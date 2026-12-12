//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <deque>
#include <functional>
#include <limits>
#include <queue>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
ShortestPathTree
shortestPaths(const Graph& graph, const std::vector<double>& weights, index_t source,
    PathMethod method, bool reverse)
{
    const index_t n = graph.numNodes();
    const double inf = std::numeric_limits<double>::infinity();
    ShortestPathTree tree;
    tree.distance.assign(n, inf);
    tree.parent.assign(n, invalidIndex);
    tree.parentEdge.assign(n, invalidIndex);
    if (source >= n) {
        return tree;
    }
    const Adjacency& adj
        = (reverse && graph.isDirected()) ? graph.inAdjacency() : graph.outAdjacency();
    auto weight = [&](index_t e) { return method == PathMethod::Unweighted ? 1.0 : weights[e]; };
    if (method != PathMethod::Unweighted && weights.size() != graph.numEdges()) {
        throw GraphAlgorithmError(GraphAlgorithmError::Kind::InvalidWeights, "invalid weights");
    }
    tree.distance[source] = 0;
    // strict improvement only: the first lightest edge and the first path found are kept
    auto relax = [&](index_t u, index_t k) {
        const index_t w = adj.targets[k];
        const index_t e = adj.edges[k];
        const double d = tree.distance[u] + weight(e);
        if (d < tree.distance[w]) {
            tree.distance[w] = d;
            tree.parent[w] = u;
            tree.parentEdge[w] = e;
            return true;
        }
        return false;
    };
    switch (method) {
    case PathMethod::Unweighted: {
        std::deque<index_t> queue { source };
        while (!queue.empty()) {
            const index_t u = queue.front();
            queue.pop_front();
            for (index_t k = adj.offsets[u]; k < adj.offsets[u + 1]; ++k) {
                if (tree.distance[adj.targets[k]] == inf && relax(u, k)) {
                    queue.push_back(adj.targets[k]);
                }
            }
        }
    } break;
    case PathMethod::Positive: {
        for (double w : weights) {
            if (w < 0) {
                throw GraphAlgorithmError(
                    GraphAlgorithmError::Kind::NegativeWeight, "negative weight");
            }
        }
        using Item = std::pair<double, index_t>;
        std::priority_queue<Item, std::vector<Item>, std::greater<Item>> heap;
        std::vector<bool> done(n, false);
        heap.emplace(0.0, source);
        while (!heap.empty()) {
            const index_t u = heap.top().second;
            heap.pop();
            if (done[u]) {
                continue;
            }
            done[u] = true;
            for (index_t k = adj.offsets[u]; k < adj.offsets[u + 1]; ++k) {
                if (!done[adj.targets[k]] && relax(u, k)) {
                    heap.emplace(tree.distance[adj.targets[k]], adj.targets[k]);
                }
            }
        }
    } break;
    case PathMethod::Mixed: {
        // queue-based Bellman-Ford; a path of n edges reveals a negative cycle
        std::deque<index_t> queue { source };
        std::vector<bool> queued(n, false);
        std::vector<index_t> edgesOnPath(n, 0);
        queued[source] = true;
        while (!queue.empty()) {
            const index_t u = queue.front();
            queue.pop_front();
            queued[u] = false;
            for (index_t k = adj.offsets[u]; k < adj.offsets[u + 1]; ++k) {
                const index_t w = adj.targets[k];
                if (relax(u, k)) {
                    edgesOnPath[w] = edgesOnPath[u] + 1;
                    if (edgesOnPath[w] >= n || w == source) {
                        throw GraphAlgorithmError(
                            GraphAlgorithmError::Kind::NegativeCycle, "negative cycle");
                    }
                    if (!queued[w]) {
                        queued[w] = true;
                        queue.push_back(w);
                    }
                }
            }
        }
    } break;
    case PathMethod::Acyclic: {
        std::vector<index_t> order = topologicalSort(graph, false);
        if (reverse) {
            std::reverse(order.begin(), order.end());
        }
        for (index_t u : order) {
            if (tree.distance[u] == inf) {
                continue;
            }
            for (index_t k = adj.offsets[u]; k < adj.offsets[u + 1]; ++k) {
                relax(u, k);
            }
        }
    } break;
    }
    return tree;
}
//=============================================================================
SpanningForest
minimumSpanningTree(
    const Graph& graph, const std::vector<double>& weights, index_t root, bool prim, bool forest)
{
    const index_t n = graph.numNodes();
    const index_t m = graph.numEdges();
    SpanningForest result;
    result.parent.assign(n, invalidIndex);
    result.inTree.assign(n, false);
    if (n == 0 || root >= n) {
        return result;
    }
    const Adjacency& adj = graph.outAdjacency();
    auto weight = [&](index_t e) { return weights.empty() ? 1.0 : weights[e]; };
    if (prim) {
        using Item = std::pair<std::pair<double, index_t>, index_t>; // ((weight, edge), node)
        std::priority_queue<Item, std::vector<Item>, std::greater<Item>> heap;
        auto grow = [&](index_t r) {
            result.inTree[r] = true;
            auto push = [&](index_t u) {
                for (index_t k = adj.offsets[u]; k < adj.offsets[u + 1]; ++k) {
                    const index_t w = adj.targets[k];
                    if (!result.inTree[w]) {
                        heap.push({ { weight(adj.edges[k]), adj.edges[k] }, w });
                    }
                }
            };
            push(r);
            while (!heap.empty()) {
                const index_t e = heap.top().first.second;
                const index_t w = heap.top().second;
                heap.pop();
                if (result.inTree[w]) {
                    continue;
                }
                result.inTree[w] = true;
                result.parent[w]
                    = (graph.edgeSource(e) == w) ? graph.edgeTarget(e) : graph.edgeSource(e);
                result.edges.push_back(e);
                push(w);
            }
        };
        grow(root);
        if (forest) {
            for (index_t v = 0; v < n; ++v) {
                if (!result.inTree[v]) {
                    grow(v);
                }
            }
        }
    } else {
        std::vector<index_t> order(m);
        for (index_t e = 0; e < m; ++e) {
            order[e] = e;
        }
        std::stable_sort(order.begin(), order.end(),
            [&](index_t a, index_t b) { return weight(a) < weight(b); });
        DisjointSets sets(n);
        std::vector<index_t> chosen;
        for (index_t e : order) {
            if (sets.unite(graph.edgeSource(e), graph.edgeTarget(e))) {
                chosen.push_back(e);
            }
        }
        // orient the selected edges away from the roots
        std::vector<std::vector<std::pair<index_t, index_t>>> treeAdj(n);
        for (index_t e : chosen) {
            treeAdj[graph.edgeSource(e)].emplace_back(graph.edgeTarget(e), e);
            treeAdj[graph.edgeTarget(e)].emplace_back(graph.edgeSource(e), e);
        }
        auto orient = [&](index_t r) {
            std::deque<index_t> queue { r };
            result.inTree[r] = true;
            while (!queue.empty()) {
                const index_t u = queue.front();
                queue.pop_front();
                for (const auto& [w, e] : treeAdj[u]) {
                    if (!result.inTree[w]) {
                        result.inTree[w] = true;
                        result.parent[w] = u;
                        result.edges.push_back(e);
                        queue.push_back(w);
                    }
                }
            }
        };
        orient(root);
        if (forest) {
            for (index_t v = 0; v < n; ++v) {
                if (!result.inTree[v]) {
                    orient(v);
                }
            }
        }
    }
    std::sort(result.edges.begin(), result.edges.end());
    return result;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
