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
#include <cstdint>
#include <functional>
#include <queue>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
DisjointSets::DisjointSets(index_t n) : parents(n), sizes(n, 1)
{
    for (index_t v = 0; v < n; ++v) {
        parents[v] = v;
    }
}
//=============================================================================
index_t
DisjointSets::find(index_t v)
{
    while (parents[v] != v) {
        parents[v] = parents[parents[v]];
        v = parents[v];
    }
    return v;
}
//=============================================================================
bool
DisjointSets::unite(index_t a, index_t b)
{
    a = find(a);
    b = find(b);
    if (a == b) {
        return false;
    }
    if (sizes[a] < sizes[b]) {
        std::swap(a, b);
    }
    parents[b] = a;
    sizes[a] += sizes[b];
    return true;
}
//=============================================================================
std::vector<index_t>
weakComponents(const Graph& graph, index_t& count)
{
    const index_t n = graph.numNodes();
    DisjointSets sets(n);
    for (index_t e = 0; e < graph.numEdges(); ++e) {
        sets.unite(graph.edgeSource(e), graph.edgeTarget(e));
    }
    std::vector<index_t> label(n, invalidIndex);
    std::vector<index_t> bins(n);
    count = 0;
    for (index_t v = 0; v < n; ++v) {
        const index_t r = sets.find(v);
        if (label[r] == invalidIndex) {
            label[r] = count++;
        }
        bins[v] = label[r];
    }
    return bins;
}
//=============================================================================
std::vector<index_t>
strongComponents(const Graph& graph, index_t& count)
{
    if (!graph.isDirected()) {
        return weakComponents(graph, count);
    }
    const index_t n = graph.numNodes();
    const Adjacency& adj = graph.outAdjacency();
    std::vector<index_t> order(n, invalidIndex);
    std::vector<index_t> low(n, 0);
    std::vector<bool> onStack(n, false);
    std::vector<index_t> stack;
    std::vector<index_t> completion(n, invalidIndex);
    std::vector<std::pair<index_t, index_t>> calls;
    index_t counter = 0;
    index_t completed = 0;
    for (index_t r = 0; r < n; ++r) {
        if (order[r] != invalidIndex) {
            continue;
        }
        auto visit = [&](index_t v) {
            order[v] = low[v] = counter++;
            stack.push_back(v);
            onStack[v] = true;
            calls.emplace_back(v, adj.offsets[v]);
        };
        visit(r);
        while (!calls.empty()) {
            const index_t v = calls.back().first;
            const index_t k = calls.back().second;
            if (k < adj.offsets[v + 1]) {
                calls.back().second++;
                const index_t w = adj.targets[k];
                if (order[w] == invalidIndex) {
                    visit(w);
                } else if (onStack[w]) {
                    low[v] = std::min(low[v], order[w]);
                }
                continue;
            }
            calls.pop_back();
            if (low[v] == order[v]) {
                index_t w;
                do {
                    w = stack.back();
                    stack.pop_back();
                    onStack[w] = false;
                    completion[w] = completed;
                } while (w != v);
                completed++;
            }
            if (!calls.empty()) {
                const index_t parent = calls.back().first;
                low[parent] = std::min(low[parent], low[v]);
            }
        }
    }
    // Tarjan completes the sinks first: reverse to get a topological numbering
    count = completed;
    std::vector<index_t> bins(n);
    for (index_t v = 0; v < n; ++v) {
        bins[v] = count - 1 - completion[v];
    }
    return bins;
}
//=============================================================================
bool
isAcyclic(const Graph& graph)
{
    if (!graph.isDirected()) {
        return !hasCycles(graph); // forest test
    }
    const index_t n = graph.numNodes();
    const Adjacency& adj = graph.outAdjacency();
    std::vector<index_t> indeg = graph.inDegree();
    std::vector<index_t> ready;
    for (index_t v = 0; v < n; ++v) {
        if (indeg[v] == 0) {
            ready.push_back(v);
        }
    }
    index_t seen = 0;
    while (!ready.empty()) {
        const index_t v = ready.back();
        ready.pop_back();
        seen++;
        for (index_t k = adj.offsets[v]; k < adj.offsets[v + 1]; ++k) {
            if (--indeg[adj.targets[k]] == 0) {
                ready.push_back(adj.targets[k]);
            }
        }
    }
    return seen == n;
}
//=============================================================================
bool
hasCycles(const Graph& graph)
{
    if (graph.isDirected()) {
        return !isAcyclic(graph);
    }
    for (index_t e = 0; e < graph.numEdges(); ++e) {
        if (graph.edgeSource(e) == graph.edgeTarget(e)) {
            return true;
        }
    }
    if (graph.isMultigraph()) {
        return true;
    }
    index_t count = 0;
    weakComponents(graph, count);
    // a forest has exactly n - c edges
    return graph.numEdges() + count > graph.numNodes();
}
//=============================================================================
std::vector<index_t>
topologicalSort(const Graph& graph, bool stable)
{
    const index_t n = graph.numNodes();
    const Adjacency& adj = graph.outAdjacency();
    std::vector<index_t> result;
    result.reserve(n);
    if (stable) {
        std::vector<index_t> indeg = graph.inDegree();
        std::priority_queue<index_t, std::vector<index_t>, std::greater<index_t>> ready;
        for (index_t v = 0; v < n; ++v) {
            if (indeg[v] == 0) {
                ready.push(v);
            }
        }
        while (!ready.empty()) {
            const index_t v = ready.top();
            ready.pop();
            result.push_back(v);
            for (index_t k = adj.offsets[v]; k < adj.offsets[v + 1]; ++k) {
                if (--indeg[adj.targets[k]] == 0) {
                    ready.push(adj.targets[k]);
                }
            }
        }
        if (result.size() != n) {
            throw GraphAlgorithmError(
                GraphAlgorithmError::Kind::NotAcyclic, "graph is not acyclic");
        }
        return result;
    }
    std::vector<unsigned char> state(n, 0);
    std::vector<std::pair<index_t, index_t>> stack;
    for (index_t r = 0; r < n; ++r) {
        if (state[r] != 0) {
            continue;
        }
        state[r] = 1;
        stack.emplace_back(r, adj.offsets[r]);
        while (!stack.empty()) {
            const index_t v = stack.back().first;
            const index_t k = stack.back().second;
            if (k < adj.offsets[v + 1]) {
                stack.back().second++;
                const index_t w = adj.targets[k];
                if (state[w] == 1) {
                    throw GraphAlgorithmError(
                        GraphAlgorithmError::Kind::NotAcyclic, "graph is not acyclic");
                }
                if (state[w] == 0) {
                    state[w] = 1;
                    stack.emplace_back(w, adj.offsets[w]);
                }
                continue;
            }
            state[v] = 2;
            result.push_back(v);
            stack.pop_back();
        }
    }
    std::reverse(result.begin(), result.end());
    return result;
}
//=============================================================================
namespace {
    // Reachability between strong components, as bit sets (one word row per
    // component). reach[c] holds the components reached by a nonempty path.
    struct ComponentReach
    {
        index_t count = 0;
        index_t words = 0;
        std::vector<index_t> bins;
        std::vector<std::vector<index_t>> successors; // distinct, ascending
        std::vector<std::uint64_t> reach;
        bool
        test(index_t c, index_t d) const
        {
            return (reach[c * words + d / 64] >> (d % 64)) & 1u;
        }
        void
        set(index_t c, index_t d)
        {
            reach[c * words + d / 64] |= (std::uint64_t(1) << (d % 64));
        }
    };
    //=============================================================================
    ComponentReach
    componentReach(const Graph& graph)
    {
        ComponentReach cr;
        cr.bins = strongComponents(graph, cr.count);
        const index_t k = cr.count;
        cr.words = (k + 63) / 64;
        cr.reach.assign(k * cr.words, 0);
        cr.successors.assign(k, { });
        std::vector<bool> cyclic(k, false);
        std::vector<index_t> sizes(k, 0);
        for (index_t v = 0; v < graph.numNodes(); ++v) {
            sizes[cr.bins[v]]++;
        }
        for (index_t c = 0; c < k; ++c) {
            cyclic[c] = sizes[c] > 1;
        }
        for (index_t e = 0; e < graph.numEdges(); ++e) {
            const index_t a = cr.bins[graph.edgeSource(e)];
            const index_t b = cr.bins[graph.edgeTarget(e)];
            if (a == b) {
                cyclic[a] = true; // self-loop or edge inside a strong component
            } else {
                cr.successors[a].push_back(b);
            }
        }
        for (auto& s : cr.successors) {
            std::sort(s.begin(), s.end());
            s.erase(std::unique(s.begin(), s.end()), s.end());
        }
        // components are numbered in topological order: sinks have the largest numbers
        for (index_t c = k; c-- > 0;) {
            if (cyclic[c]) {
                cr.set(c, c);
            }
            for (index_t d : cr.successors[c]) {
                cr.set(c, d);
                for (index_t w = 0; w < cr.words; ++w) {
                    cr.reach[c * cr.words + w] |= cr.reach[d * cr.words + w];
                }
            }
        }
        return cr;
    }
} // namespace
//=============================================================================
std::vector<std::pair<index_t, index_t>>
transitiveClosure(const Graph& graph)
{
    const index_t n = graph.numNodes();
    ComponentReach cr = componentReach(graph);
    std::vector<std::pair<index_t, index_t>> edges;
    for (index_t u = 0; u < n; ++u) {
        const index_t c = cr.bins[u];
        for (index_t v = 0; v < n; ++v) {
            if (cr.test(c, cr.bins[v])) {
                edges.emplace_back(u, v);
            }
        }
    }
    return edges;
}
//=============================================================================
std::vector<std::pair<index_t, index_t>>
transitiveReduction(const Graph& graph)
{
    const index_t n = graph.numNodes();
    ComponentReach cr = componentReach(graph);
    std::vector<std::vector<index_t>> members(cr.count);
    for (index_t v = 0; v < n; ++v) {
        members[cr.bins[v]].push_back(v);
    }
    std::vector<std::pair<index_t, index_t>> edges;
    for (index_t c = 0; c < cr.count; ++c) {
        const std::vector<index_t>& m = members[c];
        if (m.size() > 1) {
            for (size_t i = 0; i < m.size(); ++i) {
                edges.emplace_back(m[i], m[(i + 1) % m.size()]);
            }
        } else if (cr.test(c, c)) {
            edges.emplace_back(m[0], m[0]); // self-loop keeps the node reachable from itself
        }
        for (index_t d : cr.successors[c]) {
            bool redundant = false;
            for (index_t other : cr.successors[c]) {
                if (other != d && cr.test(other, d)) {
                    redundant = true;
                    break;
                }
            }
            if (!redundant) {
                edges.emplace_back(m[0], members[d][0]);
            }
        }
    }
    std::sort(edges.begin(), edges.end());
    return edges;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
