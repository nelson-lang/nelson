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
#include <cmath>
#include <deque>
#include <functional>
#include <limits>
#include <queue>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
namespace {
    //=========================================================================
    // Residual network: arcs 2k and 2k + 1 are the two directions of edge k.
    struct Residual
    {
        std::vector<index_t> head;
        std::vector<double> capacity;
        std::vector<double> cost;
        std::vector<std::vector<index_t>> arcsOf;
    };
    //=========================================================================
    Residual
    buildResidual(const Graph& graph, const std::vector<double>& capacity,
        const std::vector<double>* cost, bool symmetricCapacity)
    {
        const index_t n = graph.numNodes();
        const index_t m = graph.numEdges();
        Residual r;
        r.head.resize(2 * m);
        r.capacity.resize(2 * m);
        r.cost.assign(2 * m, 0.0);
        r.arcsOf.resize(n);
        for (index_t k = 0; k < m; ++k) {
            const index_t u = graph.edgeSource(k);
            const index_t v = graph.edgeTarget(k);
            r.head[2 * k] = v;
            r.head[2 * k + 1] = u;
            r.capacity[2 * k] = capacity[k];
            r.capacity[2 * k + 1] = symmetricCapacity ? capacity[k] : 0.0;
            if (cost != nullptr) {
                r.cost[2 * k] = (*cost)[k];
                r.cost[2 * k + 1] = -(*cost)[k];
            }
            if (u != v) {
                r.arcsOf[u].push_back(2 * k);
                r.arcsOf[v].push_back(2 * k + 1);
            }
        }
        return r;
    }
    //=========================================================================
    void
    checkCapacities(const Graph& graph, const std::vector<double>& capacity)
    {
        if (capacity.size() != graph.numEdges()) {
            throw GraphAlgorithmError(
                GraphAlgorithmError::Kind::InvalidWeights, "invalid capacities");
        }
        for (double c : capacity) {
            if (!(c >= 0) || std::isinf(c)) {
                throw GraphAlgorithmError(
                    GraphAlgorithmError::Kind::NegativeWeight, "invalid capacities");
            }
        }
    }
    //=========================================================================
} // namespace
//=============================================================================
MaxFlowResult
maxFlow(const Graph& graph, const std::vector<double>& capacity, index_t source, index_t sink)
{
    checkCapacities(graph, capacity);
    const index_t n = graph.numNodes();
    const index_t m = graph.numEdges();
    MaxFlowResult result;
    result.value = 0;
    result.flow.assign(m, 0.0);
    result.sourceSide.assign(n, false);
    if (source >= n || sink >= n) {
        return result;
    }
    Residual r = buildResidual(graph, capacity, nullptr, !graph.isDirected());
    std::vector<double> residual = r.capacity;
    // Dinic: level graph by breadth-first search, then blocking flows.
    std::vector<index_t> level(n);
    std::vector<index_t> next(n);
    auto bfs = [&]() {
        std::fill(level.begin(), level.end(), invalidIndex);
        std::deque<index_t> queue;
        level[source] = 0;
        queue.push_back(source);
        while (!queue.empty()) {
            index_t u = queue.front();
            queue.pop_front();
            for (index_t a : r.arcsOf[u]) {
                index_t v = r.head[a];
                if (residual[a] > 0 && level[v] == invalidIndex) {
                    level[v] = level[u] + 1;
                    queue.push_back(v);
                }
            }
        }
        return level[sink] != invalidIndex;
    };
    if (source != sink) {
        std::vector<index_t> pathArcs;
        while (bfs()) {
            std::fill(next.begin(), next.end(), 0);
            // iterative depth-first search for augmenting paths in the level graph
            while (true) {
                pathArcs.clear();
                index_t u = source;
                bool found = false;
                while (true) {
                    if (u == sink) {
                        found = true;
                        break;
                    }
                    bool advanced = false;
                    while (next[u] < r.arcsOf[u].size()) {
                        index_t a = r.arcsOf[u][next[u]];
                        index_t v = r.head[a];
                        if (residual[a] > 0 && level[v] == level[u] + 1) {
                            pathArcs.push_back(a);
                            u = v;
                            advanced = true;
                            break;
                        }
                        ++next[u];
                    }
                    if (!advanced) {
                        if (pathArcs.empty()) {
                            break;
                        }
                        // dead end: retreat and skip the arc that led here
                        level[u] = invalidIndex;
                        index_t a = pathArcs.back();
                        pathArcs.pop_back();
                        u = r.head[a ^ 1];
                        ++next[u];
                    }
                }
                if (!found) {
                    break;
                }
                double push = std::numeric_limits<double>::infinity();
                for (index_t a : pathArcs) {
                    push = std::min(push, residual[a]);
                }
                for (index_t a : pathArcs) {
                    residual[a] -= push;
                    residual[a ^ 1] += push;
                }
                result.value += push;
            }
        }
    }
    for (index_t k = 0; k < m; ++k) {
        // net flow from source to target of edge k (signed for an undirected edge)
        result.flow[k] = r.capacity[2 * k] - residual[2 * k];
    }
    // minimum cut: nodes still reachable from the source in the residual network
    std::deque<index_t> queue;
    result.sourceSide[source] = true;
    queue.push_back(source);
    while (!queue.empty()) {
        index_t u = queue.front();
        queue.pop_front();
        for (index_t a : r.arcsOf[u]) {
            index_t v = r.head[a];
            if (residual[a] > 0 && !result.sourceSide[v]) {
                result.sourceSide[v] = true;
                queue.push_back(v);
            }
        }
    }
    return result;
}
//=============================================================================
MinCostFlowResult
minCostFlow(const Graph& graph, const std::vector<double>& capacity,
    const std::vector<double>& cost, index_t source, index_t sink, double amount)
{
    checkCapacities(graph, capacity);
    if (cost.size() != graph.numEdges()) {
        throw GraphAlgorithmError(GraphAlgorithmError::Kind::InvalidWeights, "invalid costs");
    }
    for (double c : cost) {
        if (std::isnan(c) || std::isinf(c)) {
            throw GraphAlgorithmError(GraphAlgorithmError::Kind::InvalidWeights, "invalid costs");
        }
    }
    const index_t n = graph.numNodes();
    const index_t m = graph.numEdges();
    const double inf = std::numeric_limits<double>::infinity();
    MinCostFlowResult result;
    result.value = 0;
    result.cost = 0;
    result.flow.assign(m, 0.0);
    if (source >= n || sink >= n || source == sink) {
        return result;
    }
    // An undirected edge is a pair of opposite arcs with the same cost: model
    // it as a second directed edge.
    std::vector<index_t> s, t;
    std::vector<double> cap, cst;
    std::vector<index_t> owner;
    for (index_t k = 0; k < m; ++k) {
        s.push_back(graph.edgeSource(k));
        t.push_back(graph.edgeTarget(k));
        cap.push_back(capacity[k]);
        cst.push_back(cost[k]);
        owner.push_back(k);
        if (!graph.isDirected()) {
            if (cost[k] < 0) {
                throw GraphAlgorithmError(
                    GraphAlgorithmError::Kind::NegativeCycle, "negative cycle");
            }
            s.push_back(graph.edgeTarget(k));
            t.push_back(graph.edgeSource(k));
            cap.push_back(capacity[k]);
            cst.push_back(cost[k]);
            owner.push_back(k);
        }
    }
    Graph arcs(n, s, t, true);
    Residual r = buildResidual(arcs, cap, &cst, false);
    std::vector<double> residual = r.capacity;
    // potentials from Bellman-Ford (costs may be negative, cycles may not)
    std::vector<double> potential(n, inf);
    potential[source] = 0;
    for (index_t round = 0; round <= n; ++round) {
        bool changed = false;
        for (index_t a = 0; a < r.head.size(); ++a) {
            if (residual[a] <= 0) {
                continue;
            }
            index_t u = r.head[a ^ 1];
            if (potential[u] == inf) {
                continue;
            }
            double d = potential[u] + r.cost[a];
            if (d < potential[r.head[a]]) {
                potential[r.head[a]] = d;
                changed = true;
            }
        }
        if (!changed) {
            break;
        }
        if (round == n) {
            throw GraphAlgorithmError(GraphAlgorithmError::Kind::NegativeCycle, "negative cycle");
        }
    }
    for (double& p : potential) {
        if (p == inf) {
            p = 0;
        }
    }
    // successive shortest paths (Dijkstra on reduced costs)
    std::vector<double> dist(n);
    std::vector<index_t> viaArc(n);
    using Item = std::pair<double, index_t>;
    while (result.value < amount) {
        std::fill(dist.begin(), dist.end(), inf);
        std::fill(viaArc.begin(), viaArc.end(), invalidIndex);
        std::priority_queue<Item, std::vector<Item>, std::greater<Item>> heap;
        dist[source] = 0;
        heap.push({ 0.0, source });
        while (!heap.empty()) {
            auto [d, u] = heap.top();
            heap.pop();
            if (d > dist[u]) {
                continue;
            }
            for (index_t a : r.arcsOf[u]) {
                if (residual[a] <= 0) {
                    continue;
                }
                index_t v = r.head[a];
                double reduced = r.cost[a] + potential[u] - potential[v];
                if (reduced < 0) {
                    reduced = 0; // rounding
                }
                if (d + reduced < dist[v]) {
                    dist[v] = d + reduced;
                    viaArc[v] = a;
                    heap.push({ dist[v], v });
                }
            }
        }
        if (dist[sink] == inf) {
            break;
        }
        for (index_t v = 0; v < n; ++v) {
            if (dist[v] < inf) {
                potential[v] += dist[v];
            }
        }
        double push = amount - result.value;
        for (index_t v = sink; v != source; v = r.head[viaArc[v] ^ 1]) {
            push = std::min(push, residual[viaArc[v]]);
        }
        for (index_t v = sink; v != source; v = r.head[viaArc[v] ^ 1]) {
            residual[viaArc[v]] -= push;
            residual[viaArc[v] ^ 1] += push;
            result.cost += push * r.cost[viaArc[v]];
        }
        result.value += push;
    }
    for (index_t a = 0; a < owner.size(); ++a) {
        double f = cap[a] - residual[2 * a];
        if (graph.isDirected() || (a % 2) == 0) {
            result.flow[owner[a]] += f;
        } else {
            result.flow[owner[a]] -= f;
        }
    }
    return result;
}
//=============================================================================
std::vector<index_t>
eulerTrail(const Graph& graph, bool closed, bool& exists)
{
    const index_t n = graph.numNodes();
    const index_t m = graph.numEdges();
    exists = false;
    std::vector<index_t> trail;
    if (m == 0) {
        exists = closed;
        return trail;
    }
    // degree conditions
    std::vector<long long> balance(n, 0);
    for (index_t k = 0; k < m; ++k) {
        if (graph.isDirected()) {
            balance[graph.edgeSource(k)] += 1;
            balance[graph.edgeTarget(k)] -= 1;
        } else {
            balance[graph.edgeSource(k)] += 1;
            balance[graph.edgeTarget(k)] += 1;
        }
    }
    index_t start = invalidIndex;
    index_t firstWithEdges = invalidIndex;
    index_t odd = 0;
    for (index_t v = 0; v < n; ++v) {
        bool hasEdges = graph.outAdjacency().degree(v) > 0
            || (graph.isDirected() && graph.inAdjacency().degree(v) > 0);
        if (hasEdges && firstWithEdges == invalidIndex) {
            firstWithEdges = v;
        }
        if (graph.isDirected()) {
            if (balance[v] == 1) {
                if (start != invalidIndex || closed) {
                    return trail;
                }
                start = v;
                ++odd;
            } else if (balance[v] == -1) {
                if (closed) {
                    return trail;
                }
                ++odd;
            } else if (balance[v] != 0) {
                return trail;
            }
        } else if (balance[v] % 2 != 0) {
            if (closed) {
                return trail;
            }
            if (start == invalidIndex) {
                start = v;
            }
            ++odd;
        }
    }
    if (!closed && odd != 2) {
        return trail;
    }
    if (start == invalidIndex) {
        start = firstWithEdges;
    }
    // Hierholzer, iterative; neighbours in adjacency order
    const Adjacency& adj = graph.outAdjacency();
    std::vector<index_t> next(n, 0);
    std::vector<bool> used(m, false);
    std::vector<std::pair<index_t, index_t>> stack; // (node, edge that reached it)
    stack.push_back({ start, invalidIndex });
    while (!stack.empty()) {
        index_t u = stack.back().first;
        bool moved = false;
        while (next[u] < adj.degree(u)) {
            index_t pos = adj.offsets[u] + next[u];
            ++next[u];
            index_t e = adj.edges[pos];
            if (used[e]) {
                continue;
            }
            used[e] = true;
            stack.push_back({ adj.targets[pos], e });
            moved = true;
            break;
        }
        if (!moved) {
            if (stack.back().second != invalidIndex) {
                trail.push_back(stack.back().second);
            }
            stack.pop_back();
        }
    }
    if (trail.size() != m) {
        trail.clear();
        return trail; // edges in more than one component
    }
    std::reverse(trail.begin(), trail.end());
    exists = true;
    return trail;
}
//=============================================================================
std::vector<std::pair<index_t, index_t>>
condensationEdges(const Graph& graph, const std::vector<index_t>& bins)
{
    std::vector<std::pair<index_t, index_t>> edges;
    for (index_t k = 0; k < graph.numEdges(); ++k) {
        index_t a = bins[graph.edgeSource(k)];
        index_t b = bins[graph.edgeTarget(k)];
        if (a != b) {
            edges.push_back({ a, b });
        }
    }
    std::sort(edges.begin(), edges.end());
    edges.erase(std::unique(edges.begin(), edges.end()), edges.end());
    return edges;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
