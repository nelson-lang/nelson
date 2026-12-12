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
#include <limits>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
BiconnectedComponents
biconnectedComponents(const Graph& graph)
{
    const index_t n = graph.numNodes();
    const index_t m = graph.numEdges();
    const Adjacency& adj = graph.outAdjacency();
    BiconnectedComponents result;
    result.edgeBins.assign(m, invalidIndex);
    result.count = 0;
    std::vector<index_t> disc(n, invalidIndex);
    std::vector<index_t> low(n, 0);
    std::vector<bool> isCut(n, false);
    std::vector<index_t> edgeStack;
    struct Frame
    {
        index_t node;
        index_t parentEdge;
        index_t next; // position in the adjacency of node
        index_t children;
    };
    index_t time = 0;
    for (index_t root = 0; root < n; ++root) {
        if (disc[root] != invalidIndex) {
            continue;
        }
        std::vector<Frame> stack;
        disc[root] = low[root] = time++;
        stack.push_back({ root, invalidIndex, adj.offsets[root], 0 });
        while (!stack.empty()) {
            Frame& f = stack.back();
            const index_t u = f.node;
            if (f.next < adj.offsets[u + 1]) {
                const index_t pos = f.next++;
                const index_t w = adj.targets[pos];
                const index_t e = adj.edges[pos];
                if (w == u || e == f.parentEdge) {
                    continue; // self-loop, or the edge back to the parent
                }
                if (disc[w] == invalidIndex) {
                    edgeStack.push_back(e);
                    disc[w] = low[w] = time++;
                    ++f.children;
                    stack.push_back({ w, e, adj.offsets[w], 0 });
                } else if (disc[w] < disc[u]) {
                    edgeStack.push_back(e);
                    low[u] = std::min(low[u], disc[w]);
                }
                continue;
            }
            // u is finished
            const index_t parentEdge = f.parentEdge;
            const index_t children = f.children;
            stack.pop_back();
            if (stack.empty()) {
                if (children > 1) {
                    isCut[u] = true; // root with two or more tree children
                }
                continue;
            }
            Frame& p = stack.back();
            const index_t v = p.node;
            low[v] = std::min(low[v], low[u]);
            if (low[u] >= disc[v]) {
                if (stack.size() > 1) {
                    isCut[v] = true;
                }
                // pop the component closed by the tree edge v-u
                while (!edgeStack.empty()) {
                    index_t e = edgeStack.back();
                    edgeStack.pop_back();
                    result.edgeBins[e] = result.count;
                    if (e == parentEdge) {
                        break;
                    }
                }
                ++result.count;
            }
        }
    }
    for (index_t v = 0; v < n; ++v) {
        if (isCut[v]) {
            result.cutVertices.push_back(v);
        }
    }
    return result;
}
//=============================================================================
namespace {
    //=========================================================================
    // Cycle given as nodes c[0..k-1] and edges[i] from c[i] to c[i + 1]
    // (the last edge closes the cycle). Rotate to start at the smallest node;
    // for an undirected graph, walk towards the smaller of its two neighbours.
    void
    canonicalCycle(std::vector<index_t>& nodes, std::vector<index_t>& edges, bool undirected)
    {
        const index_t k = nodes.size();
        if (k <= 1) {
            return;
        }
        index_t first
            = static_cast<index_t>(std::min_element(nodes.begin(), nodes.end()) - nodes.begin());
        std::rotate(nodes.begin(), nodes.begin() + first, nodes.end());
        std::rotate(edges.begin(), edges.begin() + first, edges.end());
        if (!undirected) {
            return;
        }
        bool reverse = false;
        if (k == 2) {
            reverse = edges[1] < edges[0];
        } else {
            reverse = nodes[k - 1] < nodes[1];
        }
        if (reverse) {
            // c0 c(k-1) ... c1, edges: e(k-1), e(k-2), ..., e0
            std::reverse(nodes.begin() + 1, nodes.end());
            std::reverse(edges.begin(), edges.end());
        }
    }
    //=========================================================================
} // namespace
//=============================================================================
CycleList
cycleBasis(const Graph& graph)
{
    const index_t n = graph.numNodes();
    const index_t m = graph.numEdges();
    const Adjacency& adj = graph.outAdjacency();
    CycleList result;
    // degree without self-loops
    std::vector<index_t> degree(n, 0);
    for (index_t k = 0; k < m; ++k) {
        if (graph.edgeSource(k) != graph.edgeTarget(k)) {
            ++degree[graph.edgeSource(k)];
            ++degree[graph.edgeTarget(k)];
        }
    }
    index_t count = 0;
    std::vector<index_t> comp = weakComponents(graph, count);
    // root of each component: its node of largest degree (smallest index on ties)
    std::vector<index_t> root(count, invalidIndex);
    for (index_t v = 0; v < n; ++v) {
        index_t c = comp[v];
        if (root[c] == invalidIndex || degree[v] > degree[root[c]]) {
            root[c] = v;
        }
    }
    // breadth-first spanning forest from the roots
    std::vector<index_t> parent(n, invalidIndex);
    std::vector<index_t> parentEdge(n, invalidIndex);
    std::vector<index_t> depth(n, 0);
    std::vector<bool> seen(n, false);
    std::vector<bool> treeEdge(m, false);
    for (index_t c = 0; c < count; ++c) {
        std::deque<index_t> queue;
        seen[root[c]] = true;
        queue.push_back(root[c]);
        while (!queue.empty()) {
            index_t u = queue.front();
            queue.pop_front();
            for (index_t pos = adj.offsets[u]; pos < adj.offsets[u + 1]; ++pos) {
                index_t w = adj.targets[pos];
                if (!seen[w]) {
                    seen[w] = true;
                    parent[w] = u;
                    parentEdge[w] = adj.edges[pos];
                    depth[w] = depth[u] + 1;
                    treeEdge[adj.edges[pos]] = true;
                    queue.push_back(w);
                }
            }
        }
    }
    // one cycle per edge outside the tree, in edge order
    for (index_t e = 0; e < m; ++e) {
        if (treeEdge[e]) {
            continue;
        }
        index_t u = graph.edgeSource(e);
        index_t v = graph.edgeTarget(e);
        std::vector<index_t> nodes;
        std::vector<index_t> edges;
        if (u == v) {
            nodes.push_back(u);
            edges.push_back(e);
        } else {
            // walk u -> ... -> lca <- ... <- v, then close with e (v -> u)
            std::vector<index_t> up, upEdges, down, downEdges;
            index_t a = u, b = v;
            while (depth[a] > depth[b]) {
                up.push_back(a);
                upEdges.push_back(parentEdge[a]);
                a = parent[a];
            }
            while (depth[b] > depth[a]) {
                down.push_back(b);
                downEdges.push_back(parentEdge[b]);
                b = parent[b];
            }
            while (a != b) {
                up.push_back(a);
                upEdges.push_back(parentEdge[a]);
                a = parent[a];
                down.push_back(b);
                downEdges.push_back(parentEdge[b]);
                b = parent[b];
            }
            nodes = up;
            edges = upEdges;
            nodes.push_back(a); // lowest common ancestor
            for (index_t i = down.size(); i-- > 0;) {
                edges.push_back(downEdges[i]);
                nodes.push_back(down[i]);
            }
            edges.push_back(e);
        }
        canonicalCycle(nodes, edges, true);
        result.nodes.push_back(nodes);
        result.edges.push_back(edges);
    }
    return result;
}
//=============================================================================
CycleList
allPaths(const Graph& graph, index_t source, index_t target, index_t maxCount, index_t maxLength,
    index_t minLength)
{
    const index_t n = graph.numNodes();
    const Adjacency& adj = graph.outAdjacency();
    CycleList result;
    if (source >= n || target >= n || maxCount == 0) {
        return result;
    }
    if (source == target) {
        if (minLength == 0) {
            result.nodes.push_back({ source });
            result.edges.push_back({ });
        }
        return result;
    }
    // nodes that can still reach the target
    std::vector<bool> useful(n, false);
    {
        const Adjacency& back = graph.inAdjacency();
        std::deque<index_t> queue;
        useful[target] = true;
        queue.push_back(target);
        while (!queue.empty()) {
            index_t u = queue.front();
            queue.pop_front();
            for (index_t pos = back.offsets[u]; pos < back.offsets[u + 1]; ++pos) {
                index_t w = back.targets[pos];
                if (!useful[w]) {
                    useful[w] = true;
                    queue.push_back(w);
                }
            }
        }
    }
    if (!useful[source]) {
        return result;
    }
    std::vector<bool> onPath(n, false);
    std::vector<index_t> nodes { source };
    std::vector<index_t> edges;
    std::vector<index_t> next { adj.offsets[source] };
    onPath[source] = true;
    while (!next.empty()) {
        index_t u = nodes.back();
        index_t& pos = next.back();
        if (pos >= adj.offsets[u + 1]) {
            onPath[u] = false;
            nodes.pop_back();
            next.pop_back();
            if (!edges.empty()) {
                edges.pop_back();
            }
            continue;
        }
        index_t w = adj.targets[pos];
        index_t e = adj.edges[pos];
        ++pos;
        if (onPath[w] || !useful[w] || edges.size() + 1 > maxLength) {
            continue;
        }
        if (w == target) {
            if (edges.size() + 1 >= minLength) {
                std::vector<index_t> p = nodes;
                p.push_back(w);
                std::vector<index_t> pe = edges;
                pe.push_back(e);
                result.nodes.push_back(p);
                result.edges.push_back(pe);
                if (result.nodes.size() >= maxCount) {
                    return result;
                }
            }
            continue;
        }
        onPath[w] = true;
        nodes.push_back(w);
        edges.push_back(e);
        next.push_back(adj.offsets[w]);
    }
    return result;
}
//=============================================================================
CycleList
allCycles(const Graph& graph, index_t maxCount, index_t maxLength, index_t minLength)
{
    // Johnson's algorithm: a node stays blocked while no cycle through it can
    // close, which bounds the work between two cycles. Neighbors are visited in
    // increasing order and the start node is the smallest, so cycles come out
    // in lexicographic order.
    const index_t n = graph.numNodes();
    const bool undirected = !graph.isDirected();
    const Adjacency& adj = graph.outAdjacency();
    const Adjacency& back = graph.inAdjacency();
    CycleList result;
    if (maxCount == 0 || maxLength == 0) {
        return result;
    }
    auto emit = [&](const std::vector<index_t>& nodes, const std::vector<index_t>& edges) {
        index_t len = edges.size();
        if (len >= minLength && len <= maxLength) {
            result.nodes.push_back(nodes);
            result.edges.push_back(edges);
        }
        return result.nodes.size() >= maxCount;
    };
    std::vector<bool> useful(n, false);
    std::vector<bool> blocked(n, false);
    std::vector<std::vector<index_t>> blockedBy(n);
    std::vector<index_t> touched;
    std::vector<index_t> unblockStack;
    auto unblock = [&](index_t u) {
        unblockStack.assign(1, u);
        while (!unblockStack.empty()) {
            index_t v = unblockStack.back();
            unblockStack.pop_back();
            if (!blocked[v]) {
                continue;
            }
            blocked[v] = false;
            for (index_t w : blockedBy[v]) {
                if (blocked[w]) {
                    unblockStack.push_back(w);
                }
            }
            blockedBy[v].clear();
        }
    };
    struct Frame
    {
        index_t node;
        index_t pos;
        bool found;
    };
    for (index_t s = 0; s < n; ++s) {
        // self-loops at s
        for (index_t pos = adj.offsets[s]; pos < adj.offsets[s + 1]; ++pos) {
            if (adj.targets[pos] == s) {
                index_t e = adj.edges[pos];
                // an undirected self-loop is listed twice in the adjacency
                if (undirected && pos > adj.offsets[s] && adj.edges[pos - 1] == e) {
                    continue;
                }
                if (emit({ s }, { e })) {
                    return result;
                }
            }
        }
        // nodes > s that can reach s through nodes > s
        for (index_t v : touched) {
            useful[v] = false;
            blocked[v] = false;
            blockedBy[v].clear();
        }
        touched.clear();
        std::deque<index_t> queue;
        queue.push_back(s);
        touched.push_back(s);
        useful[s] = true;
        while (!queue.empty()) {
            index_t u = queue.front();
            queue.pop_front();
            for (index_t pos = back.offsets[u]; pos < back.offsets[u + 1]; ++pos) {
                index_t w = back.targets[pos];
                if (w > s && !useful[w]) {
                    useful[w] = true;
                    touched.push_back(w);
                    queue.push_back(w);
                }
            }
        }
        if (touched.size() == 1) {
            continue;
        }
        std::vector<index_t> nodes { s };
        std::vector<index_t> edges;
        std::vector<Frame> stack;
        blocked[s] = true;
        stack.push_back({ s, adj.offsets[s], false });
        while (!stack.empty()) {
            Frame& f = stack.back();
            const index_t u = f.node;
            if (f.pos == adj.offsets[u] && u != s) {
                // cycles closing at u (before the extensions: s is the smallest neighbor)
                for (index_t pos = adj.offsets[u]; pos < adj.offsets[u + 1]; ++pos) {
                    if (adj.targets[pos] != s) {
                        continue;
                    }
                    index_t e = adj.edges[pos];
                    bool emitIt = true;
                    if (undirected) {
                        if (nodes.size() == 2) {
                            if (e == edges[0]) {
                                continue; // back along the same edge: not a cycle
                            }
                            emitIt = e > edges[0]; // a pair of parallel edges, listed once
                        } else {
                            emitIt = nodes.back() > nodes[1]; // canonical direction
                        }
                    }
                    f.found = true;
                    if (emitIt && edges.size() + 1 <= maxLength) {
                        std::vector<index_t> ce = edges;
                        ce.push_back(e);
                        if (emit(nodes, ce)) {
                            return result;
                        }
                    }
                }
            }
            bool descended = false;
            if (edges.size() + 1 >= maxLength) {
                // cut by the length limit: keep the node free for shorter paths
                f.found = true;
                f.pos = adj.offsets[u + 1];
            }
            while (f.pos < adj.offsets[u + 1]) {
                index_t w = adj.targets[f.pos];
                index_t e = adj.edges[f.pos];
                ++f.pos;
                if (w <= s || !useful[w] || blocked[w]) {
                    continue;
                }
                blocked[w] = true;
                nodes.push_back(w);
                edges.push_back(e);
                stack.push_back({ w, adj.offsets[w], false });
                descended = true;
                break;
            }
            if (descended) {
                continue;
            }
            // u is finished
            const bool found = f.found;
            if (found) {
                unblock(u);
            } else {
                for (index_t pos = adj.offsets[u]; pos < adj.offsets[u + 1]; ++pos) {
                    index_t w = adj.targets[pos];
                    if (w > s && useful[w]) {
                        std::vector<index_t>& list = blockedBy[w];
                        if (std::find(list.begin(), list.end(), u) == list.end()) {
                            list.push_back(u);
                        }
                    }
                }
            }
            stack.pop_back();
            nodes.pop_back();
            if (!edges.empty()) {
                edges.pop_back();
            }
            if (!stack.empty() && found) {
                stack.back().found = true;
            }
        }
    }
    return result;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
