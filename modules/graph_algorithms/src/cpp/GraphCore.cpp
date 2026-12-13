//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GraphCore.hpp"
#include "GraphEdgeSort.hpp"
#include <algorithm>
#include <numeric>
#include <stdexcept>
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
Graph::Graph(index_t nbNodes_, std::vector<index_t> source, std::vector<index_t> target,
    bool directed_, std::vector<std::uint64_t> ids_)
    : nbNodes(nbNodes_)
    , directed(directed_)
    , src(std::move(source))
    , dst(std::move(target))
    , ids(std::move(ids_))
{
    if (src.size() != dst.size()) {
        throw std::invalid_argument("source and target must have the same size.");
    }
    for (index_t k = 0; k < src.size(); ++k) {
        if (src[k] >= nbNodes || dst[k] >= nbNodes) {
            throw std::out_of_range("edge end node out of range.");
        }
    }
    if (ids.empty()) {
        ids.resize(src.size());
        std::iota(ids.begin(), ids.end(), static_cast<std::uint64_t>(0));
    } else if (ids.size() != src.size()) {
        throw std::invalid_argument("ids must have one entry per edge.");
    }
}
//=============================================================================
void
Graph::invalidate()
{
    outValid = false;
    inValid = false;
}
//=============================================================================
std::vector<index_t>
Graph::canonicalize()
{
    std::vector<index_t> permutation;
    sortEdges(src, dst, directed, permutation);
    std::vector<std::uint64_t> sortedIds(ids.size());
    for (index_t k = 0; k < permutation.size(); ++k) {
        sortedIds[k] = ids[permutation[k]];
    }
    ids = std::move(sortedIds);
    invalidate();
    return permutation;
}
//=============================================================================
Adjacency
Graph::buildAdjacency(bool incoming) const
{
    Adjacency adj;
    adj.offsets.assign(nbNodes + 1, 0);
    const index_t nbEdges = src.size();
    auto addCount = [&](index_t from) { adj.offsets[from + 1]++; };
    for (index_t e = 0; e < nbEdges; ++e) {
        if (directed) {
            addCount(incoming ? dst[e] : src[e]);
        } else {
            addCount(src[e]);
            if (src[e] != dst[e]) {
                addCount(dst[e]);
            }
        }
    }
    for (index_t v = 0; v < nbNodes; ++v) {
        adj.offsets[v + 1] += adj.offsets[v];
    }
    adj.targets.resize(adj.offsets[nbNodes]);
    adj.edges.resize(adj.offsets[nbNodes]);
    // edges in the standard order (sorted pairs, source <= target when undirected) fill each
    // row already sorted by (neighbour, edge position)
    bool standardOrder = true;
    for (index_t e = 0; e < nbEdges && standardOrder; ++e) {
        if (!directed && src[e] > dst[e]) {
            standardOrder = false;
        } else if (e > 0
            && (src[e - 1] > src[e] || (src[e - 1] == src[e] && dst[e - 1] > dst[e]))) {
            standardOrder = false;
        }
    }
    if (standardOrder) {
        std::vector<index_t> cursor(adj.offsets.begin(), adj.offsets.end() - 1);
        auto put = [&](index_t from, index_t to, index_t e) {
            adj.targets[cursor[from]] = to;
            adj.edges[cursor[from]] = e;
            cursor[from]++;
        };
        for (index_t e = 0; e < nbEdges; ++e) {
            if (directed) {
                if (incoming) {
                    put(dst[e], src[e], e);
                } else {
                    put(src[e], dst[e], e);
                }
            } else {
                put(src[e], dst[e], e);
                if (src[e] != dst[e]) {
                    put(dst[e], src[e], e);
                }
            }
        }
        return adj;
    }
    // otherwise half-edges (from, to, e) are bucketed by their end first, then by their start:
    // each row is sorted by (neighbour, edge position) in linear time
    std::vector<index_t> byEnd(adj.offsets[nbNodes]);
    {
        std::vector<index_t> endCursor(nbNodes + 1, 0);
        auto countEnd = [&](index_t to) { endCursor[to + 1]++; };
        for (index_t e = 0; e < nbEdges; ++e) {
            if (directed) {
                countEnd(incoming ? src[e] : dst[e]);
            } else {
                countEnd(dst[e]);
                if (src[e] != dst[e]) {
                    countEnd(src[e]);
                }
            }
        }
        for (index_t v = 0; v < nbNodes; ++v) {
            endCursor[v + 1] += endCursor[v];
        }
        // a half-edge is coded 2 e (from src to dst) or 2 e + 1 (from dst to src)
        auto placeEnd = [&](index_t to, index_t code) { byEnd[endCursor[to]++] = code; };
        for (index_t e = 0; e < nbEdges; ++e) {
            if (directed) {
                placeEnd(incoming ? src[e] : dst[e], 2 * e);
            } else {
                placeEnd(dst[e], 2 * e);
                if (src[e] != dst[e]) {
                    placeEnd(src[e], 2 * e + 1);
                }
            }
        }
    }
    std::vector<index_t> cursor(adj.offsets.begin(), adj.offsets.end() - 1);
    for (index_t code : byEnd) {
        const index_t e = code / 2;
        const bool reversedHalf = (code % 2) == 1;
        index_t from = 0;
        index_t to = 0;
        if (directed) {
            from = incoming ? dst[e] : src[e];
            to = incoming ? src[e] : dst[e];
        } else {
            from = reversedHalf ? dst[e] : src[e];
            to = reversedHalf ? src[e] : dst[e];
        }
        adj.targets[cursor[from]] = to;
        adj.edges[cursor[from]] = e;
        cursor[from]++;
    }
    return adj;
}
//=============================================================================
const Adjacency&
Graph::outAdjacency() const
{
    if (!outValid) {
        outAdj = buildAdjacency(false);
        outValid = true;
    }
    return outAdj;
}
//=============================================================================
const Adjacency&
Graph::inAdjacency() const
{
    if (!directed) {
        return outAdjacency();
    }
    if (!inValid) {
        inAdj = buildAdjacency(true);
        inValid = true;
    }
    return inAdj;
}
//=============================================================================
std::vector<index_t>
Graph::outDegree() const
{
    std::vector<index_t> deg(nbNodes, 0);
    for (index_t e = 0; e < src.size(); ++e) {
        deg[src[e]]++;
        if (!directed) {
            deg[dst[e]]++;
        }
    }
    return deg;
}
//=============================================================================
std::vector<index_t>
Graph::inDegree() const
{
    if (!directed) {
        return outDegree();
    }
    std::vector<index_t> deg(nbNodes, 0);
    for (index_t e = 0; e < dst.size(); ++e) {
        deg[dst[e]]++;
    }
    return deg;
}
//=============================================================================
static std::vector<index_t>
uniqueRow(const Adjacency& adj, index_t v)
{
    std::vector<index_t> result;
    for (index_t k = adj.offsets[v]; k < adj.offsets[v + 1]; ++k) {
        if (result.empty() || result.back() != adj.targets[k]) {
            result.push_back(adj.targets[k]);
        }
    }
    return result;
}
//=============================================================================
std::vector<index_t>
Graph::successors(index_t v) const
{
    if (v >= nbNodes) {
        throw std::out_of_range("node index out of range.");
    }
    return uniqueRow(outAdjacency(), v);
}
//=============================================================================
std::vector<index_t>
Graph::predecessors(index_t v) const
{
    if (v >= nbNodes) {
        throw std::out_of_range("node index out of range.");
    }
    return uniqueRow(inAdjacency(), v);
}
//=============================================================================
std::vector<index_t>
Graph::findEdges(index_t s, index_t t) const
{
    std::vector<index_t> result;
    if (s >= nbNodes || t >= nbNodes) {
        return result;
    }
    const Adjacency& adj = outAdjacency();
    const auto first = adj.targets.begin() + static_cast<std::ptrdiff_t>(adj.offsets[s]);
    const auto last = adj.targets.begin() + static_cast<std::ptrdiff_t>(adj.offsets[s + 1]);
    auto range = std::equal_range(first, last, t);
    for (auto it = range.first; it != range.second; ++it) {
        result.push_back(adj.edges[static_cast<index_t>(it - adj.targets.begin())]);
    }
    std::sort(result.begin(), result.end());
    result.erase(std::unique(result.begin(), result.end()), result.end());
    return result;
}
//=============================================================================
bool
Graph::isMultigraph() const
{
    const Adjacency& adj = outAdjacency();
    for (index_t v = 0; v < nbNodes; ++v) {
        for (index_t k = adj.offsets[v] + 1; k < adj.offsets[v + 1]; ++k) {
            if (adj.targets[k] == adj.targets[k - 1] && adj.edges[k] != adj.edges[k - 1]) {
                return true;
            }
        }
    }
    return false;
}
//=============================================================================
Hierarchy::Hierarchy(const std::vector<index_t>& parent) : parents(parent)
{
    const index_t n = parents.size();
    depths.assign(n, invalidIndex);
    childLists.assign(n, {});
    for (index_t v = 0; v < n; ++v) {
        if (parents[v] != invalidIndex) {
            if (parents[v] >= n) {
                throw std::out_of_range("parent index out of range.");
            }
            childLists[parents[v]].push_back(v);
        }
    }
    // iterative depth computation with cycle detection
    std::vector<index_t> path;
    for (index_t v = 0; v < n; ++v) {
        index_t u = v;
        path.clear();
        while (u != invalidIndex && depths[u] == invalidIndex) {
            path.push_back(u);
            if (path.size() > n) {
                throw std::invalid_argument("parent array contains a cycle.");
            }
            u = parents[u];
        }
        index_t d = (u == invalidIndex) ? 0 : depths[u] + 1;
        for (auto it = path.rbegin(); it != path.rend(); ++it) {
            depths[*it] = d++;
        }
    }
}
//=============================================================================
std::vector<index_t>
Hierarchy::ancestors(index_t v) const
{
    std::vector<index_t> result;
    for (index_t u = v; u != invalidIndex; u = parents[u]) {
        result.push_back(u);
    }
    return result;
}
//=============================================================================
bool
Hierarchy::isAncestor(index_t a, index_t v) const
{
    if (depths[a] > depths[v]) {
        return false;
    }
    index_t u = v;
    while (depths[u] > depths[a]) {
        u = parents[u];
    }
    return u == a;
}
//=============================================================================
index_t
Hierarchy::lowestCommonAncestor(index_t a, index_t b) const
{
    while (depths[a] > depths[b]) {
        a = parents[a];
    }
    while (depths[b] > depths[a]) {
        b = parents[b];
    }
    while (a != b) {
        a = parents[a];
        b = parents[b];
        if (a == invalidIndex || b == invalidIndex) {
            return invalidIndex;
        }
    }
    return a;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
