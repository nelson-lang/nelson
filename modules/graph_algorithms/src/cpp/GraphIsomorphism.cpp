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
#include <map>
#include <tuple>
#include <utility>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
namespace {
    //=========================================================================
    using Key = std::pair<index_t, index_t>;
    // Edges between each pair of nodes, as (label, edge) sorted by label then edge.
    using PairEdges = std::map<Key, std::vector<std::pair<index_t, index_t>>>;
    //=========================================================================
    Key
    pairKey(bool directed, index_t a, index_t b)
    {
        if (!directed && b < a) {
            std::swap(a, b);
        }
        return { a, b };
    }
    //=========================================================================
    PairEdges
    pairEdges(const Graph& g, const std::vector<index_t>& edgeLabels)
    {
        PairEdges result;
        for (index_t e = 0; e < g.numEdges(); ++e) {
            index_t label = edgeLabels.empty() ? 0 : edgeLabels[e];
            result[pairKey(g.isDirected(), g.edgeSource(e), g.edgeTarget(e))].push_back(
                { label, e });
        }
        for (auto& item : result) {
            std::sort(item.second.begin(), item.second.end());
        }
        return result;
    }
    //=========================================================================
    bool
    sameLabels(const std::vector<std::pair<index_t, index_t>>* a,
        const std::vector<std::pair<index_t, index_t>>* b)
    {
        size_t na = a ? a->size() : 0;
        size_t nb = b ? b->size() : 0;
        if (na != nb) {
            return false;
        }
        for (size_t k = 0; k < na; ++k) {
            if ((*a)[k].first != (*b)[k].first) {
                return false;
            }
        }
        return true;
    }
    //=========================================================================
    const std::vector<std::pair<index_t, index_t>>*
    find(const PairEdges& edges, const Key& key)
    {
        auto it = edges.find(key);
        return it == edges.end() ? nullptr : &it->second;
    }
    //=========================================================================
} // namespace
//=============================================================================
bool
isomorphism(const Graph& g1, const Graph& g2, const std::vector<index_t>& nodeLabels1,
    const std::vector<index_t>& nodeLabels2, const std::vector<index_t>& edgeLabels1,
    const std::vector<index_t>& edgeLabels2, std::vector<index_t>& nodeMap,
    std::vector<index_t>& edgeMap)
{
    nodeMap.clear();
    edgeMap.clear();
    const index_t n = g1.numNodes();
    const bool directed = g1.isDirected();
    if (g2.numNodes() != n || g1.numEdges() != g2.numEdges() || g2.isDirected() != directed) {
        return false;
    }
    std::vector<index_t> out1 = g1.outDegree(), out2 = g2.outDegree();
    std::vector<index_t> in1 = g1.inDegree(), in2 = g2.inDegree();
    auto label1 = [&](index_t v) { return nodeLabels1.empty() ? 0 : nodeLabels1[v]; };
    auto label2 = [&](index_t v) { return nodeLabels2.empty() ? 0 : nodeLabels2[v]; };
    {
        std::vector<std::tuple<index_t, index_t, index_t>> s1, s2;
        for (index_t v = 0; v < n; ++v) {
            s1.emplace_back(label1(v), out1[v], in1[v]);
            s2.emplace_back(label2(v), out2[v], in2[v]);
        }
        std::sort(s1.begin(), s1.end());
        std::sort(s2.begin(), s2.end());
        if (s1 != s2) {
            return false;
        }
    }
    const PairEdges edges1 = pairEdges(g1, edgeLabels1);
    const PairEdges edges2 = pairEdges(g2, edgeLabels2);
    // neighbours (both directions, without duplicates) of each node
    auto neighbours = [](const Graph& g, index_t v) {
        std::vector<index_t> r = g.successors(v);
        if (g.isDirected()) {
            std::vector<index_t> p = g.predecessors(v);
            r.insert(r.end(), p.begin(), p.end());
            std::sort(r.begin(), r.end());
            r.erase(std::unique(r.begin(), r.end()), r.end());
        }
        return r;
    };
    std::vector<std::vector<index_t>> nb1(n), nb2(n);
    for (index_t v = 0; v < n; ++v) {
        nb1[v] = neighbours(g1, v);
        nb2[v] = neighbours(g2, v);
    }
    // matching order of the nodes of g1: next unmatched neighbour of the
    // matched set with the smallest index, else the smallest unmatched node
    std::vector<index_t> order;
    {
        std::vector<bool> placed(n, false);
        std::vector<bool> frontier(n, false);
        for (index_t k = 0; k < n; ++k) {
            index_t pick = invalidIndex;
            for (index_t v = 0; v < n; ++v) {
                if (!placed[v] && frontier[v]) {
                    pick = v;
                    break;
                }
            }
            if (pick == invalidIndex) {
                for (index_t v = 0; v < n; ++v) {
                    if (!placed[v]) {
                        pick = v;
                        break;
                    }
                }
            }
            placed[pick] = true;
            order.push_back(pick);
            for (index_t w : nb1[pick]) {
                frontier[w] = true;
            }
        }
    }
    std::vector<index_t> map12(n, invalidIndex), map21(n, invalidIndex);
    auto feasible = [&](index_t u, index_t x) {
        if (label1(u) != label2(x) || out1[u] != out2[x] || in1[u] != in2[x]
            || nb1[u].size() != nb2[x].size()) {
            return false;
        }
        if (!sameLabels(find(edges1, { u, u }), find(edges2, { x, x }))) {
            return false;
        }
        index_t mapped1 = 0, mapped2 = 0;
        for (index_t w : nb1[u]) {
            if (map12[w] == invalidIndex || w == u) {
                continue;
            }
            ++mapped1;
            index_t y = map12[w];
            if (!sameLabels(
                    find(edges1, pairKey(directed, u, w)), find(edges2, pairKey(directed, x, y)))) {
                return false;
            }
            if (directed
                && !sameLabels(
                    find(edges1, pairKey(directed, w, u)), find(edges2, pairKey(directed, y, x)))) {
                return false;
            }
        }
        for (index_t y : nb2[x]) {
            if (map21[y] != invalidIndex && y != x) {
                ++mapped2;
            }
        }
        return mapped1 == mapped2;
    };
    // iterative backtracking over order
    std::vector<index_t> next(n + 1, 0);
    index_t depth = 0;
    while (true) {
        if (depth == n) {
            break;
        }
        index_t u = order[depth];
        bool placed = false;
        while (next[depth] < n) {
            index_t x = next[depth]++;
            if (map21[x] == invalidIndex && feasible(u, x)) {
                map12[u] = x;
                map21[x] = u;
                placed = true;
                break;
            }
        }
        if (placed) {
            ++depth;
            next[depth] = 0;
            continue;
        }
        if (depth == 0) {
            return false;
        }
        --depth;
        index_t back = order[depth];
        map21[map12[back]] = invalidIndex;
        map12[back] = invalidIndex;
    }
    nodeMap = map12;
    edgeMap.assign(g1.numEdges(), invalidIndex);
    for (const auto& item : edges1) {
        index_t a = map12[item.first.first];
        index_t b = map12[item.first.second];
        const auto* other = find(edges2, pairKey(directed, a, b));
        for (size_t k = 0; k < item.second.size(); ++k) {
            edgeMap[item.second[k].second] = (*other)[k].second;
        }
    }
    return true;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
