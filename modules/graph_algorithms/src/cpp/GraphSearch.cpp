//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <deque>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
namespace {
    enum : unsigned char
    {
        Undiscovered = 0,
        Discovered = 1,
        Finished = 2
    };
    //=============================================================================
    class SearchRecorder
    {
    public:
        SearchRecorder(unsigned eventMask) : mask(eventMask) { }
        void
        node(SearchEvent e, index_t v)
        {
            if (mask & searchEventBit(e)) {
                records.push_back({ e, v, invalidIndex, invalidIndex, invalidIndex });
            }
        }
        void
        edge(SearchEvent e, index_t from, index_t to, index_t position)
        {
            if (mask & searchEventBit(e)) {
                records.push_back({ e, invalidIndex, from, to, position });
            }
        }
        std::vector<SearchRecord> records;

    private:
        unsigned mask;
    };
} // namespace
//=============================================================================
std::vector<SearchRecord>
graphSearch(const Graph& graph, index_t start, bool depthFirst, unsigned mask, bool restart)
{
    const index_t n = graph.numNodes();
    SearchRecorder out(mask);
    if (start >= n) {
        return out.records;
    }
    const Adjacency& adj = graph.outAdjacency();
    const bool undirected = !graph.isDirected();
    std::vector<unsigned char> state(n, Undiscovered);
    std::vector<bool> edgeSeen(undirected ? graph.numEdges() : 0, false);
    // classify the edge (c -> w); returns true when w is new
    auto examine = [&](index_t c, index_t w, index_t e) {
        if (state[w] == Undiscovered) {
            out.edge(SearchEvent::EdgeToNew, c, w, e);
            return true;
        }
        out.edge(
            state[w] == Discovered ? SearchEvent::EdgeToDiscovered : SearchEvent::EdgeToFinished, c,
            w, e);
        return false;
    };
    auto skipEdge = [&](index_t e) {
        if (!undirected) {
            return false;
        }
        if (edgeSeen[e]) {
            return true;
        }
        edgeSeen[e] = true;
        return false;
    };
    auto breadthFrom = [&](index_t s) {
        out.node(SearchEvent::StartNode, s);
        state[s] = Discovered;
        out.node(SearchEvent::DiscoverNode, s);
        std::deque<index_t> queue { s };
        while (!queue.empty()) {
            const index_t c = queue.front();
            queue.pop_front();
            for (index_t k = adj.offsets[c]; k < adj.offsets[c + 1]; ++k) {
                const index_t w = adj.targets[k];
                const index_t e = adj.edges[k];
                if (skipEdge(e)) {
                    continue;
                }
                if (examine(c, w, e)) {
                    state[w] = Discovered;
                    out.node(SearchEvent::DiscoverNode, w);
                    queue.push_back(w);
                }
            }
            state[c] = Finished;
            out.node(SearchEvent::FinishNode, c);
        }
    };
    auto depthFrom = [&](index_t s) {
        out.node(SearchEvent::StartNode, s);
        std::vector<std::pair<index_t, index_t>> stack; // (node, next adjacency position)
        auto discover = [&](index_t v) {
            state[v] = Discovered;
            out.node(SearchEvent::DiscoverNode, v);
            stack.emplace_back(v, adj.offsets[v]);
        };
        discover(s);
        while (!stack.empty()) {
            const index_t c = stack.back().first;
            const index_t k = stack.back().second;
            if (k < adj.offsets[c + 1]) {
                stack.back().second++;
                const index_t w = adj.targets[k];
                const index_t e = adj.edges[k];
                if (skipEdge(e)) {
                    continue;
                }
                if (examine(c, w, e)) {
                    discover(w);
                }
            } else {
                stack.pop_back();
                state[c] = Finished;
                out.node(SearchEvent::FinishNode, c);
            }
        }
    };
    auto runFrom = [&](index_t s) {
        if (depthFirst) {
            depthFrom(s);
        } else {
            breadthFrom(s);
        }
    };
    runFrom(start);
    if (restart) {
        for (index_t v = 0; v < n; ++v) {
            if (state[v] == Undiscovered) {
                runFrom(v);
            }
        }
    }
    return out.records;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
