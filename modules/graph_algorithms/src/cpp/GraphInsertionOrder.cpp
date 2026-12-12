//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <stdexcept>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
static std::vector<index_t>
inDegrees(const std::vector<std::vector<index_t>>& successors)
{
    const index_t n = successors.size();
    std::vector<index_t> indegree(n, 0);
    for (const auto& list : successors) {
        for (index_t w : list) {
            if (w >= n) {
                throw std::out_of_range("node index out of range");
            }
            ++indegree[w];
        }
    }
    return indegree;
}
//=============================================================================
static std::vector<index_t>
runKahn(const std::vector<std::vector<index_t>>& successors, std::vector<index_t> indegree,
    std::vector<index_t> order)
{
    // FIFO queue held in the result itself: order[read] is the next node to take.
    // A node joins the queue when its count of untaken predecessors drops to 0;
    // a count already at 0 (a seed taken again) stays at 0.
    for (index_t read = 0; read < order.size(); ++read) {
        for (index_t w : successors[order[read]]) {
            if (indegree[w] > 0 && --indegree[w] == 0) {
                order.push_back(w);
            }
        }
    }
    return order;
}
//=============================================================================
std::vector<index_t>
kahnOrder(const std::vector<std::vector<index_t>>& successors)
{
    std::vector<index_t> indegree = inDegrees(successors);
    std::vector<index_t> seeds;
    seeds.reserve(successors.size());
    for (index_t v = 0; v < successors.size(); ++v) {
        if (indegree[v] == 0) {
            seeds.push_back(v);
        }
    }
    return runKahn(successors, std::move(indegree), std::move(seeds));
}
//=============================================================================
std::vector<index_t>
kahnOrder(const std::vector<std::vector<index_t>>& successors, const std::vector<index_t>& seeds)
{
    std::vector<index_t> indegree = inDegrees(successors);
    for (index_t v : seeds) {
        if (v >= successors.size()) {
            throw std::out_of_range("node index out of range");
        }
    }
    return runKahn(successors, std::move(indegree), seeds);
}
//=============================================================================
std::vector<std::vector<index_t>>
tarjanComponents(const std::vector<std::vector<index_t>>& successors)
{
    const index_t n = successors.size();
    std::vector<std::vector<index_t>> components;
    std::vector<index_t> index(n, invalidIndex), low(n, 0);
    std::vector<bool> onStack(n, false);
    std::vector<index_t> stack;
    index_t counter = 0;
    struct Frame
    {
        index_t node;
        index_t child;
    };
    std::vector<Frame> call;
    for (index_t start = 0; start < n; ++start) {
        if (index[start] != invalidIndex) {
            continue;
        }
        index[start] = low[start] = counter++;
        stack.push_back(start);
        onStack[start] = true;
        call.push_back({ start, 0 });
        while (!call.empty()) {
            Frame& f = call.back();
            const index_t v = f.node;
            const std::vector<index_t>& list = successors[v];
            if (f.child < list.size()) {
                const index_t w = list[f.child++];
                if (w >= n) {
                    throw std::out_of_range("node index out of range");
                }
                if (index[w] == invalidIndex) {
                    index[w] = low[w] = counter++;
                    stack.push_back(w);
                    onStack[w] = true;
                    call.push_back({ w, 0 });
                } else if (onStack[w] && index[w] < low[v]) {
                    low[v] = index[w];
                }
                continue;
            }
            if (low[v] == index[v]) {
                std::vector<index_t> component;
                while (true) {
                    const index_t w = stack.back();
                    stack.pop_back();
                    onStack[w] = false;
                    component.push_back(w);
                    if (w == v) {
                        break;
                    }
                }
                components.push_back(std::move(component));
            }
            call.pop_back();
            if (!call.empty() && low[v] < low[call.back().node]) {
                low[call.back().node] = low[v];
            }
        }
    }
    return components;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
