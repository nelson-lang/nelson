//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GraphEdgeSort.hpp"
#include <algorithm>
#include <numeric>
#include <utility>
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
void
sortEdges(std::vector<size_t>& source, std::vector<size_t>& target, bool directed,
    std::vector<size_t>& permutation)
{
    const size_t nbEdges = std::min(source.size(), target.size());
    source.resize(nbEdges);
    target.resize(nbEdges);
    if (!directed) {
        for (size_t k = 0; k < nbEdges; ++k) {
            if (source[k] > target[k]) {
                std::swap(source[k], target[k]);
            }
        }
    }
    permutation.resize(nbEdges);
    std::iota(permutation.begin(), permutation.end(), static_cast<size_t>(0));
    std::stable_sort(permutation.begin(), permutation.end(), [&](size_t a, size_t b) {
        if (source[a] != source[b]) {
            return source[a] < source[b];
        }
        return target[a] < target[b];
    });
    std::vector<size_t> sortedSource(nbEdges);
    std::vector<size_t> sortedTarget(nbEdges);
    for (size_t k = 0; k < nbEdges; ++k) {
        sortedSource[k] = source[permutation[k]];
        sortedTarget[k] = target[permutation[k]];
    }
    source = std::move(sortedSource);
    target = std::move(sortedTarget);
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
