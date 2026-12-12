//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <cstddef>
#include <vector>
#include "nlsGraph_algorithms_exports.h"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
/**
 * Put an edge list in the canonical order of the de facto standard graph API.
 *
 * Undirected edges are first oriented so that source <= target. Edges are then
 * sorted by source, then by target. The sort is stable: parallel edges keep
 * their input order, which keeps the result deterministic.
 *
 * On return, source and target hold the sorted end nodes and permutation holds
 * the 0-based input position of each sorted edge (sorted[k] = input[permutation[k]]).
 */
NLSGRAPH_ALGORITHMS_IMPEXP void
sortEdges(std::vector<size_t>& source, std::vector<size_t>& target, bool directed,
    std::vector<size_t>& permutation);
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
