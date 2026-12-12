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
#include <vector>
#include "ArrayOf.hpp"
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithmsGateway {
//=============================================================================
/** Convert 1-based node indices to 0-based; errors (with name) on invalid values. */
std::vector<GraphAlgorithms::index_t>
toZeroBasedIndices(const ArrayOf& value, const std::wstring& name);
//=============================================================================
/** Nonnegative integer scalar. */
GraphAlgorithms::index_t
toCount(const ArrayOf& value, const std::wstring& name);
//=============================================================================
/** Column vector of doubles from indices + offset. */
ArrayOf
toDoubleColumn(const std::vector<GraphAlgorithms::index_t>& values, double offset);
//=============================================================================
/** Edge weights: empty (no weights) or one finite real value per edge. */
std::vector<double>
toWeights(const ArrayOf& value, GraphAlgorithms::index_t nbEdges);
//=============================================================================
/** Raise the Nelson error matching an exception of the graph core. */
[[noreturn]] void
raiseGraphAlgorithmError(const GraphAlgorithms::GraphAlgorithmError& e);
//=============================================================================
/** Build a graph from (n, s, t, directed) Nelson arguments starting at argIn[first]. */
GraphAlgorithms::Graph
graphFromArguments(const ArrayOfVector& argIn, size_t first);
//=============================================================================
} // namespace Nelson::GraphAlgorithmsGateway
//=============================================================================
