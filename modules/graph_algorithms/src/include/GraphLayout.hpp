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
// Node layouts of the internal graph core: circle, force-directed
// (Fruchterman-Reingold), layered (Sugiyama) and subspace (Koren).
// Every layout is deterministic: no random start, stable tie-breaking.
// Layouts need no figure: NFlow GUI, the editor or nmm can call them directly.
//=============================================================================
#include <array>
#include <string>
#include <vector>
#include "GraphAlgorithmsCore.hpp"
#include "GraphCore.hpp"
#include "nlsGraph_algorithms_exports.h"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
using Point3 = std::array<double, 3>;
//=============================================================================
struct NLSGRAPH_ALGORITHMS_IMPEXP LayoutResult
{
    std::vector<double> x;
    std::vector<double> y;
    std::vector<double> z;
    /** Polyline of each edge, end nodes included; empty when edges are straight. */
    std::vector<std::vector<Point3>> edgePaths;
};
//=============================================================================
/** Nodes on a circle of radius 1; with a center node, that node is at the origin. */
NLSGRAPH_ALGORITHMS_IMPEXP LayoutResult
circleLayout(const Graph& graph, index_t center = invalidIndex);
//=============================================================================
/**
 * Koren's high-dimensional embedding: graph distances to `dimension` pivots,
 * projected on their principal axes. dims is 2 or 3.
 */
NLSGRAPH_ALGORITHMS_IMPEXP LayoutResult
subspaceLayout(const Graph& graph, int dims, index_t dimension);
//=============================================================================
enum class WeightEffect
{
    None,
    Direct,
    Inverse
};
//=============================================================================
struct NLSGRAPH_ALGORITHMS_IMPEXP ForceOptions
{
    int dims = 2;
    index_t iterations = 100;
    WeightEffect weightEffect = WeightEffect::None;
    std::vector<double> weights; // one per edge, used with weightEffect
    bool useGravity = false;
    std::vector<double> xStart; // optional start coordinates (one per node)
    std::vector<double> yStart;
    std::vector<double> zStart;
};
//=============================================================================
/** Fruchterman-Reingold force-directed layout. */
NLSGRAPH_ALGORITHMS_IMPEXP LayoutResult
forceLayout(const Graph& graph, const ForceOptions& options);
//=============================================================================
enum class LayerDirection
{
    Down,
    Up,
    Left,
    Right
};
//=============================================================================
enum class LayerAssignment
{
    Auto,
    Asap,
    Alap
};
//=============================================================================
struct NLSGRAPH_ALGORITHMS_IMPEXP LayeredOptions
{
    LayerDirection direction = LayerDirection::Down;
    LayerAssignment assignment = LayerAssignment::Auto;
    std::vector<index_t> sources; // forced in the first layer
    std::vector<index_t> sinks; // forced in the last layer
};
//=============================================================================
/**
 * Sugiyama layered layout: cycle removal, layer assignment, dummy nodes,
 * barycenter crossing reduction, coordinate assignment. Long edges follow
 * the dummy nodes (edgePaths).
 */
NLSGRAPH_ALGORITHMS_IMPEXP LayoutResult
layeredLayout(const Graph& graph, const LayeredOptions& options);
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
