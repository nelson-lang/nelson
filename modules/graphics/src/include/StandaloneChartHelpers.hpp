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
#include <string>
#include "nlsGraphics_exports.h"
#include "ArrayOf.hpp"
#include "GraphicsObject.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Creates a chart that is a graphics object of its own (pie, donut, bubble cloud) from
// name-value pairs: its parent is a figure, a ui container or a tiled layout, the current
// figure by default. In a tiled layout the chart takes the tile of the current axes it
// replaces, else the next empty tile.
NLSGRAPHICS_IMPEXP ArrayOfVector
createStandaloneChart(GraphicsObject* chart, const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson
//=============================================================================
