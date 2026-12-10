//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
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
#include "GraphicsObject.hpp"
#include "RenderInterface.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
#define GO_BRUSH_DATA_PROPERTY_NAME_STR L"BrushData"
#define GO_BRUSH_COLOR_PROPERTY_NAME_STR L"BrushColor"
//=============================================================================
// BrushData marks the brushed points of a chart: any numeric array, a nonzero element
// brushing the point at the same linear index. It starts as [] and is kept as given.
// BrushColor, hidden, is the color they are drawn in: red, or the brush color of the
// figure when they were brushed from the figure window.
NLSGRAPHICS_IMPEXP void
registerBrushDataProperty(GraphicsObject* go);
//=============================================================================
// The brushed flags of the first `count` points; elements past BrushData are not brushed.
// Empty when no point is brushed.
NLSGRAPHICS_IMPEXP std::vector<bool>
brushedPoints(GraphicsObject* go, size_t count);
//=============================================================================
// The color the brushed points of a chart are drawn in.
NLSGRAPHICS_IMPEXP std::vector<double>
brushColor(GraphicsObject* go);
//=============================================================================
// The width, in points, of the opaque stroke over brushed stems and stairs.
#define BRUSH_STROKE_WIDTH_POINTS 4.0
//=============================================================================
// A brushed marker takes the brush color, opaque, on its drawn edge and face.
NLSGRAPHICS_IMPEXP void
brushMarkerColors(const std::vector<bool>& brushed, size_t index, const std::vector<double>& color,
    std::vector<double>& edgeColor, std::vector<double>& faceColor);
//=============================================================================
// Over a line: a wide translucent band along each run of brushed points, a translucent
// disc at both ends of a run and on a brushed point alone. mxs, mys and mzs are the mapped points
// of the line.
NLSGRAPHICS_IMPEXP void
paintBrushedLine(RenderInterface& gc, const std::vector<bool>& brushed,
    const std::vector<double>& color, const std::vector<double>& mxs,
    const std::vector<double>& mys, const std::vector<double>& mzs);
//=============================================================================
} // namespace Nelson
//=============================================================================
