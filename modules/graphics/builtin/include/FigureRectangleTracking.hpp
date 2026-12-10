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
#include <functional>
#include <vector>
#include "ArrayOf.hpp"
#include "Evaluator.hpp"
#include "Types.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
using FigureRectangles = std::vector<std::vector<double>>;
// The rectangles for a pointer moved by (dx, dy) figure units since the tracking began.
using RectanglesAtOffset = std::function<FigureRectangles(double dx, double dy)>;
//=============================================================================
// Draws the rectangles over the figure and moves them with the pointer until the mouse
// button held in the figure is released; returns their last position. Returns the
// initial rectangles at once when no button is held.
FigureRectangles
trackFigureRectangles(Evaluator* eval, int64 figureId, const FigureRectangles& initial,
    const RectanglesAtOffset& rectanglesAt);
//=============================================================================
// The current figure, created when there is none.
int64
currentOrNewFigure();
//=============================================================================
// An n-by-4 real array of [x y width height] rows.
FigureRectangles
rectanglesArgument(const ArrayOf& value, const std::wstring& functionName);
//=============================================================================
ArrayOf
rectanglesToArray(const FigureRectangles& rectangles);
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
