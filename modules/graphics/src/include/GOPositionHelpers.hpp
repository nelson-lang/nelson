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
#include "nlsGraphics_exports.h"
#include <string>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
class GraphicsObject;
//=============================================================================
NLSGRAPHICS_IMPEXP bool
syncSimplePositionTriplet(GraphicsObject* object);
// A component of fixed shape (width / height = ratio) fits the size given in pixels to
// Position or InnerPosition; swap exchanges width and height first (a new orientation).
NLSGRAPHICS_IMPEXP void
fitPositionToShape(GraphicsObject* object, double ratio, bool swap);
NLSGRAPHICS_IMPEXP bool
syncInnerDrivenPositionTriplet(GraphicsObject* object);
NLSGRAPHICS_IMPEXP bool
syncOuterDrivenPositionTriplet(GraphicsObject* object);
NLSGRAPHICS_IMPEXP bool
setPositionConstraintIfPresent(GraphicsObject* object, const std::wstring& value);
// True when the named position was set after Units (it is then in the new units).
NLSGRAPHICS_IMPEXP bool
positionSetAfterUnits(GraphicsObject* object, const std::wstring& name);
NLSGRAPHICS_IMPEXP bool
syncPositionUnitsTriplet(GraphicsObject* object, const std::wstring& previousUnits,
    const std::wstring& currentUnits, double width, double height, bool pixelOrigin = false);
// Position set in the same call as new Units: moves its pixel origin to those Units.
NLSGRAPHICS_IMPEXP void
reconcilePositionPixelOrigin(GraphicsObject* object);
// Convert a chart Position triplet on a Units change; clearPositionChanged drops stale flags.
NLSGRAPHICS_IMPEXP void
syncChartPositionUnits(GraphicsObject* object, bool clearPositionChanged = true);
// Margin cap, in pixels, of a chart laid out in its outer box with the 'loose' insets.
constexpr double CHART_LOOSE_MARGIN_CAP_PIXELS = 400.0 / 3.0;
// Inner box of a chart parented to a figure, from its normalized outer box: each margin
// [left bottom right top] is a fraction of the outer box, no larger than capPixels on the
// figure. Without a figure, the margins stay fractions. figureWidth and figureHeight
// receive the figure size used (0 without a figure).
NLSGRAPHICS_IMPEXP std::vector<double>
chartInnerFromOuter(GraphicsObject* object, const std::vector<double>& outer,
    const double margins[4], double capPixels, int& figureWidth, int& figureHeight);
// Outer box shrunk by margins [left bottom right top] (fractions of the box), each no
// larger than capPixels on a width x height area (no cap when the area is unknown).
NLSGRAPHICS_IMPEXP std::vector<double>
insetOuterBox(const std::vector<double>& outer, const double margins[4], double capPixels,
    double width, double height);
// Inverse of insetOuterBox: the outer box whose inset box is inner.
NLSGRAPHICS_IMPEXP std::vector<double>
outerBoxAroundInset(const std::vector<double>& inner, const double margins[4], double capPixels,
    double width, double height);
// Chart drawn in an axes it hosts: an outer-driven chart takes the 'loose' inner box with
// margins capped in pixels, again after a figure resize, and the hosted axes takes the chart
// Position; a given Position makes the chart inner-driven, its outer box laid around it.
// layoutWidth and layoutHeight keep the figure size of the last layout. With a
// decorationFontPoints, the bottom and top margins also leave 8 points of room around the
// chart decorations (tick labels, CoordinateLabel, Title) written at that size;
// relayoutNow lays an outer-driven chart again. rightRoomPixels keeps that much of the outer
// box free at the right of the chart (a legend beside it).
NLSGRAPHICS_IMPEXP void
layoutHostedChartPosition(GraphicsObject* chart, GraphicsObject* hostedAxes, int& layoutWidth,
    int& layoutHeight, double decorationFontPoints = 0., bool relayoutNow = false,
    double rightRoomPixels = 0.);
// Height in pixels the coordinate rulers of a hosted chart take their ticks from: that of
// its box laid without CoordinateLabel and Title, or of its given Position; 0 when unknown.
NLSGRAPHICS_IMPEXP double
hostedChartRulerLength(GraphicsObject* chart, GraphicsObject* hostedAxes, double fontPoints);
//=============================================================================
} // namespace Nelson
//=============================================================================
