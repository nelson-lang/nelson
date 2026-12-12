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
#include <cmath>
//=============================================================================
// Shared numeric constants for the GOAxis translation units. Extracted from
// GOAxis.cpp so that split-out TUs (GOAxis_*.cpp) can reuse them without
// duplicating the values. inline constexpr keeps a single definition (no ODR issue).
//=============================================================================
namespace Nelson {
//=============================================================================
inline constexpr double DEFAULT_CAMERA_VIEW_ANGLE = 6.60861036031192;
inline constexpr double PROJECTION_CLIP_MARGIN = 0.01;
inline constexpr double DEPTH_PROJECTION_CLIP_EXPANSION = 100.0;
// A projected length under this, in pixels, is an edge-on view: below it the direction is
// the numerical noise of the renderer.
inline constexpr double EDGE_ON_PIXEL_LENGTH = 0.5;
// An edge within this angle of the screen axes leaves the box square on the screen.
inline constexpr double SCREEN_ALIGNED_EDGE_DEGREES = 1e-6;
// Smallest tick interval the automatic limits of the Y ruler of a 2D axes allow, in em of
// the axes font.
inline constexpr double Y_LIMIT_TICK_INTERVAL_EM = 2.0;
// Gap between a 2D ruler and its tick labels, in em of the axes font.
inline constexpr double TICK_LABEL_GAP_EM = 0.2;
// The gap grows by as much as the font from this size, in points, over this many points.
inline constexpr double TICK_LABEL_GAP_GROWTH_START = 8.0;
inline constexpr double TICK_LABEL_GAP_GROWTH = 2.0;
// Ticks are kept this many digit widths apart on a flat ruler, and this many line heights
// apart on an upright one.
inline constexpr double TICK_FLAT_SPACING_DIGITS = 6.0;
inline constexpr double TICK_UPRIGHT_SPACING_LINES = 1.8;
// Line height, in font sizes, of the tick labels of a 3D view: 14.95 pixels at 10 points
// where a 2D ruler rounds it to 15 (8 intervals hold 215.45 pixels, not 215.22).
inline constexpr double PROJECTED_LINE_HEIGHT_EM = 1.1215;
// On a scaled screen, the ticks of a 3D view keep this much more room upwards: 27.38
// pixels at 10 points (8 intervals need 219 pixels, 9 need 246.5). An unscaled screen
// keeps 1.8 line heights (26.91 pixels).
inline constexpr double PROJECTED_UPRIGHT_SPACING_SCALE = 1.0173;
// Height of a tick label with a raised power (10^{3}), in line heights.
inline constexpr double RAISED_TICK_LABEL_HEIGHT = 1.28;
// Room the common exponent of the x tick labels takes under them, in line heights of the
// axes font (19 pixels at 10 points).
inline constexpr double EXPONENT_ROOM_LINES = 19.0 / 15.0;
// Room the date of a datetime x ruler or the unit of a duration one takes under the tick
// labels: a line height of the axes font plus pixels.
inline constexpr double DATE_ROOM_PIXELS = 1.2;
// Length an upright ruler loses, for its tick count, on a screen scaled above 100 %.
inline constexpr double SCALED_SCREEN_UPRIGHT_TRIM_PIXELS = 0.5;
// Room the common exponent of the y tick labels takes over the plot box: a share of the
// line height plus pixels (17.6 pixels at 10 points, 15.2 at 8 and 8.5).
inline constexpr double Y_EXPONENT_ROOM_LINES = 0.8;
inline constexpr double Y_EXPONENT_ROOM_PIXELS = 5.6;
// Gap in pixels between the plot box and its title, per point of the font of the title.
inline constexpr double TITLE_GAP_PER_POINT = 0.25;
// Gap in pixels between the tick labels of a 2D ruler and its label, by the side of the
// text that faces the ruler: its ascent, its descent or one of its ends.
inline constexpr double X_LABEL_GAP_ASCENT = 1.3;
inline constexpr double X_LABEL_GAP_DESCENT = 2.8;
inline constexpr double X_LABEL_GAP_END = 2.0;
inline constexpr double Y_LABEL_GAP_ASCENT = 4.6;
inline constexpr double Y_LABEL_GAP_DESCENT = 3.7;
inline constexpr double Y_LABEL_GAP_END = 4.2;
// The same gaps for the rulers of a view from straight above turned a quarter turn, on either
// side of the ruler: level and upright.
inline constexpr double ALIGNED_TOP_LABEL_GAP_LEVEL = 4.0 / 3.0;
inline constexpr double ALIGNED_TOP_LABEL_GAP_UPRIGHT = 4.0;
// Gap in points between the widest tick label of the vertical ruler of a 3D view and its
// label, before the growth of the gaps with the font.
inline constexpr double Z_LABEL_GAP_POINTS_3D = 1.0;
// Power of ten of the vertical ruler of a 3D view: gap in points to the left of the plot box,
// before the growth of the gaps with the font, and rise of its bottom above the top tick
// label, in pixels.
inline constexpr double Z_EXPONENT_GAP_POINTS_3D = 1.0;
inline constexpr double Z_EXPONENT_RISE_3D = 4.0;
// Power of ten of the other rulers: beside the outer tick label (pixels) and under it (lines).
inline constexpr double XY_EXPONENT_SHIFT_3D = 7.0;
// A power of ten set as TeX does: its exponent at TEX_SCRIPT_SCALE, and a margin in em.
// Tick labels of a flat 3D ruler: below this angle from level the ticks count as pointing
// down (or up), so the labels hang under (or over) them.
inline constexpr double FLAT_TICK_LABEL_ANGLE = 10.5;
// Ticks closer than this angle to their ruler put the labels across the ruler instead.
inline constexpr double ACROSS_TICK_LABEL_ANGLE = 11.0;
inline constexpr double TEX_SCRIPT_MARGIN_EM = 0.2;
inline constexpr double X_EXPONENT_DROP_3D = 1.3;
inline constexpr double Y_EXPONENT_DROP_3D = 2.1;
inline constexpr double XY_LABEL_GAP_3D = 3.5;
// Anchor of a flat x or y label of a 3D view: the ruler point a quarter of its length from its
// lower end, moved sideways and down by the tick, the tick labels and these font shares.
inline constexpr double XY_LABEL_ALONG_3D = 0.25;
inline constexpr double XY_LABEL_SIDE_EM_3D = 1.2;
inline constexpr double XY_LABEL_DROP_EM_3D = 1.425;
inline constexpr double XY_LABEL_DROP_BASE_3D = 3.0;
// Gap in pixels between a 2D ruler without tick labels and its label.
inline constexpr double BARE_RULER_LABEL_GAP = 5.0;
// Room past the label of a 2D ruler that counts in the tight inset, in pixels: one point
// under an x label, three beside a y label.
inline constexpr double X_LABEL_TIGHT_MARGIN = 96. / 72.;
inline constexpr double Y_LABEL_TIGHT_MARGIN = 3. * 96. / 72.;
// Whole pixel a box edge falls on.
inline double
wholePixel(double value)
{
    // a half pixel left by rounding errors (33 + 0.815 * 300) rounds up, as 0.925 * 300 does
    return std::floor(value + 0.5 + 1e-9);
}
// Edge between two screen pixels nearest to 'value', in figure pixels, with 'ratio' screen
// pixels per figure pixel.
inline double
screenPixelEdge(double value, double ratio)
{
    return wholePixel(value * ratio) / ratio;
}
// Length of a side of a box that starts at 'start', between the whole pixels of its ends.
inline double
wholePixelLength(double start, double length)
{
    return wholePixel(start + length) - wholePixel(start);
}
// Margins [left bottom right top] of the plot box of a subplot, as shares of its grid cell:
// the room its decorations have before the plot box shrinks.
inline constexpr double SUBPLOT_CELL_MARGINS[4] = { 0.2, 0.18, 0.04, 0.1 };
// Default margins of the plot box, as shares of the outer box.
inline constexpr double PLOT_BOX_LEFT_MARGIN = 0.13;
inline constexpr double PLOT_BOX_BOTTOM_MARGIN = 0.11;
inline constexpr double PLOT_BOX_RIGHT_MARGIN = 0.095;
inline constexpr double PLOT_BOX_TOP_MARGIN = 0.075;
// Smallest margin, in pixels, between the outer box of a uiaxes and its plot box.
inline constexpr double UI_AXES_MIN_INSET = 5.0;
inline constexpr double AUTO_FONT_FULL_WIDTH = 299.96;
inline constexpr double AUTO_FONT_MIN_WIDTH = 106.08;
inline constexpr double AUTO_FONT_HEIGHT_TO_WIDTH = 1.2495;
inline constexpr double AUTO_FONT_MIN_SCALE = 0.8;
inline constexpr double AXES_FACTORY_FONT_SIZE = 10.0;
inline constexpr double DEFAULT_PLOT_BOX_WIDTH = 0.775;
inline constexpr double DEFAULT_PLOT_BOX_HEIGHT = 0.815;
// Room past the disc, in pixels and font sizes, that the ThetaAxis label and the title band
// count for the theta labels (fitted on the reference).
inline constexpr double POLAR_THETA_LABEL_ROOM_BASE = 3.3;
inline constexpr double POLAR_THETA_LABEL_ROOM_EM = 0.24;
// Gap between the box of the highest theta label and the bottom of the title: pixels, plus
// pixels per point of the font size of the axes.
inline constexpr double POLAR_TITLE_LABEL_GAP_BASE = 1.1;
inline constexpr double POLAR_TITLE_LABEL_GAP_PER_POINT = 0.22;
// Gap from the disc to a theta label box: this fraction of the font size, plus the points of
// font size past POLAR_THETA_LABEL_GAP_FROM, up to POLAR_THETA_LABEL_GAP_MAX_POINTS.
inline constexpr double POLAR_THETA_LABEL_GAP_FONT = 0.2;
inline constexpr double POLAR_THETA_LABEL_GAP_FROM = 8.0;
inline constexpr double POLAR_THETA_LABEL_GAP_MAX_POINTS = 2.0;
// A theta label is centred on its direction within this angle of the vertical axis, and
// middled within this angle of the horizontal one (degrees).
inline constexpr double POLAR_LABEL_CENTRE_DEGREES = 11.25;
inline constexpr double POLAR_LABEL_MIDDLE_DEGREES = 22.5;
// Labels of the RAxis and ThetaAxis of a polar axes (pixels at 96 dpi, measured on the
// reference): the gap past the widest r tick label of a label turned along a nearly vertical
// radial axis, the gap past the height of a tick label of one lying across it, and the gaps
// past the theta tick labels where theta is zero.
inline constexpr double POLAR_RULER_LABEL_FONT_MULTIPLIER = 1.2;
inline constexpr double POLAR_R_LABEL_ACROSS_BASE = 6.66;
inline constexpr double POLAR_R_LABEL_ACROSS_EM = 0.196;
inline constexpr double POLAR_R_LABEL_ALONG_BASE = 4.0;
inline constexpr double POLAR_R_LABEL_ALONG_EM = 0.197;
inline constexpr double POLAR_R_LABEL_TURN_DEGREES = 77.5;
inline constexpr double POLAR_THETA_RULER_LABEL_SIDE_GAP = 2.66;
inline constexpr double POLAR_THETA_RULER_LABEL_TOP_GAP = 1.6;
inline constexpr double POLAR_THETA_RULER_LABEL_BOTTOM_GAP = 0.35;
//=============================================================================
} // namespace Nelson
//=============================================================================
