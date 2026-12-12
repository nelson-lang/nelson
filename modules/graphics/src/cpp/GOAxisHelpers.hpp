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
#include <list>
#include <vector>
#include "Types.hpp"
#include "GOTextInterpreterProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
double
tickLog(double x);
//=============================================================================
std::list<double>
getTicksInner(double amin, double amax, bool isLog, int requestedCounts, int maxIntervals = 10);
//=============================================================================
void
formatAxisManual(TEXT_INTERPRETER_FORMAT textFormat, double t1, double t2, int tickcount,
    bool isLogarithmic, double& tStart, double& tStop, std::vector<double>& tickLocations,
    wstringVector& tlabels);
//=============================================================================
void
formatAxisTickLabels(TEXT_INTERPRETER_FORMAT textFormat, const std::vector<double>& tickLocations,
    bool isLogarithmic, wstringVector& tickLabels);
//=============================================================================
int
tickLabelCommonExponent(const std::vector<double>& tickLocations, bool isLogarithmic);
//=============================================================================
// Tick labels of a linear ruler written with a given power of ten (0: in full).
void
formatAxisTickLabelsWithExponent(TEXT_INTERPRETER_FORMAT textFormat,
    const std::vector<double>& tickLocations, int exponent, wstringVector& tickLabels);
//=============================================================================
std::list<double>
getTicksOuter(double amin, double amax, bool isLog, int requestedCounts);
//=============================================================================
void
formatAxisAuto(TEXT_INTERPRETER_FORMAT textFormat, double tMin, double tMax, int tickcount,
    bool isLogarithmic, double& tStart, double& tStop, std::vector<double>& tickLocations,
    wstringVector& tlabels);
//=============================================================================
void
formatAxisAuto(TEXT_INTERPRETER_FORMAT textFormat, double tMin, double tMax, int tickcount,
    bool isLogarithmic, const std::wstring& limitMethod, double& tStart, double& tStop,
    std::vector<double>& tickLocations, wstringVector& tlabels);
//=============================================================================
std::vector<double>
getMinorTicks(
    const std::vector<double>& tickLocations, double limMin, double limMax, bool isLogarithmic);
// Number of parts a minor tick cuts a linear major step into.
double
linearMinorParts(double majorStep);
//=============================================================================
// Smallest interval, in pixels, between the ticks of a flat ruler (6 digit widths) and of an
// upright one (1.8 line heights); the defaults are those of a 10 point font.
struct TickSpacing
{
    double flat = 48.0;
    double upright = 27.0;
    // On a scaled screen an upright 2D ruler offers half a pixel less than its length.
    double uprightLengthTrim = 0.0;
    // Rulers of a 3D view keep the older rule, from their projected length and the size of
    // their font.
    bool byProjectedLength = false;
    // A depth ruler of a box of a given data aspect ratio, too short for four ticks, takes the
    // limits of a short 2D ruler, as a view from the top does.
    bool shortRulerWhenShort = false;
};
//=============================================================================
// Expected automatic ticks for one axis, computed from the final
// axis limits (raw values, not log10) and the axis length in pixels.
// labelAngleDeg is the screen angle of the axis direction (0 = horizontal,
// 90 = vertical); label clearance follows min(gapX/|cos|, gapY/|sin|).
// forcedMaxCount > 0 overrides the pixel-based tick budget (degenerate axes).
// projectedEdge: the axis is an edge of a 3-D box with a locked aspect ratio; when the
// general rule leaves it fewer than three ticks, the projected-edge rule chooses them.
std::vector<double>
computeReferenceAutoTicks(double lo, double hi, double axisLengthPx, double labelAngleDeg,
    bool isLog, int forcedMaxCount, double fontSizePoints = 10.0,
    const TickSpacing& spacing = TickSpacing(), bool projectedEdge = false);
//=============================================================================
// Automatic limits of a log ruler of a 2D axes, or of a 3D view for the length it is drawn:
// each end goes to its next decade tick when that pads by a quarter of the span at most, in
// decades; false when no limits were chosen.
bool
computeReferenceLogLimits(double dataMin, double dataMax, double axisLengthPx, double labelAngleDeg,
    const TickSpacing& spacing, double& lo, double& hi);
//=============================================================================
// Pixel length and screen angle of the x, y and z rulers of a 3D view whose camera is
// automatic: the unit cube seen from this view, stretched to fill the plot box, or the box of
// a given aspect ratio fitted in it.
void
projectedReferenceRulers(double azimuthDeg, double elevationDeg, double widthPx, double heightPx,
    double lengthPx[3], double angleDeg[3], const double* plotBoxAspect = nullptr);
//=============================================================================
// The same rulers for a camera turned about its line of sight: toward points from the target
// to the camera and up is the up vector of the camera, both in the axes scaled by the data
// aspect. Returns false when up runs along the line of sight.
bool
rolledReferenceRulers(const double toward[3], const double up[3], double widthPx, double heightPx,
    double lengthPx[3], double angleDeg[3], const double* plotBoxAspect = nullptr);
//=============================================================================
// The same rulers in perspective, the camera at distance times the side of the cube from its
// centre: the view stretched to the plot box as the projection draws it, each ruler measured
// from the corner of the lower limits, wherever it is drawn.
void
perspectiveReferenceRulers(double azimuthDeg, double elevationDeg, double widthPx, double heightPx,
    double distance, double lengthPx[3], double angleDeg[3]);
//=============================================================================
// Limits of a ruler too short for four ticks, and of the depth ruler of a view from the top:
// for a round step, each end stays on the data or goes to its tick when that pads the data by a
// quarter of their span at most; two ticks at least, and three places at most for the ticks and
// the ends left off them. More ends on a tick first, then the least padding. Returns false for
// an empty or infinite span.
bool
shortRulerLimits(double dataMin, double dataMax, double& lo, double& hi);
//=============================================================================
// Automatic tick-aligned limits of a linear ruler: each end goes to the next tick of the
// least padding step that fits, when that pads by a quarter of the span at most.
bool
computeReferenceAlignedLimits(double dataMin, double dataMax, double axisLengthPx,
    double shownLengthPx, double labelAngleDeg, const TickSpacing& spacing, double& lo, double& hi,
    std::vector<double>& ticks);
//=============================================================================
// Outward tick-aligned exponent limits for an automatic log axis whose data
// spans [dataMin, dataMax] (linear, > 0). Shares the decade-stride density
// model of computeReferenceAutoTicks so the limit and the ticks regenerated
// from it land on one grid. Returns false when the data extent is not a valid
// positive interval.
bool
computeLogAxisAlignedLimits(double dataMin, double dataMax, double axisLengthPx,
    double labelAngleDeg, double fontSizePoints, double& loExponent, double& hiExponent);
//=============================================================================
void
minMaxVector(double* vals, int len, double& vmin, double& vmax);
//=============================================================================
void
rescale(double& amin, double& amax, double& ascale);
//=============================================================================
void
rerange(double& amin, double& amax, double arange);
//=============================================================================
} // namespace Nelson
//=============================================================================
