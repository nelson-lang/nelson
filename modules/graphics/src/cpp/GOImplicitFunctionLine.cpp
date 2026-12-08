//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOImplicitFunctionLine.hpp"
#include "GOAxis.hpp"
#include "RenderHelpers.hpp"
#include "GOAutoFlatColorProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOSeriesIndexProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOSymbolProperty.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
static void
copyProperty(GraphicsObject* object, const std::wstring& source, const std::wstring& target)
{
    GOGenericProperty* sourceProperty = object->findProperty(source);
    GOGenericProperty* targetProperty = object->findProperty(target);
    targetProperty->set(sourceProperty->get());
    targetProperty->clearModified();
}
//=============================================================================
static void
gridExtent(const ArrayOf& grid, double& low, double& high);
static void
appendSpacedMarkers(RenderInterface& gc, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs, double spacing,
    std::vector<double>& mxs, std::vector<double>& mys, std::vector<double>& mzs);
//=============================================================================
GOImplicitFunctionLine::GOImplicitFunctionLine() : GOFunctionContour()
{
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOSymbolProperty, GO_MARKER_PROPERTY_NAME_STR);
    // Line-series marker/color properties. The implicit function line is built
    // through the contour chain, which does not register them, so add them here.
    registerProperty(new GOAutoManualProperty, GO_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_LINE_STYLE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_MARKER_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_MARKER_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOSeriesIndexProperty, GO_SERIES_INDEX_PROPERTY_NAME_STR);
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 0.066, 0.443, 0.745);
    setRestrictedStringDefault(GO_MARKER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR);
    setRestrictedStringDefault(GO_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_LINE_STYLE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_MARKER_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringColorDefault(
        GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR, -1, -1, -1);
    setRestrictedStringColorDefault(
        GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR, -1, -1, -1);
    setScalarDoubleDefault(GO_MARKER_SIZE_PROPERTY_NAME_STR, 6);
    static_cast<GOSeriesIndexProperty*>(findProperty(GO_SERIES_INDEX_PROPERTY_NAME_STR))
        ->setValue(1);
    setScalarPositiveIntegerValueDefault(GO_MESH_DENSITY_PROPERTY_NAME_STR, 151);
    setVectorDoubleDefault(GO_LEVEL_LIST_PROPERTY_NAME_STR, { 0. });
    setStringDefault(GO_LEVEL_LIST_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setRestrictedStringColorDefault(
        GO_LINE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_COLORSPEC_STR, 0.066, 0.443, 0.745);
    setRestrictedStringColorDefault(
        GO_EDGE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_COLORSPEC_STR, 0.066, 0.443, 0.745);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    sortProperties();
}
//=============================================================================
GOImplicitFunctionLine::~GOImplicitFunctionLine() = default;
//=============================================================================
std::wstring
GOImplicitFunctionLine::getType()
{
    return GO_PROPERTY_VALUE_IMPLICIT_FUNCTION_LINE_STR;
}
//=============================================================================
void
GOImplicitFunctionLine::updateState()
{
    setVectorDoubleDefault(GO_LEVEL_LIST_PROPERTY_NAME_STR, { 0. });
    setStringDefault(GO_LEVEL_LIST_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    if (hasChanged(GO_COLOR_PROPERTY_NAME_STR)) {
        copyProperty(this, GO_COLOR_PROPERTY_NAME_STR, GO_LINE_COLOR_PROPERTY_NAME_STR);
        copyProperty(this, GO_COLOR_PROPERTY_NAME_STR, GO_EDGE_COLOR_PROPERTY_NAME_STR);
        clearChanged(GO_COLOR_PROPERTY_NAME_STR);
    }
    GOFunctionContour::updateState();
    fitAutomaticRanges();
}
//=============================================================================
void
GOImplicitFunctionLine::fitAutomaticRanges()
{
    // An automatic range reports the extent of the curve drawn ([0 1] without curve).
    const bool autoX = isAuto(GO_X_RANGE_MODE_PROPERTY_NAME_STR);
    const bool autoY = isAuto(GO_Y_RANGE_MODE_PROPERTY_NAME_STR);
    if (!autoX && !autoY) {
        return;
    }
    double xMin = std::numeric_limits<double>::infinity();
    double xMax = -xMin;
    double yMin = xMin;
    double yMax = -xMin;
    for (const contourLineSet& lineSet : tracedContourLines()) {
        for (const contourLine& line : lineSet) {
            for (const auto& point : line) {
                if (std::isfinite(point.x) && std::isfinite(point.y)) {
                    xMin = std::min(xMin, point.x);
                    xMax = std::max(xMax, point.x);
                    yMin = std::min(yMin, point.y);
                    yMax = std::max(yMax, point.y);
                }
            }
        }
    }
    // A curve sampled again over the extent found first reports that extent, the box of
    // the grids, even where the curve drawn stops short of it.
    if (xMin < xMax) {
        gridExtent(findArrayOfProperty(GO_X_DATA_PROPERTY_NAME_STR), xMin, xMax);
    } else {
        xMin = 0.;
        xMax = 1.;
    }
    if (yMin < yMax) {
        gridExtent(findArrayOfProperty(GO_Y_DATA_PROPERTY_NAME_STR), yMin, yMax);
    } else {
        yMin = 0.;
        yMax = 1.;
    }
    if (autoX) {
        setTwoVectorDefault(GO_X_RANGE_PROPERTY_NAME_STR, xMin, xMax);
        clearChanged(GO_X_RANGE_PROPERTY_NAME_STR);
    }
    if (autoY) {
        setTwoVectorDefault(GO_Y_RANGE_PROPERTY_NAME_STR, yMin, yMax);
        clearChanged(GO_Y_RANGE_PROPERTY_NAME_STR);
    }
}
//=============================================================================
std::vector<double>
GOImplicitFunctionLine::getLimits()
{
    // Frames the solution set it drew, not the sampling range: x^2 + y^2 - 4 keeps
    // the limits on the circle of radius 2, not on [-5 5]. The range-based extent of
    // GOFunctionContour is skipped on purpose. An automatic range is that extent, [0 1]
    // when there is no curve.
    std::vector<double> limits = linesLimits();
    const wchar_t* ranges[2] = { GO_X_RANGE_PROPERTY_NAME_STR, GO_Y_RANGE_PROPERTY_NAME_STR };
    const wchar_t* modes[2]
        = { GO_X_RANGE_MODE_PROPERTY_NAME_STR, GO_Y_RANGE_MODE_PROPERTY_NAME_STR };
    for (size_t k = 0; k < 2 && limits.size() >= 4; ++k) {
        std::vector<double> range = findVectorDoubleProperty(ranges[k]);
        if (isAuto(modes[k]) && range.size() == 2) {
            limits[2 * k] = range[0];
            limits[2 * k + 1] = range[1];
        }
    }
    return limits;
}
//=============================================================================
void
GOImplicitFunctionLine::curveVertices(std::vector<double>& xs, std::vector<double>& ys) const
{
    xs.clear();
    ys.clear();
    for (const contourLineSet& lineSet : tracedContourLines()) {
        for (const contourLine& line : lineSet) {
            if (line.empty()) {
                continue;
            }
            if (!xs.empty()) {
                xs.push_back(std::nan(""));
                ys.push_back(std::nan(""));
            }
            for (const auto& point : line) {
                xs.push_back(point.x);
                ys.push_back(point.y);
            }
        }
    }
}
//=============================================================================
void
GOImplicitFunctionLine::paintMe(RenderInterface& gc)
{
    GOFunctionContour::paintMe(gc);
    RenderInterface::SymbolType symbol
        = StringToSymbol(findStringProperty(GO_MARKER_PROPERTY_NAME_STR));
    GOAxis* axis = getParentAxis();
    if (symbol == RenderInterface::None || !axis
        || stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::vector<double> lineColor = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    std::vector<double> axesColor = axis->findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    auto resolved = [&](const std::wstring& name, const std::vector<double>& automatic) {
        auto* property = static_cast<GOAutoFlatColorProperty*>(findProperty(name));
        if (property->isEqual(GO_PROPERTY_VALUE_NONE_STR)) {
            return std::vector<double> { -1, -1, -1 };
        }
        if (property->isEqual(GO_PROPERTY_VALUE_AUTO_STR)
            || property->isEqual(GO_PROPERTY_VALUE_FLAT_STR)) {
            return automatic;
        }
        return property->colorSpec();
    };
    // An automatic edge takes Color; an automatic face takes the axes background.
    std::vector<double> edgeColor = resolved(GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, lineColor);
    std::vector<double> faceColor = resolved(GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR,
        axesColor.size() >= 3 ? axesColor : std::vector<double> { 1, 1, 1 });
    // The markers keep 1.6 marker sizes apart along each piece of the curve.
    constexpr double MARKER_SPACING_SIZES = 1.6;
    const double markerSize = findScalarDoubleProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR);
    const double spacing = gc.pointsToPixels(MARKER_SPACING_SIZES * markerSize);
    std::vector<double> mxs, mys, mzs;
    for (const contourLineSet& lineSet : tracedContourLines()) {
        for (const contourLine& line : lineSet) {
            std::vector<double> xs, ys, zs;
            xs.reserve(line.size());
            ys.reserve(line.size());
            for (const auto& point : line) {
                xs.push_back(point.x);
                ys.push_back(point.y);
            }
            zs.assign(xs.size(), 0.);
            std::vector<double> lx, ly, lz;
            axis->reMap(xs, ys, zs, lx, ly, lz);
            appendSpacedMarkers(gc, lx, ly, lz, spacing, mxs, mys, mzs);
        }
    }
    DrawMarkersAtPoints(gc, symbol, mxs, mys, mzs, markerSize, edgeColor, faceColor,
        findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
}
//=============================================================================
// The finite extent of a sampling grid; low and high are kept without one.
static void
gridExtent(const ArrayOf& grid, double& low, double& high)
{
    if (grid.isEmpty() || grid.dataClass() != NLS_DOUBLE) {
        return;
    }
    const double* values = static_cast<const double*>(grid.dataPointer());
    double gridLow = std::numeric_limits<double>::infinity();
    double gridHigh = -gridLow;
    for (indexType k = 0; k < grid.elementCount(); ++k) {
        if (std::isfinite(values[k])) {
            gridLow = std::min(gridLow, values[k]);
            gridHigh = std::max(gridHigh, values[k]);
        }
    }
    if (gridLow < gridHigh) {
        low = gridLow;
        high = gridHigh;
    }
}
//=============================================================================
//=============================================================================
//=============================================================================
// Markers of one piece of curve: its first vertex, then each vertex at least 'spacing'
// pixels from the last marker; its last vertex ends it, in place of a marker closer to it
// than 'spacing'.
static void
appendSpacedMarkers(RenderInterface& gc, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs, double spacing,
    std::vector<double>& mxs, std::vector<double>& mys, std::vector<double>& mzs)
{
    const size_t count = std::min({ xs.size(), ys.size(), zs.size() });
    if (count == 0) {
        return;
    }
    std::vector<size_t> kept;
    double lastU = 0.;
    double lastV = 0.;
    double u = 0.;
    double v = 0.;
    for (size_t k = 0; k < count; ++k) {
        gc.toPixels(xs[k], ys[k], zs[k], u, v);
        if (kept.empty() || std::hypot(u - lastU, v - lastV) >= spacing) {
            kept.push_back(k);
            lastU = u;
            lastV = v;
        }
    }
    if (kept.back() != count - 1) {
        gc.toPixels(xs[count - 1], ys[count - 1], zs[count - 1], u, v);
        if (kept.size() > 1 && std::hypot(u - lastU, v - lastV) < spacing) {
            kept.back() = count - 1;
        } else {
            kept.push_back(count - 1);
        }
    }
    for (size_t k : kept) {
        mxs.push_back(xs[k]);
        mys.push_back(ys[k]);
        mzs.push_back(zs[k]);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
