//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include <limits>
#include <algorithm>
#include "GOPolarRegion.hpp"
#include "GOAxis.hpp"
#include "GOLineSeries.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOCommonProperties.hpp"
#include "RenderInterface.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static constexpr double POLAR_REGION_PI = 3.141592653589793238462643383279502884;
static constexpr double POLAR_REGION_TWO_PI = 2. * POLAR_REGION_PI;
// Mid grey (125/255) of a region, drawn with FaceAlpha.
static constexpr double POLAR_REGION_GREY = 125. / 255.;
//=============================================================================
struct PolarRegionGeometry
{
    double zeroOffset = 0.;
    double dirSign = 1.;
    bool reverse = false;
    double rSpanSum = 0.;
    // angular pieces (radians), each drawn as its own sector
    std::vector<std::pair<double, double>> pieces;
    bool fullTurn = false;
    double r1 = 0.;
    double r2 = 0.;
    bool innerEdge = false;
    bool outerEdge = false;
    bool thetaEdges = false;
};
//=============================================================================
static bool
polarRegionGeometry(GOPolarRegion* region, GOAxis* axis, PolarRegionGeometry& geometry);
static void
polarRegionPoint(GOAxis* axis, const PolarRegionGeometry& geometry, double theta, double radius,
    double& x, double& y, double& z);
static std::vector<double>
polarRegionAngles(double low, double high);
//=============================================================================
GOPolarRegion::GOPolarRegion()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOPolarRegion::~GOPolarRegion() = default;
//=============================================================================
std::wstring
GOPolarRegion::getType()
{
    return GO_PROPERTY_VALUE_POLARREGION_STR;
}
//=============================================================================
void
GOPolarRegion::constructProperties()
{
    registerProperty(new GOTwoVectorProperty, GO_THETA_SPAN_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_RADIUS_SPAN_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_FACE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_FACE_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleProperty, GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_BOTTOM_STR, GO_PROPERTY_VALUE_TOP_STR }),
        GO_LAYER_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_FACE_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_DISPLAY_NAME_PROPERTY_NAME_STR);

    registerBaseProperties(this);
    registerStandardContainerProperties(this);

    registerCommonProperties(this);
    sortProperties();
}
//=============================================================================
void
GOPolarRegion::setupDefaults()
{
    const double inf = std::numeric_limits<double>::infinity();
    setTwoVectorDefault(GO_THETA_SPAN_PROPERTY_NAME_STR, -inf, inf);
    setTwoVectorDefault(GO_RADIUS_SPAN_PROPERTY_NAME_STR, -inf, inf);
    setThreeVectorDefault(
        GO_FACE_COLOR_PROPERTY_NAME_STR, POLAR_REGION_GREY, POLAR_REGION_GREY, POLAR_REGION_GREY);
    setScalarDoubleDefault(GO_FACE_ALPHA_PROPERTY_NAME_STR, 0.3);
    // no edge
    setThreeVectorDefault(GO_EDGE_COLOR_PROPERTY_NAME_STR, -1, -1, -1);
    setRestrictedStringDefault(GO_LINE_STYLE_PROPERTY_NAME_STR, L"-");
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setRestrictedStringDefault(GO_LAYER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR);
    setRestrictedStringDefault(GO_FACE_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_DISPLAY_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);

    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POLARREGION_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);

    initializeCommonProperties(this);
    clearAllChanged();
}
//=============================================================================
void
GOPolarRegion::updateState()
{
    // a face color of its own leaves the automatic color
    if (hasChanged(GO_FACE_COLOR_PROPERTY_NAME_STR)
        && !hasChanged(GO_FACE_COLOR_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_FACE_COLOR_MODE_PROPERTY_NAME_STR);
    }
    clearChanged(GO_FACE_COLOR_PROPERTY_NAME_STR);
    clearChanged(GO_FACE_COLOR_MODE_PROPERTY_NAME_STR);
}
//=============================================================================
std::vector<double>
GOPolarRegion::getLimits()
{
    // the polar axes sets its own data limits from RLim
    const double inf = std::numeric_limits<double>::infinity();
    return { inf, -inf, inf, -inf, inf, -inf, inf, -inf, inf, -inf };
}
//=============================================================================
void
GOPolarRegion::paintMe(RenderInterface& gc)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    GOAxis* axis = static_cast<GOAxis*>(getParentAxis());
    PolarRegionGeometry geometry;
    if (!axis || !polarRegionGeometry(this, axis, geometry)) {
        return;
    }
    auto* faceColor = static_cast<GOColorProperty*>(findProperty(GO_FACE_COLOR_PROPERTY_NAME_STR));
    if (!faceColor->isNone()) {
        std::vector<double> color(faceColor->data());
        color.resize(3);
        color.push_back(
            std::clamp(findScalarDoubleProperty(GO_FACE_ALPHA_PROPERTY_NAME_STR), 0., 1.));
        gc.color(color);
        gc.setLineStyle(GO_PROPERTY_VALUE_NONE_STR);
        for (const auto& piece : geometry.pieces) {
            // one outline: the outer arc forward, the inner arc back, so the hole of
            // an annulus stays empty and the fill has no seam
            std::vector<double> angles = polarRegionAngles(piece.first, piece.second);
            std::vector<std::vector<double>> polygon;
            polygon.reserve(2 * angles.size());
            double x, y, z;
            for (double a : angles) {
                polarRegionPoint(axis, geometry, a, geometry.r2, x, y, z);
                polygon.push_back({ x, y, z });
            }
            for (auto it = angles.rbegin(); it != angles.rend(); ++it) {
                polarRegionPoint(axis, geometry, *it, geometry.r1, x, y, z);
                polygon.push_back({ x, y, z });
            }
            if (!gc.polygonFill(polygon, color)) {
                for (size_t k = 0; k + 1 < angles.size(); ++k) {
                    const size_t back = polygon.size() - 1 - k;
                    gc.quad(polygon[k][0], polygon[k][1], polygon[k][2], polygon[k + 1][0],
                        polygon[k + 1][1], polygon[k + 1][2], polygon[back - 1][0],
                        polygon[back - 1][1], polygon[back - 1][2], polygon[back][0],
                        polygon[back][1], polygon[back][2]);
                }
            }
        }
    }
    auto* edgeColor = static_cast<GOColorProperty*>(findProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR));
    const std::wstring lineStyle(findStringProperty(GO_LINE_STYLE_PROPERTY_NAME_STR));
    if (edgeColor->isNone() || lineStyle == GO_PROPERTY_VALUE_NONE_STR) {
        return;
    }
    // the edges are drawn only at the finite bounds of the spans
    std::vector<double> color(edgeColor->data());
    color.resize(3);
    gc.color(color);
    gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
    gc.setLineStyle(lineStyle);
    for (const auto& piece : geometry.pieces) {
        std::vector<double> angles = polarRegionAngles(piece.first, piece.second);
        for (int side = 0; side < 2; ++side) {
            const bool drawn = side == 0 ? geometry.innerEdge : geometry.outerEdge;
            if (!drawn) {
                continue;
            }
            const double radius = side == 0 ? geometry.r1 : geometry.r2;
            std::vector<double> xs, ys, zs;
            for (double a : angles) {
                double x, y, z;
                polarRegionPoint(axis, geometry, a, radius, x, y, z);
                xs.push_back(x);
                ys.push_back(y);
                zs.push_back(z);
            }
            gc.lineSeries(xs, ys, zs);
        }
        if (geometry.thetaEdges && !geometry.fullTurn) {
            for (double a : { piece.first, piece.second }) {
                double x1, y1, z1, x2, y2, z2;
                polarRegionPoint(axis, geometry, a, geometry.r1, x1, y1, z1);
                polarRegionPoint(axis, geometry, a, geometry.r2, x2, y2, z2);
                gc.lineSeries({ x1, x2 }, { y1, y2 }, { z1, z2 });
            }
        }
    }
}
//=============================================================================
// Spans of the region clipped to the radial and angular limits of its polar axes.
bool
polarRegionGeometry(GOPolarRegion* region, GOAxis* axis, PolarRegionGeometry& geometry)
{
    std::vector<double> thetaSpan
        = region->findVectorDoubleProperty(GO_THETA_SPAN_PROPERTY_NAME_STR);
    std::vector<double> radiusSpan
        = region->findVectorDoubleProperty(GO_RADIUS_SPAN_PROPERTY_NAME_STR);
    std::vector<double> rLim = axis->findVectorDoubleProperty(GO_R_LIM_PROPERTY_NAME_STR);
    if (thetaSpan.size() < 2 || radiusSpan.size() < 2 || rLim.size() < 2 || std::isnan(thetaSpan[0])
        || std::isnan(thetaSpan[1]) || std::isnan(radiusSpan[0]) || std::isnan(radiusSpan[1])) {
        return false;
    }
    polarAngleConvention(region, geometry.zeroOffset, geometry.dirSign);
    polarRadialConvention(region, geometry.reverse, geometry.rSpanSum);
    const double rMin = std::min(rLim[0], rLim[1]);
    const double rMax = std::max(rLim[0], rLim[1]);
    const double low = std::min(radiusSpan[0], radiusSpan[1]);
    const double high = std::max(radiusSpan[0], radiusSpan[1]);
    geometry.r1 = std::max(low, rMin);
    geometry.r2 = std::min(high, rMax);
    if (!(geometry.r2 > geometry.r1)) {
        return false;
    }
    geometry.innerEdge = std::isfinite(low) && low >= rMin && low > 0;
    geometry.outerEdge = std::isfinite(high) && high <= rMax;
    if (geometry.reverse) {
        std::swap(geometry.innerEdge, geometry.outerEdge);
    }
    // angular extent, then the part inside ThetaLim
    double t1 = std::min(thetaSpan[0], thetaSpan[1]);
    double t2 = std::max(thetaSpan[0], thetaSpan[1]);
    geometry.thetaEdges = std::isfinite(t1) && std::isfinite(t2);
    if (!geometry.thetaEdges || t2 - t1 >= POLAR_REGION_TWO_PI) {
        t1 = 0.;
        t2 = POLAR_REGION_TWO_PI;
        geometry.fullTurn = true;
    }
    double l1 = 0.;
    double l2 = POLAR_REGION_TWO_PI;
    std::vector<double> thetaLim = axis->findVectorDoubleProperty(GO_THETA_LIM_PROPERTY_NAME_STR);
    if (thetaLim.size() >= 2) {
        const bool degrees = !axis->stringCheck(
            GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RADIANS_STR);
        const double unit = degrees ? POLAR_REGION_PI / 180. : 1.;
        l1 = std::min(thetaLim[0], thetaLim[1]) * unit;
        l2 = std::max(thetaLim[0], thetaLim[1]) * unit;
    }
    if (l2 - l1 >= POLAR_REGION_TWO_PI - 1e-12) {
        geometry.pieces.emplace_back(t1, t2);
    } else {
        // the angular span repeats every turn: keep each overlap with ThetaLim
        geometry.fullTurn = false;
        const double first = std::floor((t1 - l2) / POLAR_REGION_TWO_PI);
        const double last = std::ceil((t2 - l1) / POLAR_REGION_TWO_PI);
        for (double k = first; k <= last; k += 1.) {
            const double a = std::max(t1, l1 + k * POLAR_REGION_TWO_PI);
            const double b = std::min(t2, l2 + k * POLAR_REGION_TWO_PI);
            if (b > a) {
                geometry.pieces.emplace_back(a, b);
            }
        }
    }
    return !geometry.pieces.empty();
}
//=============================================================================
void
polarRegionPoint(GOAxis* axis, const PolarRegionGeometry& geometry, double theta, double radius,
    double& x, double& y, double& z)
{
    const double angle = geometry.zeroOffset + geometry.dirSign * theta;
    const double distance = std::max(geometry.reverse ? geometry.rSpanSum - radius : radius, 0.);
    std::vector<double> xs = { distance * std::cos(angle) };
    std::vector<double> ys = { distance * std::sin(angle) };
    std::vector<double> zs = { 0. };
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    x = mx.empty() ? xs[0] : mx[0];
    y = my.empty() ? ys[0] : my[0];
    z = mz.empty() ? 0. : mz[0];
}
//=============================================================================
// One sample per degree along an arc, its two ends included.
std::vector<double>
polarRegionAngles(double low, double high)
{
    const int steps
        = std::max(1, static_cast<int>(std::ceil((high - low) * 180. / POLAR_REGION_PI)));
    std::vector<double> angles(steps + 1);
    for (int k = 0; k <= steps; ++k) {
        angles[k] = low + (high - low) * k / steps;
    }
    return angles;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
