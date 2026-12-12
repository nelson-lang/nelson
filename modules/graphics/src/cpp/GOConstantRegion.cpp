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
#include "GOConstantRegion.hpp"
#include "GOAxis.hpp"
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
// Mid grey (125/255) of a band, drawn with FaceAlpha.
static constexpr double CONSTANT_REGION_GREY = 125. / 255.;
//=============================================================================
GOConstantRegion::GOConstantRegion()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOConstantRegion::~GOConstantRegion() = default;
//=============================================================================
std::wstring
GOConstantRegion::getType()
{
    return GO_PROPERTY_VALUE_CONSTANTREGION_STR;
}
//=============================================================================
void
GOConstantRegion::constructProperties()
{
    registerProperty(new GOTwoVectorProperty, GO_VALUE_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_X_STR, GO_PROPERTY_VALUE_Y_STR }),
        GO_INTERCEPT_AXIS_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_EDGE_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleProperty, GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_FACE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_FACE_ALPHA_PROPERTY_NAME_STR);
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
GOConstantRegion::setupDefaults()
{
    setTwoVectorDefault(GO_VALUE_PROPERTY_NAME_STR, 0., 1.);
    setRestrictedStringDefault(GO_INTERCEPT_AXIS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_X_STR);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    // no edge
    setThreeVectorDefault(GO_EDGE_COLOR_PROPERTY_NAME_STR, -1, -1, -1);
    setScalarDoubleDefault(GO_EDGE_ALPHA_PROPERTY_NAME_STR, 1.);
    setRestrictedStringDefault(GO_LINE_STYLE_PROPERTY_NAME_STR, L"-");
    setThreeVectorDefault(GO_FACE_COLOR_PROPERTY_NAME_STR, CONSTANT_REGION_GREY,
        CONSTANT_REGION_GREY, CONSTANT_REGION_GREY);
    setScalarDoubleDefault(GO_FACE_ALPHA_PROPERTY_NAME_STR, 0.3);
    setRestrictedStringDefault(GO_LAYER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR);
    setRestrictedStringDefault(GO_FACE_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_DISPLAY_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);

    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CONSTANTREGION_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);

    initializeCommonProperties(this);
    clearAllChanged();
}
//=============================================================================
void
GOConstantRegion::updateState()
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
GOConstantRegion::getLimits()
{
    std::vector<double> value = findVectorDoubleProperty(GO_VALUE_PROPERTY_NAME_STR);
    if (value.size() < 2 || !std::isfinite(value[0]) || !std::isfinite(value[1])) {
        return {};
    }
    // Only the InterceptAxis takes the band into its automatic limits; the other ranges are
    // left inverted so they never drive the limits (see GOAxis::updateLimits).
    const double inf = std::numeric_limits<double>::infinity();
    const double low = std::min(value[0], value[1]);
    const double high = std::max(value[0], value[1]);
    const bool vertical
        = findStringProperty(GO_INTERCEPT_AXIS_PROPERTY_NAME_STR) != GO_PROPERTY_VALUE_Y_STR;
    std::vector<double> limits(10);
    limits[0] = vertical ? low : inf;
    limits[1] = vertical ? high : -inf;
    limits[2] = vertical ? inf : low;
    limits[3] = vertical ? -inf : high;
    limits[4] = inf;
    limits[5] = -inf;
    limits[6] = inf;
    limits[7] = -inf;
    limits[8] = inf;
    limits[9] = -inf;
    return limits;
}
//=============================================================================
void
GOConstantRegion::paintMe(RenderInterface& gc)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    GOAxis* parent = static_cast<GOAxis*>(getParentAxis());
    if (!parent) {
        return;
    }
    std::vector<double> xLimits(parent->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR));
    std::vector<double> yLimits(parent->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR));
    std::vector<double> value = findVectorDoubleProperty(GO_VALUE_PROPERTY_NAME_STR);
    if (xLimits.size() < 2 || yLimits.size() < 2 || value.size() < 2 || !std::isfinite(value[0])
        || !std::isfinite(value[1])) {
        return;
    }
    const bool vertical
        = findStringProperty(GO_INTERCEPT_AXIS_PROPERTY_NAME_STR) != GO_PROPERTY_VALUE_Y_STR;
    // the band runs over the whole span of the other axis
    std::vector<double> xs(4);
    std::vector<double> ys(4);
    std::vector<double> zs(4, 0.);
    if (vertical) {
        xs = { value[0], value[0], value[1], value[1] };
        ys = { yLimits[0], yLimits[1], yLimits[1], yLimits[0] };
    } else {
        xs = { xLimits[0], xLimits[1], xLimits[1], xLimits[0] };
        ys = { value[0], value[0], value[1], value[1] };
    }
    std::vector<double> mx;
    std::vector<double> my;
    std::vector<double> mz;
    parent->reMap(xs, ys, zs, mx, my, mz);
    if (mx.size() < 4) {
        return;
    }
    auto* faceColor = static_cast<GOColorProperty*>(findProperty(GO_FACE_COLOR_PROPERTY_NAME_STR));
    if (!faceColor->isNone()) {
        std::vector<double> color(faceColor->data());
        color.resize(3);
        color.push_back(
            std::clamp(findScalarDoubleProperty(GO_FACE_ALPHA_PROPERTY_NAME_STR), 0., 1.));
        gc.color(color);
        gc.quad(mx[0], my[0], mz[0], mx[1], my[1], mz[1], mx[2], my[2], mz[2], mx[3], my[3], mz[3]);
    }
    auto* edgeColor = static_cast<GOColorProperty*>(findProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR));
    const std::wstring lineStyle(findStringProperty(GO_LINE_STYLE_PROPERTY_NAME_STR));
    if (!edgeColor->isNone() && lineStyle != GO_PROPERTY_VALUE_NONE_STR) {
        std::vector<double> color(edgeColor->data());
        color.resize(3);
        color.push_back(
            std::clamp(findScalarDoubleProperty(GO_EDGE_ALPHA_PROPERTY_NAME_STR), 0., 1.));
        gc.color(color);
        gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
        gc.setLineStyle(lineStyle);
        // the two edges along the band, not its ends at the axes limits
        gc.lineSeries({ mx[0], mx[1] }, { my[0], my[1] }, { mz[0], mz[1] });
        gc.lineSeries({ mx[2], mx[3] }, { my[2], my[3] }, { mz[2], mz[3] });
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
