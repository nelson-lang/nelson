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
#include "GOTextLinesProperty.hpp"
#include "GOConstantLine.hpp"
#include "GOAxis.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOAlignHorizProperty.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOCommonProperties.hpp"
#include "RenderInterface.hpp"
#include "TexToUnicode.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Dark grey (33/255) shared with the default line/label colour.
static constexpr double CONSTANT_LINE_GREY = 0.129411764705882;
// pixels between the label and the axes edge (along the line) or the line (across it)
static constexpr double LABEL_PAD = 4.0;
static constexpr double LABEL_GAP = 3.0;
//=============================================================================
namespace {
    struct ConstantLineLabel
    {
        std::wstring text;
        FontSpec font;
        std::vector<double> color;
        double x = 0.;
        double y = 0.;
        double rotation = 0.;
        RenderInterface::AlignmentFlag xFlag = RenderInterface::Min;
        RenderInterface::AlignmentFlag yFlag = RenderInterface::Min;
        // a label on the line hides the line over [gapStart, gapEnd] (pixels along it)
        bool breaksLine = false;
        double gapStart = 0.;
        double gapEnd = 0.;
    };
}
//=============================================================================
static bool
layoutConstantLineLabel(GOConstantLine* line, GOAxis* axis, RenderInterface& gc, bool vertical,
    const std::vector<double>& xLimits, const std::vector<double>& yLimits,
    ConstantLineLabel& label);
static void
drawLineWithGap(RenderInterface& gc, bool vertical, const std::vector<double>& mxs,
    const std::vector<double>& mys, const std::vector<double>& mzs, const ConstantLineLabel& label);
//=============================================================================
GOConstantLine::GOConstantLine()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOConstantLine::~GOConstantLine() = default;
//=============================================================================
std::wstring
GOConstantLine::getType()
{
    return GO_PROPERTY_VALUE_CONSTANTLINE_STR;
}
//=============================================================================
void
GOConstantLine::constructProperties()
{
    registerProperty(new GOScalarProperty, GO_VALUE_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_X_STR, GO_PROPERTY_VALUE_Y_STR }),
        GO_INTERCEPT_AXIS_PROPERTY_NAME_STR);
    registerProperty(new GOTextLinesProperty, GO_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOFontWeightProperty, GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOTextInterpreterProperty, GO_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_ALIGNED_STR, GO_PROPERTY_VALUE_HORIZONTAL_STR }),
        GO_LABEL_ORIENTATION_PROPERTY_NAME_STR);
    registerProperty(new GOAlignHorizProperty, GO_LABEL_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(
        new GORestrictedStringProperty(std::vector<std::wstring> { GO_PROPERTY_VALUE_TOP_STR,
            GO_PROPERTY_VALUE_MIDDLE_STR, GO_PROPERTY_VALUE_BOTTOM_STR }),
        GO_LABEL_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_LABEL_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleProperty, GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_BOTTOM_STR, GO_PROPERTY_VALUE_TOP_STR }),
        GO_LAYER_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_LABEL_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_LINE_STYLE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_DISPLAY_NAME_PROPERTY_NAME_STR);

    registerBaseProperties(this);
    registerStandardContainerProperties(this);

    registerCommonProperties(this);
    sortProperties();
}
//=============================================================================
void
GOConstantLine::setupDefaults()
{
    setScalarDoubleDefault(GO_VALUE_PROPERTY_NAME_STR, 1.);
    setRestrictedStringDefault(GO_INTERCEPT_AXIS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_X_STR);
    setStringDefault(GO_LABEL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10.);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, L"Helvetica");
    setRestrictedStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setRestrictedStringDefault(
        GO_LABEL_ORIENTATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ALIGNED_STR);
    setRestrictedStringDefault(
        GO_LABEL_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RIGHT_STR);
    setRestrictedStringDefault(
        GO_LABEL_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR);
    setScalarDoubleDefault(GO_ALPHA_PROPERTY_NAME_STR, 0.7);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setThreeVectorDefault(
        GO_COLOR_PROPERTY_NAME_STR, CONSTANT_LINE_GREY, CONSTANT_LINE_GREY, CONSTANT_LINE_GREY);
    setThreeVectorDefault(GO_LABEL_COLOR_PROPERTY_NAME_STR, CONSTANT_LINE_GREY, CONSTANT_LINE_GREY,
        CONSTANT_LINE_GREY);
    setRestrictedStringDefault(GO_LINE_STYLE_PROPERTY_NAME_STR, L"-");
    setRestrictedStringDefault(GO_LAYER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR);
    setRestrictedStringDefault(GO_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_LABEL_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_LINE_STYLE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_DISPLAY_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);

    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CONSTANTLINE_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);

    initializeCommonProperties(this);
    clearAllChanged();
}
//=============================================================================
std::vector<double>
GOConstantLine::getLimits()
{
    const double value = findScalarDoubleProperty(GO_VALUE_PROPERTY_NAME_STR);
    if (!std::isfinite(value)) {
        return {};
    }
    // The axes autoscale to include the constant value on the InterceptAxis
    // only. The spanning axis (and z / color / alpha) get a neutral, inverted
    // range [+inf, -inf] so the line never drives those limits; the axis merge
    // keeps the current limits for any dimension left inverted (see
    // GOAxis::updateLimits).
    const double inf = std::numeric_limits<double>::infinity();
    const bool vertical
        = findStringProperty(GO_INTERCEPT_AXIS_PROPERTY_NAME_STR) != GO_PROPERTY_VALUE_Y_STR;
    std::vector<double> limits(10);
    limits[0] = vertical ? value : inf;
    limits[1] = vertical ? value : -inf;
    limits[2] = vertical ? inf : value;
    limits[3] = vertical ? -inf : value;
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
GOConstantLine::updateState()
{
    // a color of its own leaves the automatic mode
    if (hasChanged(GO_COLOR_PROPERTY_NAME_STR) && !hasChanged(GO_COLOR_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_COLOR_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_LABEL_COLOR_PROPERTY_NAME_STR)
        && !hasChanged(GO_LABEL_COLOR_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_LABEL_COLOR_MODE_PROPERTY_NAME_STR);
    }
    clearChanged(GO_LABEL_COLOR_PROPERTY_NAME_STR);
    clearChanged(GO_LABEL_COLOR_MODE_PROPERTY_NAME_STR);
    clearChanged(GO_COLOR_MODE_PROPERTY_NAME_STR);
    // the label takes the color of the line while LabelColorMode is auto
    if (hasChanged(GO_COLOR_PROPERTY_NAME_STR)
        && stringCheck(GO_LABEL_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR)) {
        GOColorProperty* color
            = static_cast<GOColorProperty*>(findProperty(GO_COLOR_PROPERTY_NAME_STR));
        std::vector<double> rgb = color->data();
        if (!color->isNone() && rgb.size() >= 3) {
            setThreeVectorDefault(GO_LABEL_COLOR_PROPERTY_NAME_STR, rgb[0], rgb[1], rgb[2]);
            clearChanged(GO_LABEL_COLOR_PROPERTY_NAME_STR);
        }
    }
    clearChanged(GO_COLOR_PROPERTY_NAME_STR);
}
//=============================================================================
void
GOConstantLine::paintMe(RenderInterface& gc)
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
    if (xLimits.size() < 2 || yLimits.size() < 2) {
        return;
    }
    const bool vertical
        = findStringProperty(GO_INTERCEPT_AXIS_PROPERTY_NAME_STR) != GO_PROPERTY_VALUE_Y_STR;
    const double value = findScalarDoubleProperty(GO_VALUE_PROPERTY_NAME_STR);
    if (!std::isfinite(value)) {
        return;
    }

    std::vector<double> xs(2);
    std::vector<double> ys(2);
    std::vector<double> zs(2, 0.);
    if (vertical) {
        // xline: vertical segment at x = value spanning the full y range.
        xs[0] = value;
        xs[1] = value;
        ys[0] = yLimits[0];
        ys[1] = yLimits[1];
    } else {
        // yline: horizontal segment at y = value spanning the full x range.
        xs[0] = xLimits[0];
        xs[1] = xLimits[1];
        ys[0] = value;
        ys[1] = value;
    }

    std::vector<double> mxs;
    std::vector<double> mys;
    std::vector<double> mzs;
    parent->reMap(xs, ys, zs, mxs, mys, mzs);
    ConstantLineLabel label;
    const bool hasLabel
        = layoutConstantLineLabel(this, parent, gc, vertical, xLimits, yLimits, label);

    std::wstring lineStyle(findStringProperty(GO_LINE_STYLE_PROPERTY_NAME_STR));
    GOColorProperty* colorProperty
        = static_cast<GOColorProperty*>(findProperty(GO_COLOR_PROPERTY_NAME_STR));
    if (!colorProperty->isNone() && lineStyle != GO_PROPERTY_VALUE_NONE_STR) {
        gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
        // the line is drawn with its Alpha transparency
        std::vector<double> color(colorProperty->data());
        color.resize(3);
        color.push_back(std::clamp(findScalarDoubleProperty(GO_ALPHA_PROPERTY_NAME_STR), 0., 1.));
        gc.color(color);
        gc.setLineStyle(lineStyle);
        if (hasLabel && label.breaksLine) {
            drawLineWithGap(gc, vertical, mxs, mys, mzs, label);
        } else {
            gc.line(mxs[0], mys[0], mzs[0], mxs[1], mys[1], mzs[1]);
        }
    }
    if (hasLabel) {
        gc.setupDirectDraw();
        gc.putText(label.x, label.y, label.text, label.color, label.xFlag, label.yFlag, label.font,
            label.rotation);
        gc.releaseDirectDraw();
    }
}
//=============================================================================
// The label sits inside the axes: along an xline at its top, middle or bottom
// (LabelVerticalAlignment) and to the left of, on or to the right of the line
// (LabelHorizontalAlignment), turned along it when LabelOrientation is 'aligned'; along a
// yline the roles swap and the text stays horizontal. A label on the line breaks it.
static bool
layoutConstantLineLabel(GOConstantLine* line, GOAxis* axis, RenderInterface& gc, bool vertical,
    const std::vector<double>& xLimits, const std::vector<double>& yLimits,
    ConstantLineLabel& label)
{
    label.text = line->findStringProperty(GO_LABEL_PROPERTY_NAME_STR);
    GOColorProperty* labelColor
        = static_cast<GOColorProperty*>(line->findProperty(GO_LABEL_COLOR_PROPERTY_NAME_STR));
    if (label.text.empty() || labelColor->isNone()) {
        return false;
    }
    label.color = labelColor->data();
    if (line->findStringProperty(GO_INTERPRETER_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_TEX_STR) {
        label.text = texToUnicode(label.text);
    }
    label.font.family = line->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    label.font.pointSizeF = line->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    if (line->findStringProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_BOLD_STR) {
        label.font.setWeight(FontSpec::WeightBold);
    }
    std::wstring angle(line->findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR));
    label.font.italic
        = angle == GO_PROPERTY_VALUE_ITALIC_STR || angle == GO_PROPERTY_VALUE_OBLIQUE_STR;
    label.font.antialias = true;

    // the axes box and the line, in pixels
    const double value = line->findScalarDoubleProperty(GO_VALUE_PROPERTY_NAME_STR);
    std::vector<double> xs = { xLimits[0], xLimits[1], vertical ? value : xLimits[0] };
    std::vector<double> ys = { yLimits[0], yLimits[1], vertical ? yLimits[0] : value };
    std::vector<double> zs(3, 0.);
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    if (mx.size() < 3) {
        return false;
    }
    double px[3], py[3];
    for (int k = 0; k < 3; ++k) {
        gc.toPixels(mx[k], my[k], mz[k], px[k], py[k]);
    }
    const double left = std::min(px[0], px[1]);
    const double right = std::max(px[0], px[1]);
    const double bottom = std::min(py[0], py[1]);
    const double top = std::max(py[0], py[1]);
    const double at = vertical ? px[2] : py[2];

    int width = 0, height = 0, xOffset = 0, yOffset = 0;
    gc.measureText(label.text, label.font, RenderInterface::Min, RenderInterface::Min, width,
        height, xOffset, yOffset);
    const std::wstring vAlign(
        line->findStringProperty(GO_LABEL_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR));
    const std::wstring hAlign(
        line->findStringProperty(GO_LABEL_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
    const bool vTop = vAlign == GO_PROPERTY_VALUE_TOP_STR;
    const bool vBottom = vAlign == GO_PROPERTY_VALUE_BOTTOM_STR;
    const bool hLeft = hAlign == GO_PROPERTY_VALUE_LEFT_STR;
    const bool hRight = hAlign == GO_PROPERTY_VALUE_RIGHT_STR;
    if (vertical) {
        const bool aligned = line->findStringProperty(GO_LABEL_ORIENTATION_PROPERTY_NAME_STR)
            == GO_PROPERTY_VALUE_ALIGNED_STR;
        const double extent = aligned ? width : height;
        label.y = vTop ? top - LABEL_PAD : (vBottom ? bottom + LABEL_PAD : (top + bottom) / 2.);
        const double start = vTop ? label.y - extent : (vBottom ? label.y : label.y - extent / 2.);
        label.x = hRight ? at + LABEL_GAP : (hLeft ? at - LABEL_GAP : at);
        if (aligned) {
            // turned a quarter: the text runs up the line, its top toward the left
            label.rotation = 90.;
            label.xFlag = vTop ? RenderInterface::Max
                               : (vBottom ? RenderInterface::Min : RenderInterface::Mean);
            label.yFlag = hRight ? RenderInterface::Max
                                 : (hLeft ? RenderInterface::Min : RenderInterface::Mean);
        } else {
            label.yFlag = vTop ? RenderInterface::Max
                               : (vBottom ? RenderInterface::Min : RenderInterface::Mean);
            label.xFlag = hRight ? RenderInterface::Min
                                 : (hLeft ? RenderInterface::Max : RenderInterface::Mean);
        }
        label.breaksLine = !hLeft && !hRight;
        label.gapStart = start - LABEL_PAD;
        label.gapEnd = start + extent + LABEL_PAD;
    } else {
        label.x = hLeft ? left + LABEL_PAD : (hRight ? right - LABEL_PAD : (left + right) / 2.);
        label.xFlag = hLeft ? RenderInterface::Min
                            : (hRight ? RenderInterface::Max : RenderInterface::Mean);
        label.y = vTop ? at + LABEL_GAP : (vBottom ? at - LABEL_GAP : at);
        label.yFlag = vTop ? RenderInterface::Min
                           : (vBottom ? RenderInterface::Max : RenderInterface::Mean);
        const double start = hLeft ? label.x : (hRight ? label.x - width : label.x - width / 2.);
        label.breaksLine = !vTop && !vBottom;
        label.gapStart = start - LABEL_PAD;
        label.gapEnd = start + width + LABEL_PAD;
    }
    return true;
}
//=============================================================================
// the line in two pieces, around the label set on it
static void
drawLineWithGap(RenderInterface& gc, bool vertical, const std::vector<double>& mxs,
    const std::vector<double>& mys, const std::vector<double>& mzs, const ConstantLineLabel& label)
{
    if (mxs.size() != 2 || mys.size() != 2 || mzs.size() != 2) {
        gc.lineSeries(mxs, mys, mzs);
        return;
    }
    double x0 = 0., y0 = 0., x1 = 0., y1 = 0.;
    gc.toPixels(mxs[0], mys[0], mzs[0], x0, y0);
    gc.toPixels(mxs[1], mys[1], mzs[1], x1, y1);
    const double a0 = vertical ? y0 : x0;
    const double length = (vertical ? y1 : x1) - a0;
    if (std::fabs(length) < 1e-9) {
        gc.lineSeries(mxs, mys, mzs);
        return;
    }
    double f0 = std::clamp((label.gapStart - a0) / length, 0., 1.);
    double f1 = std::clamp((label.gapEnd - a0) / length, 0., 1.);
    if (f0 > f1) {
        std::swap(f0, f1);
    }
    auto piece = [&](double from, double to) {
        if (to - from <= 1e-9) {
            return;
        }
        std::vector<double> px, py, pz;
        for (double f : { from, to }) {
            px.push_back(mxs[0] + f * (mxs[1] - mxs[0]));
            py.push_back(mys[0] + f * (mys[1] - mys[0]));
            pz.push_back(mzs[0] + f * (mzs[1] - mzs[0]));
        }
        gc.line(px[0], py[0], pz[0], px[1], py[1], pz[1]);
    };
    piece(0., f0);
    piece(f1, 1.);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
