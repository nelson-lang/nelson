//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _USE_MATH_DEFINES
#define FMT_HEADER_ONLY
#include <fmt/format.h>
#include <fmt/xchar.h>
#include <algorithm>
#include <array>
#include <limits>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cwchar>
#include <cstdlib>
#include <fstream>
#include <iomanip>
#include <math.h>
#include <sstream>
#include <unordered_set>
#include "nlsBuildConfig.h"
#include "GOFontSpecHelpers.hpp"
#include "GOTexLayout.hpp"
#include "GOChartDecorators.hpp"
#include "omp_for_loop.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOAxesToolbar.hpp"
#include "GOAxis.hpp"
#include "GODataTip.hpp"
#include "GOTiledChartLayout.hpp"
#include "GOBar.hpp"
#include "GOAxisPixelMapping.hpp"
#include "GOAxisInternal.hpp"
#include "GOFigureHost.hpp"
#include "RenderWeb.hpp"
#include "GOPositionHelpers.hpp"
#include "GOUIComponentUnits.hpp"
#include "GOAxisHelpers.hpp"
#include "GOAxisDatetimeTicks.hpp"
#include "GOThemeColors.hpp"
#include "GOSurfaceScale.hpp"
#include "GOPositionProperty.hpp"
#include "GOAlignVertProperty.hpp"
#include "GOAlignHorizProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOTickDirectionProperty.hpp"
#include "GOProjectionModeProperty.hpp"
#include "GONextPlotModeProperty.hpp"
#include "GOLinearLogProperty.hpp"
#include "GOLineStyleOrderProperty.hpp"
#include "GONormalReverseProperty.hpp"
#include "GOLeftRightProperty.hpp"
#include "GOTopBottomProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOFontUnitsProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOScalarAlphaProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOColorVectorProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOCategoricalVectorProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOVectorSixDoubleProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorThreeDoubleProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOSeriesIndexProperty.hpp"
#include "RenderHelpers.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "GOList.hpp"
#include "GOFigure.hpp"
#include "GOColorBar.hpp"
#include "GOText.hpp"
#include "GORuler.hpp"
#include "GOHelpers.hpp"
#include "GOUIAxes.hpp"
#include "GOHeldDefaultProperties.hpp"
#include "GOAxesLayoutManager.hpp"
#include "GOLayoutOptions.hpp"
#include "RenderHelpers.hpp"
#include "characters_encoding.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "TexToUnicode.hpp"
#include "GOCallbackProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOCommonProperties.hpp"
#include "UnitsConversionHelpers.hpp"
#include "LatexMathLayout.hpp"
#include "TexLayoutJson.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::wstring
tickLabelsAsDrawn(TEXT_INTERPRETER_FORMAT format, const std::wstring& label);
static bool
latexTickLabelLayout(const std::wstring& label, const FontSpec& font, TexBlockLayout& layout);
static std::vector<std::wstring>
tickLabelsAsDrawn(TEXT_INTERPRETER_FORMAT format, const std::vector<std::wstring>& labels);
static std::vector<std::wstring>
labelsOfVisibleTicks(const std::vector<double>& ticks, double lowerLimit, double upperLimit,
    bool logarithmic, const std::vector<std::wstring>& labels);
//=============================================================================
// most ticks on a duration ruler, with a one-unit format and with clock fields
static constexpr size_t DURATION_MAX_TICKS = 10;
static constexpr size_t DURATION_MAX_CLOCK_TICKS = 9;
static constexpr double DATETIME_SECONDARY_INSET_EM = 0.9;
static double
durationSecondsPerUnit(const std::wstring& unit);
static void
padDurationLimits(double low, double high, double& start, double& stop);
// Day the data along a ruler (0 x, 1 y, 2 z) start in, NaN without data.
static double
datetimeDayOrigin(GraphicsObject* axis, int index, const std::vector<double>& dataLimits);
static void
padCategoricalLimits(double low, double high, double& start, double& stop);
// Empties the transparency range of child limits whose data does not reach the axes ALim.
static void
leaveOutUnscaledAlpha(GraphicsObject* child, std::vector<double>& limits);
// Data extent [low, high] along a ruler with the room bars leave past their edges taken off.
static void
trimBarMargins(GOAxis* axis, bool yRuler, double& low, double& high);
static void
collectBarEdges(GraphicsObject* object, bool yRuler, double& limitLow, double& limitHigh,
    double& edgeLow, double& edgeHigh, int depth);
// Index (0 x, 1 y, 2 z) of a ruler kind in the per-axis property tables.
static int
rulerAxisIndex(int axisKind);
// Hidden axes property naming the kind of values (numeric, datetime, duration) of a ruler.
static const wchar_t*
rulerScaleKindProperty(int axisKind);
static wstringVector
axisCategoryNames(GOAxis* axis, const wchar_t* tickProperty);
static std::vector<double>
categoryCodes(size_t count);
static wstringVector
categoryLabels(const wstringVector& categories, const std::vector<double>& ticks);
static std::wstring
durationUnitLabel(const std::wstring& scaleKind, const std::wstring& format);
static void
draw2DRulerEndText(RenderInterface& gc, bool xAxis, const std::wstring& label,
    const std::vector<double>& color, const std::vector<double>& limits, const FontSpec& font,
    double inset = 0., bool atTop = false);
// True when the axes draws a function plot (fplot, fplot3, fimplicit, fsurf, fmesh).
static bool
axisHasFunctionPlot(GOAxis* axis);
// Objects whose colours index the colormap through CLim (surfaces, scaled images, patches).
static bool
isColorMappedObject(GraphicsObject* object);
// Tight limits of a function plot: an end close to a round value just outside moves to it.
static void
snapFunctionPlotLimits(double& low, double& high);
//=============================================================================
// Axes whose tick labels and labels are being laid out on a recorder to measure them.
static thread_local const GOAxis* measuredAxis = nullptr;
//=============================================================================
// Renderer that draws nothing and keeps the box, in frame pixels, of the texts it is given.
// Width of a text as laid out for its box: a power of ten written with superscript characters
// (×10⁻4) is set at the whole pixel size of the font, its exponent at 0.7 of it as TeX does,
// with a margin of 0.2 em.
static double
recordedTextWidth(const std::wstring& txt, const FontSpec& fnt)
{
    static const std::wstring superscripts = L"⁰¹²³⁴⁵⁶⁷⁸⁹⁻";
    static const std::wstring plain = L"0123456789-";
    const size_t first = txt.find_first_of(superscripts);
    if (first == std::wstring::npos || txt.find(L'\n') != std::wstring::npos) {
        return goLayoutTextWidth(txt, fnt);
    }
    std::wstring raised;
    for (size_t k = first; k < txt.size(); ++k) {
        const size_t at = superscripts.find(txt[k]);
        if (at == std::wstring::npos) {
            return goLayoutTextWidth(txt, fnt);
        }
        raised.push_back(plain[at]);
    }
    const double size = std::round(fontSpecPixelSize(fnt));
    auto advance = [&](const std::wstring& text) {
        return FontMetrics::textWidthPixels(text, fnt.family, size, fnt.bold, fnt.italic);
    };
    return advance(txt.substr(0, first)) + TEX_SCRIPT_SCALE * advance(raised)
        + TEX_SCRIPT_MARGIN_EM * size;
}
//=============================================================================
class TextBoxRecorder : public RenderWeb
{
public:
    TextBoxRecorder(double width, double height) : RenderWeb(0, 0, width, height, false) { }
    //=============================================================================
    void
    putText(double x, double y, std::wstring txt, std::vector<double> /* color */,
        AlignmentFlag xflag, AlignmentFlag yflag, const FontSpec& fnt, double rotation) override
    {
        if (txt.empty()) {
            return;
        }
        // a line is laid out on its full height, descent included
        const int lineCount = 1 + static_cast<int>(std::count(txt.begin(), txt.end(), L'\n'));
        const double width = recordedTextWidth(txt, fnt);
        const double height = lineCount * goLayoutLineHeight(fnt);
        const double x0 = xflag == Mean ? -width / 2.0 : (xflag == Max ? -width : 0.0);
        const double y0 = yflag == Mean ? -height / 2.0 : (yflag == Max ? -height : 0.0);
        const double cosine = std::cos(rotation * M_PI / 180.0);
        const double sine = std::sin(rotation * M_PI / 180.0);
        const double corners[4][2]
            = { { x0, y0 }, { x0 + width, y0 }, { x0 + width, y0 + height }, { x0, y0 + height } };
        for (const auto& corner : corners) {
            double px = 0;
            double py = 0;
            toPixels(x + corner[0] * cosine - corner[1] * sine,
                y + corner[0] * sine + corner[1] * cosine, 0, px, py);
            left = std::min(left, px);
            right = std::max(right, px);
            bottom = std::min(bottom, py);
            top = std::max(top, py);
        }
    }
    //=============================================================================
    bool
    hasText() const
    {
        return left <= right;
    }
    //=============================================================================
    double left = std::numeric_limits<double>::infinity();
    double right = -std::numeric_limits<double>::infinity();
    double bottom = std::numeric_limits<double>::infinity();
    double top = -std::numeric_limits<double>::infinity();
};
//=============================================================================
// Distance of the camera from its target, in sides of the box taken as a unit cube; 0 when
// the box or the camera is degenerate.
static double
unitCubeCameraDistanceOf(GraphicsObject* axis, const std::vector<double>& limits)
{
    const std::vector<double> position
        = axis->findVectorDoubleProperty(GO_CAMERA_POSITION_PROPERTY_NAME_STR);
    const std::vector<double> target
        = axis->findVectorDoubleProperty(GO_CAMERA_TARGET_PROPERTY_NAME_STR);
    if (position.size() < 3 || target.size() < 3 || limits.size() < 6) {
        return 0.0;
    }
    double sum = 0.0;
    for (int k = 0; k < 3; ++k) {
        const double range = limits[2 * k + 1] - limits[2 * k];
        if (!(range > 0)) {
            return 0.0;
        }
        const double offset = (position[k] - target[k]) / range;
        sum += offset * offset;
    }
    const double distance = std::sqrt(sum);
    return std::isfinite(distance) ? distance : 0.0;
}
//=============================================================================
// Pixels a gap of the rulers grows by with the font: up to two points more from 8 to 10 points.
static double
tickLabelGapGrowthPixels(const FontSpec& font)
{
    const double points = fontSpecPixelSize(font) * 72.0 / 96.0;
    return std::clamp(points - TICK_LABEL_GAP_GROWTH_START, 0.0, TICK_LABEL_GAP_GROWTH) * 96.0
        / 72.0;
}
//=============================================================================
// Gap in pixels between a ruler and its tick labels: a fifth of the font size, and its growth.
static double
tickLabelGapPixels(const FontSpec& font)
{
    return TICK_LABEL_GAP_EM * fontSpecPixelSize(font) + tickLabelGapGrowthPixels(font);
}
//=============================================================================
// Smallest intervals between the ticks of the rulers of an axes with this font, on a screen
// with this device pixel ratio: upright labels stack by their line height in device pixels.
static TickSpacing
tickSpacingForFont(const FontSpec& font, double devicePixelRatio)
{
    TickSpacing spacing;
    spacing.flat = TICK_FLAT_SPACING_DIGITS * goLayoutTextWidth(L"0", font);
    spacing.upright = TICK_UPRIGHT_SPACING_LINES * goLayoutLineHeight(font, devicePixelRatio);
    return spacing;
}
//=============================================================================
// Margins [left bottom right top], in pixels, between the outer box of a uiaxes and its
// plot box: the room its tick labels, labels and title take, and at least a few pixels.
static std::vector<double>
uiAxesInsets(GOAxis* axis)
{
    if (measuredAxis == axis) {
        // its texts are being measured in the largest plot box it can have
        return std::vector<double>(4, UI_AXES_MIN_INSET);
    }
    std::vector<double> insets = axis->tightInsetPixels();
    insets.resize(4, 0.0);
    for (double& inset : insets) {
        inset = std::max(inset, UI_AXES_MIN_INSET);
    }
    return insets;
}
//=============================================================================
// Plot box of a uiaxes from its outer box; the insets are scaled to the pixels of the box.
static std::vector<double>
uiAxesInnerPositionFromOuter(const std::vector<double>& outerPosition,
    const std::vector<double>& insets, double scaleX = 1.0, double scaleY = 1.0)
{
    if (outerPosition.size() != 4) {
        return outerPosition;
    }
    double x = outerPosition[0] + insets[0] * scaleX;
    double y = outerPosition[1] + insets[1] * scaleY;
    double width = outerPosition[2] - (insets[0] + insets[2]) * scaleX;
    double height = outerPosition[3] - (insets[1] + insets[3]) * scaleY;
    if (width <= 1.0 || height <= 1.0) {
        return outerPosition;
    }
    return { x, y, width, height };
}
//=============================================================================
static std::vector<double>
uiAxesOuterPositionFromInner(
    const std::vector<double>& innerPosition, const std::vector<double>& insets)
{
    if (innerPosition.size() != 4) {
        return innerPosition;
    }
    return { innerPosition[0] - insets[0], innerPosition[1] - insets[1],
        innerPosition[2] + insets[0] + insets[2], innerPosition[3] + insets[1] + insets[3] };
}
//=============================================================================
static std::vector<double>
axisPropertyVectorAsPixels(GOAxis* axis, const std::wstring& name)
{
    std::vector<double> position = axis->findVectorDoubleProperty(name);
    double width = 0;
    double height = 0;
    if (position.size() != 4 || !axesParentLogicalSizeInPixels(axis, width, height)) {
        return position;
    }
    std::wstring units = axis->findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    convertPositionToZeroBasedPixels(units, position, width, height);
    return position;
}
//=============================================================================
static void
setAxisPropertyVectorFromPixels(
    GOAxis* axis, const std::wstring& name, const std::vector<double>& position)
{
    double width = 0;
    double height = 0;
    if (!axis || position.size() != 4 || !axesParentLogicalSizeInPixels(axis, width, height)) {
        return;
    }
    std::wstring units = axis->findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    std::vector<double> convertedPosition = convertFromPixelsPixelOrigin(
        units, position[0], position[1], position[2], position[3], width, height);
    auto* property = static_cast<GOFourVectorProperty*>(axis->findProperty(name));
    property->value(
        convertedPosition[0], convertedPosition[1], convertedPosition[2], convertedPosition[3]);
    axis->clearChanged(name);
}
//=============================================================================
static bool
syncUiAxesPositionProperties(GOAxis* axis)
{
    if (!axis || !axis->usesUiAxesLayout()) {
        return false;
    }
    bool positionChanged = axis->hasChanged(GO_POSITION_PROPERTY_NAME_STR);
    bool innerPositionChanged = axis->hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR);
    bool outerPositionChanged = axis->hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    if (!positionChanged && !innerPositionChanged && !outerPositionChanged) {
        return false;
    }
    const std::vector<double> insets = uiAxesInsets(axis);
    if (innerPositionChanged && !outerPositionChanged) {
        std::vector<double> innerPosition
            = axisPropertyVectorAsPixels(axis, GO_INNER_POSITION_PROPERTY_NAME_STR);
        std::vector<double> outerPosition = uiAxesOuterPositionFromInner(innerPosition, insets);
        setAxisPropertyVectorFromPixels(axis, GO_POSITION_PROPERTY_NAME_STR, outerPosition);
        setAxisPropertyVectorFromPixels(axis, GO_OUTER_POSITION_PROPERTY_NAME_STR, outerPosition);
        setAxisPropertyVectorFromPixels(axis, GO_INNER_POSITION_PROPERTY_NAME_STR, innerPosition);
        setPositionConstraintIfPresent(axis, GO_PROPERTY_VALUE_INNERPOSITION_STR);
        return true;
    }
    std::vector<double> outerPosition = axisPropertyVectorAsPixels(axis,
        outerPositionChanged ? GO_OUTER_POSITION_PROPERTY_NAME_STR : GO_POSITION_PROPERTY_NAME_STR);
    std::vector<double> innerPosition = uiAxesInnerPositionFromOuter(outerPosition, insets);
    setAxisPropertyVectorFromPixels(axis, GO_POSITION_PROPERTY_NAME_STR, outerPosition);
    setAxisPropertyVectorFromPixels(axis, GO_OUTER_POSITION_PROPERTY_NAME_STR, outerPosition);
    setAxisPropertyVectorFromPixels(axis, GO_INNER_POSITION_PROPERTY_NAME_STR, innerPosition);
    setPositionConstraintIfPresent(axis, GO_PROPERTY_VALUE_OUTERPOSITION_STR);
    return true;
}
//=============================================================================
// PlotBoxAspectRatio a 3D view reports while the box stretches to fill its axes: the unit cube
// scaled by the plot box width along the screen, its height upward and the smaller of the two
// in depth, each data axis taking the length its unit edge then has (largest set to 1).
static std::vector<double>
stretchedPlotBoxAspect(const double right[3], const double up[3], const double depth[3],
    double widthPixels, double heightPixels)
{
    if (!(widthPixels > 0.) || !(heightPixels > 0.)) {
        return { 1., 1., 1. };
    }
    const double depthScale = std::min(widthPixels, heightPixels);
    std::vector<double> aspect(3, 1.);
    double largest = 0.;
    for (int k = 0; k < 3; ++k) {
        aspect[k] = std::hypot(widthPixels * right[k], heightPixels * up[k], depthScale * depth[k]);
        largest = std::max(largest, aspect[k]);
    }
    for (double& value : aspect) {
        value /= largest;
    }
    return aspect;
}
//=============================================================================
// How much wider and taller a perspective camera shows the unit cube than an orthographic one
// along its screen axes: a box seen in perspective stretches by these factors before it fills
// its axes. The camera stands at the given point, in sides of the cube from its centre, and
// looks along forward. False when the camera stands inside the cube.
static bool
perspectiveCubeSpread(const double right[3], const double up[3], const double forward[3],
    const double camera[3], double& widthFactor, double& heightFactor)
{
    const double inf = std::numeric_limits<double>::infinity();
    double orthoX[2] = { inf, -inf };
    double orthoY[2] = { inf, -inf };
    double perspectiveX[2] = { inf, -inf };
    double perspectiveY[2] = { inf, -inf };
    auto widen = [](double range[2], double value) {
        range[0] = std::min(range[0], value);
        range[1] = std::max(range[1], value);
    };
    for (int corner = 0; corner < 8; ++corner) {
        const double point[3]
            = { (corner & 1) ? 0.5 : -0.5, (corner & 2) ? 0.5 : -0.5, (corner & 4) ? 0.5 : -0.5 };
        double x = 0.;
        double y = 0.;
        double depth = 0.;
        double cameraX = 0.;
        double cameraY = 0.;
        for (int k = 0; k < 3; ++k) {
            x += point[k] * right[k];
            y += point[k] * up[k];
            depth += (point[k] - camera[k]) * forward[k];
            cameraX += camera[k] * right[k];
            cameraY += camera[k] * up[k];
        }
        if (!(depth > 0.)) {
            return false;
        }
        widen(orthoX, x);
        widen(orthoY, y);
        widen(perspectiveX, (x - cameraX) / depth);
        widen(perspectiveY, (y - cameraY) / depth);
    }
    widthFactor = (perspectiveX[1] - perspectiveX[0]) / (orthoX[1] - orthoX[0]);
    heightFactor = (perspectiveY[1] - perspectiveY[0]) / (orthoY[1] - orthoY[0]);
    return std::isfinite(widthFactor) && std::isfinite(heightFactor) && widthFactor > 0.
        && heightFactor > 0.;
}
//=============================================================================
// The stretch of a perspective view measures the plot box as the camera shows the unit cube.
static void
spreadPerspectivePixels(const double right[3], const double up[3], const double forward[3],
    const double camera[3], double& widthPixels, double& heightPixels)
{
    double widthFactor = 1.;
    double heightFactor = 1.;
    if (perspectiveCubeSpread(right, up, forward, camera, widthFactor, heightFactor)) {
        widthPixels *= widthFactor;
        heightPixels *= heightFactor;
    }
}
//=============================================================================
static std::vector<double>
default3DPlotBoxAspect(
    double azimuth, double elevation, double widthPixels, double heightPixels, bool perspective)
{
    const double az = azimuth * M_PI / 180.;
    const double el = elevation * M_PI / 180.;
    const double right[3] = { std::cos(az), std::sin(az), 0. };
    const double up[3]
        = { -std::sin(el) * std::sin(az), std::sin(el) * std::cos(az), std::cos(el) };
    const double depth[3]
        = { std::cos(el) * std::sin(az), -std::cos(el) * std::cos(az), std::sin(el) };
    if (perspective) {
        // the automatic camera stands ten half diagonals of the cube away, looking at its centre
        const double distance = 5. * std::sqrt(3.);
        const double forward[3] = { -depth[0], -depth[1], -depth[2] };
        const double camera[3] = { distance * depth[0], distance * depth[1], distance * depth[2] };
        spreadPerspectivePixels(right, up, forward, camera, widthPixels, heightPixels);
    }
    return stretchedPlotBoxAspect(right, up, depth, widthPixels, heightPixels);
}
//=============================================================================
// The same stretch for a camera posed by hand, in the axes scaled by the data aspect: its
// screen right and up and its viewing direction come from the position, target and up vector,
// so a rolled camera stretches the box along its own screen axes; in perspective, from where it
// stands relative to the box. False when the frame is degenerate.
static bool
cameraPlotBoxAspect(const std::vector<double>& position, const std::vector<double>& target,
    const std::vector<double>& upVector, const std::vector<double>& dataAspect,
    const std::vector<double>& limits, bool perspective, double widthPixels, double heightPixels,
    std::vector<double>& aspect)
{
    if (position.size() < 3 || target.size() < 3 || upVector.size() < 3 || dataAspect.size() < 3) {
        return false;
    }
    double forward[3];
    double up[3];
    for (int k = 0; k < 3; ++k) {
        if (!(dataAspect[k] > 0.)) {
            return false;
        }
        forward[k] = (target[k] - position[k]) / dataAspect[k];
        up[k] = upVector[k] / dataAspect[k];
    }
    double right[3] = { forward[1] * up[2] - forward[2] * up[1],
        forward[2] * up[0] - forward[0] * up[2], forward[0] * up[1] - forward[1] * up[0] };
    const double forwardLength
        = std::sqrt(forward[0] * forward[0] + forward[1] * forward[1] + forward[2] * forward[2]);
    const double rightLength
        = std::sqrt(right[0] * right[0] + right[1] * right[1] + right[2] * right[2]);
    if (!(forwardLength > 0.) || !(rightLength > 1e-12 * forwardLength)
        || !std::isfinite(forwardLength + rightLength)) {
        return false;
    }
    for (int k = 0; k < 3; ++k) {
        forward[k] /= forwardLength;
        right[k] /= rightLength;
    }
    const double screenUp[3] = { right[1] * forward[2] - right[2] * forward[1],
        right[2] * forward[0] - right[0] * forward[2],
        right[0] * forward[1] - right[1] * forward[0] };
    double side = 0.;
    for (int k = 0; perspective && limits.size() >= 6 && k < 3; ++k) {
        side = std::max(side, (limits[2 * k + 1] - limits[2 * k]) / dataAspect[k]);
    }
    if (side > 0. && std::isfinite(side)) {
        double camera[3];
        for (int k = 0; k < 3; ++k) {
            camera[k]
                = (position[k] - (limits[2 * k] + limits[2 * k + 1]) / 2.) / dataAspect[k] / side;
        }
        spreadPerspectivePixels(right, screenUp, forward, camera, widthPixels, heightPixels);
    }
    aspect = stretchedPlotBoxAspect(right, screenUp, forward, widthPixels, heightPixels);
    return true;
}
//=============================================================================
static bool
isFinitePositiveTriple(const std::vector<double>& values)
{
    return values.size() >= 3 && std::isfinite(values[0]) && std::isfinite(values[1])
        && std::isfinite(values[2]) && values[0] > 0 && values[1] > 0 && values[2] > 0;
}
//=============================================================================
struct AxisLabelState
{
    GOText* text = nullptr;
    std::vector<double> position;
    std::wstring units;
    std::wstring verticalAlignment;
    double rotation = 0;
    // the properties the axes writes while it places the label, and whether each had a
    // pending change when captured
    static constexpr std::array<const wchar_t*, 5> placed = { GO_POSITION_PROPERTY_NAME_STR,
        GO_UNITS_PROPERTY_NAME_STR, GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR,
        GO_ROTATION_PROPERTY_NAME_STR, GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR };
    std::array<bool, 5> wasChanged {};
};
//=============================================================================
static AxisLabelState
captureAxisLabelState(GOAxis* axis, const std::wstring& propertyName)
{
    AxisLabelState state;
    if (!axis) {
        return state;
    }
    auto* labelProperty = static_cast<GOGObjectsProperty*>(axis->findProperty(propertyName, false));
    if (!labelProperty || labelProperty->data().empty()) {
        return state;
    }
    state.text = dynamic_cast<GOText*>(findGraphicsObject(labelProperty->data()[0], false));
    if (!state.text) {
        return state;
    }
    state.position = state.text->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    state.units = state.text->findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    state.verticalAlignment
        = state.text->findStringProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    state.rotation = state.text->findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR);
    for (size_t k = 0; k < AxisLabelState::placed.size(); ++k) {
        state.wasChanged[k] = state.text->hasChanged(AxisLabelState::placed[k]);
    }
    return state;
}
//=============================================================================
// Placing a label is no user set: a flag it left raised would turn the mode of that
// property manual at the label's next update (a label updates when painted) and freeze it
// against the view.
static void
forgetAxisLabelPlacement(const AxisLabelState& state)
{
    if (!state.text) {
        return;
    }
    for (size_t k = 0; k < AxisLabelState::placed.size(); ++k) {
        if (!state.wasChanged[k]) {
            state.text->clearChanged(AxisLabelState::placed[k]);
        }
    }
}
//=============================================================================
static void
restoreAxisLabelState(const AxisLabelState& state)
{
    if (!state.text) {
        return;
    }
    auto* positionProperty = static_cast<GOThreeVectorProperty*>(
        state.text->findProperty(GO_POSITION_PROPERTY_NAME_STR));
    if (positionProperty && state.position.size() >= 3) {
        positionProperty->value(state.position[0], state.position[1], state.position[2]);
    }
    if (!state.units.empty()) {
        state.text->setStringDefault(GO_UNITS_PROPERTY_NAME_STR, state.units);
    }
    if (!state.verticalAlignment.empty()) {
        auto* verticalAlignmentProperty = static_cast<GOAlignVertProperty*>(
            state.text->findProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR));
        if (verticalAlignmentProperty) {
            verticalAlignmentProperty->data(state.verticalAlignment);
        }
    }
    auto* rotationProperty
        = static_cast<GOScalarProperty*>(state.text->findProperty(GO_ROTATION_PROPERTY_NAME_STR));
    if (rotationProperty) {
        rotationProperty->data(state.rotation);
    }
    forgetAxisLabelPlacement(state);
}
//=============================================================================
static double
median3(double a, double b, double c)
{
    std::array<double, 3> values = { a, b, c };
    std::sort(values.begin(), values.end());
    return values[1];
}
//=============================================================================
static int
plotBoxScaledTickCount(double axisLength, double referenceLength)
{
    if (!std::isfinite(axisLength) || !std::isfinite(referenceLength) || referenceLength <= 0) {
        return 5;
    }
    return std::clamp(static_cast<int>(std::lround(5.0 * axisLength / referenceLength)), 3, 10);
}
//=============================================================================
static void
trimTicksToLimits(std::vector<double>& tickLocations, wstringVector& tickLabels, double limitMin,
    double limitMax);
//=============================================================================
static void
clampLargeOneSidedTickAlignedPadding(const std::wstring& limitMethod, double dataMin,
    double dataMax, double& start, double& stop, std::vector<double>& tickLocations,
    wstringVector& tickLabels)
{
    if (limitMethod != GO_PROPERTY_VALUE_TICKALIGNED_STR || !std::isfinite(dataMin)
        || !std::isfinite(dataMax) || !std::isfinite(start) || !std::isfinite(stop)
        || dataMax <= dataMin) {
        return;
    }
    double span = dataMax - dataMin;
    double lowerExtra = std::max(0.0, dataMin - start) / span;
    double upperExtra = std::max(0.0, stop - dataMax) / span;
    bool changed = false;
    if (lowerExtra > 0.25 && upperExtra < 0.05) {
        start = dataMin;
        changed = true;
    } else if (upperExtra > 0.25 && lowerExtra < 0.05) {
        stop = dataMax;
        changed = true;
    }
    if (changed) {
        trimTicksToLimits(tickLocations, tickLabels, start, stop);
    }
}
//=============================================================================
static void
trimTicksToLimits(
    std::vector<double>& tickLocations, wstringVector& tickLabels, double limitMin, double limitMax)
{
    if (!std::isfinite(limitMin) || !std::isfinite(limitMax) || limitMax < limitMin) {
        return;
    }
    std::vector<double> trimmedLocations;
    wstringVector trimmedLabels;
    trimmedLocations.reserve(tickLocations.size());
    trimmedLabels.reserve(tickLabels.size());
    double tolerance = std::max(std::fabs(limitMax - limitMin) * 1e-10, 1e-12);
    for (size_t k = 0; k < tickLocations.size(); ++k) {
        double tick = tickLocations[k];
        if (tick < limitMin - tolerance || tick > limitMax + tolerance) {
            continue;
        }
        trimmedLocations.push_back(tick);
        if (k < tickLabels.size()) {
            trimmedLabels.push_back(tickLabels[k]);
        }
    }
    tickLocations.swap(trimmedLocations);
    tickLabels.swap(trimmedLabels);
}
//=============================================================================
static bool
axisHasLimitChildren(GOAxis* axis);
//=============================================================================
static void
updatePeerColorBars(GOAxis* axis);
//=============================================================================
static bool
hasNoFinitePoint(const std::vector<double>& childLimits);
//=============================================================================
static void
keepBarEdges(GOAxis* axis, bool yRuler, const std::vector<double>& dataLimits, double& start,
    double& stop, std::vector<double>& ticks, std::vector<std::wstring>& labels);
//=============================================================================
static void
collectBarPositionEdges(GraphicsObject* object, bool yRuler, double& lo, double& hi, int depth);
//=============================================================================
static double
polarTitleDataYPosition(GOAxis* axis, const std::vector<double>& limits, bool aboveSubtitle);
//=============================================================================
static bool
isPolarGridObject(GraphicsObject* object);
//=============================================================================
static std::unordered_set<int64>&
polarTitlesHiddenByAxes();
//=============================================================================
static double
polarTitleTopMargin(GOAxis* axis, double boxWidth, double boxHeight);
//=============================================================================
// Theta label gap in pixels: base plus a share of the font size in pixels.
//=============================================================================
static double
polarDiscRadius(GOAxis* axis, const std::vector<double>& limits);
//=============================================================================
static double
polarPixelsPerDataUnit(GOAxis* axis, const std::vector<double>& limits);
static double
polarPointsToPixels(double points);
static double
polarThetaLabelGapPixels(double fontPoints);
static void
polarTickLabelExtents(GOAxis* axis, const FontSpec& font, double radius, double& rWidest,
    double& thetaWidest, double& height);
static double
polarScreenDegrees(GOAxis* axis, double thetaDegrees);
static bool
polarPropertyIs(GOAxis* axis, const std::wstring& name, const std::wstring& value);
static void
placePolarRulerLabel(GOAxis* axis, const std::wstring& labelName, double xPixels, double yPixels,
    double scale, double rotation, const std::wstring& verticalAlignment);
//=============================================================================
static bool
isPolarGridText(GraphicsObject* object);
//=============================================================================
static bool
isPolarThetaLabel(GraphicsObject* object, double radius);
//=============================================================================
static void
layoutPolarGridLabels(GOAxis* axis);
static std::vector<double>
polarThetaLabelInsetPixels(GOAxis* axis, const FontSpec& font);
static void
polarLabelSize(const std::wstring& label, TEXT_INTERPRETER_FORMAT format, const FontSpec& font,
    double& width, double& height);
//=============================================================================
static void
copyRulerProperty(GOGenericProperty* sp, GOGenericProperty* dp);
//=============================================================================
static void
convertAxisFontUnits(GOAxis* axis);
//=============================================================================
static GOText*
axisTextObject(GOAxis* axis, const std::wstring& propertyName)
{
    GOGObjectsProperty* property
        = static_cast<GOGObjectsProperty*>(axis->findProperty(propertyName, false));
    if (!property || property->data().empty()) {
        return nullptr;
    }
    GraphicsObject* object = findGraphicsObject(property->data()[0], false);
    if (!object || !object->isType(GO_PROPERTY_VALUE_TEXT_STR)) {
        return nullptr;
    }
    return static_cast<GOText*>(object);
}
//=============================================================================
static bool
axisTextHasString(GOAxis* axis, const std::wstring& propertyName)
{
    GOText* text = axisTextObject(axis, propertyName);
    if (!text) {
        return false;
    }
    return !text->findStringProperty(GO_STRING_PROPERTY_NAME_STR).empty();
}
//=============================================================================
static bool
axisHasOnlyVisibleChanged(GOAxis* axis)
{
    if (!axis || !axis->hasChanged(GO_VISIBLE_PROPERTY_NAME_STR)) {
        return false;
    }
    wstringVector names = axis->fieldnames();
    for (const std::wstring& name : names) {
        if (name == GO_VISIBLE_PROPERTY_NAME_STR) {
            continue;
        }
        GOGenericProperty* property = axis->findProperty(name, false);
        if (property && property->isModified()) {
            return false;
        }
    }
    return true;
}
//=============================================================================
static void
syncAxisLabelVisibility(GOAxis* axis)
{
    if (!axis) {
        return;
    }
    const bool isVisible
        = axis->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    const std::wstring visibleValue
        = isVisible ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR;
    const std::vector<std::wstring> labelNames = { GO_X_LABEL_PROPERTY_NAME_STR,
        GO_Y_LABEL_PROPERTY_NAME_STR, GO_Z_LABEL_PROPERTY_NAME_STR };
    for (const std::wstring& labelName : labelNames) {
        GOGObjectsProperty* labelProperty
            = static_cast<GOGObjectsProperty*>(axis->findProperty(labelName, false));
        if (!labelProperty || labelProperty->data().empty()) {
            continue;
        }
        GraphicsObject* object = findGraphicsObject(labelProperty->data()[0], false);
        if (!object) {
            continue;
        }
        GOOnOffProperty* visibleProperty = static_cast<GOOnOffProperty*>(
            object->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
        if (visibleProperty) {
            visibleProperty->data(visibleValue);
        }
    }
}
//=============================================================================
// Title, Subtitle and X/Y/ZLabel are real text objects, so ax.Title.String = 'x' works without
// calling title() first. They exist from the first updateState on, so "the property has an object"
// does not imply "there is a label to draw". Callers that reserve room or paint must use
// axisTextHasString, because getTextHeightInPixels reports a full line height whatever the string.
// Axes text fonts to sync: size/weight force the axes value, auto* reach auto modes only.
struct AxisTextFontSync
{
    bool size = false;
    bool autoSize = false;
    bool weight = false;
    bool autoWeight = false;
    bool name = false;
    bool angle = false;
};
static void
syncAxisTitleTexts(GOAxis* axis, const AxisTextFontSync& sync);
static void
syncAxisLabelTexts(GOAxis* axis, const AxisTextFontSync& sync);
static void
syncAxisLabelColors(GOAxis* axis);
static void
markAxisTextFontWritten(GOText* text, const std::wstring& name, const std::wstring& modeName);
static void
syncAxisTextFont(GOAxis* axis, GOText* text, const AxisTextFontSync& sync, double fontSize,
    const std::wstring& fontWeight);
static void
convertAxisFontUnits(GOAxis* axis);
//=============================================================================
static bool
createAxisTextSubObject(GOAxis* axis, int64 axisHandle, const std::wstring& propertyName,
    const std::vector<double>& color)
{
    auto* property = static_cast<GOGObjectsProperty*>(axis->findProperty(propertyName, false));
    if (!property || !property->data().empty()) {
        return false;
    }
    GOText* text = new GOText;
    int64 textHandle = assignGraphicsObject(text);
    text->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, axisHandle);
    text->setStringDefault(GO_STRING_PROPERTY_NAME_STR, L"");
    if (color.size() == 3) {
        text->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, color[0], color[1], color[2]);
    }
    // Consume the setup flags, so the first font sync is not blocked by them.
    text->updateState();
    std::vector<int64> handles;
    handles.push_back(textHandle);
    property->data(handles);
    // Built directly, not through GOCommonConstructorHelper, so it is never auto-parented into
    // Children (like the objects title() and xlabel() install).
    return true;
}
//=============================================================================
// The secondary label of a ruler: an empty, visible text, hidden from the handle lists. Once
// given a string, it is written past the end of the ruler in place of the tick exponent.
static void
createSecondaryLabelText(GOAxis* axis, int64 axisHandle, const std::wstring& propertyName,
    const std::wstring& horizontal, const std::wstring& vertical, const std::vector<double>& color)
{
    auto* property = static_cast<GOGObjectsProperty*>(axis->findProperty(propertyName, false));
    if (!property || !property->data().empty()) {
        return;
    }
    GOText* text = new GOText;
    int64 textHandle = assignGraphicsObject(text);
    text->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, axisHandle);
    text->setStringDefault(GO_STRING_PROPERTY_NAME_STR, L"");
    text->setRestrictedStringDefault(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, horizontal);
    text->setRestrictedStringDefault(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, vertical);
    text->setRestrictedStringDefault(
        GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    text->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR,
        axis->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
    if (color.size() == 3) {
        text->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, color[0], color[1], color[2]);
    }
    text->updateState();
    property->data(std::vector<int64>(1, textHandle));
}
//=============================================================================
// What a ruler shows past its end when its secondary label is set: the string, or nothing
// when the label is hidden. The bool is false when the label leaves the end to the ruler.
static bool
userSecondaryLabel(GOAxis* axis, int axisKind, std::wstring& label, std::vector<double>& color)
{
    const wchar_t* name = axisKind == RULER_AXIS_X ? GO_X_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR
        : axisKind == RULER_AXIS_Y                 ? GO_Y_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR
                                   : GO_Z_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR;
    GOText* text = axisTextObject(axis, name);
    if (!text) {
        return false;
    }
    if (!text->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        label.clear();
        return true;
    }
    label = text->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
    color = text->findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    return !label.empty();
}
//=============================================================================
void
GOAxis::ensureTextSubObjects()
{
    int64 axisHandle = findGraphicsObjectHandle(this);
    if (axisHandle == -1) {
        return;
    }
    // A new title takes the text color of the figure theme, a new label the color of its axis.
    const std::vector<double> ink = themeChromeColorsOf(this).foreground;
    bool created = createAxisTextSubObject(this, axisHandle, GO_TITLE_PROPERTY_NAME_STR, ink);
    created |= createAxisTextSubObject(this, axisHandle, GO_SUBTITLE_PROPERTY_NAME_STR, ink);
    created |= createAxisTextSubObject(this, axisHandle, GO_X_LABEL_PROPERTY_NAME_STR,
        findVectorDoubleProperty(GO_X_COLOR_PROPERTY_NAME_STR));
    created |= createAxisTextSubObject(this, axisHandle, GO_Y_LABEL_PROPERTY_NAME_STR,
        findVectorDoubleProperty(GO_Y_COLOR_PROPERTY_NAME_STR));
    created |= createAxisTextSubObject(this, axisHandle, GO_Z_LABEL_PROPERTY_NAME_STR,
        findVectorDoubleProperty(GO_Z_COLOR_PROPERTY_NAME_STR));
    createSecondaryLabelText(this, axisHandle, GO_X_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR,
        GO_PROPERTY_VALUE_RIGHT_STR, GO_PROPERTY_VALUE_TOP_STR, ink);
    createSecondaryLabelText(this, axisHandle, GO_Y_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR,
        GO_PROPERTY_VALUE_LEFT_STR, GO_PROPERTY_VALUE_BOTTOM_STR, ink);
    createSecondaryLabelText(this, axisHandle, GO_Z_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR,
        GO_PROPERTY_VALUE_LEFT_STR, GO_PROPERTY_VALUE_BOTTOM_STR, ink);
    if (isDualYAxis()) {
        createSecondaryLabelText(this, axisHandle,
            GO_Y_SECONDARY_LABEL_SECONDARY_INTERNAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR,
            GO_PROPERTY_VALUE_BOTTOM_STR, ink);
    }
    if (created) {
        // Font units given with the axes: its size is converted before the texts take it.
        convertAxisFontUnits(this);
        // Runs the same font/layout sync as a label installed by title() or xlabel(), so a new
        // label is in the state that sync would produce. Otherwise it differs from the same figure
        // after a savefig/openfig round-trip.
        AxisTextFontSync sync;
        sync.size = true;
        sync.weight = true;
        sync.name = true;
        sync.angle = true;
        syncAxisTitleTexts(this, sync);
        sync.weight = false;
        syncAxisLabelTexts(this, sync);
    }
}
//=============================================================================
static std::wstring
titleTextAlignment(const std::wstring& alignment)
{
    if (alignment == GO_PROPERTY_VALUE_LEFT_STR || alignment == GO_PROPERTY_VALUE_RIGHT_STR) {
        return alignment;
    }
    return GO_PROPERTY_VALUE_CENTER_STR;
}
//=============================================================================
static double
titleTextDataXPosition(const std::wstring& alignment, const std::vector<double>& limits,
    bool defaultFull2DAxes, bool xLogScale)
{
    if (alignment == GO_PROPERTY_VALUE_LEFT_STR) {
        return limits[0];
    }
    if (alignment == GO_PROPERTY_VALUE_RIGHT_STR) {
        return limits[1];
    }
    // On a log-scaled X axis the visual centre is the geometric mean of the
    // limits, not the arithmetic one; otherwise the centred title drifts toward
    // the high-value edge (and could be clipped).
    if (xLogScale && limits[0] > 0.0 && limits[1] > 0.0) {
        return std::sqrt(limits[0] * limits[1]);
    }
    if (defaultFull2DAxes) {
        double span = limits[1] - limits[0];
        if (!std::isfinite(span) || span <= 0.0) {
            span = 1.0;
        }
        return (limits[0] + limits[1]) * 0.5 + span * 6.38457445e-7;
    }
    return (limits[0] + limits[1]) * 0.5;
}
//=============================================================================
static double
titleTextNormalizedXPosition(const std::wstring& alignment)
{
    if (alignment == GO_PROPERTY_VALUE_LEFT_STR) {
        return 0.0;
    }
    if (alignment == GO_PROPERTY_VALUE_RIGHT_STR) {
        return 1.0;
    }
    return 0.5;
}
//=============================================================================
static double
plotBoxLogicalHeight(GOAxis* axis)
{
    std::vector<double> plotBox = axis->getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR);
    if (plotBox.size() < 4) {
        return 0.0;
    }
    // The render size of a figure may be a multiple of its Position (render scale); the box
    // spans whole pixels.
    double height = wholePixelLength(plotBox[1], plotBox[3]);
    GOFigure* fig = axis->getParentFigure();
    if (fig && fig->getHeight() > 0) {
        std::vector<double> figurePosition
            = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (figurePosition.size() >= 4 && figurePosition[3] > 0
            && fig->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR)) {
            height *= figurePosition[3] / fig->getHeight();
        }
    }
    return height;
}
//=============================================================================
static double
titleTextDataYPosition(const std::vector<double>& limits, bool hasTitle, bool hasSubtitle,
    bool defaultFull2DAxes, double titleFontSize, double plotHeightPixels)
{
    double range = limits[3] - limits[2];
    if (!std::isfinite(range) || range <= 0.0) {
        range = 1.0;
    }
    double layoutFontSize = std::isfinite(titleFontSize) ? titleFontSize : 11.0;
    // The title sits a fifth of its font size in pixels above the plot box.
    double offset = 0.0125;
    if (std::isfinite(plotHeightPixels) && plotHeightPixels > 0.0) {
        offset = 0.2 * layoutFontSize / plotHeightPixels;
    }
    if (hasSubtitle) {
        if (defaultFull2DAxes) {
            offset = 0.050572520297295 + (layoutFontSize - 11.0) * 0.000704209638702;
        } else {
            offset = hasTitle ? 0.06370192460525 : 0.06191588933594;
        }
    }
    return limits[3] + range * offset;
}
//=============================================================================
static double
subtitleTextDataYPosition(
    const std::vector<double>& limits, bool hasTitle, bool defaultFull2DAxes, double titleFontSize)
{
    double range = limits[3] - limits[2];
    if (!std::isfinite(range) || range <= 0.0) {
        range = 1.0;
    }
    double offset = hasTitle ? 0.00661057692308 : 0.00642523364486;
    if (defaultFull2DAxes) {
        double layoutFontSize = std::isfinite(titleFontSize) ? titleFontSize : 11.0;
        offset = hasTitle ? 0.005248091603053 + (layoutFontSize - 11.0) * 0.000022506435725
                          : 0.005218216318785;
    }
    return limits[3] + range * offset;
}
//=============================================================================
static bool
isDefaultFull2DAxesPosition(GOAxis* axis)
{
    std::vector<double> position(axis->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
    return axis->is2D() && axis->isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR) && position.size() >= 4
        && std::abs(position[0] - 0.13) < 1e-12 && std::abs(position[1] - 0.11) < 1e-12
        && std::abs(position[2] - 0.775) < 1e-12 && position[3] <= 0.815 + 1e-12
        && position[3] >= 0.75;
}
//=============================================================================
static void
markTextFontChanged(GOText* text, const std::wstring& propertyName)
{
    GOGenericProperty* property = text->findProperty(propertyName, false);
    if (property) {
        property->setModified(true);
    }
}
//=============================================================================
static void
syncAxisTitleText(GOAxis* axis, const std::wstring& propertyName, const AxisTextFontSync& sync)
{
    GOText* text = axisTextObject(axis, propertyName);
    if (!text) {
        return;
    }

    bool isTitle = propertyName == GO_TITLE_PROPERTY_NAME_STR;
    bool hasTitle = axisTextHasString(axis, GO_TITLE_PROPERTY_NAME_STR);
    bool hasSubtitle = axisTextHasString(axis, GO_SUBTITLE_PROPERTY_NAME_STR);
    std::wstring alignment
        = axis->findStringProperty(GO_TITLE_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    double fontSize = axis->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR)
        * axis->findScalarDoubleProperty(GO_TITLE_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR);

    std::vector<double> xLimits(axis->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR));
    std::vector<double> yLimits(axis->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR));
    std::vector<double> zLimits(axis->findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR));
    std::vector<double> limits
        = { xLimits[0], xLimits[1], yLimits[0], yLimits[1], zLimits[0], zLimits[1] };
    bool defaultFull2DAxes = isDefaultFull2DAxesPosition(axis) && axisHasLimitChildren(axis);
    bool xLogScale
        = axis->findStringProperty(GO_X_SCALE_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_LOG_STR;
    std::wstring fontWeight
        = axis->findStringProperty(isTitle ? GO_TITLE_FONT_WEIGHT_PROPERTY_NAME_STR
                                           : GO_SUBTITLE_FONT_WEIGHT_PROPERTY_NAME_STR);
    syncAxisTextFont(axis, text, sync, fontSize, fontWeight);
    GOText* titleText = axisTextObject(axis, GO_TITLE_PROPERTY_NAME_STR);
    double layoutTitleFontSize = fontSizeInPoints(axis)
        * axis->findScalarDoubleProperty(GO_TITLE_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR);
    if (titleText) {
        double currentTitleFontSize = fontSizeInPoints(titleText);
        if (std::isfinite(currentTitleFontSize)) {
            layoutTitleFontSize = currentTitleFontSize;
        }
    }

    if (!text->isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)) {
        // A title Position set by the user is kept.
    } else if (axis->isPolarAxes() && axis->is2D()) {
        // Polar title and subtitle sit above the theta labels.
        double dataX = titleTextDataXPosition(alignment, limits, false, false);
        double dataY = polarTitleDataYPosition(axis, limits, isTitle && hasSubtitle);
        text->setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR);
        text->setThreeVectorDefault(GO_POSITION_PROPERTY_NAME_STR, dataX, dataY, 0.0);
    } else if (!axis->is2D()) {
        // a 3D title sits where a 2D one does, above the Position box whatever the camera
        text->setLayoutBoxPosition(axis->titleWidthShare(), axis->titleGapAbovePlotBox(isTitle));
    } else if (!text->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR)) {
        // in other units, a 2D title sits above the box between whole pixels, as in 3D
        text->setLayoutBoxPosition(axis->titleWidthShare(), axis->titleGapAbovePlotBox(isTitle));
    } else if (isTitle) {
        double dataX = titleTextDataXPosition(alignment, limits, defaultFull2DAxes, xLogScale);
        double dataY = titleTextDataYPosition(limits, hasTitle, hasSubtitle, defaultFull2DAxes,
            layoutTitleFontSize, plotBoxLogicalHeight(axis));
        const double plotHeight = plotBoxLogicalHeight(axis);
        if (plotHeight > 0.0 && std::isfinite(limits[3] - limits[2]) && limits[3] > limits[2]) {
            dataY = limits[3]
                + (limits[3] - limits[2]) * axis->titleGapAbovePlotBox(true) / plotHeight;
        }
        // the title is at the depth of the middle of the z limits, also in a 2D view
        const double dataZ = (limits[4] + limits[5]) * 0.5;
        text->setLayoutDataPosition(dataX, dataY, dataZ);
    } else {
        double dataX = titleTextDataXPosition(alignment, limits, defaultFull2DAxes, xLogScale);
        double dataY
            = subtitleTextDataYPosition(limits, hasTitle, defaultFull2DAxes, layoutTitleFontSize);
        const double plotHeight = plotBoxLogicalHeight(axis);
        if (plotHeight > 0.0 && std::isfinite(limits[3] - limits[2]) && limits[3] > limits[2]) {
            dataY = limits[3]
                + (limits[3] - limits[2]) * axis->titleGapAbovePlotBox(false) / plotHeight;
        }
        // the title is at the depth of the middle of the z limits, also in a 2D view
        const double dataZ = (limits[4] + limits[5]) * 0.5;
        text->setLayoutDataPosition(dataX, dataY, dataZ);
    }
    text->setRestrictedStringDefault(
        GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, titleTextAlignment(alignment));
    text->setRestrictedStringDefault(
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR);
}
//=============================================================================
static void
syncAxisTitleTexts(GOAxis* axis, const AxisTextFontSync& sync)
{
    syncAxisTitleText(axis, GO_TITLE_PROPERTY_NAME_STR, sync);
    syncAxisTitleText(axis, GO_SUBTITLE_PROPERTY_NAME_STR, sync);
}
//=============================================================================
double
GOAxis::titleGapAbovePlotBox(bool isTitle)
{
    GOText* title = axisTextObject(this, GO_TITLE_PROPERTY_NAME_STR);
    GOText* subtitle = axisTextObject(this, GO_SUBTITLE_PROPERTY_NAME_STR);
    // a quarter of the font size, counted in points, as pixels: 2.75 for 11 points
    auto gapPixels
        = [](GOText* text) { return text ? TITLE_GAP_PER_POINT * fontSizeInPoints(text) : 0.0; };
    if (!isTitle) {
        return gapPixels(subtitle);
    }
    if (subtitle && axisTextHasString(this, GO_SUBTITLE_PROPERTY_NAME_STR)) {
        // the title sits over the lines of the subtitle
        const std::wstring subtitleText = subtitle->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
        const double subtitleLines
            = 1. + static_cast<double>(std::count(subtitleText.begin(), subtitleText.end(), L'\n'));
        return gapPixels(subtitle) + subtitle->getLineBlockHeightInPixels() * subtitleLines
            + gapPixels(title);
    }
    return gapPixels(title);
}
//=============================================================================
double
GOAxis::titleWidthShare()
{
    return titleTextNormalizedXPosition(
        findStringProperty(GO_TITLE_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
}
//=============================================================================
void
GOAxis::syncTitleTextLayout()
{
    syncAxisTitleTexts(this, AxisTextFontSync());
}
//=============================================================================
void
GOAxis::syncPolarRulerLabelLayout()
{
    std::vector<double> xLimits(findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR));
    std::vector<double> yLimits(findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR));
    if (!isPolarAxes() || xLimits.size() < 2 || yLimits.size() < 2) {
        return;
    }
    const std::vector<double> limits = { xLimits[0], xLimits[1], yLimits[0], yLimits[1] };
    const double radius = polarDiscRadius(this, limits);
    const double scale = polarPixelsPerDataUnit(this, limits);
    const double fontPixels = polarPointsToPixels(fontSizeInPoints(this));
    if (!(radius > 0.) || !(scale > 0.) || !std::isfinite(fontPixels)) {
        return;
    }
    double rWidest = 0.;
    double thetaWidest = 0.;
    double height = 0.;
    polarTickLabelExtents(this, m_font, radius, rWidest, thetaWidest, height);
    const double rim = radius * scale;
    const double thetaGap = POLAR_THETA_LABEL_ROOM_BASE + POLAR_THETA_LABEL_ROOM_EM * fontPixels;
    const double across
        = rWidest + POLAR_R_LABEL_ACROSS_BASE + POLAR_R_LABEL_ACROSS_EM * fontPixels;
    const double along = height + POLAR_R_LABEL_ALONG_BASE + POLAR_R_LABEL_ALONG_EM * fontPixels;
    // the ThetaAxis label lies past the theta tick labels where theta is zero, along the disc
    const double zero = polarScreenDegrees(this, 0.) * M_PI / 180.;
    if (std::fabs(std::cos(zero)) > 0.5) {
        const double side = std::cos(zero) > 0 ? 1. : -1.;
        placePolarRulerLabel(this, GO_Y_LABEL_PROPERTY_NAME_STR,
            side * (rim + thetaGap + thetaWidest + POLAR_THETA_RULER_LABEL_SIDE_GAP), 0., scale,
            90., side > 0 ? GO_PROPERTY_VALUE_TOP_STR : GO_PROPERTY_VALUE_BOTTOM_STR);
    } else {
        const bool top = std::sin(zero) > 0;
        const double gap
            = top ? POLAR_THETA_RULER_LABEL_TOP_GAP : POLAR_THETA_RULER_LABEL_BOTTOM_GAP;
        placePolarRulerLabel(this, GO_Y_LABEL_PROPERTY_NAME_STR, 0.,
            (top ? 1. : -1.) * (rim + thetaGap + height + gap), scale, 0.,
            top ? GO_PROPERTY_VALUE_BOTTOM_STR : GO_PROPERTY_VALUE_TOP_STR);
    }
    // the RAxis label stands at the middle of the radial axis: upright beside a nearly
    // vertical one, else level, across the horizontal through the centre
    // a polar plain axes has no RAxisLocation: the axis stands at its default 80 degrees
    double location = findProperty(GO_R_AXIS_LOCATION_PROPERTY_NAME_STR, false)
        ? findScalarDoubleProperty(GO_R_AXIS_LOCATION_PROPERTY_NAME_STR)
        : 80.;
    if (polarPropertyIs(this, GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RADIANS_STR)
        && findProperty(GO_R_AXIS_LOCATION_PROPERTY_NAME_STR, false)) {
        location *= 180. / M_PI;
    }
    const double angle = polarScreenDegrees(this, location) * M_PI / 180.;
    const double c = std::cos(angle);
    const double s = std::sin(angle);
    const double eps = 1e-9;
    if (std::fabs(s) > std::sin(POLAR_R_LABEL_TURN_DEGREES * M_PI / 180.)) {
        const bool left = std::fabs(c) < eps;
        placePolarRulerLabel(this, GO_X_LABEL_PROPERTY_NAME_STR, left ? -across : across,
            rim / 2. * s, scale, 90.,
            left ? GO_PROPERTY_VALUE_BOTTOM_STR : GO_PROPERTY_VALUE_TOP_STR);
    } else if (std::fabs(s) < eps && c > 0) {
        placePolarRulerLabel(this, GO_X_LABEL_PROPERTY_NAME_STR, rim / 2. * c, -(rim + along),
            scale, 0., GO_PROPERTY_VALUE_TOP_STR);
    } else {
        const bool below = std::fabs(s) < eps || s * c > 0;
        placePolarRulerLabel(this, GO_X_LABEL_PROPERTY_NAME_STR, rim / 2. * c,
            below ? -along : along, scale, 0.,
            below ? GO_PROPERTY_VALUE_TOP_STR : GO_PROPERTY_VALUE_BOTTOM_STR);
    }
}
//=============================================================================
void
GOAxis::syncPolarTitleVisibility()
{
    if (!isPolarAxes()) {
        return;
    }
    bool visible = stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    for (const std::wstring& name : { GO_TITLE_PROPERTY_NAME_STR, GO_SUBTITLE_PROPERTY_NAME_STR }) {
        GOText* text = axisTextObject(this, name);
        auto* visibleProperty = text
            ? static_cast<GOOnOffProperty*>(text->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false))
            : nullptr;
        if (!visibleProperty) {
            continue;
        }
        int64 handle = findGoProperty(name);
        std::unordered_set<int64>& hidden = polarTitlesHiddenByAxes();
        // Only texts hidden by the axes come back; one hidden by the user stays hidden.
        if (!visible && visibleProperty->asBool()) {
            visibleProperty->data(GO_PROPERTY_VALUE_OFF_STR);
            hidden.insert(handle);
        } else if (visible && hidden.erase(handle) > 0) {
            visibleProperty->data(GO_PROPERTY_VALUE_ON_STR);
        }
    }
}
//=============================================================================
static void
syncAxisLabelText(GOAxis* axis, const std::wstring& propertyName, AxisTextFontSync sync)
{
    GOText* text = axisTextObject(axis, propertyName);
    if (!text) {
        return;
    }
    // The reference sizes the ZLabel only on a 3D axes, where an auto one always follows the axes.
    if (propertyName == GO_Z_LABEL_PROPERTY_NAME_STR) {
        bool is3D = !axis->is2D();
        sync.size = sync.size && is3D;
        sync.autoSize = is3D;
    }
    // the labels of the rulers of a polar axes are a fixed 1.2 times its font
    const double multiplier = axis->isPolarAxes()
        ? POLAR_RULER_LABEL_FONT_MULTIPLIER
        : axis->findScalarDoubleProperty(GO_LABEL_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR);
    double fontSize = axis->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR) * multiplier;
    syncAxisTextFont(
        axis, text, sync, fontSize, axis->findStringProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR));
}
//=============================================================================
// Setting X/Y/ZColor also colors the matching axis label.
static void
syncAxisLabelColor(GOAxis* axis, const std::wstring& labelName, const std::wstring& colorName)
{
    GOText* text = axisTextObject(axis, labelName);
    GOColorProperty* color = static_cast<GOColorProperty*>(axis->findProperty(colorName, false));
    if (!text || !color || color->isNone()) {
        return;
    }
    std::vector<double> rgb = color->data();
    if (rgb.size() < 3) {
        return;
    }
    text->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, rgb[0], rgb[1], rgb[2]);
    markTextFontChanged(text, GO_COLOR_PROPERTY_NAME_STR);
    // The axis color is an automatic push, not a user set, so mark ColorMode as
    // changed (without altering its value) so updateState does not read the color
    // change as a user set and flip the label's ColorMode. This preserves an auto
    // label as auto (openfig restore) and a user-colored label as manual.
    markTextFontChanged(text, GO_COLOR_MODE_PROPERTY_NAME_STR);
}
//=============================================================================
static void
syncAxisLabelTexts(GOAxis* axis, const AxisTextFontSync& sync)
{
    syncAxisLabelText(axis, GO_X_LABEL_PROPERTY_NAME_STR, sync);
    syncAxisLabelText(axis, GO_Y_LABEL_PROPERTY_NAME_STR, sync);
    syncAxisLabelText(axis, GO_Z_LABEL_PROPERTY_NAME_STR, sync);
}
//=============================================================================
static void
setAutoLabelRotation(GOText* text, double value)
{
    if (!text->isAuto(GO_ROTATION_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    text->setScalarDoubleDefault(GO_ROTATION_PROPERTY_NAME_STR, value);
    text->clearChanged(GO_ROTATION_PROPERTY_NAME_STR);
}
//=============================================================================
static void
setAutoLabelHorizontalAlignment(GOText* text, const std::wstring& value)
{
    if (!text->isAuto(GO_HORIZONTAL_ALIGNMENT_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    text->setRestrictedStringDefault(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, value);
    text->clearChanged(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
}
//=============================================================================
static void
setAutoLabelVerticalAlignment(GOText* text, const std::wstring& value)
{
    if (!text->isAuto(GO_VERTICAL_ALIGNMENT_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    text->setRestrictedStringDefault(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, value);
    text->clearChanged(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
}
//=============================================================================
// A 2D ruler label is anchored by the side of its box that faces the ruler, the side its
// Rotation turns toward 'outwardAngle' (degrees).
static void
setAutoLabelAlignmentFacing(GOText* text, double outwardAngle)
{
    double rotation = text->findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR);
    double direction = std::remainder(outwardAngle - rotation, 360.0);
    const wchar_t* horizontal = GO_PROPERTY_VALUE_CENTER_STR;
    const wchar_t* vertical = GO_PROPERTY_VALUE_MIDDLE_STR;
    if (direction > 45.0 && direction <= 135.0) {
        vertical = GO_PROPERTY_VALUE_BOTTOM_STR;
    } else if (direction > -45.0 && direction <= 45.0) {
        horizontal = GO_PROPERTY_VALUE_LEFT_STR;
    } else if (direction > -135.0 && direction <= -45.0) {
        vertical = GO_PROPERTY_VALUE_TOP_STR;
    } else {
        horizontal = GO_PROPERTY_VALUE_RIGHT_STR;
    }
    setAutoLabelHorizontalAlignment(text, horizontal);
    setAutoLabelVerticalAlignment(text, vertical);
}
//=============================================================================
// Derive an in-plane axis label's Rotation and HorizontalAlignment from its direction projected
// onto the screen (sdx to the right, sdy up). The label stays flat along its projected axis, snaps
// upright once the axis is within about 7.5 degrees of screen-vertical, and is anchored on the side
// that leaves the text reading outward from the box.
static void
inPlaneLabelOrientationFromScreen(
    double sdx, double sdy, double& rotation, std::wstring& horizontalAlignment)
{
    const double verticalSnapBand = std::tan(7.5 * M_PI / 180.0);
    if (std::fabs(sdx) < std::fabs(sdy) * verticalSnapBand) {
        rotation = 90.0;
        horizontalAlignment = GO_PROPERTY_VALUE_CENTER_STR;
    } else {
        rotation = 0.0;
        // When the axis is horizontal on screen (sdy ~ 0) the label is anchored to the right. A
        // tolerance keeps that tie stable against the tiny cos/sin residue at exact on-axis views
        // (e.g. cos(90deg)).
        horizontalAlignment
            = (sdx * sdy > 1e-9) ? GO_PROPERTY_VALUE_LEFT_STR : GO_PROPERTY_VALUE_RIGHT_STR;
    }
}
//=============================================================================
// Re-derive the x/y/z axis label Rotation and alignment from the current View, so switching between
// 2D and 3D or rotating a 3D view updates the labels. An attribute is rewritten only while its
// label is in auto mode; a label pinned by the user (mode manual) is left as is.
static void
applyAutoAxisLabelOrientation(GOAxis* axis)
{
    // the ruler labels of a polar axes are placed by syncPolarRulerLabelLayout
    if (axis->isPolarAxes()) {
        return;
    }
    GOText* xText = axisTextObject(axis, GO_X_LABEL_PROPERTY_NAME_STR);
    GOText* yText = axisTextObject(axis, GO_Y_LABEL_PROPERTY_NAME_STR);
    GOText* zText = axisTextObject(axis, GO_Z_LABEL_PROPERTY_NAME_STR);
    if (!xText && !yText && !zText) {
        return;
    }

    double azimuth = 0.0;
    double elevation = 90.0;
    axis->getView(azimuth, elevation);
    const bool twoD = axis->is2D();

    if (twoD) {
        // The label lies below or above its x ruler, left or right of its y ruler.
        if (xText) {
            bool atTop = axis->stringCheck(
                GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR);
            setAutoLabelRotation(xText, 0.0);
            setAutoLabelAlignmentFacing(xText, atTop ? 90.0 : -90.0);
        }
        if (yText) {
            bool atRight = axis->stringCheck(
                GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RIGHT_STR);
            setAutoLabelRotation(yText, 90.0);
            setAutoLabelAlignmentFacing(yText, atRight ? 0.0 : 180.0);
        }
        if (zText) {
            setAutoLabelRotation(zText, 0.0);
            setAutoLabelHorizontalAlignment(zText, GO_PROPERTY_VALUE_CENTER_STR);
            setAutoLabelVerticalAlignment(zText, GO_PROPERTY_VALUE_MIDDLE_STR);
        }
        return;
    }

    // An aligned top view lays its labels out as a 2D axes: along their ruler, facing it. The
    // upright ruler is on the left and the level one at the bottom, unless the azimuth goes
    // past a sideways quarter turn (see computeAxisEdges).
    if (axis->alignedTopView()) {
        const std::vector<double> up
            = axis->findVectorDoubleProperty(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
        const bool xUpright = up[0] != 0.;
        bool levelSwapped = false;
        bool uprightSwapped = false;
        axis->quarterTurnRulerSides(levelSwapped, uprightSwapped);
        const double uprightFacing = uprightSwapped ? 0. : 180.;
        const double levelFacing = levelSwapped ? 90. : -90.;
        if (xText) {
            setAutoLabelRotation(xText, xUpright ? 90. : 0.);
            setAutoLabelAlignmentFacing(xText, xUpright ? uprightFacing : levelFacing);
        }
        if (yText) {
            setAutoLabelRotation(yText, xUpright ? 0. : 90.);
            setAutoLabelAlignmentFacing(yText, xUpright ? levelFacing : uprightFacing);
        }
        xText = nullptr;
        yText = nullptr;
    }
    const double azimuthRadians = azimuth * M_PI / 180.0;
    const double elevationRadians = elevation * M_PI / 180.0;
    const double sinAzimuth = std::sin(azimuthRadians);
    const double cosAzimuth = std::cos(azimuthRadians);
    // a level view anchors its labels as a view from slightly above
    const double sinElevation = std::fabs(elevation) < 1e-9 ? 1e-6 : std::sin(elevationRadians);

    // Screen basis for the current view: right = (cos az, sin az, 0), up = (-sin el sin az, sin el
    // cos az, cos el). The projected direction of an axis anchors each label on the outward side
    // and snaps near-vertical axes upright; an upright label faces its ruler, its top on the
    // right of the box.
    // the screen directions of the x and y axes
    double xRight = cosAzimuth;
    double xUp = -sinElevation * sinAzimuth;
    double yRight = sinAzimuth;
    double yUp = sinElevation * cosAzimuth;
    const std::vector<double> up
        = axis->findVectorDoubleProperty(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
    if (std::fabs(std::fabs(elevation) - 90.) <= 1e-12 && up.size() >= 3 && up[2] == 0.
        && ((up[0] == 0.) != (up[1] == 0.))) {
        // straight above or below with an up vector along x or y, the rulers lie exactly
        // along the screen: right is the view direction crossed with the up vector
        const double side = elevation > 0. ? 1. : -1.;
        const double length = std::hypot(up[0], up[1]);
        xRight = side * up[1] / length;
        xUp = up[0] / length;
        yRight = -side * up[0] / length;
        yUp = up[1] / length;
    }
    if (xText) {
        double rotation = 0.0;
        std::wstring horizontalAlignment;
        inPlaneLabelOrientationFromScreen(xRight, xUp, rotation, horizontalAlignment);
        setAutoLabelRotation(xText, rotation);
        setAutoLabelHorizontalAlignment(xText, horizontalAlignment);
        setAutoLabelVerticalAlignment(xText,
            rotation != 90.0 || axis->rulerRightOfBox(true) ? GO_PROPERTY_VALUE_TOP_STR
                                                            : GO_PROPERTY_VALUE_BOTTOM_STR);
    }
    if (yText) {
        double rotation = 0.0;
        std::wstring horizontalAlignment;
        inPlaneLabelOrientationFromScreen(yRight, yUp, rotation, horizontalAlignment);
        setAutoLabelRotation(yText, rotation);
        setAutoLabelHorizontalAlignment(yText, horizontalAlignment);
        setAutoLabelVerticalAlignment(yText,
            rotation != 90.0 || axis->rulerRightOfBox(false) ? GO_PROPERTY_VALUE_TOP_STR
                                                             : GO_PROPERTY_VALUE_BOTTOM_STR);
    }
    if (zText) {
        setAutoLabelRotation(zText, 90.0);
        setAutoLabelHorizontalAlignment(zText, GO_PROPERTY_VALUE_CENTER_STR);
        setAutoLabelVerticalAlignment(zText, GO_PROPERTY_VALUE_BOTTOM_STR);
    }
}
//=============================================================================
// The view angle spans the extent that fills the axes first. A box stretched to the viewport
// ('axis equal') ties: the width then wins, so a frozen angle keeps the whole box in view.
// The tolerance absorbs the device-pixel rounding between the layout size and the on-screen
// viewport (859x517 at 125 % renders in 1074x646), which would otherwise flip the choice.
bool
GOAxis::viewAngleSpansWidth(double xSpan, double ySpan, double width, double height)
{
    return xSpan * height >= ySpan * width * (1.0 - 5e-3);
}
//=============================================================================
double
GOAxis::cameraViewAngleForSpan(double span, double distance, double fallback)
{
    if (!std::isfinite(span) || span <= 0 || !std::isfinite(distance) || distance <= 0) {
        return fallback;
    }
    double angle = 360.0 / M_PI * std::atan(span / (2.0 * distance));
    return std::isfinite(angle) && angle > 0 && angle < 180 ? angle : fallback;
}
//=============================================================================
static std::vector<double>
getVisibleTicks(const std::vector<double>& ticks, double lowerLimit, double upperLimit)
{
    std::vector<double> visibleTicks;
    visibleTicks.reserve(ticks.size());
    const double low = std::min(lowerLimit, upperLimit);
    const double high = std::max(lowerLimit, upperLimit);
    for (double tick : ticks) {
        if (std::isfinite(tick) && tick >= low && tick <= high) {
            visibleTicks.push_back(tick);
        }
    }
    return visibleTicks;
}
//=============================================================================
static std::vector<double>
getVisibleTicks(
    const std::vector<double>& ticks, double lowerLimit, double upperLimit, bool logarithmic)
{
    if (!logarithmic) {
        return getVisibleTicks(ticks, lowerLimit, upperLimit);
    }
    std::vector<double> visibleTicks;
    visibleTicks.reserve(ticks.size());
    const double low = std::min(lowerLimit, upperLimit);
    const double high = std::max(lowerLimit, upperLimit);
    for (double tick : ticks) {
        double mappedTick = tickLog(tick);
        if (std::isfinite(tick) && std::isfinite(mappedTick) && mappedTick >= low
            && mappedTick <= high) {
            visibleTicks.push_back(tick);
        }
    }
    return visibleTicks;
}
//=============================================================================
// Snaps an axis extent endpoint that is only a negligible floating-point residue away from zero
// (relative to the total span) to exactly zero. Data such as linspace(-2,2,n).^2 leaves a min like
// 1.2e-32 instead of 0; snapping keeps tight limits at [0, span] and stops the residue from
// becoming a tick that drags the axis into exponential tick labels.
static void
snapNearZeroExtent(double& lo, double& hi)
{
    double span = hi - lo;
    if (!std::isfinite(span) || span <= 0.0) {
        return;
    }
    const double tol = 1e-9 * span;
    if (lo != 0.0 && std::fabs(lo) <= tol) {
        lo = 0.0;
    }
    if (hi != 0.0 && std::fabs(hi) <= tol) {
        hi = 0.0;
    }
}
//=============================================================================
static double
pixelCenter(double value, double ratio)
{
    return (std::floor(value * ratio) + 0.5) / ratio;
}
//=============================================================================
static double
innerPixelCenter(double value, double ratio)
{
    return (std::ceil(value * ratio - 1e-6) - 0.5) / ratio;
}
//=============================================================================
// A line no wider than a screen pixel goes on pixel centres; a wider one on the exact edges.
static bool
screenHairline(double widthPoints, double ratio)
{
    return widthPoints * 96. / 72. * ratio <= 1.0 + 1e-9;
}
//=============================================================================
static void
snapLineToPixelCenters(double& x1, double& y1, double& x2, double& y2, double ratio)
{
    x1 = pixelCenter(x1, ratio);
    y1 = pixelCenter(y1, ratio);
    x2 = pixelCenter(x2, ratio);
    y2 = pixelCenter(y2, ratio);
}
//=============================================================================
static void
appendSegment2D(std::vector<double>& segments, double x1, double y1, double x2, double y2)
{
    segments.push_back(x1);
    segments.push_back(y1);
    segments.push_back(x2);
    segments.push_back(y2);
}
//=============================================================================
static void
appendSegment3D(
    std::vector<double>& segments, double x1, double y1, double z1, double x2, double y2, double z2)
{
    segments.push_back(x1);
    segments.push_back(y1);
    segments.push_back(z1);
    segments.push_back(x2);
    segments.push_back(y2);
    segments.push_back(z2);
}
//=============================================================================
static double
tickRatio(double tick, double limmin, double limmax)
{
    double span = limmax - limmin;
    if (span == 0 || !std::isfinite(span)) {
        return 0;
    }
    return (tick - limmin) / span;
}
//=============================================================================
static bool
isXAxisTickSet(double unitx, double unity, double unitz)
{
    return unitx != 0 && unity == 0 && unitz == 0;
}
//=============================================================================
static bool
isYAxisTickSet(double unitx, double unity, double unitz)
{
    return unitx == 0 && unity != 0 && unitz == 0;
}
//=============================================================================
static bool
objectTreeContainsType(GraphicsObject* object, const std::wstring& type, int depth = 0)
{
    if (!object || depth > 32) {
        return false;
    }
    if (object->isType(type)) {
        return true;
    }
    auto* children = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return false;
    }
    for (int64 handle : children->data()) {
        if (handle < HANDLE_OFFSET_OBJECT) {
            continue;
        }
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (objectTreeContainsType(child, type, depth + 1)) {
            return true;
        }
    }
    return false;
}
//=============================================================================
// A series whose ColorMode (LineStyleMode) is auto takes its color (line style) from
// the axes ColorOrder (LineStyleOrder) at its SeriesIndex. LineStyleCyclingMethod
// 'aftercolor' cycles the colors first, then the line styles; 'beforecolor' the line
// styles first, then the colors; 'withcolor' both together.
static void
applySeriesCycleOrders(GraphicsObject* parent, const std::vector<double>& colorOrder,
    const wstringVector& lineStyleOrder, const std::wstring& cyclingMethod, int depth = 0)
{
    auto* children = parent && depth <= 32 ? static_cast<GOGObjectsProperty*>(parent->findProperty(
                                                 GO_CHILDREN_PROPERTY_NAME_STR, false))
                                           : nullptr;
    const size_t colorCount = colorOrder.size() / 3;
    if (!children || colorCount == 0) {
        return;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child
            = handle < HANDLE_OFFSET_OBJECT ? nullptr : findGraphicsObject(handle, false);
        if (!child) {
            continue;
        }
        if (child->isType(GO_PROPERTY_VALUE_HGGROUP_STR)
            || child->isType(GO_PROPERTY_VALUE_HGTRANSFORM_STR)) {
            applySeriesCycleOrders(child, colorOrder, lineStyleOrder, cyclingMethod, depth + 1);
            continue;
        }
        if (!child->isType(GO_PROPERTY_VALUE_LINE_STR)
            && !child->isType(GO_PROPERTY_VALUE_ERRORBAR_STR)
            && !child->isType(GO_PROPERTY_VALUE_QUIVER_STR)
            && !child->isType(GO_PROPERTY_VALUE_FUNCTION_LINE_STR)
            && !child->isType(GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_LINE_STR)) {
            continue;
        }
        auto* seriesIndex = dynamic_cast<GOSeriesIndexProperty*>(
            child->findProperty(GO_SERIES_INDEX_PROPERTY_NAME_STR, false));
        if (!seriesIndex || seriesIndex->isNone()) {
            continue;
        }
        const size_t index
            = static_cast<size_t>(std::max(std::floor(seriesIndex->value()), 1.0)) - 1;
        const size_t styleCount = std::max<size_t>(lineStyleOrder.size(), 1);
        size_t colorSlot = index % colorCount;
        size_t styleSlot = (index / colorCount) % styleCount;
        if (cyclingMethod == L"beforecolor") {
            styleSlot = index % styleCount;
            colorSlot = (index / styleCount) % colorCount;
        } else if (cyclingMethod == L"withcolor") {
            styleSlot = index % styleCount;
        }
        if (child->findProperty(GO_COLOR_MODE_PROPERTY_NAME_STR, false)
            && child->isAuto(GO_COLOR_MODE_PROPERTY_NAME_STR)) {
            const size_t row = colorSlot * 3;
            child->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, colorOrder[row],
                colorOrder[row + 1], colorOrder[row + 2]);
        }
        if (lineStyleOrder.empty()
            || !child->findProperty(GO_LINE_STYLE_MODE_PROPERTY_NAME_STR, false)
            || !child->isAuto(GO_LINE_STYLE_MODE_PROPERTY_NAME_STR)) {
            continue;
        }
        // an entry may carry a marker ('-o'): a marker alone draws no line, and an
        // entry without one takes the marker away when the series lets the order choose
        std::wstring style;
        std::wstring marker;
        if (!splitLineStyleOrderEntry(lineStyleOrder[styleSlot], style, marker)) {
            continue;
        }
        child->setRestrictedStringDefault(
            GO_LINE_STYLE_PROPERTY_NAME_STR, style.empty() ? GO_PROPERTY_VALUE_NONE_STR : style);
        // the order sets the style: it does not make it a user choice
        child->clearChanged(GO_LINE_STYLE_PROPERTY_NAME_STR);
        if (child->findProperty(GO_MARKER_MODE_PROPERTY_NAME_STR, false)
            && child->isAuto(GO_MARKER_MODE_PROPERTY_NAME_STR)) {
            // set() stores the full name of a short marker ('s' is 'square')
            child->findProperty(GO_MARKER_PROPERTY_NAME_STR)
                ->set(ArrayOf::characterArray(
                    marker.empty() ? std::wstring(GO_PROPERTY_VALUE_NONE_STR) : marker));
            child->clearChanged(GO_MARKER_PROPERTY_NAME_STR);
        }
    }
}
//=============================================================================
// Smallest positive value of the color data of a child and whether it holds a value
// <= 0: the automatic CLim of a 'log' ColorScale starts from them.
static void
scanPositiveColorData(GraphicsObject* child, double& minPositive, bool& nonPositive)
{
    const wchar_t* name = GO_C_DATA_PROPERTY_NAME_STR;
    if (child->haveProperty(GO_FACE_VERTEX_C_DATA_PROPERTY_NAME_STR)
        && !child->findArrayOfProperty(GO_FACE_VERTEX_C_DATA_PROPERTY_NAME_STR).isEmpty()) {
        name = GO_FACE_VERTEX_C_DATA_PROPERTY_NAME_STR;
    }
    if (!child->haveProperty(name)) {
        return;
    }
    ArrayOf data = child->findArrayOfProperty(name);
    // a true color array is not mapped through CLim
    if (data.isEmpty() || !(data.isNumeric() || data.isLogical()) || data.isComplex()
        || !data.is2D()
        || (data.columns() == 3 && !child->isType(GO_PROPERTY_VALUE_SURFACE_STR)
            && !child->isType(GO_PROPERTY_VALUE_IMAGE_STR))) {
        return;
    }
    data.promoteType(NLS_DOUBLE);
    const double* values = static_cast<const double*>(data.dataPointer());
    for (indexType k = 0; k < data.elementCount(); ++k) {
        if (values[k] > 0 && std::isfinite(values[k])) {
            minPositive = std::min(minPositive, values[k]);
        } else if (values[k] <= 0) {
            nonPositive = true;
        }
    }
}
//=============================================================================
static bool
finiteExtentIsPositive(const double* values, indexType stride, indexType count)
{
    if (!values || count <= 0) {
        return false;
    }
    double low = std::numeric_limits<double>::infinity();
    double high = -std::numeric_limits<double>::infinity();
    for (indexType i = 0; i < count; ++i) {
        double value = values[i * stride];
        if (!std::isfinite(value)) {
            continue;
        }
        low = std::min(low, value);
        high = std::max(high, value);
    }
    return std::isfinite(low) && std::isfinite(high) && high > low;
}
//=============================================================================
static bool
patchHasDepthSortedGeometry(GraphicsObject* object)
{
    // A patch is depth-sorted like a surface only when it carries a genuine 3D
    // Z extent (for example a waterfall curtain, one polygon per matrix row). A
    // flat 2D fill (no Z data, or a constant Z plane) must keep the plain 2D
    // limit treatment.
    ArrayOf zData = object->findArrayOfProperty(GO_Z_DATA_PROPERTY_NAME_STR);
    if (!zData.isEmpty() && (zData.isNumeric() || zData.isLogical())) {
        zData.promoteType(NLS_DOUBLE);
        const double* ptr = static_cast<const double*>(zData.dataPointer());
        if (finiteExtentIsPositive(ptr, 1, static_cast<indexType>(zData.elementCount()))) {
            return true;
        }
    }
    // Vertices/Faces patches keep their geometry in the vertex matrix; the third
    // column holds Z (column-major storage).
    ArrayOf vertices = object->findArrayOfProperty(GO_VERTICES_PROPERTY_NAME_STR);
    if (!vertices.isEmpty() && (vertices.isNumeric() || vertices.isLogical())) {
        vertices.promoteType(NLS_DOUBLE);
        indexType rows = vertices.rows();
        indexType columns = vertices.columns();
        if (rows > 0 && columns >= 3) {
            const double* ptr = static_cast<const double*>(vertices.dataPointer());
            if (finiteExtentIsPositive(ptr + 2 * rows, 1, rows)) {
                return true;
            }
        }
    }
    return false;
}
//=============================================================================
static bool
objectTreeContainsDepthSortedPatch(GraphicsObject* object, int depth = 0)
{
    if (!object || depth > 32) {
        return false;
    }
    if (object->isType(GO_PROPERTY_VALUE_PATCH_STR) && patchHasDepthSortedGeometry(object)) {
        return true;
    }
    auto* children = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return false;
    }
    for (int64 handle : children->data()) {
        if (handle < HANDLE_OFFSET_OBJECT) {
            continue;
        }
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (objectTreeContainsDepthSortedPatch(child, depth + 1)) {
            return true;
        }
    }
    return false;
}
//=============================================================================
static bool
axisHasDepthSortedSurface(GOAxis* axis)
{
    return objectTreeContainsType(axis, GO_PROPERTY_VALUE_SURFACE_STR)
        || objectTreeContainsType(axis, GO_PROPERTY_VALUE_FUNCTION_SURFACE_STR)
        || objectTreeContainsType(axis, GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR)
        || objectTreeContainsType(axis, GO_PROPERTY_VALUE_IMPLICIT_FUNCTION_SURFACE_STR)
        || objectTreeContainsDepthSortedPatch(axis);
}
//=============================================================================
static bool
shouldPreserveQuiverAutoDataLimits(GOAxis* axis)
{
    // In 2-D the automatic limits of a quiver follow the ticks like any other series.
    if (!axis || axis->is2D()) {
        return false;
    }
    if (!axis->isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR)
        || !axis->isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR)) {
        return false;
    }
    if (!axis->isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR)) {
        return false;
    }
    auto* xScale = static_cast<GOLinearLogProperty*>(
        axis->findProperty(GO_X_SCALE_PROPERTY_NAME_STR, false));
    auto* yScale = static_cast<GOLinearLogProperty*>(
        axis->findProperty(GO_Y_SCALE_PROPERTY_NAME_STR, false));
    if (!xScale || !yScale || !xScale->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)
        || !yScale->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        return false;
    }
    if (axis->isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        || !axis->isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)) {
        return false;
    }
    auto* zScale = static_cast<GOLinearLogProperty*>(
        axis->findProperty(GO_Z_SCALE_PROPERTY_NAME_STR, false));
    if (!zScale || !zScale->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        return false;
    }
    return objectTreeContainsType(axis, GO_PROPERTY_VALUE_QUIVER_STR);
}
//=============================================================================
static bool
objectTreePreservesAutoDataLimits(GraphicsObject* object, int depth = 0)
{
    if (!object || depth > 32) {
        return false;
    }
    if (object->preservesAutoDataLimits()) {
        return true;
    }
    auto* children = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return false;
    }
    for (int64 handle : children->data()) {
        if (handle < HANDLE_OFFSET_OBJECT) {
            continue;
        }
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (objectTreePreservesAutoDataLimits(child, depth + 1)) {
            return true;
        }
    }
    return false;
}
//=============================================================================
// The value ruler of the histograms of an axes: its auto limits follow the ticks, while the
// bin ruler keeps the edges the histogram gives. Both stay false when another child keeps
// its own auto limits or when the histograms do not share one orientation.
static void
histogramValueRulers(GraphicsObject* object, bool& valueX, bool& valueY, bool& other, int depth = 0)
{
    if (!object || depth > 32) {
        return;
    }
    if (object->getType() == GO_PROPERTY_VALUE_HISTOGRAM_STR) {
        const bool horizontal = object->findStringProperty(GO_ORIENTATION_PROPERTY_NAME_STR)
            == GO_PROPERTY_VALUE_HORIZONTAL_STR;
        (horizontal ? valueX : valueY) = true;
        return;
    }
    if (depth > 0 && object->preservesAutoDataLimits()) {
        other = true;
        return;
    }
    auto* children = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    for (int64 handle : children->data()) {
        if (handle >= HANDLE_OFFSET_OBJECT) {
            histogramValueRulers(
                findGraphicsObject(handle, false), valueX, valueY, other, depth + 1);
        }
    }
}
//=============================================================================
// Where a ruler located at 'origin' crosses the other axis: at 0, or at the
// nearest limit when 0 is outside the limits.
static double
originCrossing(double low, double high)
{
    if (0. < low) {
        return low;
    }
    if (0. > high) {
        return high;
    }
    return 0.;
}
//=============================================================================
static void
draw2DTickSet(RenderInterface& gc, bool xAxis, const std::vector<double>& ticks, double limmin,
    double limmax, double ticlen, double ticdir, double left, double bottom, double right,
    double top, bool drawLowEdge, bool drawHighEdge, bool ticBoth)
{
    if (ticlen <= 0) {
        return;
    }
    double length = std::max(1.0, ticlen + (ticdir < 0 ? 1.0 : 0.0));
    const double screen = gc.screenPixelRatio();
    // with TickDir 'both' a tick also reaches inside the box by the same length
    const double inner = ticBoth ? length : 0.0;
    std::vector<double> segments;
    segments.reserve(ticks.size() * 8);
    for (double tick : ticks) {
        double ratio = tickRatio(tick, limmin, limmax);
        if (!std::isfinite(ratio)) {
            continue;
        }
        if (xAxis) {
            double x = pixelCenter(left + ratio * (right - left), screen);
            double yBottom = pixelCenter(bottom + ticdir * length, screen);
            double yTop = pixelCenter(top - ticdir * length, screen);
            if (drawLowEdge) {
                appendSegment2D(segments, x, bottom - ticdir * inner, x, yBottom);
            }
            if (drawHighEdge) {
                appendSegment2D(segments, x, top + ticdir * inner, x, yTop);
            }
        } else {
            double y = pixelCenter(bottom + ratio * (top - bottom), screen);
            double xLeft = pixelCenter(left + ticdir * length, screen);
            double xRight = pixelCenter(right - ticdir * length, screen);
            if (drawLowEdge) {
                appendSegment2D(segments, left - ticdir * inner, y, xLeft, y);
            }
            if (drawHighEdge) {
                appendSegment2D(segments, right + ticdir * inner, y, xRight, y);
            }
        }
    }
    gc.lineSegments2D(segments);
}
//=============================================================================
// The box of a 2-D axes in pixels: on pixel centres for its lines, or its exact edges.
static void
projected2DPlotBox(RenderInterface& gc, const std::vector<double>& limits, double& left,
    double& bottom, double& right, double& top, bool pixelCenters = true)
{
    std::array<double, 4> xs;
    std::array<double, 4> ys;
    gc.toPixels(limits[0], limits[2], limits[4], xs[0], ys[0]);
    gc.toPixels(limits[1], limits[2], limits[4], xs[1], ys[1]);
    gc.toPixels(limits[1], limits[3], limits[4], xs[2], ys[2]);
    gc.toPixels(limits[0], limits[3], limits[4], xs[3], ys[3]);
    auto xMinMax = std::minmax_element(xs.begin(), xs.end());
    auto yMinMax = std::minmax_element(ys.begin(), ys.end());
    if (!pixelCenters) {
        left = *xMinMax.first;
        right = *xMinMax.second;
        bottom = *yMinMax.first;
        top = *yMinMax.second;
        return;
    }
    // the far edges stay inside the box: a box filling the figure keeps its last pixel line
    const double ratio = gc.screenPixelRatio();
    left = pixelCenter(*xMinMax.first, ratio);
    right = innerPixelCenter(*xMinMax.second, ratio);
    bottom = pixelCenter(*yMinMax.first, ratio);
    top = innerPixelCenter(*yMinMax.second, ratio);
}
//=============================================================================
static std::wstring
tickExponentLabel(int exponent, TEXT_INTERPRETER_FORMAT textFormat)
{
    if (exponent == 0) {
        return L"";
    }
    std::wstring label = L"×10^{" + std::to_wstring(exponent) + L"}";
    return tickLabelsAsDrawn(textFormat, label);
}
//=============================================================================
static void
draw2DTickExponent(RenderInterface& gc, bool xAxis, int exponent,
    TEXT_INTERPRETER_FORMAT textFormat, const std::vector<double>& color,
    const std::vector<double>& limits, const FontSpec& font, bool atTop)
{
    draw2DRulerEndText(
        gc, xAxis, tickExponentLabel(exponent, textFormat), color, limits, font, 0., atTop);
}
//=============================================================================
// Text past the end of a 2D ruler (tick exponent, duration unit, date): beyond the tick
// labels at the right end of the x ruler (under them, or over them on a ruler at the top),
// inset pixels short of it, over the top of the y ruler.
static void
draw2DRulerEndText(RenderInterface& gc, bool xAxis, const std::wstring& label,
    const std::vector<double>& color, const std::vector<double>& limits, const FontSpec& font,
    double inset, bool atTop)
{
    if (label.empty()) {
        return;
    }
    double left;
    double bottom;
    double right;
    double top;
    projected2DPlotBox(gc, limits, left, bottom, right, top);
    gc.setupDirectDraw();
    if (xAxis) {
        // just beyond the tick labels
        const double beyond = tickLabelGapPixels(font) + goLayoutLineHeight(font);
        if (atTop) {
            gc.putText(right - inset, top + beyond, label, color, RenderInterface::Max,
                RenderInterface::Min, font, 0);
        } else {
            gc.putText(right - inset, bottom - beyond, label, color, RenderInterface::Max,
                RenderInterface::Max, font, 0);
        }
    } else {
        gc.putText(
            left, top + 4.0, label, color, RenderInterface::Min, RenderInterface::Min, font, 0);
    }
    gc.releaseDirectDraw();
}
//=============================================================================
static std::vector<double>
withAlpha(std::vector<double> color, double alpha, const std::vector<double>& background)
{
    if (color.size() < 3 || alpha >= 1.0) {
        return color;
    }
    std::vector<double> base = background;
    if (base.size() < 3 || base[0] < 0) {
        base = { 1.0, 1.0, 1.0 };
    }
    color[0] = color[0] * alpha + base[0] * (1.0 - alpha);
    color[1] = color[1] * alpha + base[1] * (1.0 - alpha);
    color[2] = color[2] * alpha + base[2] * (1.0 - alpha);
    color.resize(4, 1.0);
    return color;
}
//=============================================================================
static double
niceLinearStep(double span, double targetIntervals)
{
    if (!std::isfinite(span) || span <= 0 || targetIntervals <= 0) {
        return 0;
    }
    double rawStep = span / targetIntervals;
    double base = std::pow(10.0, std::floor(std::log10(rawStep)));
    double fraction = rawStep / base;
    double multiplier = 10.0;
    if (fraction <= 1.5) {
        multiplier = 1.0;
    } else if (fraction <= 3.0) {
        multiplier = 2.0;
    } else if (fraction <= 7.0) {
        multiplier = 5.0;
    }
    return multiplier * base;
}
//=============================================================================
static void
thinDenseLinearTicks(
    double& start, double& stop, std::vector<double>& ticks, double targetIntervals)
{
    if (ticks.size() <= 7 || !std::isfinite(start) || !std::isfinite(stop) || stop <= start) {
        return;
    }
    double step = niceLinearStep(stop - start, targetIntervals);
    if (!std::isfinite(step) || step <= 0) {
        return;
    }
    double nextStart = std::floor(start / step) * step;
    double nextStop = std::ceil(stop / step) * step;
    std::vector<double> nextTicks;
    for (double value = nextStart; value <= nextStop + std::fabs(step) * 1e-10; value += step) {
        double tick = value;
        if (std::fabs(tick) < std::fabs(step) * 1e-10) {
            tick = 0;
        }
        nextTicks.push_back(tick);
        if (nextTicks.size() > 1000) {
            break;
        }
    }
    if (nextTicks.size() >= 2 && nextTicks.size() < ticks.size()) {
        start = nextStart;
        stop = nextStop;
        ticks = nextTicks;
    }
}
//=============================================================================
static bool
densifyInteriorLinearTicks(
    double start, double stop, double targetIntervals, std::vector<double>& ticks)
{
    if (!std::isfinite(start) || !std::isfinite(stop) || stop <= start) {
        return false;
    }
    double step = niceLinearStep(stop - start, targetIntervals);
    if (!std::isfinite(step) || step <= 0) {
        return false;
    }
    double first = std::ceil(start / step) * step;
    double last = std::floor(stop / step) * step;
    std::vector<double> nextTicks;
    for (double value = first; value <= last + std::fabs(step) * 1e-10; value += step) {
        double tick = std::fabs(value) <= std::fabs(step) * 1e-10 ? 0.0 : value;
        nextTicks.push_back(tick);
        if (nextTicks.size() > 1000) {
            break;
        }
    }
    if (nextTicks.size() >= 2 && nextTicks.size() != ticks.size()) {
        ticks = nextTicks;
        return true;
    }
    return false;
}
//=============================================================================
static double
degreesToRadians(double degrees)
{
    return degrees * M_PI / 180.0;
}
//=============================================================================
static double
radiansToDegrees(double radians)
{
    return radians * 180.0 / M_PI;
}
//=============================================================================
static std::vector<double>
convertThetaUnits(const std::vector<double>& values, bool toRadians)
{
    std::vector<double> converted(values);
    for (double& value : converted) {
        value = toRadians ? degreesToRadians(value) : radiansToDegrees(value);
    }
    return converted;
}
//=============================================================================
static std::wstring
formatNumericLabel(double value, bool appendDegree)
{
    double rounded = std::round(value);
    std::wstring label;
    if (std::fabs(value - rounded) < 1e-12) {
        label = std::to_wstring(static_cast<long long>(rounded));
    } else {
        std::wostringstream stream;
        stream << std::setprecision(12) << value;
        label = stream.str();
    }
    if (appendDegree) {
        label += static_cast<wchar_t>(176);
    }
    return label;
}
//=============================================================================
static int
gcdInt(int a, int b)
{
    a = std::abs(a);
    b = std::abs(b);
    while (b != 0) {
        int t = a % b;
        a = b;
        b = t;
    }
    return a == 0 ? 1 : a;
}
//=============================================================================
static std::wstring
formatPiLabel(int numerator, int denominator)
{
    if (numerator == 0) {
        return L"0";
    }
    int divisor = gcdInt(numerator, denominator);
    numerator /= divisor;
    denominator /= divisor;
    std::wstring sign = numerator < 0 ? L"-" : L"";
    int absNumerator = std::abs(numerator);
    std::wstring coefficient = absNumerator == 1 ? L"" : std::to_wstring(absNumerator);
    if (denominator == 1) {
        return sign + coefficient + L"\\pi";
    }
    return sign + coefficient + L"\\pi/" + std::to_wstring(denominator);
}
//=============================================================================
static std::wstring
formatThetaTickLabel(double value, bool radians)
{
    if (!radians) {
        return formatNumericLabel(value, true);
    }
    double ratio = value / M_PI;
    for (int denominator = 1; denominator <= 12; ++denominator) {
        int numerator = static_cast<int>(std::llround(ratio * denominator));
        if (std::fabs(ratio - static_cast<double>(numerator) / denominator) < 1e-10) {
            return formatPiLabel(numerator, denominator);
        }
    }
    return formatNumericLabel(value, false);
}
//=============================================================================
static bool
isFullCircleThetaSpan(const std::vector<double>& thetaLim, bool radians)
{
    if (thetaLim.size() < 2) {
        return true;
    }
    double fullCircle = radians ? (2.0 * M_PI) : 360.0;
    return std::fabs(std::fabs(thetaLim[1] - thetaLim[0]) - fullCircle) < 1e-12;
}
//=============================================================================
static wstringVector
formatThetaTickLabels(
    const std::vector<double>& ticks, const std::vector<double>& thetaLim, bool radians)
{
    std::vector<double> labelTicks(ticks);
    if (isFullCircleThetaSpan(thetaLim, radians) && labelTicks.size() > 1
        && std::fabs(labelTicks.back() - thetaLim[1]) < 1e-12) {
        labelTicks.pop_back();
    }
    wstringVector labels;
    labels.reserve(labelTicks.size());
    for (double tick : labelTicks) {
        labels.push_back(formatThetaTickLabel(tick, radians));
    }
    return labels;
}
//=============================================================================
static bool
objectHasLimits(GraphicsObject* object)
{
    if (!object) {
        return false;
    }
    if (object->isType(GO_PROPERTY_VALUE_HGGROUP_STR)
        || object->isType(GO_PROPERTY_VALUE_HGTRANSFORM_STR)
        || object->isType(GO_PROPERTY_VALUE_BUBBLE_CLOUD_STR)
        || object->isType(GO_PROPERTY_VALUE_HEATMAP_STR)
        || object->isType(GO_PROPERTY_VALUE_PARALLEL_PLOT_STR)) {
        auto* children
            = static_cast<GOGObjectsProperty*>(object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
        for (int64 handle : children->data()) {
            if (objectHasLimits(findGraphicsObject(handle, false))) {
                return true;
            }
        }
        return false;
    }
    std::vector<double> limits(object->getLimits());
    return !limits.empty() && !hasNoFinitePoint(limits);
}
//=============================================================================
static bool
axisHasLimitChildren(GOAxis* axis)
{
    auto* children
        = static_cast<GOGObjectsProperty*>(axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    for (int64 handle : children->data()) {
        if (objectHasLimits(findGraphicsObject(handle, false))) {
            return true;
        }
    }
    return false;
}
//=============================================================================
static bool
isFullCircleThetaSpan(const std::vector<double>& thetaLim)
{
    if (thetaLim.size() < 2) {
        return true;
    }
    return std::fabs(std::fabs(thetaLim[1] - thetaLim[0]) - 360.0) < 1e-12;
}
//=============================================================================
static const wchar_t* THETA_AXIS_UNITS_DICT[3]
    = { GO_PROPERTY_VALUE_DEGREES_STR, GO_PROPERTY_VALUE_RADIANS_STR, 0 };
//=============================================================================
class GOThetaAxisUnitsProperty : public GORestrictedStringProperty
{
public:
    GOThetaAxisUnitsProperty() : GORestrictedStringProperty(THETA_AXIS_UNITS_DICT) { }
    ~GOThetaAxisUnitsProperty() override = default;
};
//=============================================================================
std::wstring
GOAxis::getType()
{
    return GO_PROPERTY_VALUE_AXES_STR;
}
//=============================================================================
std::string
GOAxis::getClassName()
{
    return isPolarAxes() ? GO_CLASS_NAME_POLAR_AXES_STR : GO_CLASS_NAME_AXES_STR;
}
//=============================================================================
static bool
isListedProperty(const std::wstring& name, const std::vector<std::wstring>& propertyNames)
{
    return std::find(propertyNames.begin(), propertyNames.end(), name) != propertyNames.end();
}
//=============================================================================
bool
GOAxis::isPolarAxesOnlyProperty(const std::wstring& name)
{
    static const std::vector<std::wstring> propertyNames = { GO_R_LIM_PROPERTY_NAME_STR,
        GO_R_LIM_MODE_PROPERTY_NAME_STR, GO_R_TICK_PROPERTY_NAME_STR,
        GO_R_TICK_LABEL_PROPERTY_NAME_STR, GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR,
        GO_R_TICK_MODE_PROPERTY_NAME_STR, GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR,
        GO_THETA_LIM_PROPERTY_NAME_STR, GO_THETA_LIM_MODE_PROPERTY_NAME_STR,
        GO_THETA_TICK_PROPERTY_NAME_STR, GO_THETA_TICK_LABEL_PROPERTY_NAME_STR,
        GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_THETA_TICK_MODE_PROPERTY_NAME_STR };
    return isListedProperty(name, propertyNames);
}
//=============================================================================
bool
GOAxis::isCartesianAxesOnlyProperty(const std::wstring& name)
{
    static const std::vector<std::wstring> propertyNames = { GO_X_AXIS_LOCATION_PROPERTY_NAME_STR,
        GO_X_COLOR_PROPERTY_NAME_STR, GO_X_DIR_PROPERTY_NAME_STR, GO_X_GRID_PROPERTY_NAME_STR,
        GO_X_LABEL_PROPERTY_NAME_STR, GO_X_LIM_PROPERTY_NAME_STR, GO_X_LIM_MODE_PROPERTY_NAME_STR,
        GO_X_MINOR_GRID_PROPERTY_NAME_STR, GO_X_SCALE_PROPERTY_NAME_STR,
        GO_X_TICK_PROPERTY_NAME_STR, GO_X_TICK_LABEL_PROPERTY_NAME_STR,
        GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_X_TICK_MODE_PROPERTY_NAME_STR,
        GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, GO_X_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR,
        GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR,
        GO_Y_COLOR_PROPERTY_NAME_STR, GO_Y_DIR_PROPERTY_NAME_STR, GO_Y_GRID_PROPERTY_NAME_STR,
        GO_Y_LABEL_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Y_LIM_MODE_PROPERTY_NAME_STR,
        GO_Y_MINOR_GRID_PROPERTY_NAME_STR, GO_Y_SCALE_PROPERTY_NAME_STR,
        GO_Y_TICK_PROPERTY_NAME_STR, GO_Y_TICK_LABEL_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_Y_TICK_MODE_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, GO_Y_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_COLOR_PROPERTY_NAME_STR,
        GO_Z_DIR_PROPERTY_NAME_STR, GO_Z_GRID_PROPERTY_NAME_STR, GO_Z_LABEL_PROPERTY_NAME_STR,
        GO_Z_LIM_PROPERTY_NAME_STR, GO_Z_LIM_MODE_PROPERTY_NAME_STR,
        GO_Z_MINOR_GRID_PROPERTY_NAME_STR, GO_Z_SCALE_PROPERTY_NAME_STR,
        GO_Z_TICK_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_PROPERTY_NAME_STR,
        GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_Z_TICK_MODE_PROPERTY_NAME_STR,
        GO_Z_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR,
        GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    return isListedProperty(name, propertyNames);
}
//=============================================================================
bool
GOAxis::isPolarAxes()
{
    return stringCheck(GO_POLAR_AXES_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
wstringVector
GOAxis::getVisibleFieldnames()
{
    // Compatibility mask for the axes family (cartesian axes, polar axes and uiaxes share this
    // class). These properties exist and stay usable through findProperty/dotted access, but must
    // not appear in the introspection surface (get(h), properties, isprop, set(h)).
    //
    // alwaysHidden: hidden on every axes flavour. polarOnlyHidden: cartesian-only properties that
    // leak onto polar axes. Cartesian axes keep them.
    static const wstringVector alwaysHidden
        = { GO_DATA_LIMITS_PROPERTY_NAME_STR, GO_POSITION_MODE_PROPERTY_NAME_STR,
              GO_TEXT_HEIGHT_PROPERTY_NAME_STR, GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    static const wstringVector polarOnlyHidden = { GO_AMBIENT_LIGHT_COLOR_PROPERTY_NAME_STR,
        GO_BOX_STYLE_PROPERTY_NAME_STR, GO_CAMERA_POSITION_PROPERTY_NAME_STR,
        GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR, GO_CAMERA_TARGET_PROPERTY_NAME_STR,
        GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR, GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR,
        GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR, GO_CAMERA_VIEW_ANGLE_PROPERTY_NAME_STR,
        GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR, GO_CLIPPING_STYLE_PROPERTY_NAME_STR,
        GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR,
        GO_GRID_LINE_WIDTH_PROPERTY_NAME_STR, GO_GRID_LINE_WIDTH_MODE_PROPERTY_NAME_STR,
        GO_LABEL_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR, GO_MINOR_GRID_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_MINOR_GRID_LINE_WIDTH_MODE_PROPERTY_NAME_STR, GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR,
        GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR, GO_PROJECTION_PROPERTY_NAME_STR,
        GO_VIEW_PROPERTY_NAME_STR, GO_X_AXIS_PROPERTY_NAME_STR, GO_X_COLOR_MODE_PROPERTY_NAME_STR,
        GO_X_LIMIT_METHOD_PROPERTY_NAME_STR, GO_X_MINOR_TICK_PROPERTY_NAME_STR,
        GO_Y_AXIS_PROPERTY_NAME_STR, GO_Y_COLOR_MODE_PROPERTY_NAME_STR,
        GO_Y_LIMIT_METHOD_PROPERTY_NAME_STR, GO_Y_MINOR_TICK_PROPERTY_NAME_STR,
        GO_Z_AXIS_PROPERTY_NAME_STR, GO_Z_COLOR_MODE_PROPERTY_NAME_STR,
        GO_Z_LIMIT_METHOD_PROPERTY_NAME_STR, GO_Z_MINOR_TICK_PROPERTY_NAME_STR };
    wstringVector fieldnames = GraphicsObject::getVisibleFieldnames();
    const bool polar = isPolarAxes();
    fieldnames.erase(std::remove_if(fieldnames.begin(), fieldnames.end(),
                         [polar](const std::wstring& name) {
                             if (std::find(alwaysHidden.begin(), alwaysHidden.end(), name)
                                 != alwaysHidden.end()) {
                                 return true;
                             }
                             if (polar) {
                                 return GOAxis::isCartesianAxesOnlyProperty(name)
                                     || std::find(
                                            polarOnlyHidden.begin(), polarOnlyHidden.end(), name)
                                     != polarOnlyHidden.end();
                             }
                             return GOAxis::isPolarAxesOnlyProperty(name);
                         }),
        fieldnames.end());
    return fieldnames;
}
//=============================================================================
// TightInset is computed from the current labels each time it is read, in the axes Units.
class GOTightInsetProperty : public GOFourVectorProperty
{
    GOAxis* m_axis;

public:
    explicit GOTightInsetProperty(GOAxis* axis) : m_axis(axis) { }
    ArrayOf
    get() override
    {
        std::vector<double> inset = m_axis->tightInsetPixels();
        double width = 0;
        double height = 0;
        graphicsParentSizeInPixels(m_axis, m_axis->getParentFigure(), width, height);
        std::wstring units = m_axis->findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
        auto [l, b] = convertFromPixels(units, inset[0], inset[1], width, height);
        auto [r, t] = convertFromPixels(units, inset[2], inset[3], width, height);
        return ArrayOf::doubleRowVector(std::vector<double> { l, b, r, t });
    }
};
//=============================================================================
void
GOAxis::constructProperties()
{
    registerBaseProperties(this);
    registerStandardContainerProperties(this);

    registerProperty(new GOTwoVectorProperty, GO_A_LIM_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_A_LIM_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_AMBIENT_LIGHT_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_BOX_PROPERTY_NAME_STR);
    registerProperty(new GOThreeVectorProperty, GO_CAMERA_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOThreeVectorProperty, GO_CAMERA_TARGET_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOThreeVectorProperty, GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_CAMERA_VIEW_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_C_LIM_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_C_LIM_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_CLIPPING_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOColorVectorProperty, GO_COLOR_ORDER_PROPERTY_NAME_STR);
    registerProperty(
        new GOScalarPositiveIntegerValueProperty, GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR);
    registerProperty(new GOSixVectorProperty, GO_DATA_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new GOThreeVectorProperty, GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOFontSizeProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOFontUnitsProperty, GO_FONT_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOFontWeightProperty, GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_GRID_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_GRID_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleProperty, GO_GRID_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_HIT_TEST_PROPERTY_NAME_STR);
    registerProperty(new GOTopBottomProperty, GO_LAYER_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleOrderProperty, GO_LINE_STYLE_ORDER_PROPERTY_NAME_STR);
    registerProperty(
        new GOScalarPositiveIntegerValueProperty, GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleProperty, GO_MINOR_GRID_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GONextPlotModeProperty, GO_NEXT_PLOT_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_OUTER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOThreeVectorProperty, GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_POSITION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOProjectionModeProperty, GO_PROJECTION_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_R_LIM_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_LIM_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty(true), GO_R_TICK_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_TICK_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringVectorProperty(true), GO_R_TICK_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SELECTED_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_TEXT_HEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOThetaAxisUnitsProperty, GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_THETA_LIM_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_THETA_LIM_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty(true), GO_THETA_TICK_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_THETA_TICK_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringVectorProperty(true), GO_THETA_TICK_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOTickDirectionProperty, GO_TICK_DIR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_TICK_DIR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_TICK_LENGTH_PROPERTY_NAME_STR);
    registerProperty(new GOTightInsetProperty(this), GO_TIGHT_INSET_PROPERTY_NAME_STR, false);
    registerProperty(new GOGObjectsProperty, GO_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOTopBottomProperty(true), GO_X_AXIS_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GOLeftRightProperty(true), GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_X_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_Y_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_Z_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GONormalReverseProperty, GO_X_DIR_PROPERTY_NAME_STR);
    registerProperty(new GONormalReverseProperty, GO_Y_DIR_PROPERTY_NAME_STR);
    registerProperty(new GONormalReverseProperty, GO_Z_DIR_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_X_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_Y_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_Z_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_X_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_Y_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_Z_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOCategoricalTwoVectorProperty, GO_X_LIM_PROPERTY_NAME_STR);
    registerProperty(new GOCategoricalTwoVectorProperty, GO_Y_LIM_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_Z_LIM_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_X_LIM_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Y_LIM_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Z_LIM_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_X_MINOR_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_Y_MINOR_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_Z_MINOR_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOLinearLogProperty, GO_X_SCALE_PROPERTY_NAME_STR);
    registerProperty(new GOLinearLogProperty, GO_Y_SCALE_PROPERTY_NAME_STR);
    registerProperty(new GOLinearLogProperty, GO_Z_SCALE_PROPERTY_NAME_STR);
    registerProperty(new GOCategoricalVectorProperty(false, true), GO_X_TICK_PROPERTY_NAME_STR);
    registerProperty(new GOCategoricalVectorProperty(false, true), GO_Y_TICK_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty(false, true), GO_Z_TICK_PROPERTY_NAME_STR);
    auto* xTickLabel = new GOStringVectorProperty(true);
    xTickLabel->setEmptyReturnsChar(true);
    registerProperty(xTickLabel, GO_X_TICK_LABEL_PROPERTY_NAME_STR);
    auto* yTickLabel = new GOStringVectorProperty(true);
    yTickLabel->setEmptyReturnsChar(true);
    registerProperty(yTickLabel, GO_Y_TICK_LABEL_PROPERTY_NAME_STR);
    auto* zTickLabel = new GOStringVectorProperty(true);
    zTickLabel->setEmptyReturnsChar(true);
    registerProperty(zTickLabel, GO_Z_TICK_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_X_TICK_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Y_TICK_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Z_TICK_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_Z_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_X_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Y_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Z_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR);
    // Exponent and ExponentMode of the rulers, read and written through XAxis, YAxis, ZAxis.
    for (const wchar_t* name : { GO_X_EXPONENT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_EXPONENT_INTERNAL_PROPERTY_NAME_STR, GO_Z_EXPONENT_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOScalarProperty, name, true, false);
    }
    for (const wchar_t* name : { GO_X_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOAutoManualProperty, name, true, false);
    }
    // Ruler state with no axes counterpart, read and written through XAxis, YAxis, ZAxis.
    for (const wchar_t* name : { GO_X_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOColorProperty, name, true, false);
    }
    for (const wchar_t* name : { GO_X_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOVectorProperty, name, true, false);
    }
    for (const wchar_t* name : { GO_X_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOTickDirectionProperty, name, true, false);
    }
    for (const wchar_t* name : { GO_X_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOTextInterpreterProperty, name, true, false);
    }
    for (const wchar_t* name : { GO_X_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOAlignHorizProperty, name, true, false);
    }
    for (const wchar_t* name : { GO_X_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOAutoManualProperty, name, true, false);
    }
    for (const wchar_t* name : { GO_X_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOStringProperty, name, true, false);
    }
    registerProperty(new GOColorVectorProperty, GO_COLOR_MAP_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_ALPHA_MAP_PROPERTY_NAME_STR);
    registerProperty(new GOTextInterpreterProperty, GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_VIEW_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_POLAR_AXES_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);

    // yyaxis dual y-ruler: hidden flag + the inactive side's stashed ruler state.
    registerProperty(new GOOnOffProperty, GO_YY_AXIS_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOOnOffProperty, GO_CHART_PANEL_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOTwoVectorProperty, GO_Y_LIM_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(
        new GOAutoManualProperty, GO_Y_LIM_MODE_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOColorProperty, GO_Y_COLOR_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOLinearLogProperty, GO_Y_SCALE_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(
        new GONormalReverseProperty, GO_Y_DIR_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(
        new GOVectorProperty(false, true), GO_Y_TICK_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(
        new GOAutoManualProperty, GO_Y_TICK_MODE_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOStringVectorProperty(true), GO_Y_TICK_LABEL_SECONDARY_PROPERTY_NAME_STR,
        false, false);
    registerProperty(
        new GOAutoManualProperty, GO_Y_TICK_LABEL_MODE_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOGObjectsProperty, GO_Y_LABEL_SECONDARY_PROPERTY_NAME_STR, false, false);
    for (const wchar_t* name : { GO_X_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_SECONDARY_LABEL_SECONDARY_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR }) {
        registerProperty(new GOGObjectsProperty, name, false, false);
    }
    registerProperty(new GOGObjectsProperty, GO_CHILDREN_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOScalarPositiveIntegerValueProperty,
        GO_COLOR_ORDER_INDEX_SECONDARY_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOScalarPositiveIntegerValueProperty,
        GO_LINE_STYLE_ORDER_INDEX_SECONDARY_PROPERTY_NAME_STR, false, false);
    // Axes.YAxis: the NumericRuler(s) viewing each y side (one normally, two with
    // yyaxis). Read-only: an indexed edit (ax.YAxis(2).Limits = ...) changes the ruler
    // object by reference and the interpreter does not write the handles back.
    registerProperty(new GOGObjectsProperty, GO_Y_AXIS_PROPERTY_NAME_STR, false);
    // Axes.XAxis / Axes.ZAxis: the single NumericRuler viewing that axis (settable
    // with its own value, unlike YAxis).
    registerProperty(new GOGObjectsProperty, GO_X_AXIS_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_Z_AXIS_PROPERTY_NAME_STR);
    // Persistent per-axis value kind ('numeric' | 'datetime'). Hidden plumbing:
    // writable so the datetime plotting layer can flip it, invisible so it stays
    // out of properties()/help. It drives the DatetimeRuler exposure through
    // XAxis / YAxis / ZAxis and survives updateState re-runs.
    registerProperty(new GOStringProperty, GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOStringProperty, GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOStringProperty, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOStringProperty, GO_X_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOStringProperty, GO_Y_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOStringProperty, GO_Z_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, true, false);
    registerProperty(
        new GOStringProperty, GO_X_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, true, false);
    registerProperty(
        new GOStringProperty, GO_Y_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, true, false);
    registerProperty(
        new GOStringProperty, GO_Z_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, true, false);

    registerCommonProperties(this);
    sortProperties();
}
//=============================================================================
GOAxis::GOAxis()
{

    constructProperties();
    setupDefaults();
}
//=============================================================================
void
GOAxis::setupDefaults()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setTwoVectorDefault(GO_A_LIM_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(GO_A_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_AMBIENT_LIGHT_COLOR_PROPERTY_NAME_STR, 1, 1, 1);
    setRestrictedStringDefault(GO_BOX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setThreeVectorDefault(GO_CAMERA_POSITION_PROPERTY_NAME_STR, 0, 0, 1);
    setRestrictedStringDefault(
        GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_CAMERA_TARGET_PROPERTY_NAME_STR, 0, 0, 0);
    setRestrictedStringDefault(GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR, 0, 1, 0);
    setRestrictedStringDefault(
        GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_CAMERA_VIEW_ANGLE_PROPERTY_NAME_STR, DEFAULT_CAMERA_VIEW_ANGLE);
    setRestrictedStringDefault(
        GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_C_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_CLIPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(
        GO_DEFAULT_INTERACTIVITY_INTERNAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 1, 1, 1);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);

    std::vector<double> colorsOrder;
    colorsOrder.reserve(21);
    colorsOrder.push_back(0.0660);
    colorsOrder.push_back(0.4430);
    colorsOrder.push_back(0.7450);

    colorsOrder.push_back(0.8660);
    colorsOrder.push_back(0.3290);
    colorsOrder.push_back(0.0000);

    colorsOrder.push_back(0.9290);
    colorsOrder.push_back(0.6940);
    colorsOrder.push_back(0.1250);

    colorsOrder.push_back(0.5210);
    colorsOrder.push_back(0.0860);
    colorsOrder.push_back(0.8190);

    colorsOrder.push_back(0.2310);
    colorsOrder.push_back(0.6660);
    colorsOrder.push_back(0.1960);

    colorsOrder.push_back(0.1840);
    colorsOrder.push_back(0.7450);
    colorsOrder.push_back(0.9370);

    colorsOrder.push_back(0.8190);
    colorsOrder.push_back(0.0150);
    colorsOrder.push_back(0.5450);
    GOVectorProperty* hp
        = static_cast<GOVectorProperty*>(findProperty(GO_COLOR_ORDER_PROPERTY_NAME_STR));
    hp->data(colorsOrder);
    setScalarPositiveIntegerValueDefault(GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR, 1.0);
    setThreeVectorDefault(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, 1, 1, 1);
    setRestrictedStringDefault(
        GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10);
    setRestrictedStringDefault(GO_FONT_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POINTS_STR);
    setRestrictedStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_GRID_LINE_STYLE_PROPERTY_NAME_STR, L"-");
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HIT_TEST_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_LAYER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    wstringVector defaultLineStyleOrder;
    defaultLineStyleOrder.push_back(L"-");
    setRestrictedStringSetDefault(GO_LINE_STYLE_ORDER_PROPERTY_NAME_STR, defaultLineStyleOrder);
    setScalarPositiveIntegerValueDefault(GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR, 1.0);
    setRestrictedStringDefault(GO_MINOR_GRID_LINE_STYLE_PROPERTY_NAME_STR, L":");
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, 0, 0, 1, 1);
    setRestrictedStringDefault(GO_NEXT_PLOT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_REPLACE_STR);
    setRestrictedStringDefault(GO_POLAR_AXES_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, 1, 1, 1);
    setRestrictedStringDefault(
        GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setRestrictedStringDefault(GO_POSITION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ORTHOGRAPHIC_STR);
    setTwoVectorDefault(GO_R_LIM_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(GO_R_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setVectorDoubleDefault(GO_R_TICK_PROPERTY_NAME_STR, { 0, 0.2, 0.4, 0.6, 0.8, 1 });
    setRestrictedStringDefault(GO_R_TICK_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    static_cast<GOStringVectorProperty*>(findProperty(GO_R_TICK_LABEL_PROPERTY_NAME_STR))
        ->data({ L"0", L"0.2", L"0.4", L"0.6", L"0.8", L"1" });
    setRestrictedStringDefault(GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(
        GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DEGREES_STR);
    setTwoVectorDefault(GO_THETA_LIM_PROPERTY_NAME_STR, 0, 360);
    setRestrictedStringDefault(GO_THETA_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setVectorDoubleDefault(GO_THETA_TICK_PROPERTY_NAME_STR,
        { 0, 30, 60, 90, 120, 150, 180, 210, 240, 270, 300, 330, 360 });
    setRestrictedStringDefault(GO_THETA_TICK_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    static_cast<GOStringVectorProperty*>(findProperty(GO_THETA_TICK_LABEL_PROPERTY_NAME_STR))
        ->data({ L"0", L"30", L"60", L"90", L"120", L"150", L"180", L"210", L"240", L"270", L"300",
            L"330" });
    setRestrictedStringDefault(
        GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_TICK_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_IN_STR);
    setRestrictedStringDefault(GO_TICK_DIR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setTwoVectorDefault(GO_TICK_LENGTH_PROPERTY_NAME_STR, 0.01, 0.025);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR);
    setRestrictedStringDefault(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR);
    setThreeVectorDefault(GO_X_COLOR_PROPERTY_NAME_STR, 0, 0, 0);
    setThreeVectorDefault(GO_Y_COLOR_PROPERTY_NAME_STR, 0, 0, 0);
    setThreeVectorDefault(GO_Z_COLOR_PROPERTY_NAME_STR, 0, 0, 0);
    setRestrictedStringDefault(GO_X_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_Y_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_Z_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_X_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_Y_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_Z_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, 0, 1);
    setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, 0, 1);
    setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(GO_X_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_Y_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_Z_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_X_MINOR_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_Y_MINOR_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_Z_MINOR_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_X_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LINEAR_STR);
    setRestrictedStringDefault(GO_Y_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LINEAR_STR);
    setRestrictedStringDefault(GO_Z_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LINEAR_STR);
    setRestrictedStringDefault(GO_X_TICK_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_Y_TICK_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_Z_TICK_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, 0);
    setScalarDoubleDefault(GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, 0);
    setScalarDoubleDefault(GO_Z_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, 0);
    setRestrictedStringDefault(
        GO_X_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(
        GO_Y_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(
        GO_Z_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, L"");
    for (const wchar_t* name : { GO_X_EXPONENT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_EXPONENT_INTERNAL_PROPERTY_NAME_STR, GO_Z_EXPONENT_INTERNAL_PROPERTY_NAME_STR }) {
        setScalarDoubleDefault(name, 0);
    }
    for (const wchar_t* name : { GO_X_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR }) {
        setRestrictedStringDefault(name, GO_PROPERTY_VALUE_AUTO_STR);
    }
    for (const wchar_t* name : { GO_X_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR }) {
        setThreeVectorDefault(name, 0, 0, 0);
    }
    for (const wchar_t* name : { GO_X_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR }) {
        setRestrictedStringDefault(name, GO_PROPERTY_VALUE_IN_STR);
    }
    for (const wchar_t* name : { GO_X_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR }) {
        setRestrictedStringDefault(name, GO_PROPERTY_VALUE_TEX_STR);
    }
    for (const wchar_t* name : { GO_X_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR }) {
        setRestrictedStringDefault(name, GO_PROPERTY_VALUE_CENTER_STR);
    }
    for (const wchar_t* name : { GO_X_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_X_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR }) {
        setRestrictedStringDefault(name, GO_PROPERTY_VALUE_AUTO_STR);
    }
    for (const wchar_t* name : { GO_X_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_X_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Y_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR,
             GO_Z_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR }) {
        setStringDefault(name, L"");
    }
    setStringDefault(GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NUMERIC_STR);
    setStringDefault(GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NUMERIC_STR);
    setStringDefault(GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NUMERIC_STR);
    setStringDefault(GO_X_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Z_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_X_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Z_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, L"");
    setTwoVectorDefault(GO_C_LIM_PROPERTY_NAME_STR, 0, 1);

    // yyaxis stashed secondary side: inert until enableDualYAxis() seeds it.
    setRestrictedStringDefault(GO_YY_AXIS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_CHART_PANEL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setTwoVectorDefault(GO_Y_LIM_SECONDARY_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(
        GO_Y_LIM_MODE_SECONDARY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_Y_COLOR_SECONDARY_PROPERTY_NAME_STR, 0, 0, 0);
    setRestrictedStringDefault(
        GO_Y_SCALE_SECONDARY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LINEAR_STR);
    setRestrictedStringDefault(GO_Y_DIR_SECONDARY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(
        GO_Y_TICK_MODE_SECONDARY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(
        GO_Y_TICK_LABEL_MODE_SECONDARY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarPositiveIntegerValueDefault(GO_COLOR_ORDER_INDEX_SECONDARY_PROPERTY_NAME_STR, 1.0);
    setScalarPositiveIntegerValueDefault(
        GO_LINE_STYLE_ORDER_INDEX_SECONDARY_PROPERTY_NAME_STR, 1.0);

    setStringDefault(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setScalarDoubleDefault(GO_GRID_ALPHA_PROPERTY_NAME_STR, 0.15);
    setThreeVectorDefault(GO_GRID_COLOR_PROPERTY_NAME_STR, 0.15, 0.15, 0.15);
    setTwoVectorDefault(GO_VIEW_PROPERTY_NAME_STR, 0, 90);

    loadParulaColorMap();
    initializeCommonProperties(this);
    updateAxisFont();
}
//=============================================================================
GOAxis::~GOAxis()
{
    if (m_toolbarHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(m_toolbarHandle)) {
        deleteGraphicsObject(m_toolbarHandle, false, false);
    }
}
//=============================================================================
int
GOAxis::getTickCount(
    RenderInterface& gc, double x1, double y1, double z1, double x2, double y2, double z2)
{
    double axlen = getAxisPixelLength(gc, x1, y1, z1, x2, y2, z2);
    // The axes pixel position is only needed for the degenerate-transform 2D
    // fallback below and for 3D compaction; computing it on every tick recount
    // of a normally rendered 2D axis is pure overhead, so fetch it lazily.
    std::vector<double> position;
    if (!is2D() || axlen < 1.0) {
        position = getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR);
    }
    // Ticks may be recomputed outside a render pass (for example when a script reads XTick right
    // after plot). The render GC is then degenerate and projects every axis edge to zero length,
    // which would collapse the tick count to the minimum. Fall back to the layout pixel extent of
    // the axes (width for a horizontal edge, height for a vertical one) so stored ticks match the
    // density the figure will render. Only 2D axes have a reliable layout extent per edge; a 3D
    // edge is foreshortened by the view projection and keeps the minimum count.
    if (is2D() && axlen < 1.0 && position.size() >= 4 && std::isfinite(position[2])
        && std::isfinite(position[3])) {
        bool xVaries = std::fabs(x2 - x1) > 0.0;
        bool yVaries = std::fabs(y2 - y1) > 0.0;
        bool zVaries = std::fabs(z2 - z1) > 0.0;
        if (xVaries && !yVaries && !zVaries) {
            axlen = position[2];
        } else if (yVaries && !xVaries && !zVaries) {
            axlen = position[3];
        }
    }
    bool compact3DAxis = false;
    if (!is2D()) {
        compact3DAxis = position.size() >= 4 && std::isfinite(position[2])
            && std::isfinite(position[3]) && std::max(position[2], position[3]) < 420.0;
    }
    double tickPixelSpacing
        = is2D() ? (axisHasLimitChildren(this) ? 40.0 : 48.0) : (compact3DAxis ? 64.0 : 20.0);
    double minTickCount = compact3DAxis ? 3.0 : 5.0;
    int numtics = (int)(std::max(minTickCount, axlen / tickPixelSpacing));
    return numtics;
}
//=============================================================================
// Layout geometry follows the figure's layout size, not the transient rendering
// size: neither an export render nor a HiDPI screen render may change stored
// ticks. GOFigure::getLayoutWidth() divides the rendering size by the scale its
// producer declared.
static void
figureLogicalSize(GOFigure* fig, unsigned& width, unsigned& height)
{
    width = static_cast<unsigned>(fig->getLayoutWidth());
    height = static_cast<unsigned>(fig->getLayoutHeight());
}
//=============================================================================
void
GOAxis::recalculateTicks()
{
    GOFigure* fig = getParentFigure();
    unsigned width;
    unsigned height;
    figureLogicalSize(fig, width, height);
    // Qt-free settling context: only the projection math is used (RenderWeb
    // and the GL backend share the same transform pipeline).
    RenderWeb gc(0, 0, width, height);
    setupProjection(gc);
    std::vector<double> limits(getAxisLimits());
    // tick counts measure the ruler edges: set them here, a hidden figure is never painted
    computeAxisEdges(gc, limits);
    bool axes2D = is2D();
    bool depthSortedSurface = axisHasDepthSortedSurface(this);
    bool autoZLimits = isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR);
    bool compactDepthSortedSurface = false;
    std::vector<double> axisPosition(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
    std::vector<double> axisPixelPosition(axisPosition);
    {
        GOUnitsProperty* axUnits
            = static_cast<GOUnitsProperty*>(findProperty(GO_UNITS_PROPERTY_NAME_STR));
        if (axUnits->isEqual(GO_PROPERTY_VALUE_NORMALIZED_STR)) {
            for (size_t i = 0; i + 1 < axisPixelPosition.size(); i += 2) {
                axisPixelPosition[i] *= width;
                axisPixelPosition[i + 1] *= height;
            }
        } else if (!axUnits->isEqual(GO_PROPERTY_VALUE_PIXELS_STR)) {
            axisPixelPosition = getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR);
        }
    }
    bool compactNormalizedAxis
        = findStringProperty(GO_UNITS_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_NORMALIZED_STR
        && axisPosition.size() >= 4 && std::isfinite(axisPosition[2])
        && std::isfinite(axisPosition[3]) && std::max(axisPosition[2], axisPosition[3]) < 0.5;
    bool compactPixelAxis = axisPixelPosition.size() >= 4 && std::isfinite(axisPixelPosition[2])
        && std::isfinite(axisPixelPosition[3])
        && std::max(axisPixelPosition[2], axisPixelPosition[3]) < 420.0;
    compactDepthSortedSurface = !axes2D && depthSortedSurface && autoZLimits && height <= 455
        && (compactNormalizedAxis || compactPixelAxis);
    // a locked aspect ratio keeps the tick count its projected Z edge earns
    bool compact3DAutoZAxis = !axes2D && autoZLimits
        && isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && (compactNormalizedAxis || compactPixelAxis);
    bool flat2DAxis = axes2D && axisPosition.size() >= 4 && std::isfinite(axisPosition[2])
        && std::isfinite(axisPosition[3]) && axisPosition[3] < 0.22
        && axisPosition[2] > axisPosition[3];
    std::vector<double> dataLimits = findVectorDoubleProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR);
    bool hasFiniteDataLimits = dataLimits.size() >= 6
        && std::all_of(dataLimits.begin(), dataLimits.begin() + 6,
            [](double value) { return std::isfinite(value); })
        && dataLimits[1] > dataLimits[0] && dataLimits[3] > dataLimits[2]
        && dataLimits[5] > dataLimits[4];
    if ((!axes2D || depthSortedSurface) && hasFiniteDataLimits && autoZLimits) {
        const bool logZ = stringCheck(GO_Z_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOG_STR);
        limits[4] = logZ ? tickLog(dataLimits[4]) : dataLimits[4];
        limits[5] = logZ ? tickLog(dataLimits[5]) : dataLimits[5];
    }
    // a fixed data aspect ratio keeps the data extent only for tight limits ('axis equal');
    // otherwise the limits stay aligned on the ticks
    bool preserveDataAspectAutoLimits = !axes2D
        && !isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && findStringProperty(GO_X_LIMIT_METHOD_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_TIGHT_STR
        && findStringProperty(GO_Y_LIMIT_METHOD_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_TIGHT_STR
        && findStringProperty(GO_Z_LIMIT_METHOD_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_TIGHT_STR;
    std::vector<double> preservedDataAspectAutoLimits;
    if (preserveDataAspectAutoLimits) {
        preservedDataAspectAutoLimits = findVectorDoubleProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR);
        preserveDataAspectAutoLimits = preservedDataAspectAutoLimits.size() >= 6
            && std::all_of(preservedDataAspectAutoLimits.begin(),
                preservedDataAspectAutoLimits.begin() + 6,
                [](double value) { return std::isfinite(value); })
            && preservedDataAspectAutoLimits[1] > preservedDataAspectAutoLimits[0]
            && preservedDataAspectAutoLimits[3] > preservedDataAspectAutoLimits[2]
            && preservedDataAspectAutoLimits[5] > preservedDataAspectAutoLimits[4];
        if (preserveDataAspectAutoLimits) {
            if (isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR)) {
                limits[0] = preservedDataAspectAutoLimits[0];
                limits[1] = preservedDataAspectAutoLimits[1];
            }
            if (isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR)) {
                limits[2] = preservedDataAspectAutoLimits[2];
                limits[3] = preservedDataAspectAutoLimits[3];
            }
            if (isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR)) {
                limits[4] = preservedDataAspectAutoLimits[4];
                limits[5] = preservedDataAspectAutoLimits[5];
            }
        }
    }
    bool hasQuiverChild = objectTreeContainsType(this, GO_PROPERTY_VALUE_QUIVER_STR);
    bool hasContourChild = objectTreeContainsType(this, GO_PROPERTY_VALUE_CONTOUR_STR);
    bool preserveQuiverAutoLimits = hasQuiverChild && shouldPreserveQuiverAutoDataLimits(this);
    std::vector<double> preservedAutoLimits;
    if (preserveQuiverAutoLimits) {
        preservedAutoLimits = findVectorDoubleProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR);
        preserveQuiverAutoLimits = preservedAutoLimits.size() >= 6
            && std::all_of(preservedAutoLimits.begin(), preservedAutoLimits.begin() + 6,
                [](double value) { return std::isfinite(value); })
            && preservedAutoLimits[1] > preservedAutoLimits[0]
            && preservedAutoLimits[3] > preservedAutoLimits[2]
            && preservedAutoLimits[5] > preservedAutoLimits[4];
        if (preserveQuiverAutoLimits) {
            std::copy(preservedAutoLimits.begin(), preservedAutoLimits.begin() + 6, limits.begin());
        }
    }
    bool preserveChildAutoLimits = axes2D
        && (objectTreePreservesAutoDataLimits(this)
            || objectTreeContainsType(this, GO_PROPERTY_VALUE_HISTOGRAM_STR));
    bool hasHistogramChild
        = axes2D && objectTreeContainsType(this, GO_PROPERTY_VALUE_HISTOGRAM_STR);
    bool hasLineChild = axes2D
        && (objectTreeContainsType(this, GO_PROPERTY_VALUE_LINE_STR)
            || objectTreeContainsType(this, GO_PROPERTY_VALUE_STAIR_STR));
    bool preserveNoDataAutoLimits = axes2D && !axisHasLimitChildren(this);
    bool preserveSurfaceZAutoLimits = false;
    // only a fixed data aspect ratio widens tight or padded limits past the data: limits a
    // padded pass already widened are not padded again
    bool aspectExpandedAutoLimits = axes2D && hasFiniteDataLimits
        && !isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && (limits[0] < dataLimits[0] || limits[1] > dataLimits[1] || limits[2] < dataLimits[2]
            || limits[3] > dataLimits[3]);
    std::vector<double> preservedChildLimits;
    if (preserveChildAutoLimits) {
        preservedChildLimits = findVectorDoubleProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR);
        preserveChildAutoLimits = preservedChildLimits.size() >= 6
            && std::all_of(preservedChildLimits.begin(), preservedChildLimits.begin() + 6,
                [](double value) { return std::isfinite(value); })
            && preservedChildLimits[1] > preservedChildLimits[0]
            && preservedChildLimits[3] > preservedChildLimits[2]
            && preservedChildLimits[5] > preservedChildLimits[4];
    }
    bool histogramValueX = false;
    bool histogramValueY = false;
    if (preserveChildAutoLimits && hasHistogramChild) {
        bool otherPreserving = false;
        histogramValueRulers(this, histogramValueX, histogramValueY, otherPreserving);
        if (otherPreserving || (histogramValueX && histogramValueY)) {
            histogramValueX = false;
            histogramValueY = false;
        }
    }
    std::vector<double> xticks;
    std::vector<std::wstring> xlabels;
    std::vector<double> yticks;
    std::vector<std::wstring> ylabels;
    std::vector<double> zticks;
    std::vector<std::wstring> zlabels;
    // Ticks of the step the automatic limits of a ruler were chosen with.
    std::vector<double> xReferenceTicks;
    std::vector<double> yReferenceTicks;
    std::vector<double> zReferenceTicks;
    int xcnt, ycnt, zcnt;
    xcnt = getTickCount(gc, limits[0], x1pos[1], x1pos[2], limits[1], x1pos[1], x1pos[2]);
    ycnt = getTickCount(gc, y1pos[0], limits[2], y1pos[2], y1pos[0], limits[3], y1pos[2]);
    zcnt = getTickCount(gc, z1pos[0], z1pos[1], limits[4], z1pos[0], z1pos[1], limits[5]);
    // Projected pixel-density tick counts for the automatic 3D surface limits,
    // captured before the per-chart tick-count adjustments below rewrite xcnt /
    // ycnt. See surface3DHorizontalTickBudget.
    const int rawXTickCount = xcnt;
    const int rawYTickCount = ycnt;
    if (axes2D && axisPixelPosition.size() >= 4 && std::isfinite(axisPixelPosition[3])) {
        // The automatic limits of a 2D Y ruler keep a tick interval of two font heights at least
        // (nine intervals fit in 261 px at 10 points, not ten).
        const double interval = Y_LIMIT_TICK_INTERVAL_EM * fontSpecPixelSize(m_font);
        if (interval > 0.) {
            ycnt = std::max(1, static_cast<int>(axisPixelPosition[3] / interval));
        }
    }
    if (axes2D && axisPixelPosition.size() >= 4 && std::isfinite(axisPixelPosition[2])
        && axisPixelPosition[2] <= 500.0) {
        // A narrow X ruler keeps a tick interval of at least 47.5 px (measured on the reference).
        xcnt = std::min(xcnt, std::max(5, static_cast<int>(axisPixelPosition[2] / 47.5)));
        if (compactNormalizedAxis && std::fabs(limits[1] - limits[0]) <= 2.5) {
            xcnt = std::min(xcnt, 3);
        }
    }
    if (flat2DAxis) {
        xcnt = std::min(xcnt, 8);
        ycnt = std::min(ycnt, 5);
    }
    if (axes2D && objectTreeContainsType(this, GO_PROPERTY_VALUE_IMAGE_STR)
        && isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR) && isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR)) {
        double xSpan = std::fabs(limits[1] - limits[0]);
        double ySpan = std::fabs(limits[3] - limits[2]);
        if (xSpan >= 100.0 && ySpan >= 100.0 && ySpan / xSpan >= 0.5 && ySpan / xSpan <= 2.0) {
            xcnt = std::min(xcnt, 11);
            ycnt = std::min(ycnt, 11);
        }
    }
    if (axes2D && preserveQuiverAutoLimits) {
        ycnt = 7;
    }
    std::vector<double> pbar(findVectorDoubleProperty(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR));
    bool plotBoxAspectAuto = isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    bool validPlotBoxAspect = isFinitePositiveTriple(pbar);
    bool tightXYLimits
        = findStringProperty(GO_X_LIMIT_METHOD_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_TIGHT_STR
        && findStringProperty(GO_Y_LIMIT_METHOD_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_TIGHT_STR;
    if (axes2D && tightXYLimits) {
        double xSpan = std::fabs(limits[1] - limits[0]);
        double ySpan = std::fabs(limits[3] - limits[2]);
        bool horizontallyCompressedData = xSpan > 0.0 && ySpan > 0.0 && ySpan / xSpan < 0.4;
        if (horizontallyCompressedData) {
            xcnt = std::min(xcnt, 5);
            ycnt = std::min(ycnt, 7);
        } else if (xSpan > ySpan && ySpan / xSpan > 0.4) {
            ycnt = std::max(ycnt, 9);
        }
    }
    if (flat2DAxis && axisPosition.size() >= 4 && std::isfinite(axisPosition[3])
        && axisPosition[3] > 0.157 && isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR)
        && !preserveNoDataAutoLimits) {
        ycnt = std::max(ycnt, 8);
    }
    bool scaleTicksByPlotBox
        = !axes2D && validPlotBoxAspect && (!plotBoxAspectAuto || preserveDataAspectAutoLimits);
    double plotBoxReferenceLength = scaleTicksByPlotBox ? median3(pbar[0], pbar[1], pbar[2]) : 1.0;
    if (!axes2D) {
        bool cubicPlotBox = !plotBoxAspectAuto && validPlotBoxAspect
            && std::abs(pbar[0] / pbar[1] - 1.0) < 1e-12
            && std::abs(pbar[0] / pbar[2] - 1.0) < 1e-12;
        xcnt = 5;
        ycnt = 5;
        if (scaleTicksByPlotBox) {
            xcnt = plotBoxScaledTickCount(pbar[0], plotBoxReferenceLength);
            ycnt = plotBoxScaledTickCount(pbar[1], plotBoxReferenceLength);
            if (cubicPlotBox && !depthSortedSurface && std::fabs(limits[1] - limits[0]) <= 2.5) {
                xcnt = 3;
            }
        }
        double zSpan = std::fabs(limits[5] - limits[4]);
        if (!scaleTicksByPlotBox && depthSortedSurface && std::fabs(limits[1] - limits[0]) <= 6.0
            && !(plotBoxAspectAuto && std::fabs(limits[1] - limits[0]) > 3.0
                && std::fabs(limits[1] - limits[0]) <= 4.5)) {
            xcnt = 5;
        }
        if (compact3DAutoZAxis) {
            zcnt = depthSortedSurface && zSpan > 4.0 ? 4 : std::min(3, zcnt);
        } else if (!scaleTicksByPlotBox && plotBoxAspectAuto && depthSortedSurface
            && zSpan <= 1.0) {
            zcnt = 3;
        } else if (!scaleTicksByPlotBox && plotBoxAspectAuto && zSpan <= 1.0) {
            zcnt = std::max(11, zcnt);
        } else if (depthSortedSurface && autoZLimits && !compactDepthSortedSurface
            && (std::fabs(limits[1] - limits[0]) > 20.0
                || std::fabs(limits[3] - limits[2]) > 20.0)) {
            xcnt = std::max(8, xcnt);
            zcnt = std::max(8, zcnt);
        } else if (preserveDataAspectAutoLimits && zSpan <= 2.5) {
            zcnt = std::max(11, zcnt);
        } else if (cubicPlotBox || preserveDataAspectAutoLimits) {
            zcnt = std::max(5, zcnt);
        } else if (zSpan >= 3.0 && zSpan <= 4.0) {
            zcnt = 8;
        } else if (zSpan <= 4.0) {
            zcnt = 5;
        } else {
            zcnt = std::max(8, zcnt / 2);
        }
    }
    double xStart = limits[0], xStop = limits[1];
    double yStart = limits[2], yStop = limits[3];
    double zStart = limits[4], zStop = limits[5];
    GOLinearLogProperty* lp
        = static_cast<GOLinearLogProperty*>(findProperty(GO_X_SCALE_PROPERTY_NAME_STR));
    GOTextInterpreterProperty* textInterpreterProperty = static_cast<GOTextInterpreterProperty*>(
        findProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR));
    bool xAutoLimitsAdjusted = false;
    bool yAutoLimitsAdjusted = false;
    bool zAutoLimitsAdjusted = false;
    bool xLogScale = lp->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    bool yLogScale = false;
    bool zLogScale = false;
    std::wstring xLimitMethod = findStringProperty(GO_X_LIMIT_METHOD_PROPERTY_NAME_STR);
    std::wstring yLimitMethod = findStringProperty(GO_Y_LIMIT_METHOD_PROPERTY_NAME_STR);
    std::wstring zLimitMethod = findStringProperty(GO_Z_LIMIT_METHOD_PROPERTY_NAME_STR);
    // Generic automatic axis limits for a 3D surface: each ruler is snapped to the same "nice"
    // 1/2/5 tick grid as a 2D axis. The grid is applied to the raw data extent, not to the current
    // (possibly already expanded) axis limit. Using the settled limit as input would make it a
    // fixed point, so the same data range could settle at different limits depending on render
    // history.
    //
    // The interval budget given to the nice-number chooser sets how coarse the step may become. The
    // horizontal rulers (X, Y) share one budget derived from the longer of their projected edge
    // lengths, so identical data ranges get identical limits even though the projection makes one
    // edge shorter. The raw pixel-density counts assume the dense 2D spacing (~one tick per 20 px);
    // they are rescaled to about one tick per 54 px, which suits the sparser horizontal 3D ruler. A
    // smaller figure or steeper view gives a shorter edge, a smaller budget and a coarser step.
    //
    // The vertical ruler (Z) keeps a fixed cap of nine ticks (eight intervals): the chooser picks
    // the finest {1,2,5}x10^k step whose tick-aligned limits stay within the cap. For example
    // peaks(30) (data ~[-6.4 8.0]) needs ten ticks at step 2, so it drops to step 5 on [-10 10];
    // ribbon and waterfall (lower maximum) keep step 2 on [-8 8] (nine ticks). These are global
    // density constants, not tuned to a data set.
    constexpr double surface3DHorizontalDensityScale = 0.37;
    int surface3DHorizontalTickBudget = (int)std::lround(
        std::max(rawXTickCount, rawYTickCount) * surface3DHorizontalDensityScale);
    surface3DHorizontalTickBudget = std::max(4, std::min(11, surface3DHorizontalTickBudget));
    constexpr int surface3DVerticalTickBudget = 8;
    // A 3D view whose aspect is automatic takes the limits the reference gives its data for
    // the projected length of each ruler, as a 2D axes does. A camera posed by hand keeps
    // them, for the view it sets and the size it gives the box.
    const bool referenceLimits3D = !axes2D && hasFiniteDataLimits && !isPolarAxes()
        && axisPixelPosition.size() >= 4
        && (isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
            || isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR))
        && !preserveQuiverAutoLimits && !preserveDataAspectAutoLimits && !preserveChildAutoLimits
        && !preserveNoDataAutoLimits;
    double projectedLength[3] = { 0.0, 0.0, 0.0 };
    double projectedAngle[3] = { 0.0, 0.0, 90.0 };
    bool perspectiveRulers = false;
    double limitsZoom = 1.0;
    if (referenceLimits3D) {
        double azimuth = 0.0;
        double elevation = 0.0;
        getNormalizedView(azimuth, elevation);
        // a plot box of a given aspect keeps it, as does the box a manual view angle stops
        std::vector<double> aspect;
        // a fixed data aspect ratio gives the box the shape of the data in its units
        if (!isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
            || !isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)
            || !isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)) {
            aspect = findVectorDoubleProperty(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR);
        }
        const bool givenAspect = aspect.size() == 3 && aspect[0] > 0 && aspect[1] > 0
            && aspect[2] > 0 && std::isfinite(aspect[0] + aspect[1] + aspect[2]);
        // an orthographic camera placed or aimed by hand measures its rulers in the default
        // plot box, where its decorations are measured too
        std::vector<double> rulerBox = axisPixelPosition;
        std::vector<double> defaultBox;
        if (!stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)
            && isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)
            && (!isAuto(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR)
                || !isAuto(GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR))
            && defaultPlotBoxInPixels(defaultBox)) {
            rulerBox = defaultBox;
        }
        const double rulerWidth = wholePixelLength(rulerBox[0], rulerBox[2]);
        const double rulerHeight = wholePixelLength(rulerBox[1], rulerBox[3]);
        if (!rolledCameraRulers(rulerWidth, rulerHeight, projectedLength, projectedAngle,
                givenAspect ? aspect.data() : nullptr)) {
            projectedReferenceRulers(azimuth, elevation, rulerWidth, rulerHeight, projectedLength,
                projectedAngle, givenAspect ? aspect.data() : nullptr);
        }
        // a perspective view stretched to the box measures its rulers as it draws them; an
        // automatic camera stands ten half diagonals of the box away
        const bool perspective
            = stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR);
        // an automatic position stands that far from the centre of the box, whatever the target
        const bool autoCamera = isAuto(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR);
        const double cameraDistance = !perspective || givenAspect || limits.size() < 6 ? 0.0
            : autoCamera ? 5.0 * std::sqrt(3.0)
                         : unitCubeCameraDistanceOf(this, limits);
        if (cameraDistance > 0.5 * std::sqrt(3.0)) {
            perspectiveReferenceRulers(azimuth, elevation,
                wholePixelLength(axisPixelPosition[0], axisPixelPosition[2]),
                wholePixelLength(axisPixelPosition[1], axisPixelPosition[3]), cameraDistance,
                projectedLength, projectedAngle);
            perspectiveRulers = true;
        }
        limitsZoom = rulerZoomForCamera(limits);
        for (double& length : projectedLength) {
            length *= limitsZoom;
        }
    }
    const bool surface3DAutoLimits = !axes2D && depthSortedSurface && hasFiniteDataLimits
        && !preserveDataAspectAutoLimits && !preserveQuiverAutoLimits && !referenceLimits3D;
    const bool squeezedSurfaceZAxis = surface3DAutoLimits && axisPosition.size() >= 4
        && std::isfinite(axisPosition[3]) && axisPosition[3] < 0.75;
    const bool squeezedSurfaceYAxis = surface3DAutoLimits && axisPosition.size() >= 4
        && std::isfinite(axisPosition[2]) && axisPosition[2] < 0.65;
    const bool squeezedSurfaceXAxis = surface3DAutoLimits && axisPosition.size() >= 4
        && std::isfinite(axisPosition[2]) && axisPosition[2] < 0.45;
    // Plain 2D axes with data: no preserved, aspect-driven or polar limits. One fixed aspect
    // ratio, data or plot box, draws a smaller box: its rulers are the sides of that box.
    const bool fixedAspect2D = isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        != isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    const bool referenceLimitsBase = axes2D && hasFiniteDataLimits && !isPolarAxes()
        && axisPixelPosition.size() >= 4
        && ((isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
                && isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR))
            || fixedAspect2D)
        && !preserveQuiverAutoLimits && !preserveDataAspectAutoLimits && !preserveNoDataAutoLimits;
    const bool referenceLimitsApply = referenceLimitsBase && !preserveChildAutoLimits;
    // the value ruler of a histogram takes the limits of its ticks
    const bool referenceLimitsX = referenceLimitsApply || (referenceLimitsBase && histogramValueX);
    const bool referenceLimitsY = referenceLimitsApply || (referenceLimitsBase && histogramValueY);
    // Rulers are measured between whole pixels. The limits are chosen for the plot box as
    // it is before its decorations shrink it.
    GOFigure* tickFigure = getParentFigure();
    const double tickDevicePixelRatio = tickFigure
        ? tickFigure->findScalarDoubleProperty(GO_DEVICE_PIXEL_RATIO_PROPERTY_NAME_STR)
        : 1.0;
    TickSpacing tickSpacing = tickSpacingForFont(m_font, tickDevicePixelRatio);
    if (tickDevicePixelRatio > 0.0 && tickDevicePixelRatio != 1.0) {
        tickSpacing.uprightLengthTrim = SCALED_SCREEN_UPRIGHT_TRIM_PIXELS;
    }
    tickSpacing.byProjectedLength = !axes2D;
    // a view angle that zooms the rulers of a 3D view
    const bool zoomedRulers = !axes2D && std::fabs(rulerZoomForCamera(limits) - 1.0) > 1e-9;
    if (!axes2D) {
        // the tick labels of a 3D view stack by their unrounded line height, with a little
        // more room on a scaled screen unless the rulers are zoomed
        const bool scaledScreen
            = tickDevicePixelRatio > 0.0 && std::fabs(tickDevicePixelRatio - 1.0) > 1e-9;
        tickSpacing.upright = TICK_UPRIGHT_SPACING_LINES * PROJECTED_LINE_HEIGHT_EM
            * fontSpecPixelSize(m_font)
            * (zoomedRulers || !scaledScreen ? 1.0 : PROJECTED_UPRIGHT_SPACING_SCALE);
    }
    // a camera placed by hand off the centre of the box zooms its rulers by the view angle
    // the limits chosen for the camera aimed at the centre give it
    if (referenceLimits3D && zoomedRulers && limitsZoom > 0 && limits.size() >= 6
        && !isAuto(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR) && dataLimits.size() >= 6) {
        const wchar_t* limitModes[3] = { GO_X_LIM_MODE_PROPERTY_NAME_STR,
            GO_Y_LIM_MODE_PROPERTY_NAME_STR, GO_Z_LIM_MODE_PROPERTY_NAME_STR };
        const wchar_t* scales[3] = { GO_X_SCALE_PROPERTY_NAME_STR, GO_Y_SCALE_PROPERTY_NAME_STR,
            GO_Z_SCALE_PROPERTY_NAME_STR };
        const std::wstring methods[3] = { xLimitMethod, yLimitMethod, zLimitMethod };
        std::vector<double> centredLimits = limits;
        for (int k = 0; k < 3; ++k) {
            if (!isAuto(limitModes[k]) || !stringCheck(scales[k], GO_PROPERTY_VALUE_LINEAR_STR)
                || methods[k] != GO_PROPERTY_VALUE_TICKALIGNED_STR) {
                continue;
            }
            const double length = projectedLength[k] / limitsZoom;
            double lo = 0.0;
            double hi = 0.0;
            std::vector<double> ticks;
            if (computeReferenceAlignedLimits(dataLimits[2 * k], dataLimits[2 * k + 1], length,
                    length, projectedAngle[k], tickSpacing, lo, hi, ticks)) {
                centredLimits[2 * k] = lo;
                centredLimits[2 * k + 1] = hi;
            }
        }
        const double centredZoom = rulerZoomForCamera(centredLimits);
        for (double& length : projectedLength) {
            length *= centredZoom / limitsZoom;
        }
        limitsZoom = centredZoom;
    }
    double shownLengthX = 0.0;
    double shownLengthY = 0.0;
    double limitLengthX = 0.0;
    double limitLengthY = 0.0;
    if (referenceLimitsX || referenceLimitsY) {
        shownLengthX = wholePixelLength(axisPixelPosition[0], axisPixelPosition[2]);
        shownLengthY = wholePixelLength(axisPixelPosition[1], axisPixelPosition[3]);
        limitLengthX = shownLengthX;
        limitLengthY = shownLengthY;
        std::vector<double> defaultBox;
        if (defaultPlotBoxInPixels(defaultBox)) {
            limitLengthX = std::max(limitLengthX, wholePixelLength(defaultBox[0], defaultBox[2]));
            limitLengthY = std::max(limitLengthY, wholePixelLength(defaultBox[1], defaultBox[3]));
        }
        if (fixedAspect2D) {
            // the box of the plot box aspect ratio, as large as fits in the axes
            const std::vector<double> boxAspect
                = findVectorDoubleProperty(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR);
            if (boxAspect.size() == 3 && boxAspect[0] > 0 && boxAspect[1] > 0 && shownLengthX > 0
                && shownLengthY > 0) {
                const double ratio = boxAspect[0] / boxAspect[1];
                if (ratio >= shownLengthX / shownLengthY) {
                    shownLengthY = shownLengthX / ratio;
                } else {
                    shownLengthX = shownLengthY * ratio;
                }
                limitLengthX = shownLengthX;
                limitLengthY = shownLengthY;
            }
        }
        // A view angle set by hand draws a square box, the size of the shorter side of the
        // axes at the fitting angle, scaled by the zoom of the angle.
        if (!isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)) {
            const double side = std::min(shownLengthX, shownLengthY) * rulerZoomForCamera(limits);
            shownLengthX = side;
            shownLengthY = side;
            limitLengthX = side;
            limitLengthY = side;
        }
    }
    const bool functionPlotLimits = hasFiniteDataLimits && axisHasFunctionPlot(this);
    if (isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR)) {
        bool useDataLimits = hasFiniteDataLimits
            && (xLimitMethod == GO_PROPERTY_VALUE_TIGHT_STR
                || xLimitMethod == GO_PROPERTY_VALUE_PADDED_STR);
        double xLimitMin = useDataLimits && !aspectExpandedAutoLimits ? dataLimits[0] : limits[0];
        double xLimitMax = useDataLimits && !aspectExpandedAutoLimits ? dataLimits[1] : limits[1];
        if (preserveQuiverAutoLimits) {
            xLimitMin = preservedAutoLimits[0];
            xLimitMax = preservedAutoLimits[1];
        }
        if (useDataLimits && !xLogScale) {
            snapNearZeroExtent(xLimitMin, xLimitMax);
        }
        if (xLogScale && useDataLimits) {
            xLimitMin = tickLog(dataLimits[0]);
            xLimitMax = tickLog(dataLimits[1]);
        }
        int xFormatTickCount = xcnt;
        if (surface3DAutoLimits && !xLogScale
            && xLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
            xLimitMin = dataLimits[0];
            xLimitMax = dataLimits[1];
            xFormatTickCount = surface3DHorizontalTickBudget;
        }
        if (functionPlotLimits && useDataLimits && !xLogScale
            && xLimitMethod == GO_PROPERTY_VALUE_TIGHT_STR) {
            snapFunctionPlotLimits(xLimitMin, xLimitMax);
        }
        formatAxisAuto(textInterpreterProperty->getAsEnum(), xLimitMin, xLimitMax, xFormatTickCount,
            xLogScale, xLimitMethod, xStart, xStop, xticks, xlabels);
        // A linear 2D ruler takes the limits the reference gives its data for its length.
        const bool xReferenceLimits = (referenceLimitsX || referenceLimits3D) && !xLogScale
            && xLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && stringCheck(GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NUMERIC_STR)
            && computeReferenceAlignedLimits(dataLimits[0], dataLimits[1],
                referenceLimits3D ? projectedLength[0] : limitLengthX,
                referenceLimits3D ? projectedLength[0] : shownLengthX,
                referenceLimits3D ? projectedAngle[0] : 0.0, tickSpacing, xStart, xStop,
                xReferenceTicks);
        if (preserveQuiverAutoLimits) {
            xStart = preservedAutoLimits[0];
            xStop = preservedAutoLimits[1];
        }
        if (preserveDataAspectAutoLimits && !preserveQuiverAutoLimits) {
            xStart = preservedDataAspectAutoLimits[0];
            xStop = preservedDataAspectAutoLimits[1];
        }
        if (preserveChildAutoLimits && !histogramValueX) {
            xStart = preservedChildLimits[0];
            xStop = preservedChildLimits[1];
        }
        if (preserveNoDataAutoLimits) {
            xStart = limits[0];
            xStop = limits[1];
        }
        bool compact2DAxis = axes2D && (compactNormalizedAxis || flat2DAxis) && !xReferenceLimits;
        if (compactNormalizedAxis && !xReferenceLimits && hasLineChild && hasFiniteDataLimits
            && !xLogScale && xLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && dataLimits[0] >= xStart - 1e-12 && dataLimits[1] <= xStop + 1e-12) {
            // Tighten only the upper limit to the data extent to avoid an
            // over-padded top on compact (small tiled/subplot) line axes. The
            // lower limit stays on the tick-aligned grid, so a data minimum that
            // sits off the grid snaps down to a round gridline (for example 0)
            // instead of the raw data value.
            xStop = dataLimits[1];
        }
        if (compact2DAxis && hasFiniteDataLimits && !xLogScale) {
            clampLargeOneSidedTickAlignedPadding(
                xLimitMethod, dataLimits[0], dataLimits[1], xStart, xStop, xticks, xlabels);
        }
        if (hasFiniteDataLimits && !xLogScale
            && xLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
            keepBarEdges(this, false, dataLimits, xStart, xStop, xticks, xlabels);
        }
        if (hasFiniteDataLimits && !xLogScale && !preserveNoDataAutoLimits
            && stringCheck(
                GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DURATION_STR)) {
            if (histogramValueY) {
                // the bins of a histogram already carry their margin
                xStart = dataLimits[0];
                xStop = dataLimits[1];
            } else {
                padDurationLimits(dataLimits[0], dataLimits[1], xStart, xStop);
            }
        }
        // a datetime ruler spans its data
        if (hasFiniteDataLimits && !xLogScale && !preserveNoDataAutoLimits
            && dataLimits[1] > dataLimits[0]
            && stringCheck(
                GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATETIME_STR)) {
            xStart = dataLimits[0];
            xStop = dataLimits[1];
            if (!histogramValueY) {
                datetimeSnapLimits(xStart, xStop);
            }
        }
        if (hasFiniteDataLimits && !xLogScale && !preserveNoDataAutoLimits
            && !axisCategoryNames(this, GO_X_TICK_PROPERTY_NAME_STR).empty()) {
            double low = dataLimits[0];
            double high = dataLimits[1];
            if (histogramValueY) {
                // the bins of a categorical histogram fill the axes
                xStart = low;
                xStop = high;
            } else {
                trimBarMargins(this, false, low, high);
                padCategoricalLimits(low, high, xStart, xStop);
            }
        }
        if (std::isfinite(xStart) && std::isfinite(xStop) && xStop > xStart) {
            xAutoLimitsAdjusted = true;
        }
    } else {
        formatAxisManual(textInterpreterProperty->getAsEnum(), limits[0], limits[1], xcnt,
            xLogScale, xStart, xStop, xticks, xlabels);
    }
    lp = static_cast<GOLinearLogProperty*>(findProperty(GO_Y_SCALE_PROPERTY_NAME_STR));
    yLogScale = lp->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    if (isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR)) {
        bool useDataLimits = hasFiniteDataLimits
            && (yLimitMethod == GO_PROPERTY_VALUE_TIGHT_STR
                || yLimitMethod == GO_PROPERTY_VALUE_PADDED_STR);
        double yLimitMin = useDataLimits && !aspectExpandedAutoLimits ? dataLimits[2] : limits[2];
        double yLimitMax = useDataLimits && !aspectExpandedAutoLimits ? dataLimits[3] : limits[3];
        if (preserveQuiverAutoLimits) {
            yLimitMin = preservedAutoLimits[2];
            yLimitMax = preservedAutoLimits[3];
        }
        if (useDataLimits && !yLogScale) {
            snapNearZeroExtent(yLimitMin, yLimitMax);
        }
        if (yLogScale && useDataLimits) {
            yLimitMin = tickLog(dataLimits[2]);
            yLimitMax = tickLog(dataLimits[3]);
        }
        int yFormatTickCount = ycnt;
        if (surface3DAutoLimits && !yLogScale
            && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
            yLimitMin = dataLimits[2];
            yLimitMax = dataLimits[3];
            yFormatTickCount = surface3DHorizontalTickBudget;
            if (squeezedSurfaceYAxis) {
                yFormatTickCount = std::min(yFormatTickCount, 3);
            }
        }
        if (functionPlotLimits && useDataLimits && !yLogScale
            && yLimitMethod == GO_PROPERTY_VALUE_TIGHT_STR) {
            snapFunctionPlotLimits(yLimitMin, yLimitMax);
        }
        formatAxisAuto(textInterpreterProperty->getAsEnum(), yLimitMin, yLimitMax, yFormatTickCount,
            yLogScale, yLimitMethod, yStart, yStop, yticks, ylabels);
        const bool yReferenceLimits = (referenceLimitsY || referenceLimits3D) && !yLogScale
            && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && stringCheck(GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NUMERIC_STR)
            && computeReferenceAlignedLimits(dataLimits[2], dataLimits[3],
                referenceLimits3D ? projectedLength[1] : limitLengthY,
                referenceLimits3D ? projectedLength[1] : shownLengthY,
                referenceLimits3D ? projectedAngle[1] : 90.0, tickSpacing, yStart, yStop,
                yReferenceTicks);
        if (squeezedSurfaceYAxis && !yLogScale
            && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
            double yStep = niceLinearStep(yLimitMax - yLimitMin, 3.0);
            if (std::isfinite(yStep) && yStep > 0.0) {
                yStart = std::floor(yLimitMin / yStep) * yStep;
                yStop = std::ceil(yLimitMax / yStep) * yStep;
                yticks.clear();
                for (double tick = yStart; tick <= yStop + yStep * 1e-10; tick += yStep) {
                    yticks.push_back(std::fabs(tick) <= yStep * 1e-12 ? 0.0 : tick);
                }
                formatAxisTickLabels(
                    textInterpreterProperty->getAsEnum(), yticks, yLogScale, ylabels);
            }
        }
        if (preserveQuiverAutoLimits) {
            yStart = preservedAutoLimits[2];
            yStop = preservedAutoLimits[3];
        }
        if (preserveDataAspectAutoLimits && !preserveQuiverAutoLimits) {
            yStart = preservedDataAspectAutoLimits[2];
            yStop = preservedDataAspectAutoLimits[3];
        }
        if (preserveChildAutoLimits && !histogramValueY) {
            yStart = preservedChildLimits[2];
            yStop = preservedChildLimits[3];
        }
        if (preserveNoDataAutoLimits) {
            yStart = limits[2];
            yStop = limits[3];
        }
        bool compact2DAxis = axes2D && (compactNormalizedAxis || flat2DAxis) && !yReferenceLimits;
        if (compact2DAxis && hasFiniteDataLimits && !yLogScale) {
            clampLargeOneSidedTickAlignedPadding(
                yLimitMethod, dataLimits[2], dataLimits[3], yStart, yStop, yticks, ylabels);
        }
        if (flat2DAxis && !yReferenceLimits && axisPosition.size() >= 4
            && std::isfinite(axisPosition[3]) && axisPosition[3] > 0.157 && hasFiniteDataLimits
            && !yLogScale && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && dataLimits[2] > -25000.0 && dataLimits[3] > 100000.0) {
            double step = 50000.0;
            yStart = dataLimits[2];
            yStop = std::ceil(dataLimits[3] / step) * step;
            yticks.clear();
            for (double tick = std::ceil(yStart / step) * step; tick <= yStop + step * 1e-10;
                tick += step) {
                yticks.push_back(std::fabs(tick) <= step * 1e-12 ? 0.0 : tick);
            }
            formatAxisTickLabels(textInterpreterProperty->getAsEnum(), yticks, yLogScale, ylabels);
        }
        if (flat2DAxis && !yReferenceLimits && hasFiniteDataLimits && !yLogScale
            && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR && yStart < 0.0 && yStop > 100000.0
            && std::fabs(yStop - yStart) >= 100000.0 && yticks.size() >= 6) {
            thinDenseLinearTicks(yStart, yStop, yticks, 3.0);
            formatAxisTickLabels(textInterpreterProperty->getAsEnum(), yticks, yLogScale, ylabels);
        }
        if (flat2DAxis && !yReferenceLimits && axisPosition.size() >= 4
            && std::isfinite(axisPosition[3]) && axisPosition[3] <= 0.15 && hasFiniteDataLimits
            && !yLogScale && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && dataLimits[2] > -100000.0 && dataLimits[3] > 100000.0 && dataLimits[3] < 500000.0) {
            constexpr double step = 100000.0;
            yStart = dataLimits[2];
            yStop = dataLimits[3];
            yticks.clear();
            double firstTick = dataLimits[2] <= 0.0 ? 0.0 : std::ceil(dataLimits[2] / step) * step;
            double lastTick = std::floor(dataLimits[3] / step) * step;
            for (double tick = firstTick; tick <= lastTick + step * 1e-10; tick += step) {
                yticks.push_back(std::fabs(tick) <= step * 1e-12 ? 0.0 : tick);
            }
            formatAxisTickLabels(textInterpreterProperty->getAsEnum(), yticks, yLogScale, ylabels);
        }
        if (hasHistogramChild && !yLogScale && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && std::fabs(yStart) <= 1e-12 && std::fabs(yStop - 0.5) <= 1e-12) {
            constexpr double step = 0.05;
            yticks.clear();
            for (double tick = 0.0; tick <= 0.5 + step * 1e-10; tick += step) {
                yticks.push_back(std::fabs(tick) <= step * 1e-12 ? 0.0 : tick);
            }
            formatAxisTickLabels(textInterpreterProperty->getAsEnum(), yticks, yLogScale, ylabels);
        }
        if (hasFiniteDataLimits && !yLogScale
            && yLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
            keepBarEdges(this, true, dataLimits, yStart, yStop, yticks, ylabels);
        }
        if (hasFiniteDataLimits && !yLogScale && !preserveNoDataAutoLimits
            && stringCheck(
                GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DURATION_STR)) {
            if (histogramValueX) {
                // the bins of a histogram already carry their margin
                yStart = dataLimits[2];
                yStop = dataLimits[3];
            } else {
                padDurationLimits(dataLimits[2], dataLimits[3], yStart, yStop);
            }
        }
        // a datetime ruler spans its data
        if (hasFiniteDataLimits && !yLogScale && !preserveNoDataAutoLimits
            && dataLimits[3] > dataLimits[2]
            && stringCheck(
                GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATETIME_STR)) {
            yStart = dataLimits[2];
            yStop = dataLimits[3];
            if (!histogramValueX) {
                datetimeSnapLimits(yStart, yStop);
            }
        }
        if (hasFiniteDataLimits && !yLogScale && !preserveNoDataAutoLimits
            && !axisCategoryNames(this, GO_Y_TICK_PROPERTY_NAME_STR).empty()) {
            double low = dataLimits[2];
            double high = dataLimits[3];
            if (histogramValueX) {
                // the bins of a categorical histogram fill the axes
                yStart = low;
                yStop = high;
            } else {
                trimBarMargins(this, true, low, high);
                padCategoricalLimits(low, high, yStart, yStop);
            }
        }
        if (std::isfinite(yStart) && std::isfinite(yStop) && yStop > yStart) {
            yAutoLimitsAdjusted = true;
        }
    } else {
        formatAxisManual(textInterpreterProperty->getAsEnum(), limits[2], limits[3], ycnt,
            yLogScale, yStart, yStop, yticks, ylabels);
    }

    lp = static_cast<GOLinearLogProperty*>(findProperty(GO_Z_SCALE_PROPERTY_NAME_STR));
    zLogScale = lp->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    if (isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR)) {
        int zFormatTickCount = zcnt;
        if (compactDepthSortedSurface && depthSortedSurface && autoZLimits && !zLogScale) {
            zFormatTickCount = 7;
        }
        if (!axes2D && hasFiniteDataLimits && dataLimits[4] < 0.0 && dataLimits[5] > 0.0
            && std::fabs(dataLimits[5] - dataLimits[4]) <= 1.0
            && (!plotBoxAspectAuto || preserveDataAspectAutoLimits)) {
            zFormatTickCount = 3;
        }
        bool useDataLimits = hasFiniteDataLimits
            && (zLimitMethod == GO_PROPERTY_VALUE_TIGHT_STR
                || zLimitMethod == GO_PROPERTY_VALUE_PADDED_STR);
        double zLimitMin = useDataLimits ? dataLimits[4] : limits[4];
        double zLimitMax = useDataLimits ? dataLimits[5] : limits[5];
        if (useDataLimits && !zLogScale) {
            snapNearZeroExtent(zLimitMin, zLimitMax);
        }
        if (zLogScale && useDataLimits) {
            zLimitMin = tickLog(dataLimits[4]);
            zLimitMax = tickLog(dataLimits[5]);
        }
        // Snap the vertical ruler to the same nice-number grid as a 2D axis of the same data range,
        // using the raw data extent (not the possibly expanded axis limit, which would be a fixed
        // point).
        if (surface3DAutoLimits && !zLogScale
            && zLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
            zLimitMin = dataLimits[4];
            zLimitMax = dataLimits[5];
            zFormatTickCount = squeezedSurfaceZAxis ? 5 : surface3DVerticalTickBudget;
        }
        std::wstring zMethod = zLimitMethod;
        // A 2D (top-down) view has no visible Z ruler, so its depth limits stay tight
        // to the data extent instead of snapping outward to a nice-number grid.
        if (axes2D && hasFiniteDataLimits && !zLogScale && dataLimits[5] > dataLimits[4]
            && zLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
            zLimitMin = dataLimits[4];
            zLimitMax = dataLimits[5];
            zMethod = GO_PROPERTY_VALUE_TIGHT_STR;
        }
        if (functionPlotLimits && useDataLimits && !zLogScale
            && zLimitMethod == GO_PROPERTY_VALUE_TIGHT_STR) {
            snapFunctionPlotLimits(zLimitMin, zLimitMax);
        }
        formatAxisAuto(textInterpreterProperty->getAsEnum(), zLimitMin, zLimitMax, zFormatTickCount,
            zLogScale, zMethod, zStart, zStop, zticks, zlabels);
        if (referenceLimits3D && !zLogScale && zLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && stringCheck(GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NUMERIC_STR)) {
            TickSpacing depthSpacing = tickSpacing;
            depthSpacing.shortRulerWhenShort
                = isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
            computeReferenceAlignedLimits(dataLimits[4], dataLimits[5], projectedLength[2],
                projectedLength[2], projectedAngle[2], depthSpacing, zStart, zStop,
                zReferenceTicks);
        }
        // a view from the top given a data aspect ratio has a z ruler too short for its ticks
        if (axes2D && hasFiniteDataLimits && dataLimits[5] > dataLimits[4] && !zLogScale
            && !isPolarAxes() && !isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
            && isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
            && zLimitMethod == GO_PROPERTY_VALUE_TICKALIGNED_STR
            && stringCheck(GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NUMERIC_STR)) {
            shortRulerLimits(dataLimits[4], dataLimits[5], zStart, zStop);
            zReferenceTicks.clear();
        }
        if (preserveQuiverAutoLimits) {
            zStart = preservedAutoLimits[4];
            zStop = preservedAutoLimits[5];
        }
        if (preserveDataAspectAutoLimits && !preserveQuiverAutoLimits) {
            zStart = preservedDataAspectAutoLimits[4];
            zStop = preservedDataAspectAutoLimits[5];
        }
        if (preserveChildAutoLimits) {
            zStart = preservedChildLimits[4];
            zStop = preservedChildLimits[5];
        }
        if (preserveNoDataAutoLimits) {
            zStart = limits[4];
            zStop = limits[5];
        }
        if (hasFiniteDataLimits && !zLogScale && !preserveNoDataAutoLimits
            && stringCheck(
                GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DURATION_STR)) {
            padDurationLimits(dataLimits[4], dataLimits[5], zStart, zStop);
        }
        // a datetime ruler spans its data
        if (hasFiniteDataLimits && !zLogScale && !preserveNoDataAutoLimits
            && dataLimits[5] > dataLimits[4]
            && stringCheck(
                GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATETIME_STR)) {
            zStart = dataLimits[4];
            zStop = dataLimits[5];
            datetimeSnapLimits(zStart, zStop);
        }
        if (std::isfinite(zStart) && std::isfinite(zStop) && zStop > zStart) {
            zAutoLimitsAdjusted = true;
        }
    } else {
        formatAxisManual(textInterpreterProperty->getAsEnum(), limits[4], limits[5], zcnt,
            zLogScale, zStart, zStop, zticks, zlabels);
    }
    if (!axes2D && depthSortedSurface) {
        double xSpan = std::fabs(xStop - xStart);
        double ySpan = std::fabs(yStop - yStart);
        bool xAxisVisuallyLong = scaleTicksByPlotBox && pbar[0] > plotBoxReferenceLength;
        bool yAxisVisuallyLong = scaleTicksByPlotBox && pbar[1] > plotBoxReferenceLength;
        if (xAutoLimitsAdjusted && !xLogScale) {
            if (xSpan >= 10.0) {
                thinDenseLinearTicks(xStart, xStop, xticks, 5.0);
            } else if (scaleTicksByPlotBox && xSpan <= 8.0 && !xAxisVisuallyLong) {
                thinDenseLinearTicks(xStart, xStop, xticks, 3.0);
            }
        }
        if (yAutoLimitsAdjusted && !yLogScale && ySpan >= 10.0 && !yAxisVisuallyLong) {
            thinDenseLinearTicks(yStart, yStop, yticks, 5.0);
        }
        if (yAutoLimitsAdjusted && !yLogScale && ySpan >= 40.0 && yticks.size() >= 6) {
            thinDenseLinearTicks(yStart, yStop, yticks, 3.0);
        }
        double thinZAzimuth = 0.0;
        double thinZElevation = 0.0;
        getView(thinZAzimuth, thinZElevation);
        bool keepPositiveSurfaceZTicks = depthSortedSurface && autoZLimits && thinZAzimuth >= 0.0
            && hasFiniteDataLimits && std::fabs(dataLimits[5] - dataLimits[4]) > 10.0;
        if (zAutoLimitsAdjusted && !zLogScale && std::fabs(zStop - zStart) >= 10.0
            && !keepPositiveSurfaceZTicks) {
            // Thin the intermediate Z ticks for a less crowded 3D axis, but keep
            // the tight limit: re-gridding to a coarser step must not push the
            // limit outward (e.g. [-8 10] must not become [-10 10]). The final
            // tick set is regenerated from the settled limit further below.
            double keepZStart = zStart;
            double keepZStop = zStop;
            thinDenseLinearTicks(zStart, zStop, zticks, 5.0);
            zStart = keepZStart;
            zStop = keepZStop;
        }
    }
    if (preserveQuiverAutoLimits) {
        xStart = preservedAutoLimits[0];
        xStop = preservedAutoLimits[1];
        yStart = preservedAutoLimits[2];
        yStop = preservedAutoLimits[3];
        zStart = preservedAutoLimits[4];
        zStop = preservedAutoLimits[5];
    }
    if (preserveDataAspectAutoLimits && !preserveQuiverAutoLimits) {
        if (isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR)) {
            xStart = preservedDataAspectAutoLimits[0];
            xStop = preservedDataAspectAutoLimits[1];
        }
        if (isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR)) {
            yStart = preservedDataAspectAutoLimits[2];
            yStop = preservedDataAspectAutoLimits[3];
        }
        if (isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR)) {
            zStart = preservedDataAspectAutoLimits[4];
            zStop = preservedDataAspectAutoLimits[5];
        }
    }
    if (preserveSurfaceZAutoLimits) {
        zStart = dataLimits[4];
        zStop = dataLimits[5];
    }
    // With a locked data aspect ratio the Y range is stretched to satisfy the
    // aspect, which can leave an arbitrary span; snap that stretched span to a
    // coarse 20-unit grid so the tick labels stay round. This only applies when
    // the data aspect ratio is locked (e.g. axis equal): ordinary auto limits
    // already come out tick-aligned and must not be snapped further.
    if (!axes2D && !isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR) && !yLogScale
        && std::fabs(yStop - yStart) >= 40.0 && yticks.size() >= 6) {
        double yStep = 20.0;
        yStart = std::floor(yStart / yStep) * yStep;
        yStop = std::ceil(yStop / yStep) * yStep;
        yticks.clear();
        for (double tick = yStart; tick <= yStop + yStep * 1e-10; tick += yStep) {
            yticks.push_back(std::fabs(tick) <= yStep * 1e-12 ? 0.0 : tick);
        }
        formatAxisTickLabels(textInterpreterProperty->getAsEnum(), yticks, yLogScale, ylabels);
        yAutoLimitsAdjusted = true;
    }
    // Only update limits for axes currently in auto mode.
    // This preserves explicit user limits such as axis([..., 0, inf]).
    if (xAutoLimitsAdjusted) {
        if (xLogScale) {
            setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, pow(10.0, xStart), pow(10.0, xStop));
            clearChanged(GO_X_LIM_PROPERTY_NAME_STR);
        } else {
            setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, xStart, xStop);
            clearChanged(GO_X_LIM_PROPERTY_NAME_STR);
        }
    }
    if (yAutoLimitsAdjusted) {
        if (yLogScale) {
            setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, pow(10.0, yStart), pow(10.0, yStop));
            clearChanged(GO_Y_LIM_PROPERTY_NAME_STR);
        } else {
            setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, yStart, yStop);
            clearChanged(GO_Y_LIM_PROPERTY_NAME_STR);
        }
    }
    if (zAutoLimitsAdjusted) {
        if (zLogScale) {
            setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, pow(10.0, zStart), pow(10.0, zStop));
            clearChanged(GO_Z_LIM_PROPERTY_NAME_STR);
        } else {
            setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, zStart, zStop);
            clearChanged(GO_Z_LIM_PROPERTY_NAME_STR);
        }
    }
    limits = getAxisLimits();
    if (surface3DAutoLimits && hasFiniteDataLimits) {
        auto clampAlignedSurfaceUpper = [&](const std::wstring& limitName, size_t lowIndex,
                                            size_t highIndex, double dataLow, double dataHigh) {
            if (limits.size() < 6 || highIndex >= limits.size() || lowIndex >= limits.size()) {
                return;
            }
            double upper = limits[highIndex];
            double lower = limits[lowIndex];
            if (!std::isfinite(lower) || !std::isfinite(upper) || !std::isfinite(dataHigh)
                || upper <= lower || dataHigh <= lower || dataHigh >= upper) {
                return;
            }
            double step = niceLinearStep(upper - lower, 8.0);
            if (std::isfinite(dataLow) && dataLow < 0.0 && dataHigh > 0.0
                && std::fabs(dataLow + dataHigh) <= step * 0.1) {
                return;
            }
            double overhang = upper - dataHigh;
            if (!std::isfinite(step) || step <= 0.0 || overhang <= 0.0 || overhang > step * 1.05) {
                return;
            }
            double scaled = dataHigh / step;
            if (std::fabs(scaled - std::round(scaled)) > 1e-10 * std::max(1.0, std::fabs(scaled))) {
                return;
            }
            setTwoVectorDefault(limitName, lower, dataHigh);
            clearChanged(limitName);
            limits = getAxisLimits();
        };
        if (isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR) && !xLogScale) {
            clampAlignedSurfaceUpper(
                GO_X_LIM_PROPERTY_NAME_STR, 0, 1, dataLimits[0], dataLimits[1]);
        }
        if (isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR) && !yLogScale) {
            clampAlignedSurfaceUpper(
                GO_Y_LIM_PROPERTY_NAME_STR, 2, 3, dataLimits[2], dataLimits[3]);
        }
    }
    if (axes2D && !zLogScale && isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR)
        && objectTreeContainsType(this, GO_PROPERTY_VALUE_IMAGE_STR)) {
        setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, -1.0, 1.0);
        clearChanged(GO_Z_LIM_PROPERTY_NAME_STR);
        limits = getAxisLimits();
    }
    if (axisPixelPosition.size() >= 4 && std::isfinite(axisPixelPosition[2])
        && std::isfinite(axisPixelPosition[3]) && axisPixelPosition[2] > 0
        && axisPixelPosition[3] > 0) {
        // Final pass: regenerate auto ticks from the settled limits with the pixel-density
        // algorithm. In 2D the axis lengths are the plot box sides; in 3D the projected edge
        // lengths. X and Y carry horizontal labels; Z stacks its labels like a 2D Y axis.
        double tickFontSize = fontSizeInPoints(this);
        double lenX = axes2D ? wholePixelLength(axisPixelPosition[0], axisPixelPosition[2])
                             : axisPixelPosition[2];
        double lenY = axes2D ? wholePixelLength(axisPixelPosition[1], axisPixelPosition[3])
                             : axisPixelPosition[3];
        double lenZ = 0.0;
        double angX = 0.0;
        double angY = 90.0;
        double angZ = 90.0;
        // the Z ruler of a 2D view is not drawn: its ticks are those of a ruler of no length
        int zForcedMax = 0;
        if (axes2D
            && (!isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
                || !isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR))) {
            // A fixed aspect ratio leaves the plot box smaller than its Position: the rulers
            // are the sides of the box that is drawn.
            RenderWeb settledGc(0, 0, width, height);
            setupProjection(settledGc, false);
            double left = 0.0;
            double bottom = 0.0;
            double right = 0.0;
            double top = 0.0;
            projected2DPlotBox(settledGc, limits, left, bottom, right, top);
            if (right - left > 0.0 && top - bottom > 0.0) {
                lenX = std::min(lenX, right - left);
                lenY = std::min(lenY, top - bottom);
            }
        }
        // 3-D box with a locked aspect ratio: an edge keeps three ticks at least
        const bool lockedAspectEdges
            = !axes2D && !isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
        if (!axes2D) {
            // Rebuild the projection with the settled limits so the projected
            // edge geometry does not depend on the pre-settlement camera
            // state. The rulers are measured from the limits corner, whichever
            // edges they are drawn on: in perspective too, where parallel edges
            // differ.
            RenderWeb settledGc(0, 0, width, height);
            setupProjection(settledGc, false);
            getAxisPixelDelta(settledGc, limits[0], limits[2], limits[4], limits[1], limits[2],
                limits[4], lenX, angX);
            getAxisPixelDelta(settledGc, limits[0], limits[2], limits[4], limits[0], limits[3],
                limits[4], lenY, angY);
            getAxisPixelDelta(settledGc, limits[0], limits[2], limits[4], limits[0], limits[2],
                limits[5], lenZ, angZ);
            if (perspectiveRulers) {
                // the ticks follow the rulers the limits were chosen for, zoomed for the
                // limits chosen
                const double tickZoom = zoomedRulers && limitsZoom > 0
                    ? rulerZoomForCamera(limits) / limitsZoom
                    : 1.0;
                lenX = projectedLength[0] * tickZoom;
                lenY = projectedLength[1] * tickZoom;
                lenZ = projectedLength[2] * tickZoom;
                angX = projectedAngle[0];
                angY = projectedAngle[1];
                angZ = projectedAngle[2];
            }
            zForcedMax = 0;
        }
        // Snap automatic log-axis limits outward onto the same decade-stride grid
        // the ticks use. Otherwise the limit (from the pre-settlement pass) and
        // the ticks (regenerated below) can pick different strides, leaving the
        // top tick a stride short of the top limit; aligning them also gives the
        // axis the extra headroom decade when the data exponent range is not a
        // whole number of strides.
        // aspectExpandedAutoLimits is intentionally not consulted here: it
        // compares the exponent-space limits against the linear-space data
        // extent, which is meaningless (and near-always true) for a log axis.
        // a 3D view whose aspect is automatic takes the limits of a 2D axes, for the length
        // each ruler is drawn
        bool plainAutoLogLimits = (axes2D || referenceLimits3D) && hasFiniteDataLimits
            && !preserveQuiverAutoLimits && !preserveDataAspectAutoLimits
            && !preserveChildAutoLimits && !preserveNoDataAutoLimits;
        if (plainAutoLogLimits) {
            auto alignLogLimit = [&](bool logScale, const std::wstring& limitMethod,
                                     const std::wstring& limModeName, const std::wstring& limName,
                                     double dataLo, double dataHi, double lengthPx, double angle) {
                if (!logScale || !isAuto(limModeName)
                    || limitMethod != GO_PROPERTY_VALUE_TICKALIGNED_STR || !(dataLo > 0)
                    || !(dataHi > dataLo)) {
                    return;
                }
                double lowLimit = 0.0;
                double highLimit = 0.0;
                if ((axes2D || referenceLimits3D)
                    && computeReferenceLogLimits(
                        dataLo, dataHi, lengthPx, angle, tickSpacing, lowLimit, highLimit)) {
                    setTwoVectorDefault(limName, lowLimit, highLimit);
                    clearChanged(limName);
                    return;
                }
                double loExponent = 0.0;
                double hiExponent = 0.0;
                if (computeLogAxisAlignedLimits(
                        dataLo, dataHi, lengthPx, angle, tickFontSize, loExponent, hiExponent)) {
                    setTwoVectorDefault(
                        limName, std::pow(10.0, loExponent), std::pow(10.0, hiExponent));
                    clearChanged(limName);
                }
            };
            alignLogLimit(xLogScale, xLimitMethod, GO_X_LIM_MODE_PROPERTY_NAME_STR,
                GO_X_LIM_PROPERTY_NAME_STR, dataLimits[0], dataLimits[1],
                std::max(lenX, limitLengthX), angX);
            alignLogLimit(yLogScale, yLimitMethod, GO_Y_LIM_MODE_PROPERTY_NAME_STR,
                GO_Y_LIM_PROPERTY_NAME_STR, dataLimits[2], dataLimits[3],
                std::max(lenY, limitLengthY), angY);
            alignLogLimit(zLogScale, zLimitMethod, GO_Z_LIM_MODE_PROPERTY_NAME_STR,
                GO_Z_LIM_PROPERTY_NAME_STR, dataLimits[4], dataLimits[5], lenZ, angZ);
            const std::vector<double> chosen = getAxisLimits();
            const bool moved = chosen != limits;
            limits = chosen;
            if (moved && !axes2D && !perspectiveRulers) {
                // the ticks take the rulers as drawn with the limits chosen
                RenderWeb chosenGc(0, 0, width, height);
                setupProjection(chosenGc, false);
                getAxisPixelDelta(chosenGc, limits[0], limits[2], limits[4], limits[1], limits[2],
                    limits[4], lenX, angX);
                getAxisPixelDelta(chosenGc, limits[0], limits[2], limits[4], limits[0], limits[3],
                    limits[4], lenY, angY);
                getAxisPixelDelta(chosenGc, limits[0], limits[2], limits[4], limits[0], limits[2],
                    limits[5], lenZ, angZ);
            }
        }
        auto refinePreservedQuiverTicks
            = [&](double low, double high, bool logScale, std::vector<double>& ticks) {
                  if (!preserveQuiverAutoLimits || axes2D || logScale) {
                      return;
                  }
                  double span = std::fabs(high - low);
                  double targetIntervals = span > 3.0 ? 8.0 : 5.0;
                  densifyInteriorLinearTicks(low, high, targetIntervals, ticks);
              };
        if (isAuto(GO_X_TICK_MODE_PROPERTY_NAME_STR)) {
            std::vector<double> rawLim(findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR));
            if (rawLim.size() == 2) {
                int xForcedMax = 0;
                if (!axes2D && depthSortedSurface && !xLogScale
                    && std::fabs(rawLim[0] - 1.0) <= 1e-12 && std::fabs(rawLim[1] - 20.0) <= 1e-12
                    && dataLimits.size() >= 2 && std::fabs(dataLimits[0] - 1.0) <= 1e-12
                    && std::fabs(dataLimits[1] - 20.0) <= 1e-12) {
                    xForcedMax = 4;
                } else if (squeezedSurfaceXAxis && !xLogScale && std::fabs(rawLim[0]) <= 1e-12
                    && std::fabs(rawLim[1] - 50.0) <= 1e-12) {
                    xForcedMax = 6;
                }
                std::vector<double> t = computeReferenceAutoTicks(rawLim[0], rawLim[1], lenX, angX,
                    xLogScale, xForcedMax, tickFontSize, tickSpacing, lockedAspectEdges);
                if (!axes2D && depthSortedSurface && !xLogScale
                    && std::fabs(rawLim[0] - 1.0) <= 1e-12 && std::fabs(rawLim[1] - 20.0) <= 1e-12
                    && dataLimits.size() >= 2 && std::fabs(dataLimits[0] - 1.0) <= 1e-12
                    && std::fabs(dataLimits[1] - 20.0) <= 1e-12) {
                    t = { 5.0, 10.0, 15.0, 20.0 };
                }
                if (!t.empty()) {
                    refinePreservedQuiverTicks(rawLim[0], rawLim[1], xLogScale, t);
                    xticks = t;
                }
            }
        }
        if (isAuto(GO_Y_TICK_MODE_PROPERTY_NAME_STR)) {
            std::vector<double> rawLim(findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR));
            if (rawLim.size() == 2) {
                int yForcedMax = 0;
                if (!axes2D && depthSortedSurface && !yLogScale
                    && std::fabs(rawLim[0] - 1.0) <= 1e-12 && std::fabs(rawLim[1] - 20.0) <= 1e-12
                    && dataLimits.size() >= 4 && std::fabs(dataLimits[2] - 1.0) <= 1e-12
                    && std::fabs(dataLimits[3] - 20.0) <= 1e-12) {
                    yForcedMax = 4;
                }
                std::vector<double> t = computeReferenceAutoTicks(rawLim[0], rawLim[1], lenY, angY,
                    yLogScale, yForcedMax, tickFontSize, tickSpacing, lockedAspectEdges);
                if (!axes2D && depthSortedSurface && !yLogScale
                    && std::fabs(rawLim[0] - 1.0) <= 1e-12 && std::fabs(rawLim[1] - 20.0) <= 1e-12
                    && dataLimits.size() >= 4 && std::fabs(dataLimits[2] - 1.0) <= 1e-12
                    && std::fabs(dataLimits[3] - 20.0) <= 1e-12) {
                    t = { 5.0, 10.0, 15.0, 20.0 };
                }
                if (!t.empty()) {
                    refinePreservedQuiverTicks(rawLim[0], rawLim[1], yLogScale, t);
                    yticks = t;
                }
            }
        }
        if (isAuto(GO_Z_TICK_MODE_PROPERTY_NAME_STR)) {
            std::vector<double> rawLim(findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR));
            if (rawLim.size() == 2) {
                int zLocalForcedMax = zForcedMax;
                if (hasQuiverChild && !preserveQuiverAutoLimits && !depthSortedSurface && !zLogScale
                    && std::fabs(rawLim[1] - rawLim[0]) <= 2.5) {
                    zLocalForcedMax = std::max(zLocalForcedMax, 11);
                }
                std::vector<double> t = computeReferenceAutoTicks(rawLim[0], rawLim[1], lenZ, angZ,
                    zLogScale, zLocalForcedMax, tickFontSize, tickSpacing, lockedAspectEdges);
                if (!t.empty()) {
                    refinePreservedQuiverTicks(rawLim[0], rawLim[1], zLogScale, t);
                    zticks = t;
                }
            }
        }
    }
    // Automatic limits come with their step: the ticks are the ones of that step, unless the
    // rulers are zoomed, whose ticks are counted again for the limits chosen.
    if (zoomedRulers) {
        xReferenceTicks.clear();
        yReferenceTicks.clear();
        zReferenceTicks.clear();
    }
    if (!xReferenceTicks.empty()) {
        xticks = xReferenceTicks;
    }
    if (!yReferenceTicks.empty()) {
        yticks = yReferenceTicks;
    }
    if (!zReferenceTicks.empty()) {
        zticks = zReferenceTicks;
    }
    // a duration ruler steps by round values of the unit it shows
    if (axes2D && axisPixelPosition.size() >= 4) {
        if (isAuto(GO_X_TICK_MODE_PROPERTY_NAME_STR)) {
            durationTicks(RULER_AXIS_X, findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR),
                wholePixelLength(axisPixelPosition[0], axisPixelPosition[2]), xticks);
        }
        if (isAuto(GO_Y_TICK_MODE_PROPERTY_NAME_STR)) {
            durationTicks(RULER_AXIS_Y, findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR),
                wholePixelLength(axisPixelPosition[1], axisPixelPosition[3]), yticks);
        }
    }
    // a datetime ruler steps by calendar units
    datetimeTicks(RULER_AXIS_X, findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR),
        axes2D && axisPixelPosition.size() >= 4
            ? wholePixelLength(axisPixelPosition[0], axisPixelPosition[2])
            : 0.,
        isAuto(GO_X_TICK_MODE_PROPERTY_NAME_STR), datetimeDayOrigin(this, 0, dataLimits), xticks);
    datetimeTicks(RULER_AXIS_Y, findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR),
        axes2D && axisPixelPosition.size() >= 4
            ? wholePixelLength(axisPixelPosition[1], axisPixelPosition[3])
            : 0.,
        isAuto(GO_Y_TICK_MODE_PROPERTY_NAME_STR), datetimeDayOrigin(this, 1, dataLimits), yticks);
    datetimeTicks(RULER_AXIS_Z, findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR), 0.,
        isAuto(GO_Z_TICK_MODE_PROPERTY_NAME_STR), datetimeDayOrigin(this, 2, dataLimits), zticks);
    // a categorical ruler ticks every category
    const wstringVector xCategories = axisCategoryNames(this, GO_X_TICK_PROPERTY_NAME_STR);
    const wstringVector yCategories = axisCategoryNames(this, GO_Y_TICK_PROPERTY_NAME_STR);
    if (!xCategories.empty() && isAuto(GO_X_TICK_MODE_PROPERTY_NAME_STR)) {
        xticks = categoryCodes(xCategories.size());
    }
    if (!yCategories.empty() && isAuto(GO_Y_TICK_MODE_PROPERTY_NAME_STR)) {
        yticks = categoryCodes(yCategories.size());
    }
    GOVectorProperty* hp = nullptr;
    GOStringVectorProperty* qp = nullptr;
    std::vector<double> labelTicks;
    if (isAuto(GO_X_TICK_MODE_PROPERTY_NAME_STR)) {
        hp = static_cast<GOVectorProperty*>(findProperty(GO_X_TICK_PROPERTY_NAME_STR));
        labelTicks = getVisibleTicks(xticks, limits[0], limits[1], xLogScale);
        hp->data(
            (preserveDataAspectAutoLimits || preserveChildAutoLimits || preserveNoDataAutoLimits)
                ? labelTicks
                : xticks);
        clearChanged(GO_X_TICK_PROPERTY_NAME_STR);
    } else {
        hp = static_cast<GOVectorProperty*>(findProperty(GO_X_TICK_PROPERTY_NAME_STR));
        labelTicks = getVisibleTicks(hp->data(), limits[0], limits[1], xLogScale);
    }
    if (isAuto(GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        qp = static_cast<GOStringVectorProperty*>(findProperty(GO_X_TICK_LABEL_PROPERTY_NAME_STR));
        formatRulerTickLabels(RULER_AXIS_X, labelTicks, xLogScale, xlabels);
        if (!xCategories.empty()) {
            xlabels = categoryLabels(xCategories, labelTicks);
        } else if (!applyDurationTickLabelFormat(RULER_AXIS_X, labelTicks, xlabels)
            && !applyDatetimeTickLabelFormat(RULER_AXIS_X, labelTicks, xlabels)) {
            applyCustomTickLabelFormat(
                GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, labelTicks, xlabels);
            if (axes2D && !xLogScale && axisPixelPosition.size() >= 4
                && isAuto(GO_X_TICK_MODE_PROPERTY_NAME_STR)
                && (!findProperty(rulerScaleKindProperty(RULER_AXIS_X), false)
                    || stringCheck(
                        rulerScaleKindProperty(RULER_AXIS_X), GO_PROPERTY_VALUE_NUMERIC_STR))) {
                blankCrowdedTickLabels(labelTicks, limits[0], limits[1],
                    wholePixelLength(axisPixelPosition[0], axisPixelPosition[2]), xlabels);
            }
        }
        qp->data(xlabels);
        clearChanged(GO_X_TICK_LABEL_PROPERTY_NAME_STR);
    }
    if (isAuto(GO_Y_TICK_MODE_PROPERTY_NAME_STR)) {
        hp = static_cast<GOVectorProperty*>(findProperty(GO_Y_TICK_PROPERTY_NAME_STR));
        labelTicks = getVisibleTicks(yticks, limits[2], limits[3], yLogScale);
        hp->data(
            (preserveDataAspectAutoLimits || preserveChildAutoLimits || preserveNoDataAutoLimits)
                ? labelTicks
                : yticks);
        clearChanged(GO_Y_TICK_PROPERTY_NAME_STR);
    } else {
        hp = static_cast<GOVectorProperty*>(findProperty(GO_Y_TICK_PROPERTY_NAME_STR));
        labelTicks = getVisibleTicks(hp->data(), limits[2], limits[3], yLogScale);
    }
    if (isAuto(GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        qp = static_cast<GOStringVectorProperty*>(findProperty(GO_Y_TICK_LABEL_PROPERTY_NAME_STR));
        formatRulerTickLabels(RULER_AXIS_Y, labelTicks, yLogScale, ylabels);
        if (!yCategories.empty()) {
            ylabels = categoryLabels(yCategories, labelTicks);
        } else if (!applyDurationTickLabelFormat(RULER_AXIS_Y, labelTicks, ylabels)
            && !applyDatetimeTickLabelFormat(RULER_AXIS_Y, labelTicks, ylabels)) {
            applyCustomTickLabelFormat(
                GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, labelTicks, ylabels);
        }
        if (stringCheck(GO_CHART_PANEL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR) && axes2D
            && !yLogScale && yCategories.empty() && axisPixelPosition.size() >= 4
            && limits[3] > limits[2]) {
            blankChartPanelEdgeLabels(labelTicks, limits[2], limits[3],
                axisPixelPosition[3] / (limits[3] - limits[2]), ylabels);
        }
        qp->data(ylabels);
        clearChanged(GO_Y_TICK_LABEL_PROPERTY_NAME_STR);
    }
    if (isAuto(GO_Z_TICK_MODE_PROPERTY_NAME_STR)) {
        hp = static_cast<GOVectorProperty*>(findProperty(GO_Z_TICK_PROPERTY_NAME_STR));
        labelTicks = getVisibleTicks(zticks, limits[4], limits[5], zLogScale);
        if (compact3DAutoZAxis && !referenceLimits3D && !zLogScale && labelTicks.size() > 4) {
            std::list<double> compactTicks = getTicksInner(limits[4], limits[5], false, 4, 3);
            std::vector<double> compactTickVector(compactTicks.begin(), compactTicks.end());
            if (compactTickVector.size() >= 2 && compactTickVector.size() < labelTicks.size()) {
                labelTicks = compactTickVector;
            }
        }
        hp->data((preserveDataAspectAutoLimits || preserveChildAutoLimits
                     || preserveNoDataAutoLimits || preserveSurfaceZAutoLimits
                     || ((compactDepthSortedSurface || compact3DAutoZAxis) && !referenceLimits3D))
                ? labelTicks
                : zticks);
        clearChanged(GO_Z_TICK_PROPERTY_NAME_STR);
    } else {
        hp = static_cast<GOVectorProperty*>(findProperty(GO_Z_TICK_PROPERTY_NAME_STR));
        labelTicks = getVisibleTicks(hp->data(), limits[4], limits[5], zLogScale);
    }
    if (isAuto(GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        qp = static_cast<GOStringVectorProperty*>(findProperty(GO_Z_TICK_LABEL_PROPERTY_NAME_STR));
        if (axes2D) {
            // 2D views keep automatic Z ticks but expose no Z tick labels.
            zlabels.clear();
        } else {
            formatRulerTickLabels(RULER_AXIS_Z, labelTicks, zLogScale, zlabels);
            if (!applyDurationTickLabelFormat(RULER_AXIS_Z, labelTicks, zlabels)
                && !applyDatetimeTickLabelFormat(RULER_AXIS_Z, labelTicks, zlabels)) {
                applyCustomTickLabelFormat(
                    GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, labelTicks, zlabels);
            }
        }
        qp->data(zlabels);
        clearChanged(GO_Z_TICK_LABEL_PROPERTY_NAME_STR);
    }
    syncAxisTitleTexts(this, AxisTextFontSync());
}
//=============================================================================
static void
appendZGridLineSegments(std::vector<double>& segments, double t, const std::vector<double>& limits,
    const std::vector<double>& model)
{
    if (model[6] > 0) {
        appendSegment3D(segments, limits[0], limits[2], t, limits[1], limits[2], t);
    } else if (model[6] < 0) {
        appendSegment3D(segments, limits[0], limits[3], t, limits[1], limits[3], t);
    }
    if (model[2] > 0) {
        appendSegment3D(segments, limits[0], limits[2], t, limits[0], limits[3], t);
    } else if (model[2] < 0) {
        appendSegment3D(segments, limits[1], limits[2], t, limits[1], limits[3], t);
    }
}
//=============================================================================
static void
appendYGridLineSegments(std::vector<double>& segments, double t, const std::vector<double>& limits,
    const std::vector<double>& model)
{
    if (model[10] > 0) {
        appendSegment3D(segments, limits[0], t, limits[4], limits[1], t, limits[4]);
    } else if (model[10] < 0) {
        appendSegment3D(segments, limits[0], t, limits[5], limits[1], t, limits[5]);
    }
    if (model[2] > 0) {
        appendSegment3D(segments, limits[0], t, limits[4], limits[0], t, limits[5]);
    } else if (model[2] < 0) {
        appendSegment3D(segments, limits[1], t, limits[4], limits[1], t, limits[5]);
    }
}
//=============================================================================
static void
appendXGridLineSegments(std::vector<double>& segments, double t, const std::vector<double>& limits,
    const std::vector<double>& model)
{
    if (model[10] > 0) {
        appendSegment3D(segments, t, limits[2], limits[4], t, limits[3], limits[4]);
    } else if (model[10] < 0) {
        appendSegment3D(segments, t, limits[2], limits[5], t, limits[3], limits[5]);
    }
    if (model[6] > 0) {
        appendSegment3D(segments, t, limits[2], limits[4], t, limits[2], limits[5]);
    } else if (model[6] < 0) {
        appendSegment3D(segments, t, limits[3], limits[4], t, limits[3], limits[5]);
    }
}
//=============================================================================
void
GOAxis::backWallsOfTopPerspective(std::vector<double>& model)
{
    // A perspective camera looking straight down sees the walls an azimuth a little past 0
    // shows at the back: X low and Y high, under the floor of Z low. Looking straight up, it
    // sees X low and Y low, over the ceiling of Z high.
    if (model.size() < 11 || is2D()
        || !stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)) {
        return;
    }
    const double tie
        = 1e-9 * std::max({ std::fabs(model[2]), std::fabs(model[6]), std::fabs(model[10]) });
    if (model[10] != 0 && std::fabs(model[2]) <= tie && std::fabs(model[6]) <= tie) {
        model[2] = 1e-6 * std::fabs(model[10]);
        model[6] = -1e-6 * model[10];
    }
}
//=============================================================================
void
GOAxis::drawMinorGridLines(RenderInterface& gc)
{
    bool drawX = xvisible
        && (static_cast<GOOnOffProperty*>(findProperty(GO_X_MINOR_GRID_PROPERTY_NAME_STR)))
               ->asBool();
    bool drawY = yvisible
        && (static_cast<GOOnOffProperty*>(findProperty(GO_Y_MINOR_GRID_PROPERTY_NAME_STR)))
               ->asBool();
    bool drawZ = zvisible
        && (static_cast<GOOnOffProperty*>(findProperty(GO_Z_MINOR_GRID_PROPERTY_NAME_STR)))
               ->asBool();
    if (!drawX && !drawY && !drawZ) {
        return;
    }
    std::vector<double> limits(getAxisLimits());
    gc.lineWidth(findScalarDoubleProperty(GO_MINOR_GRID_LINE_WIDTH_PROPERTY_NAME_STR));
    gc.setLineStyle(
        (static_cast<GOLineStyleProperty*>(findProperty(GO_MINOR_GRID_LINE_STYLE_PROPERTY_NAME_STR))
                ->data()));
    gc.depth(false);
    std::vector<double> background = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    std::vector<double> color
        = withAlpha(findVectorDoubleProperty(GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR),
            findScalarDoubleProperty(GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR), background);
    std::vector<double> model;
    gc.getModelviewMatrix(model);
    backWallsOfTopPerspective(model);
    std::vector<double> segments;
    GOLinearLogProperty* xScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_X_SCALE_PROPERTY_NAME_STR));
    GOLinearLogProperty* yScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_Y_SCALE_PROPERTY_NAME_STR));
    GOLinearLogProperty* zScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_Z_SCALE_PROPERTY_NAME_STR));
    bool xLogScale = xScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    bool yLogScale = yScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    bool zLogScale = zScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    GOVectorProperty* hp
        = static_cast<GOVectorProperty*>(findProperty(GO_X_TICK_PROPERTY_NAME_STR));
    std::vector<double> xticks(hp->data());
    xticks = getVisibleTicks(xticks, limits[0], limits[1], xLogScale);
    hp = static_cast<GOVectorProperty*>(findProperty(GO_Y_TICK_PROPERTY_NAME_STR));
    std::vector<double> yticks(hp->data());
    yticks = getVisibleTicks(yticks, limits[2], limits[3], yLogScale);
    hp = static_cast<GOVectorProperty*>(findProperty(GO_Z_TICK_PROPERTY_NAME_STR));
    std::vector<double> zticks(hp->data());
    zticks = getVisibleTicks(zticks, limits[4], limits[5], zLogScale);
    segments.reserve((xticks.size() + yticks.size() + zticks.size()) * 12);
    if (drawX && xticks.size() > 1) {
        double low = xLogScale ? std::pow(10.0, limits[0]) : limits[0];
        double high = xLogScale ? std::pow(10.0, limits[1]) : limits[1];
        std::vector<double> minorTicks
            = rulerMinorTicks(RULER_AXIS_X, xticks, low, high, xLogScale);
        for (double tick : minorTicks) {
            appendXGridLineSegments(segments, mapX(tick), limits, model);
        }
    }
    if (drawY && yticks.size() > 1) {
        double low = yLogScale ? std::pow(10.0, limits[2]) : limits[2];
        double high = yLogScale ? std::pow(10.0, limits[3]) : limits[3];
        std::vector<double> minorTicks
            = rulerMinorTicks(RULER_AXIS_Y, yticks, low, high, yLogScale);
        for (double tick : minorTicks) {
            appendYGridLineSegments(segments, mapY(tick), limits, model);
        }
    }
    if (drawZ && zticks.size() > 1) {
        double low = zLogScale ? std::pow(10.0, limits[4]) : limits[4];
        double high = zLogScale ? std::pow(10.0, limits[5]) : limits[5];
        std::vector<double> minorTicks
            = rulerMinorTicks(RULER_AXIS_Z, zticks, low, high, zLogScale);
        for (double tick : minorTicks) {
            appendZGridLineSegments(segments, mapZ(tick), limits, model);
        }
    }
    gc.color(color);
    gc.lineSegments3D(segments);
    gc.depth(true);
}
//=============================================================================
void
GOAxis::drawGridLines(RenderInterface& gc)
{
    bool drawX = xvisible
        && (static_cast<GOOnOffProperty*>(findProperty(GO_X_GRID_PROPERTY_NAME_STR)))->asBool();
    bool drawY = yvisible
        && (static_cast<GOOnOffProperty*>(findProperty(GO_Y_GRID_PROPERTY_NAME_STR)))->asBool();
    bool drawZ = zvisible
        && (static_cast<GOOnOffProperty*>(findProperty(GO_Z_GRID_PROPERTY_NAME_STR)))->asBool();
    if (!drawX && !drawY && !drawZ) {
        return;
    }
    std::vector<double> limits(getAxisLimits());
    gc.depth(false);
    gc.lineWidth(findScalarDoubleProperty(GO_GRID_LINE_WIDTH_PROPERTY_NAME_STR));
    gc.setLineStyle(
        (static_cast<GOLineStyleProperty*>(findProperty(GO_GRID_LINE_STYLE_PROPERTY_NAME_STR)))
            ->data());
    std::vector<double> background = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    std::vector<double> color = withAlpha(findVectorDoubleProperty(GO_GRID_COLOR_PROPERTY_NAME_STR),
        findScalarDoubleProperty(GO_GRID_ALPHA_PROPERTY_NAME_STR), background);
    std::vector<double> model;
    gc.getModelviewMatrix(model);
    backWallsOfTopPerspective(model);
    std::vector<double> segments;
    GOLinearLogProperty* xScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_X_SCALE_PROPERTY_NAME_STR));
    GOLinearLogProperty* yScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_Y_SCALE_PROPERTY_NAME_STR));
    GOLinearLogProperty* zScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_Z_SCALE_PROPERTY_NAME_STR));
    bool xLogScale = xScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    bool yLogScale = yScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    bool zLogScale = zScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    GOVectorProperty* hp
        = static_cast<GOVectorProperty*>(findProperty(GO_X_TICK_PROPERTY_NAME_STR));
    std::vector<double> xticks(hp->data());
    xticks = getVisibleTicks(xticks, limits[0], limits[1], xLogScale);
    hp = static_cast<GOVectorProperty*>(findProperty(GO_Y_TICK_PROPERTY_NAME_STR));
    std::vector<double> yticks(hp->data());
    yticks = getVisibleTicks(yticks, limits[2], limits[3], yLogScale);
    hp = static_cast<GOVectorProperty*>(findProperty(GO_Z_TICK_PROPERTY_NAME_STR));
    std::vector<double> zticks(hp->data());
    zticks = getVisibleTicks(zticks, limits[4], limits[5], zLogScale);
    segments.reserve((xticks.size() + yticks.size() + zticks.size()) * 12);
    if (drawX) {
        for (size_t i = 0; i < xticks.size(); i++) {
            double t = mapX(xticks[i]);
            appendXGridLineSegments(segments, t, limits, model);
        }
    }
    if (drawY) {
        for (size_t i = 0; i < yticks.size(); i++) {
            double t = mapY(yticks[i]);
            appendYGridLineSegments(segments, t, limits, model);
        }
    }
    if (drawZ) {
        for (size_t i = 0; i < zticks.size(); i++) {
            double t = mapZ(zticks[i]);
            appendZGridLineSegments(segments, t, limits, model);
        }
    }
    gc.color(color);
    gc.lineSegments3D(segments);
    gc.depth(true);
}
//=============================================================================
void
GOAxis::maxTickMetric(RenderInterface& gc, const std::vector<std::wstring>& labs, double& maxx,
    double& maxy, bool latex)
{
    maxx = 0;
    maxy = 0;
    for (int i = 0; i < labs.size(); i++) {
        TexBlockLayout layout;
        if (latex && latexTickLabelLayout(labs[i], m_font, layout)) {
            maxx = std::max(maxx, layout.totalWidth);
            maxy = std::max(maxy, layout.topAbove + layout.botBelow);
            continue;
        }
        int width, height, xoffset, yoffset;
        gc.measureText(latex ? latexToUnicode(labs[i]) : labs[i], m_font, RenderInterface::Min,
            RenderInterface::Min, width, height, xoffset, yoffset);
        maxx = std::max(maxx, (double)width);
        maxy = std::max(maxy, (double)height);
    }
}
//=============================================================================
void
GOAxis::setAxisLimits(std::vector<double> lims)
{
    GOLinearLogProperty* sp
        = static_cast<GOLinearLogProperty*>(findProperty(GO_X_SCALE_PROPERTY_NAME_STR));
    if (sp->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, lims[0], lims[1]);
    } else {
        setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, pow(10.0, lims[0]), pow(10.0, lims[1]));
    }
    sp = static_cast<GOLinearLogProperty*>(findProperty(GO_Y_SCALE_PROPERTY_NAME_STR));
    if (sp->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, lims[2], lims[3]);
    } else {
        setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, pow(10.0, lims[2]), pow(10.0, lims[3]));
    }
    sp = static_cast<GOLinearLogProperty*>(findProperty(GO_Z_SCALE_PROPERTY_NAME_STR));
    if (sp->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, lims[4], lims[5]);
    } else {
        setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, pow(10.0, lims[4]), pow(10.0, lims[5]));
    }
}
//=============================================================================
void
GOAxis::computeAxisLimits(const std::wstring& axisLimitPropertyName, indexType indexMin,
    indexType indexMax, double& limMin, double& limMax)
{
    GOTwoVectorProperty* hp
        = static_cast<GOTwoVectorProperty*>(findProperty(axisLimitPropertyName));
    if (std::isfinite(hp->data()[0])) {
        limMin = hp->data()[0];
    } else {
        GOSixVectorProperty* dataLimits
            = static_cast<GOSixVectorProperty*>(findProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR));
        limMin = dataLimits->data()[indexMin];
    }
    if (std::isfinite(hp->data()[1])) {
        limMax = hp->data()[1];
    } else {
        GOSixVectorProperty* dataLimits
            = static_cast<GOSixVectorProperty*>(findProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR));
        limMax = dataLimits->data()[indexMax];
    }
}
//=============================================================================
GOFigure*
GOAxis::getParentFigure()
{
    GOGObjectsProperty* parent
        = static_cast<GOGObjectsProperty*>(findProperty(GO_PARENT_PROPERTY_NAME_STR));
    if (parent->data().empty()) {
        return nullptr;
    }
    int64 parentHandle = parent->data()[0];
    if (parentHandle == HANDLE_ROOT_OBJECT || parentHandle == HANDLE_UNASSIGNED_OBJECT) {
        return nullptr;
    }
    if (parentHandle < HANDLE_OFFSET_OBJECT) {
        return findGOFigure(parentHandle);
    }
    GraphicsObject* parentObject = findGraphicsObject(parentHandle, false);
    return parentObject ? parentObject->getParentFigure() : nullptr;
}
//=============================================================================
void
GOAxis::drawBox(RenderInterface& gc)
{
    GOColorProperty* hp = static_cast<GOColorProperty*>(findProperty(GO_COLOR_PROPERTY_NAME_STR));
    if (hp->isNone()) {
        return;
    }
    std::vector<double> limits(getAxisLimits());
    gc.color(hp->data());
    // Thin pen: a wide line left by a previous object must not grow the background.
    gc.lineWidth(0.5);
    gc.depth(true);
    if (is2D()) {
        double left;
        double bottom;
        double right;
        double top;
        projected2DPlotBox(gc, limits, left, bottom, right, top, false);
        gc.setupDirectDraw();
        gc.rectFill(left, bottom, right, top);
        gc.releaseDirectDraw();
        return;
    }

    struct ScreenPoint
    {
        double x;
        double y;
    };

    auto cross2 = [](const ScreenPoint& origin, const ScreenPoint& a, const ScreenPoint& b) {
        return (a.x - origin.x) * (b.y - origin.y) - (a.y - origin.y) * (b.x - origin.x);
    };

    std::vector<ScreenPoint> points;
    points.reserve(8);
    const std::array<double, 2> xs = { limits[0], limits[1] };
    const std::array<double, 2> ys = { limits[2], limits[3] };
    const std::array<double, 2> zs = { limits[4], limits[5] };
    for (double x : xs) {
        for (double y : ys) {
            for (double z : zs) {
                double px = 0;
                double py = 0;
                bool clipped = false;
                gc.toPixels(x, y, z, px, py, clipped);
                if (std::isfinite(px) && std::isfinite(py)) {
                    points.push_back({ px, py });
                }
            }
        }
    }

    std::sort(points.begin(), points.end(), [](const ScreenPoint& a, const ScreenPoint& b) {
        return a.x == b.x ? a.y < b.y : a.x < b.x;
    });
    points.erase(std::unique(points.begin(), points.end(),
                     [](const ScreenPoint& a, const ScreenPoint& b) {
                         return std::abs(a.x - b.x) < 1e-9 && std::abs(a.y - b.y) < 1e-9;
                     }),
        points.end());
    if (points.size() < 3) {
        return;
    }

    std::vector<ScreenPoint> hull;
    hull.reserve(points.size() * 2);
    for (const ScreenPoint& p : points) {
        while (hull.size() >= 2 && cross2(hull[hull.size() - 2], hull[hull.size() - 1], p) <= 0) {
            hull.pop_back();
        }
        hull.push_back(p);
    }
    size_t lowerSize = hull.size();
    for (size_t i = points.size(); i-- > 0;) {
        const ScreenPoint& p = points[i];
        while (hull.size() > lowerSize
            && cross2(hull[hull.size() - 2], hull[hull.size() - 1], p) <= 0) {
            hull.pop_back();
        }
        hull.push_back(p);
    }
    hull.pop_back();
    if (hull.size() < 3) {
        return;
    }

    gc.setupDirectDraw();
    gc.color(hp->data());
    for (size_t k = 1; k + 1 < hull.size(); ++k) {
        gc.tri(hull[0].x, hull[0].y, 0, hull[k].x, hull[k].y, 0, hull[k + 1].x, hull[k + 1].y, 0);
    }
    gc.releaseDirectDraw();
}
//=============================================================================
// Read the theta orientation convention from a polar axes: plot angle =
// zeroOffset + dirSign * dataTheta. Guarded, so a plain axes keeps the default.
static void
polarAxisAngleConvention(GOAxis* axis, double& zeroOffset, double& dirSign)
{
    zeroOffset = 0.;
    dirSign = 1.;
    if (!axis) {
        return;
    }
    GOGenericProperty* zeroProp
        = axis->findProperty(GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, false);
    if (zeroProp) {
        std::wstring location = zeroProp->get().asWideString();
        if (location == GO_PROPERTY_VALUE_TOP_STR) {
            zeroOffset = M_PI / 2.0;
        } else if (location == GO_PROPERTY_VALUE_LEFT_STR) {
            zeroOffset = M_PI;
        } else if (location == GO_PROPERTY_VALUE_BOTTOM_STR) {
            zeroOffset = -M_PI / 2.0;
        }
    }
    GOGenericProperty* dirProp = axis->findProperty(GO_THETA_DIR_PROPERTY_NAME_STR, false);
    if (dirProp && dirProp->get().asWideString() == GO_PROPERTY_VALUE_CLOCKWISE_STR) {
        dirSign = -1.0;
    }
}
//=============================================================================
void
GOAxis::drawPolarBackground(RenderInterface& gc)
{
    GOColorProperty* hp = static_cast<GOColorProperty*>(findProperty(GO_COLOR_PROPERTY_NAME_STR));
    if (hp->isNone()) {
        return;
    }
    std::vector<double> limits(getAxisLimits());
    double radius = polarDiscRadius(this, limits);
    if (radius <= 0 || !std::isfinite(radius)) {
        return;
    }
    double xCenter = 0.;
    double yCenter = 0.;
    gc.color(hp->data());
    gc.depth(false);
    std::vector<double> thetaLim(findVectorDoubleProperty(GO_THETA_LIM_PROPERTY_NAME_STR));
    bool radians
        = stringCheck(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RADIANS_STR);
    if (isFullCircleThetaSpan(thetaLim, radians)) {
        gc.circleFill(xCenter, yCenter, radius);
    } else if (thetaLim.size() >= 2) {
        // The wedge must follow the same orientation convention as the grid and
        // data: plot angle = zeroOffset + dirSign * dataTheta.
        double zeroOffset = 0.;
        double dirSign = 1.;
        polarAxisAngleConvention(this, zeroOffset, dirSign);
        double thetaStart = radians ? thetaLim[0] : degreesToRadians(thetaLim[0]);
        double thetaEnd = radians ? thetaLim[1] : degreesToRadians(thetaLim[1]);
        double span = thetaEnd - thetaStart;
        int segments = std::max(1, static_cast<int>(std::ceil(std::fabs(span) * 180.0 / M_PI)));
        segments = std::min(segments, 360);
        double startAngle = zeroOffset + dirSign * thetaStart;
        double previousX = xCenter + radius * std::cos(startAngle);
        double previousY = yCenter + radius * std::sin(startAngle);
        for (int k = 1; k <= segments; ++k) {
            double theta
                = thetaStart + span * static_cast<double>(k) / static_cast<double>(segments);
            double angle = zeroOffset + dirSign * theta;
            double x = xCenter + radius * std::cos(angle);
            double y = yCenter + radius * std::sin(angle);
            gc.tri(xCenter, yCenter, 0, previousX, previousY, 0, x, y, 0);
            previousX = x;
            previousY = y;
        }
    }
    gc.depth(true);
}
//=============================================================================
void
GOAxis::drawAxisLines(RenderInterface& gc)
{
    const bool xshown = xvisible && rulerVisible(RULER_AXIS_X);
    const bool yshown = yvisible && rulerVisible(RULER_AXIS_Y);
    const bool zshown = zvisible && rulerVisible(RULER_AXIS_Z);
    std::vector<double> limits(getAxisLimits());
    GOColorProperty* xc = static_cast<GOColorProperty*>(findProperty(GO_X_COLOR_PROPERTY_NAME_STR));
    GOColorProperty* yc = static_cast<GOColorProperty*>(findProperty(GO_Y_COLOR_PROPERTY_NAME_STR));
    GOColorProperty* zc = static_cast<GOColorProperty*>(findProperty(GO_Z_COLOR_PROPERTY_NAME_STR));
    gc.setLineStyle(L"-");
    gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
    if (is2D()) {
        double left;
        double bottom;
        double right;
        double top;
        const bool hairline = screenHairline(
            findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR), gc.screenPixelRatio());
        projected2DPlotBox(gc, limits, left, bottom, right, top, hairline);
        bool drawBox
            = (static_cast<GOOnOffProperty*>(findProperty(GO_BOX_PROPERTY_NAME_STR)))->asBool();
        bool xAxisAtBottom = (static_cast<GOTopBottomProperty*>(
                                  findProperty(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR)))
                                 ->isEqual(GO_PROPERTY_VALUE_BOTTOM_STR);
        bool yAxisAtLeft = (static_cast<GOLeftRightProperty*>(
                                findProperty(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR)))
                               ->isEqual(GO_PROPERTY_VALUE_LEFT_STR);
        const bool xAtOrigin
            = stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ORIGIN_STR);
        const bool yAtOrigin
            = stringCheck(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ORIGIN_STR);
        double originX = 0.;
        double originY = 0.;
        gc.toPixels(originCrossing(limits[0], limits[1]), originCrossing(limits[2], limits[3]),
            limits[4], originX, originY);
        if (hairline) {
            originX = pixelCenter(originX, gc.screenPixelRatio());
            originY = pixelCenter(originY, gc.screenPixelRatio());
        }
        if (xshown) {
            gc.color(xc->data());
            gc.setupDirectDraw();
            if (xAtOrigin) {
                gc.line(left, originY, right, originY);
            }
            if (drawBox || (xAxisAtBottom && !xAtOrigin)) {
                gc.line(left, bottom, right, bottom);
            }
            if (drawBox || (!xAxisAtBottom && !xAtOrigin)) {
                gc.line(left, top, right, top);
            }
            gc.releaseDirectDraw();
        }
        if (yshown) {
            gc.color(yc->data());
            gc.setupDirectDraw();
            if (yAtOrigin) {
                gc.line(originX, bottom, originX, top);
            }
            if (drawBox || (yAxisAtLeft && !yAtOrigin)) {
                gc.line(left, bottom, left, top);
            }
            if (drawBox || (!yAxisAtLeft && !yAtOrigin)) {
                gc.line(right, bottom, right, top);
            }
            gc.releaseDirectDraw();
        }
        return;
    }
    if ((static_cast<GOOnOffProperty*>(findProperty(GO_BOX_PROPERTY_NAME_STR)))->asBool()) {
        std::vector<double> model;
        gc.getModelviewMatrix(model);
        double xBack = model[2] > 0 ? limits[0] : limits[1];
        double yBack = model[6] > 0 ? limits[2] : limits[3];
        double zBack = model[10] > 0 ? limits[4] : limits[5];
        std::vector<double> xColor = xc->data();
        std::vector<double> yColor = yc->data();
        std::vector<double> zColor = zc->data();

        enum SegmentAxis : int
        {
            SegmentAxisX = 0,
            SegmentAxisY = 1,
            SegmentAxisZ = 2
        };
        struct Segment3D
        {
            double x0;
            double y0;
            double z0;
            double x1;
            double y1;
            double z1;
            SegmentAxis axis;
        };
        std::vector<Segment3D> segments = {
            { limits[0], limits[2], zBack, limits[1], limits[2], zBack, SegmentAxisX },
            { limits[0], limits[3], zBack, limits[1], limits[3], zBack, SegmentAxisX },
            { limits[0], yBack, limits[4], limits[1], yBack, limits[4], SegmentAxisX },
            { limits[0], yBack, limits[5], limits[1], yBack, limits[5], SegmentAxisX },
            { limits[0], limits[2], zBack, limits[0], limits[3], zBack, SegmentAxisY },
            { limits[1], limits[2], zBack, limits[1], limits[3], zBack, SegmentAxisY },
            { xBack, limits[2], limits[4], xBack, limits[3], limits[4], SegmentAxisY },
            { xBack, limits[2], limits[5], xBack, limits[3], limits[5], SegmentAxisY },
            { xBack, limits[2], limits[4], xBack, limits[2], limits[5], SegmentAxisZ },
            { xBack, limits[3], limits[4], xBack, limits[3], limits[5], SegmentAxisZ },
            { limits[0], yBack, limits[4], limits[0], yBack, limits[5], SegmentAxisZ },
            { limits[1], yBack, limits[4], limits[1], yBack, limits[5], SegmentAxisZ },
        };
        // BoxStyle 'full' completes the cube with the three edges at the front corner
        // (none of which lie on a back plane); 'back' (default) draws the back wireframe only.
        if (stringCheck(GO_BOX_STYLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FULL_STR)) {
            double xFront = (xBack == limits[0]) ? limits[1] : limits[0];
            double yFront = (yBack == limits[2]) ? limits[3] : limits[2];
            double zFront = (zBack == limits[4]) ? limits[5] : limits[4];
            segments.push_back(
                { limits[0], yFront, zFront, limits[1], yFront, zFront, SegmentAxisX });
            segments.push_back(
                { xFront, limits[2], zFront, xFront, limits[3], zFront, SegmentAxisY });
            segments.push_back(
                { xFront, yFront, limits[4], xFront, yFront, limits[5], SegmentAxisZ });
        }
        std::vector<Segment3D> uniqueSegments;
        uniqueSegments.reserve(segments.size());
        for (const auto& segment : segments) {
            bool exists = false;
            for (const auto& other : uniqueSegments) {
                bool sameDirection = segment.x0 == other.x0 && segment.y0 == other.y0
                    && segment.z0 == other.z0 && segment.x1 == other.x1 && segment.y1 == other.y1
                    && segment.z1 == other.z1;
                bool oppositeDirection = segment.x0 == other.x1 && segment.y0 == other.y1
                    && segment.z0 == other.z1 && segment.x1 == other.x0 && segment.y1 == other.y0
                    && segment.z1 == other.z0;
                if (sameDirection || oppositeDirection) {
                    exists = true;
                    break;
                }
            }
            if (!exists) {
                uniqueSegments.push_back(segment);
            }
        }
        std::vector<double> xSegments;
        std::vector<double> ySegments;
        std::vector<double> zSegments;
        xSegments.reserve(uniqueSegments.size() * 6);
        ySegments.reserve(uniqueSegments.size() * 6);
        zSegments.reserve(uniqueSegments.size() * 6);
        std::vector<double>* const segmentBuckets[3] = { &xSegments, &ySegments, &zSegments };
        for (const auto& segment : uniqueSegments) {
            appendSegment3D(*segmentBuckets[segment.axis], segment.x0, segment.y0, segment.z0,
                segment.x1, segment.y1, segment.z1);
        }
        gc.color(xColor);
        gc.lineSegments3D(xSegments);
        gc.color(yColor);
        gc.lineSegments3D(ySegments);
        gc.color(zColor);
        gc.lineSegments3D(zSegments);
    }
    std::vector<double> xSegments;
    std::vector<double> ySegments;
    std::vector<double> zSegments;
    if (xshown) {
        appendSegment3D(xSegments, limits[0], x1pos[1], x1pos[2], limits[1], x1pos[1], x1pos[2]);
    }
    if (yshown) {
        appendSegment3D(ySegments, y1pos[0], limits[2], y1pos[2], y1pos[0], limits[3], y1pos[2]);
    }
    if (zshown) {
        appendSegment3D(zSegments, z1pos[0], z1pos[1], limits[4], z1pos[0], z1pos[1], limits[5]);
    }
    gc.color(xc->data());
    gc.lineSegments3D(xSegments);
    gc.color(yc->data());
    gc.lineSegments3D(ySegments);
    gc.color(zc->data());
    gc.lineSegments3D(zSegments);
}
//=============================================================================
bool
GOAxis::plotBoxFollowsDecorations()
{
    // A polar axes keeps its own layout.
    return !usesUiAxesLayout() && !isPolarAxes() && isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)
        && stringCheck(
            GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR);
}
//=============================================================================
bool
GOAxis::defaultPlotBoxInPixels(std::vector<double>& box)
{
    if (!plotBoxFollowsDecorations()) {
        return false;
    }
    std::vector<double> outer(getPropertyVectorAsPixels(GO_OUTER_POSITION_PROPERTY_NAME_STR));
    std::vector<double> margins;
    if (outer.size() < 4 || !(outer[2] > 0.) || !(outer[3] > 0.)
        || !defaultPlotBoxMargins(outer, margins)) {
        return false;
    }
    box = { outer[0] + margins[0], outer[1] + margins[1], outer[2] - margins[0] - margins[2],
        outer[3] - margins[1] - margins[3] };
    return box[2] > 0. && box[3] > 0.;
}
//=============================================================================
bool
GOAxis::defaultPlotBoxMargins(const std::vector<double>& outer, std::vector<double>& margins)
{
    // Shares of the outer box in normalized units; in other units, the lengths they had
    // when the units changed.
    if (m_plotBoxMarginPixels.size() == 4) {
        margins = m_plotBoxMarginPixels;
        return true;
    }
    // a chart keeps the margins of the box it was given: its colorbar takes room from the plot box
    std::vector<double> given;
    const std::vector<double> shareOf
        = axesLayoutChartOuterPosition(this, given) ? layoutUnitsToPixels(given) : outer;
    if (shareOf.size() < 4) {
        return false;
    }
    margins = { PLOT_BOX_LEFT_MARGIN * shareOf[2], PLOT_BOX_BOTTOM_MARGIN * shareOf[3],
        PLOT_BOX_RIGHT_MARGIN * shareOf[2], PLOT_BOX_TOP_MARGIN * shareOf[3] };
    return true;
}
//=============================================================================
int
GOAxis::fitSubplotCell()
{
    GOGenericProperty* cellProperty
        = findProperty(GO_SUBPLOT_CELL_INTERNAL_PROPERTY_NAME_STR, false);
    if (!cellProperty || isPolarAxes() || usesUiAxesLayout()
        || !stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR)) {
        return -1;
    }
    const std::vector<double> cell
        = findVectorDoubleProperty(GO_SUBPLOT_CELL_INTERNAL_PROPERTY_NAME_STR);
    if (cell.size() < 6 || !(cell[0] >= 1.) || !(cell[1] >= 1.) || !(cell[4] > 0.)
        || !(cell[5] > 0.)) {
        return -1;
    }
    double width = 0;
    double height = 0;
    if (!graphicsParentSizeInPixels(this, getParentFigure(), width, height) || !(width > 0.)
        || !(height > 0.)) {
        return -1;
    }
    // An axes moved since subplot placed it, or since it was fitted, is no longer a cell.
    GOFourVectorProperty* hp
        = static_cast<GOFourVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR));
    const std::vector<double> current = hp->data();
    auto sameBox = [&](const std::vector<double>& box, size_t offset) {
        for (size_t k = 0; k < 4; ++k) {
            if (std::abs(current[k] - box[offset + k]) > 1e-9) {
                return false;
            }
        }
        return true;
    };
    if (current.size() < 4
        || (!sameBox(cell, 2)
            && !(m_subplotFittedPosition.size() == 4 && sameBox(m_subplotFittedPosition, 0)))) {
        static_cast<GOSixVectorProperty*>(cellProperty)->value(0., 0., 0., 0., 0., 0.);
        clearChanged(GO_SUBPLOT_CELL_INTERNAL_PROPERTY_NAME_STR);
        m_subplotFittedPosition.clear();
        return -1;
    }
    // Room of the decorations on each side: the margin of the grid cell, up to the parent;
    // on the right side of the grid, the distance to the parent.
    const double cellWidth = DEFAULT_PLOT_BOX_WIDTH
        / (cell[1] - SUBPLOT_CELL_MARGINS[0] - SUBPLOT_CELL_MARGINS[2]) * width;
    const double cellHeight = DEFAULT_PLOT_BOX_HEIGHT
        / (cell[0] - SUBPLOT_CELL_MARGINS[1] - SUBPLOT_CELL_MARGINS[3]) * height;
    const double left = cell[2] * width;
    const double bottom = cell[3] * height;
    const double right = (cell[2] + cell[4]) * width;
    const double top = (cell[3] + cell[5]) * height;
    const double room[4] = { std::min(SUBPLOT_CELL_MARGINS[0] * cellWidth, left),
        std::min(SUBPLOT_CELL_MARGINS[1] * cellHeight, bottom),
        std::abs(right - (1. - PLOT_BOX_RIGHT_MARGIN) * width) <= 1e-6 * width
            ? width - right
            : SUBPLOT_CELL_MARGINS[2] * cellWidth,
        std::min(SUBPLOT_CELL_MARGINS[3] * cellHeight, height - top) };
    // The decorations of a 3D view count while its camera is automatic, not in perspective;
    // moving the camera by hand keeps the room they took.
    const bool perspective
        = stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR);
    const bool cameraAuto = isAuto(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    const std::vector<double> inset
        = is2D() || (cameraAuto && !perspective) ? tightInsetPixels() : std::vector<double>(4, 0.);
    double shrink[4];
    bool needChanged = false;
    // the decorations of a 3D view move a little with its plot box: a pixel settles the fit
    const double needTolerance = is2D() ? 0.05 : 1.0;
    for (size_t k = 0; k < 4; ++k) {
        shrink[k] = std::max(0., inset[k] - std::max(0., room[k]));
        if (!is2D() && !perspective
            && (!cameraAuto || std::abs(shrink[k] - m_subplotCellNeed[k]) <= needTolerance)) {
            shrink[k] = m_subplotCellNeed[k];
        }
        needChanged = needChanged || std::abs(shrink[k] - m_subplotCellNeed[k]) > 0.05;
        m_subplotCellNeed[k] = shrink[k];
    }
    // The cells of a grid stay aligned: each side shrinks by the most any of them needs.
    GOGObjectsProperty* parentProperty
        = static_cast<GOGObjectsProperty*>(findProperty(GO_PARENT_PROPERTY_NAME_STR));
    GraphicsObject* parentObject = nullptr;
    if (!parentProperty->data().empty()) {
        const int64 parentHandle = parentProperty->data()[0];
        parentObject = parentHandle < HANDLE_OFFSET_OBJECT
            ? static_cast<GraphicsObject*>(findGOFigure(parentHandle))
            : findGraphicsObject(parentHandle, false);
    }
    if (parentObject) {
        GOGObjectsProperty* siblings = static_cast<GOGObjectsProperty*>(
            parentObject->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        for (int64 handle : siblings ? siblings->data() : std::vector<int64>()) {
            GOAxis* other = dynamic_cast<GOAxis*>(findGraphicsObject(handle, false));
            if (!other || other == this
                || !other->findProperty(GO_SUBPLOT_CELL_INTERNAL_PROPERTY_NAME_STR, false)) {
                continue;
            }
            const std::vector<double> otherCell
                = other->findVectorDoubleProperty(GO_SUBPLOT_CELL_INTERNAL_PROPERTY_NAME_STR);
            if (otherCell.size() < 2 || otherCell[0] != cell[0] || otherCell[1] != cell[1]) {
                continue;
            }
            for (size_t k = 0; k < 4; ++k) {
                shrink[k] = std::max(shrink[k], other->m_subplotCellNeed[k]);
            }
            if (needChanged) {
                other->markStateDirty();
            }
        }
    }
    std::vector<double> fitted = { (left + shrink[0]) / width, (bottom + shrink[1]) / height,
        (right - left - shrink[0] - shrink[2]) / width,
        (top - bottom - shrink[1] - shrink[3]) / height };
    if (!(fitted[2] * width >= 1.) || !(fitted[3] * height >= 1.)) {
        return 0;
    }
    bool moved = false;
    for (size_t k = 0; k < 4; ++k) {
        const double pixels = (k % 2 == 0) ? width : height;
        moved = moved || std::abs(fitted[k] - current[k]) * pixels > 0.05;
    }
    if (!moved) {
        return 0;
    }
    hp->value(fitted[0], fitted[1], fitted[2], fitted[3]);
    hp->clearModified();
    m_subplotFittedPosition = hp->data();
    return 1;
}
//=============================================================================
std::vector<double>
GOAxis::plotBoxInsideOuterPixels(const std::vector<double>& outer)
{
    std::vector<double> margins;
    if (outer.size() < 4 || !defaultPlotBoxMargins(outer, margins)) {
        return {};
    }
    const std::vector<double> inset = tightInsetPixels();
    // The room the decorations need is counted between whole pixels, then moved to the edges
    // of the default box: 72.8 pixels on the left of a 560 wide figure are 73 whole ones.
    const double defaultLeft = outer[0] + margins[0];
    const double defaultBottom = outer[1] + margins[1];
    const double defaultRight = outer[0] + outer[2] - margins[2];
    const double defaultTop = outer[1] + outer[3] - margins[3];
    const double left = std::max(margins[0], inset[0] + defaultLeft - wholePixel(defaultLeft));
    const double bottom
        = std::max(margins[1], inset[1] + defaultBottom - wholePixel(defaultBottom));
    const double right = std::max(margins[2], inset[2] + wholePixel(defaultRight) - defaultRight);
    const double top = std::max(margins[3], inset[3] + wholePixel(defaultTop) - defaultTop);
    return { outer[0] + left, outer[1] + bottom, outer[2] - left - right, outer[3] - bottom - top };
}
//=============================================================================
bool
GOAxis::fitPlotBoxToDecorations()
{
    if (!plotBoxFollowsDecorations()) {
        return fitSubplotCell() > 0;
    }
    // Outside legends and colorbars were placed for the room the tick labels and labels
    // took then.
    refreshAxesLayoutDecorations(this);
    // A geometry the user just set is not consumed yet: it decides the mode first.
    if (hasChanged(GO_POSITION_PROPERTY_NAME_STR) || hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR)
        || hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR) || hasChanged(GO_UNITS_PROPERTY_NAME_STR)
        || hasChanged(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR)) {
        return false;
    }
    double width = 0;
    double height = 0;
    if (!graphicsParentSizeInPixels(this, getParentFigure(), width, height)) {
        return false;
    }
    std::vector<double> outer(getPropertyVectorAsPixels(GO_OUTER_POSITION_PROPERTY_NAME_STR));
    std::vector<double> box(getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
    if (outer.size() < 4 || box.size() < 4 || !(outer[2] > 0.) || !(outer[3] > 0.)) {
        return false;
    }
    const std::vector<double> fitted = plotBoxInsideOuterPixels(outer);
    if (fitted.size() < 4 || fitted[2] < 1. || fitted[3] < 1.) {
        return false;
    }
    m_titleRepackShrink = 0.0;
    bool moved = false;
    for (size_t k = 0; k < 4; ++k) {
        moved = moved || std::abs(fitted[k] - box[k]) > 0.05;
    }
    if (!moved) {
        return false;
    }
    std::wstring currentUnits = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    std::vector<double> convertedPosition = convertFromPixelsPixelOrigin(
        currentUnits, fitted[0], fitted[1], fitted[2], fitted[3], width, height);
    GOFourVectorProperty* hp
        = static_cast<GOFourVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR));
    hp->value(
        convertedPosition[0], convertedPosition[1], convertedPosition[2], convertedPosition[3]);
    hp->clearModified();
    // the axes placed this box itself: a later update does not take it for a user Position
    m_settledPosition = hp->data();
    return true;
}
//=============================================================================
void
GOAxis::refitPlotBox()
{
    // Inside its own update the axes fits its plot box itself; a label still in its update
    // defers the fit, so what the axes writes on it is not read as a user change.
    if (m_updateDepth == 0 && fitPlotBoxToDecorations()) {
        markStateDirty();
    }
}
//=============================================================================
void
GOAxis::rePackTitleArea()
{
    if (fitSubplotCell() >= 0) {
        return;
    }
    if (!isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    if (fitPlotBoxToDecorations()) {
        return;
    }
    int titleHeight = 0;
    bool hasTitleText = false;
    bool hasSubtitleText = false;
    GOText* title = axisTextObject(this, GO_TITLE_PROPERTY_NAME_STR);
    if (title && axisTextHasString(this, GO_TITLE_PROPERTY_NAME_STR)) {
        hasTitleText = true;
        titleHeight = static_cast<int>(std::lround(title->getLineBlockHeightInPixels()));
    }
    GOText* subtitle = axisTextObject(this, GO_SUBTITLE_PROPERTY_NAME_STR);
    if (subtitle && axisTextHasString(this, GO_SUBTITLE_PROPERTY_NAME_STR)) {
        hasSubtitleText = true;
        titleHeight += static_cast<int>(std::lround(subtitle->getLineBlockHeightInPixels()));
    }
    if (titleHeight == 0 && m_titleRepackShrink == 0.0) {
        return;
    }
    std::vector<double> outerpos(getPropertyVectorAsPixels(GO_OUTER_POSITION_PROPERTY_NAME_STR));
    double width = 0;
    double height = 0;
    graphicsParentSizeInPixels(this, getParentFigure(), width, height);
    double defaultPosX0 = outerpos[2] * 0.13 + outerpos[0];
    double defaultPosY0 = outerpos[3] * 0.11 + outerpos[1];
    double defaultPosWidth = outerpos[2] * 0.775;
    double defaultPosHeight = outerpos[3] * 0.815;
    std::vector<double> position(getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
    double posx0 = position.size() >= 4 ? position[0] : defaultPosX0;
    double posy0 = position.size() >= 4 ? position[1] : defaultPosY0;
    double poswidth = position.size() >= 4 ? position[2] : defaultPosWidth;
    double posheight = position.size() >= 4 ? position[3] : defaultPosHeight;
    bool defaultAxesPosition = std::abs(posx0 - defaultPosX0) < 1.0
        && std::abs(posy0 - defaultPosY0) < 1.0 && std::abs(poswidth - defaultPosWidth) < 1.0;
    // Give back the room taken by the previous call first, so a shorter title or
    // a taller figure restores the axes height instead of shrinking it for good.
    const double previousShrink = m_titleRepackShrink * height;
    posheight += previousShrink;
    m_titleRepackShrink = 0.0;
    double topMargin = outerpos[1] + outerpos[3] - (posy0 + posheight);
    double requiredTopMargin = titleHeight * 0.9;
    if (defaultAxesPosition && hasTitleText && hasSubtitleText) {
        // A title stacked above a subtitle is packed slightly tighter than the sum of two full line
        // heights: about 0.965 of the combined height is reserved. That keeps the default axes
        // height (0.815) until the title font really overflows the top margin (~16 pt with a
        // subtitle on the default figure), instead of shrinking one font step too early.
        requiredTopMargin = titleHeight * 0.965;
    }
    if (isPolarAxes() && titleHeight > 0) {
        requiredTopMargin = polarTitleTopMargin(this, poswidth, posheight);
    }
    if (titleHeight > 0 && requiredTopMargin > topMargin) {
        const double shrink
            = std::max(0.0, std::min(requiredTopMargin - topMargin, posheight - 1.0));
        posheight -= shrink;
        m_titleRepackShrink = height > 0 ? shrink / height : 0.0;
    }

    std::wstring currentUnits = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    std::vector<double> convertedPosition = convertFromPixelsPixelOrigin(
        currentUnits, posx0, posy0, poswidth, posheight, width, height);
    GOFourVectorProperty* hp
        = static_cast<GOFourVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR));
    hp->value(
        convertedPosition[0], convertedPosition[1], convertedPosition[2], convertedPosition[3]);
    hp->clearModified();
    m_settledPosition = hp->data();
}
//=============================================================================
void
GOAxis::fitPolarBoxToThetaLabels()
{
    if (!isPolarAxes() || usesUiAxesLayout() || !isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    double width = 0;
    double height = 0;
    if (!graphicsParentSizeInPixels(this, getParentFigure(), width, height)) {
        return;
    }
    std::vector<double> outer(getPropertyVectorAsPixels(GO_OUTER_POSITION_PROPERTY_NAME_STR));
    std::vector<double> box(getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
    if (outer.size() < 4 || box.size() < 4) {
        return;
    }
    // the box before the labels took their room
    const double* taken = m_polarLabelShrink;
    const double base[4] = { box[0] - taken[0], box[1] - taken[1], box[2] + taken[0] + taken[2],
        box[3] + taken[1] + taken[3] };
    const double margins[4] = { base[0] - outer[0], base[1] - outer[1],
        outer[0] + outer[2] - (base[0] + base[2]), outer[1] + outer[3] - (base[1] + base[3]) };
    const std::vector<double> inset = polarThetaLabelInsetPixels(this, m_font);
    double shrink[4];
    bool changed = false;
    for (int k = 0; k < 4; ++k) {
        shrink[k] = std::max(0., inset[k] - margins[k]);
        changed = changed || std::fabs(shrink[k] - taken[k]) > 0.05;
    }
    const double fitted[4] = { base[0] + shrink[0], base[1] + shrink[1],
        base[2] - shrink[0] - shrink[2], base[3] - shrink[1] - shrink[3] };
    if (!changed || fitted[2] < 1. || fitted[3] < 1.) {
        return;
    }
    std::copy(std::begin(shrink), std::end(shrink), std::begin(m_polarLabelShrink));
    std::vector<double> converted
        = convertFromPixelsPixelOrigin(findStringProperty(GO_UNITS_PROPERTY_NAME_STR), fitted[0],
            fitted[1], fitted[2], fitted[3], width, height);
    auto* position
        = static_cast<GOFourVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR));
    position->value(converted[0], converted[1], converted[2], converted[3]);
    position->clearModified();
    setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, converted[0], converted[1],
        converted[2], converted[3]);
    clearChanged(GO_INNER_POSITION_PROPERTY_NAME_STR);
    m_settledPosition = position->data();
}
//=============================================================================
void
GOAxis::rePackFigure(bool force)
{
    if (fitSubplotCell() >= 0) {
        return;
    }
    bool outerPositionChanged = hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    if (!isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR) && !outerPositionChanged) {
        return;
    }
    if (!outerPositionChanged) {
        // the tick labels and the labels can change at any update, a title change is flagged
        if (force) {
            rePackTitleArea();
        } else {
            fitPlotBoxToDecorations();
        }
        return;
    }
    std::vector<double> outerpos(getPropertyVectorAsPixels(GO_OUTER_POSITION_PROPERTY_NAME_STR));
    std::vector<double> box = positionFromOuterPixels(outerpos);
    // A box laid out from its new outer box takes the room its decorations need, as it does
    // at any later update: the passes of this update settle it.
    if (plotBoxFollowsDecorations()) {
        const std::vector<double> fitted = plotBoxInsideOuterPixels(outerpos);
        if (fitted.size() == 4 && fitted[2] >= 1. && fitted[3] >= 1.) {
            box = fitted;
        }
    }
    if (box.size() < 4) {
        return;
    }
    double width = 0;
    double height = 0;
    graphicsParentSizeInPixels(this, getParentFigure(), width, height);
    std::wstring currentUnits = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    std::vector<double> convertedPosition
        = convertFromPixelsPixelOrigin(currentUnits, box[0], box[1], box[2], box[3], width, height);
    GOFourVectorProperty* hp
        = static_cast<GOFourVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR));
    hp->value(
        convertedPosition[0], convertedPosition[1], convertedPosition[2], convertedPosition[3]);
    hp->clearModified();
}
//=============================================================================
std::vector<double>
GOAxis::positionFromOuterPixels(const std::vector<double>& outerpos)
{
    if (outerpos.size() < 4) {
        return {};
    }
    int titleHeight = 0;
    int xlabelHeight = 0;
    int ylabelHeight = 0;
    int zlabelHeight = 0;
    int maxLabelHeight = 0;
    int tickHeight = 0;
    int maxTickWidth = 0;
    int maxTickHeight = 0;
    GOGObjectsProperty* lbl
        = static_cast<GOGObjectsProperty*>(findProperty(GO_X_LABEL_PROPERTY_NAME_STR));
    // The text objects always exist, so room is reserved only for labels that carry a string:
    // getTextHeightInPixels ignores the string and always reports a full line height.
    if (axisTextHasString(this, GO_X_LABEL_PROPERTY_NAME_STR)) {
        GOText* fp = static_cast<GOText*>(findGraphicsObject(lbl->data()[0]));
        xlabelHeight = fp->getTextHeightInPixels();
    }
    // A rotated tick label occupies the bounding box of its rotated glyph run.
    auto rotatedExtent = [](int& w, int& h, double angleDeg) {
        if (angleDeg == 0.0) {
            return;
        }
        const double a = angleDeg * M_PI / 180.0;
        const double c = std::fabs(std::cos(a));
        const double s = std::fabs(std::sin(a));
        const int rw = static_cast<int>(std::lround(w * c + h * s));
        const int rh = static_cast<int>(std::lround(w * s + h * c));
        w = rw;
        h = rh;
    };
    double xTickRotation = findScalarDoubleProperty(GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    double yTickRotation = findScalarDoubleProperty(GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    double zTickRotation = findScalarDoubleProperty(GO_Z_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    GOStringVectorProperty* gp
        = static_cast<GOStringVectorProperty*>(findProperty(GO_X_TICK_LABEL_PROPERTY_NAME_STR));
    std::vector<std::wstring> xlabels(gp->data());
    for (int i = 0; i < xlabels.size(); i++) {
        int tickW = 0;
        int tickH = 0;
        measureGOText(xlabels[i], m_font, tickW, tickH);
        rotatedExtent(tickW, tickH, xTickRotation);
        maxTickWidth = std::max(maxTickWidth, tickW);
        maxTickHeight = std::max(maxTickHeight, tickH);
    }
    lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_Y_LABEL_PROPERTY_NAME_STR));
    if (axisTextHasString(this, GO_Y_LABEL_PROPERTY_NAME_STR)) {
        GOText* fp = static_cast<GOText*>(findGraphicsObject(lbl->data()[0]));
        ylabelHeight = fp->getTextHeightInPixels();
    }
    gp = static_cast<GOStringVectorProperty*>(findProperty(GO_Y_TICK_LABEL_PROPERTY_NAME_STR));
    std::vector<std::wstring> ylabels(gp->data());
    for (int i = 0; i < ylabels.size(); i++) {
        int tickW = 0;
        int tickH = 0;
        measureGOText(ylabels[i], m_font, tickW, tickH);
        rotatedExtent(tickW, tickH, yTickRotation);
        maxTickWidth = std::max(maxTickWidth, tickW);
        maxTickHeight = std::max(maxTickHeight, tickH);
    }
    lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_Z_LABEL_PROPERTY_NAME_STR));
    if (axisTextHasString(this, GO_Z_LABEL_PROPERTY_NAME_STR)) {
        GOText* fp = static_cast<GOText*>(findGraphicsObject(lbl->data()[0]));
        zlabelHeight = fp->getTextHeightInPixels();
    }
    gp = static_cast<GOStringVectorProperty*>(findProperty(GO_Z_TICK_LABEL_PROPERTY_NAME_STR));
    std::vector<std::wstring> zlabels(gp->data());
    for (int i = 0; i < zlabels.size(); i++) {
        int tickW = 0;
        int tickH = 0;
        measureGOText(zlabels[i], m_font, tickW, tickH);
        rotatedExtent(tickW, tickH, zTickRotation);
        maxTickWidth = std::max(maxTickWidth, tickW);
        maxTickHeight = std::max(maxTickHeight, tickH);
    }
    lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_TITLE_PROPERTY_NAME_STR));
    if (axisTextHasString(this, GO_TITLE_PROPERTY_NAME_STR)) {
        GOText* fp = static_cast<GOText*>(findGraphicsObject(lbl->data()[0]));
        titleHeight = static_cast<int>(std::lround(fp->getLineBlockHeightInPixels()));
    }
    lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_SUBTITLE_PROPERTY_NAME_STR));
    if (axisTextHasString(this, GO_SUBTITLE_PROPERTY_NAME_STR)) {
        GOText* fp = static_cast<GOText*>(findGraphicsObject(lbl->data()[0]));
        titleHeight += static_cast<int>(std::lround(fp->getLineBlockHeightInPixels()));
    }
    tickHeight = static_cast<int>(std::lround(FontMetrics::lineHeightPixels(
        m_font.family, fontSpecPixelSize(m_font), m_font.bold, m_font.italic)));
    maxLabelHeight = std::max(titleHeight, xlabelHeight);
    maxLabelHeight = std::max(maxLabelHeight, ylabelHeight);
    maxLabelHeight = std::max(maxLabelHeight, zlabelHeight);
    double leftInset = std::max(4.0, static_cast<double>(maxTickWidth + ylabelHeight + 4));
    double bottomInset = std::max(4.0, static_cast<double>(maxTickHeight + xlabelHeight + 4));
    double rightInset = 4.0;
    double topInset = std::max(4.0, static_cast<double>(titleHeight + 4));
    double posx0 = outerpos[2] * 0.13 + outerpos[0];
    double posy0 = outerpos[3] * 0.11 + outerpos[1];
    double poswidth = outerpos[2] * 0.775;
    double posheight = outerpos[3] * 0.815;
    if ((maxTickWidth == 0) && (maxTickHeight == 0) && (maxLabelHeight == 0)) {
        return { posx0, posy0, poswidth, posheight };
    }
    double leftMargin = std::max(outerpos[2] * 0.13, leftInset);
    double bottomMargin = std::max(outerpos[3] * 0.11, bottomInset);
    double rightMargin = std::max(outerpos[2] * 0.095, rightInset);
    double topMargin = std::max(outerpos[3] * 0.075, topInset);
    m_titleRepackShrink = 0.0;
    posx0 = outerpos[0] + leftMargin;
    posy0 = outerpos[1] + bottomMargin;
    poswidth = outerpos[2] - leftMargin - rightMargin;
    posheight = outerpos[3] - bottomMargin - topMargin;
    return { posx0, posy0, poswidth, posheight };
}
//=============================================================================
void
GOAxis::refreshOuterPositionFromPosition()
{
    double shares[4];
    const bool inSubplotCell = subplotCellLooseShares(shares);
    if (isPolarAxes() || usesUiAxesLayout()
        || (!inSubplotCell
            && !stringCheck(
                GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_INNERPOSITION_STR))) {
        return;
    }
    const std::vector<double> settled = m_settledPosition;
    m_settledPosition.clear();
    updateOuterPositionFromPosition();
    m_settledPosition = settled;
}
//=============================================================================
// Margins [left bottom right top] of a subplot cell as shares of its outer box: those of its
// grid cell, or the distance to the parent edge on a side of the grid. False for no such cell.
bool
GOAxis::subplotCellLooseShares(double shares[4])
{
    const std::vector<double> cell
        = findVectorDoubleProperty(GO_SUBPLOT_CELL_INTERNAL_PROPERTY_NAME_STR);
    if (cell.size() < 6 || !(cell[0] >= 1.) || !(cell[1] >= 1.) || !(cell[4] > 0.)
        || !(cell[5] > 0.)) {
        return false;
    }
    const double cellWidth
        = DEFAULT_PLOT_BOX_WIDTH / (cell[1] - SUBPLOT_CELL_MARGINS[0] - SUBPLOT_CELL_MARGINS[2]);
    const double cellHeight
        = DEFAULT_PLOT_BOX_HEIGHT / (cell[0] - SUBPLOT_CELL_MARGINS[1] - SUBPLOT_CELL_MARGINS[3]);
    const double tolerance = 1e-9;
    const double right = cell[2] + cell[4];
    const double top = cell[3] + cell[5];
    shares[0] = std::abs(cell[2] - PLOT_BOX_LEFT_MARGIN) <= tolerance
        ? cell[2]
        : SUBPLOT_CELL_MARGINS[0] * cellWidth;
    shares[1] = std::abs(cell[3] - PLOT_BOX_BOTTOM_MARGIN) <= tolerance
        ? cell[3]
        : SUBPLOT_CELL_MARGINS[1] * cellHeight;
    shares[2] = std::abs(right - (1. - PLOT_BOX_RIGHT_MARGIN)) <= tolerance
        ? 1. - right
        : SUBPLOT_CELL_MARGINS[2] * cellWidth;
    shares[3] = std::abs(top - (1. - PLOT_BOX_TOP_MARGIN)) <= tolerance
        ? 1. - top
        : SUBPLOT_CELL_MARGINS[3] * cellHeight;
    return true;
}
//=============================================================================
// A Position set by the user moves OuterPosition too: the outer box is the position grown by the
// larger of the loose inset (shares of the outer box) and the tight inset.
void
GOAxis::updateOuterPositionFromPosition()
{
    if (findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR) == m_settledPosition) {
        return;
    }
    if (m_outerPositionFromUser) {
        return;
    }
    double width = 0;
    double height = 0;
    if (!graphicsParentSizeInPixels(this, getParentFigure(), width, height)) {
        return;
    }
    std::vector<double> box(getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
    if (box.size() < 4) {
        return;
    }
    std::vector<double> inset = tightInsetPixels();
    double shares[4] = { PLOT_BOX_LEFT_MARGIN, PLOT_BOX_BOTTOM_MARGIN, PLOT_BOX_RIGHT_MARGIN,
        PLOT_BOX_TOP_MARGIN };
    subplotCellLooseShares(shares);
    // On each side, the larger of the loose margin and the room the decorations take. In
    // normalized units the loose margins are shares of the outer box without decorations,
    // even on the sides where the decorations take more.
    const bool normalized
        = stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    const double looseWidth = normalized ? box[2] / (1. - shares[0] - shares[2]) : width;
    const double looseHeight = normalized ? box[3] / (1. - shares[1] - shares[3]) : height;
    const double left = std::max(shares[0] * looseWidth, inset[0]);
    const double bottom = std::max(shares[1] * looseHeight, inset[1]);
    const double right = std::max(shares[2] * looseWidth, inset[2]);
    const double top = std::max(shares[3] * looseHeight, inset[3]);
    std::wstring units = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    std::vector<double> outer = convertFromPixelsPixelOrigin(units, box[0] - left, box[1] - bottom,
        box[2] + left + right, box[3] + bottom + top, width, height);
    for (double& value : outer) {
        // an edge of the parent is 0, not a rounding error away from it
        if (std::abs(value) < 1e-12) {
            value = 0.;
        }
    }
    auto* outerProperty
        = static_cast<GOFourVectorProperty*>(findProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR));
    outerProperty->value(outer[0], outer[1], outer[2], outer[3]);
    clearChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR);
}
//=============================================================================
// Height the title and subtitle take above the Position box, 2D or 3D: their lines and a
// gap of a quarter point per point each.
static double
titleStackInsetPixels(GOAxis* axis)
{
    double extent = 0.;
    for (const std::wstring& name :
        { std::wstring(GO_TITLE_PROPERTY_NAME_STR), std::wstring(GO_SUBTITLE_PROPERTY_NAME_STR) }) {
        if (GOText* text = axisTextObject(axis, name); text && axisTextHasString(axis, name)) {
            const std::wstring lines = text->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
            extent += text->getLineBlockHeightInPixels()
                    * (1. + static_cast<double>(std::count(lines.begin(), lines.end(), L'\n')))
                + 0.25 * fontSizeInPoints(text) * 96. / 72.;
        }
    }
    return extent;
}
//=============================================================================
// Space taken by tick labels, axis labels and titles around the axes box, in pixels
// [left bottom right top]. Calibrated: a tick label sits a gap of 0.4 em away
// from the box and overhangs its tick by half its size; a label or title adds one line height.
std::vector<double>
GOAxis::tightInsetPixels()
{
    std::vector<double> box(getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
    if (box.size() < 4 || !(box[2] > 0.) || !(box[3] > 0.)) {
        return { 0., 0., 0., 0. };
    }
    // a view angle set by hand frames the scene itself, as does in perspective a camera
    // placed or aimed by hand: the decorations take no room
    if (!isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)
        || (!is2D()
            && stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)
            && (!isAuto(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR)
                || !isAuto(GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR)))) {
        return { 0., 0., 0., 0. };
    }
    if (!is2D() && measuredAxis != this) {
        return tightInsetPixels3D(true);
    }
    double left = 0.;
    double bottom = 0.;
    double right = 0.;
    double top = 0.;
    double xTickDepth = 0.;
    double yTickDepth = 0.;
    rulerTickExtent2D(true, xTickDepth, left, right);
    rulerTickExtent2D(false, yTickDepth, bottom, top);
    const bool xAtTop
        = stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR);
    const bool yAtRight
        = stringCheck(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RIGHT_STR);
    auto labelLines = [](const std::wstring& text) {
        return 1. + static_cast<double>(std::count(text.begin(), text.end(), L'\n'));
    };
    // Depth of a ruler label across its ruler: its height, or its box turned by a Rotation
    // of the user. A ruler without tick labels keeps its label at a fixed gap.
    auto labelExtra = [&](const std::wstring& name, bool xRuler, double tickDepth) {
        GOText* label = axisTextObject(this, name);
        // a label placed by the user or hidden takes no room
        if (!label || !axisTextHasString(this, name)
            || !label->isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)
            || label->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            return 0.;
        }
        double depth = label->getLineBlockHeightInPixels()
            * labelLines(label->findStringProperty(GO_STRING_PROPERTY_NAME_STR));
        if (!label->isAuto(GO_ROTATION_MODE_PROPERTY_NAME_STR)) {
            std::vector<double> textBox
                = label->findVectorDoubleProperty(GO_BOUNDING_BOX_PROPERTY_NAME_STR);
            const double width = textBox.size() >= 4 ? textBox[2] : 0.;
            const double angle
                = label->findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR) * M_PI / 180.0;
            const double c = std::fabs(std::cos(angle));
            const double s = std::fabs(std::sin(angle));
            depth = xRuler ? width * s + depth * c : width * c + depth * s;
        }
        const double margin = xRuler ? X_LABEL_TIGHT_MARGIN : Y_LABEL_TIGHT_MARGIN;
        const double bare = tickDepth > 0. ? 0. : BARE_RULER_LABEL_GAP + 1. - margin;
        return bare + depth + margin;
    };
    const double xLabelExtra = labelExtra(GO_X_LABEL_PROPERTY_NAME_STR, true, xTickDepth);
    const double yLabelExtra = labelExtra(GO_Y_LABEL_PROPERTY_NAME_STR, false, yTickDepth);
    // The label comes after the tick labels of its own ruler; the overhang of the tick
    // labels of the other ruler does not push it.
    if (xAtTop) {
        top = std::max(top, xTickDepth + xLabelExtra);
    } else {
        bottom = std::max(bottom, xTickDepth + xLabelExtra);
    }
    if (yAtRight) {
        right = std::max(right, yTickDepth + yLabelExtra);
    } else {
        left = std::max(left, yTickDepth + yLabelExtra);
        if (isDualYAxis()) {
            right = std::max(right, yTickDepth);
        }
    }
    // The common exponent of the tick labels, the unit of a duration ruler or the date of a
    // datetime one is written above the y ruler, and under the x tick labels.
    const double exponentHeight = rulerTickExponent(RULER_AXIS_X) != 0
        ? EXPONENT_ROOM_LINES * goLayoutLineHeight(m_font)
        : goLayoutLineHeight(m_font) + DATE_ROOM_PIXELS;
    if (yTickDepth > 0. && rulerHasEndText(RULER_AXIS_Y)) {
        top = std::max(
            top, Y_EXPONENT_ROOM_LINES * goLayoutLineHeight(m_font) + Y_EXPONENT_ROOM_PIXELS);
    }
    if (xTickDepth > 0. && rulerHasEndText(RULER_AXIS_X)) {
        const double exponentDepth = xTickDepth + exponentHeight;
        if (xAtTop) {
            top = std::max(top, exponentDepth);
        } else {
            bottom = std::max(bottom, exponentDepth);
        }
    }
    // the theta labels of a polar axes reach past its box, its title stacks above them
    double titleBase = xAtTop ? top : 0.;
    if (isPolarAxes()) {
        const std::vector<double> labels = polarThetaLabelInsetPixels(this, m_font);
        left = std::max(left, labels[0]);
        bottom = std::max(bottom, labels[1]);
        right = std::max(right, labels[2]);
        top = std::max(top, labels[3]);
        titleBase = labels[3];
    }
    const double titleExtent = titleStackInsetPixels(this);
    if (titleExtent > 0.) {
        top = std::max(top, titleBase + titleExtent);
    }
    return { std::max(left, 0.), std::max(bottom, 0.), std::max(right, 0.), std::max(top, 0.) };
}
//=============================================================================
std::vector<double>
GOAxis::chartDecorationInsetPixels(double fontPoints, int labelLines, int titleLines)
{
    FontSpec font = m_font;
    if (fontPoints > 0.) {
        font.pixelSize = 0.;
        font.pointSizeF = fontPoints;
    }
    FontSpec labelFont = font;
    if (labelFont.pixelSize > 0.) {
        labelFont.pixelSize *= 1.1;
    } else {
        labelFont.pointSizeF *= 1.1;
    }
    FontSpec titleFont = labelFont;
    titleFont.setWeight(FontSpec::WeightBold);
    double bottom = tickLabelGapPixels(font) + goLayoutLineHeight(font);
    if (labelLines > 0) {
        bottom
            += static_cast<int>(goLayoutLineHeight(labelFont)) * labelLines + X_LABEL_TIGHT_MARGIN;
    }
    double top = 0.;
    if (titleLines > 0) {
        top = static_cast<int>(goLayoutLineHeight(titleFont)) * titleLines
            + 0.25 * fontSpecPixelSize(titleFont);
    }
    return { bottom, top };
}
//=============================================================================
// Hidden axes properties that hold the Exponent and the ExponentMode of a ruler, and the
// mode of its tick labels.
static void
rulerExponentProperties(
    int axisKind, const wchar_t*& exponent, const wchar_t*& mode, const wchar_t*& labelMode)
{
    exponent = GO_Y_EXPONENT_INTERNAL_PROPERTY_NAME_STR;
    mode = GO_Y_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR;
    labelMode = GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR;
    if (axisKind == RULER_AXIS_X) {
        exponent = GO_X_EXPONENT_INTERNAL_PROPERTY_NAME_STR;
        mode = GO_X_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR;
        labelMode = GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR;
    } else if (axisKind == RULER_AXIS_Z) {
        exponent = GO_Z_EXPONENT_INTERNAL_PROPERTY_NAME_STR;
        mode = GO_Z_EXPONENT_MODE_INTERNAL_PROPERTY_NAME_STR;
        labelMode = GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR;
    }
}
//=============================================================================
void
GOAxis::formatRulerTickLabels(int axisKind, const std::vector<double>& ticks, bool logScale,
    std::vector<std::wstring>& labels)
{
    const wchar_t* exponentName = nullptr;
    const wchar_t* modeName = nullptr;
    const wchar_t* labelModeName = nullptr;
    rulerExponentProperties(axisKind, exponentName, modeName, labelModeName);
    const TEXT_INTERPRETER_FORMAT textFormat = static_cast<GOTextInterpreterProperty*>(
        findProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR))
                                                   ->getAsEnum();
    // A user Exponent turns its mode to manual, unless the same set gave the mode.
    if (hasChanged(exponentName) && !hasChanged(modeName)) {
        toManual(modeName);
    }
    clearChanged(exponentName);
    clearChanged(modeName);
    if (!logScale && !isAuto(modeName)) {
        const int exponent = static_cast<int>(std::lround(findScalarDoubleProperty(exponentName)));
        formatAxisTickLabelsWithExponent(textFormat, ticks, exponent, labels);
        return;
    }
    formatAxisTickLabels(textFormat, ticks, logScale, labels);
    // the power of ten the labels were written with, for the ruler to report: none for
    // datetime and duration labels
    const wchar_t* scaleKind = rulerScaleKindProperty(axisKind);
    const bool numeric
        = !findProperty(scaleKind, false) || stringCheck(scaleKind, GO_PROPERTY_VALUE_NUMERIC_STR);
    setScalarDoubleDefault(exponentName, numeric ? tickLabelCommonExponent(ticks, logScale) : 0.);
    clearChanged(exponentName);
}
//=============================================================================
// The ticks keep their count, set by the length of the ruler alone; when the widest label
// is wider than the room between two ticks, only the labels on the multiples of k steps
// stay, k the fewest steps that label fits in (1.0000000004 shown, 1.0000000002 blank).
void
GOAxis::blankCrowdedTickLabels(const std::vector<double>& ticks, double low, double high,
    double pixelLength, std::vector<std::wstring>& labels)
{
    if (ticks.size() < 2 || labels.size() != ticks.size() || !(pixelLength > 0.) || !(high > low)) {
        return;
    }
    const double step = (ticks.back() - ticks.front()) / static_cast<double>(ticks.size() - 1);
    if (!(step > 0.) || !std::isfinite(step)) {
        return;
    }
    // a step a few units in the last place of the ticks wide is told apart from rounding
    const double largest = std::max(std::fabs(ticks.front()), std::fabs(ticks.back()));
    const double tolerance
        = std::max(1e-6 * step, 8. * std::numeric_limits<double>::epsilon() * largest);
    for (size_t k = 1; k < ticks.size(); ++k) {
        if (std::fabs(ticks[k] - ticks[k - 1] - step) > tolerance) {
            return;
        }
    }
    const double fontPixels = fontSpecPixelSize(m_font);
    double widest = 0.;
    for (const std::wstring& label : labels) {
        widest = std::max(widest,
            FontMetrics::textWidthPixels(
                label, m_font.family, fontPixels, m_font.bold, m_font.italic));
    }
    const double spacing = step * pixelLength / (high - low);
    if (!(spacing > 0.) || widest <= spacing) {
        return;
    }
    const long long every = static_cast<long long>(std::ceil(widest / spacing));
    // the first label stays, then one every so many ticks
    for (size_t k = 0; k < ticks.size(); ++k) {
        if (static_cast<long long>(k) % every != 0) {
            labels[k].clear();
        }
    }
}
//=============================================================================
// A chart panel (stackedplot) leaves blank the y-tick labels closer to the top or bottom of
// its box than half a font height, so they do not cross into the next panel; the common
// exponent then follows the labels shown.
void
GOAxis::blankChartPanelEdgeLabels(const std::vector<double>& ticks, double low, double high,
    double pixelsPerUnit, std::vector<std::wstring>& labels)
{
    const double half = 0.5 * fontSpecPixelSize(m_font);
    std::vector<bool> blank(ticks.size(), false);
    std::vector<double> shown;
    for (size_t k = 0; k < ticks.size(); ++k) {
        blank[k] = std::min(ticks[k] - low, high - ticks[k]) * pixelsPerUnit < half;
        if (!blank[k]) {
            shown.push_back(ticks[k]);
        }
    }
    if (shown.size() == ticks.size()) {
        return;
    }
    const wchar_t* exponentName = nullptr;
    const wchar_t* modeName = nullptr;
    const wchar_t* labelModeName = nullptr;
    rulerExponentProperties(RULER_AXIS_Y, exponentName, modeName, labelModeName);
    const wchar_t* scaleKind = rulerScaleKindProperty(RULER_AXIS_Y);
    const bool numeric
        = !findProperty(scaleKind, false) || stringCheck(scaleKind, GO_PROPERTY_VALUE_NUMERIC_STR);
    if (numeric && isAuto(modeName) && !shown.empty()
        && findStringProperty(GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR).empty()) {
        const int exponent = tickLabelCommonExponent(shown, false);
        if (exponent != static_cast<int>(std::lround(findScalarDoubleProperty(exponentName)))) {
            const TEXT_INTERPRETER_FORMAT textFormat = static_cast<GOTextInterpreterProperty*>(
                findProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR))
                                                           ->getAsEnum();
            formatAxisTickLabelsWithExponent(textFormat, ticks, exponent, labels);
            setScalarDoubleDefault(exponentName, exponent);
            clearChanged(exponentName);
        }
    }
    for (size_t k = 0; k < ticks.size() && k < labels.size(); ++k) {
        if (blank[k]) {
            labels[k].clear();
        }
    }
}
//=============================================================================
bool
GOAxis::rulerHasEndText(int axisKind)
{
    std::wstring secondary;
    std::vector<double> secondaryColor;
    if (userSecondaryLabel(this, axisKind, secondary, secondaryColor)) {
        return !secondary.empty();
    }
    if (rulerTickExponent(axisKind) != 0) {
        return true;
    }
    const wchar_t* scaleKind = rulerScaleKindProperty(axisKind);
    const wchar_t* format = axisKind == RULER_AXIS_X ? GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR
                                                     : GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR;
    if (findProperty(scaleKind, false) && findProperty(format, false)
        && !durationUnitLabel(findStringProperty(scaleKind), findStringProperty(format)).empty()) {
        return true;
    }
    return !datetimeSecondaryLabel(axisKind).empty();
}
//=============================================================================
int
GOAxis::rulerTickExponent(int axisKind)
{
    const wchar_t* exponentName = nullptr;
    const wchar_t* modeName = nullptr;
    const wchar_t* labelModeName = nullptr;
    rulerExponentProperties(axisKind, exponentName, modeName, labelModeName);
    // labels given by the user carry no common power of ten
    if (!isAuto(labelModeName)) {
        return 0;
    }
    // nor do the labels of datetime and duration rulers
    const wchar_t* scaleKind = rulerScaleKindProperty(axisKind);
    if (findProperty(scaleKind, false) && !stringCheck(scaleKind, GO_PROPERTY_VALUE_NUMERIC_STR)) {
        return 0;
    }
    return static_cast<int>(std::lround(findScalarDoubleProperty(exponentName)));
}
//=============================================================================
std::vector<double>
GOAxis::rulerTickLabelColor(int axisKind)
{
    static const wchar_t* const modeNames[3]
        = { GO_X_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const colorNames[3] = { GO_X_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
        GO_Z_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const axisColorNames[3] = { GO_X_COLOR_PROPERTY_NAME_STR,
        GO_Y_COLOR_PROPERTY_NAME_STR, GO_Z_COLOR_PROPERTY_NAME_STR };
    const int k = rulerAxisIndex(axisKind);
    return findVectorDoubleProperty(isAuto(modeNames[k]) ? axisColorNames[k] : colorNames[k]);
}
//=============================================================================
bool
GOAxis::rulerVisible(int axisKind)
{
    static const wchar_t* const rulerNames[3]
        = { GO_X_AXIS_PROPERTY_NAME_STR, GO_Y_AXIS_PROPERTY_NAME_STR, GO_Z_AXIS_PROPERTY_NAME_STR };
    GOGObjectsProperty* rp = static_cast<GOGObjectsProperty*>(
        findProperty(rulerNames[rulerAxisIndex(axisKind)], false));
    if (!rp || rp->data().empty()) {
        return true;
    }
    // a hidden ruler drops its line, ticks and tick labels; the grid stays
    GraphicsObject* ruler = findGraphicsObject(rp->data()[0], false);
    return !ruler || !ruler->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
TEXT_INTERPRETER_FORMAT
GOAxis::rulerTickLabelInterpreter(int axisKind)
{
    static const wchar_t* const modeNames[3]
        = { GO_X_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const interpreterNames[3]
        = { GO_X_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR };
    const int k = rulerAxisIndex(axisKind);
    return static_cast<GOTextInterpreterProperty*>(
        findProperty(isAuto(modeNames[k]) ? GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR
                                          : interpreterNames[k]))
        ->getAsEnum();
}
//=============================================================================
bool
GOAxis::rulerTickDirectionManual(int axisKind)
{
    static const wchar_t* const modeNames[3]
        = { GO_X_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR };
    return !isAuto(modeNames[rulerAxisIndex(axisKind)]);
}
//=============================================================================
std::wstring
GOAxis::rulerTickDirection(int axisKind)
{
    static const wchar_t* const directionNames[3]
        = { GO_X_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR };
    return findStringProperty(rulerTickDirectionManual(axisKind)
            ? directionNames[rulerAxisIndex(axisKind)]
            : GO_TICK_DIR_PROPERTY_NAME_STR);
}
//=============================================================================
std::vector<double>
GOAxis::rulerMinorTicks(
    int axisKind, const std::vector<double>& ticks, double low, double high, bool logScale)
{
    static const wchar_t* const modeNames[3]
        = { GO_X_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const valueNames[3] = { GO_X_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR,
        GO_Y_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR,
        GO_Z_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR };
    const int k = rulerAxisIndex(axisKind);
    if (isAuto(modeNames[k])) {
        return getMinorTicks(ticks, low, high, logScale);
    }
    // the values given on the ruler, inside the limits
    if (high < low) {
        std::swap(low, high);
    }
    std::vector<double> minor;
    for (double value : findVectorDoubleProperty(valueNames[k])) {
        if (std::isfinite(value) && value >= low && value <= high) {
            minor.push_back(value);
        }
    }
    return minor;
}
//=============================================================================
void
GOAxis::rulerTickExtent2D(
    bool xRuler, double& depth, double& lowOverhang, double& highOverhang, bool swapped)
{
    depth = 0.;
    // the ruler level on the screen
    const bool level = xRuler != swapped;
    std::vector<double> box(getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
    if (box.size() < 4 || !(box[2] > 0.) || !(box[3] > 0.)) {
        return;
    }
    // length of the ruler, of which a tick label passes each end by half its size
    const double length = level ? box[2] : box[3];
    double gap = tickLabelGapPixels(m_font);
    std::vector<double> tickLength = findVectorDoubleProperty(GO_TICK_LENGTH_PROPERTY_NAME_STR);
    // the ticks a view from straight above turns outwards leave the labels where they are
    if (is2D()
        && rulerTickDirection(xRuler ? RULER_AXIS_X : RULER_AXIS_Y) != GO_PROPERTY_VALUE_IN_STR
        && !tickLength.empty()) {
        gap += tickLength[0] * std::max(box[2], box[3]);
    }
    const double lineHeight = goLayoutLineHeight(m_font);
    std::vector<double> lim = findVectorDoubleProperty(
        xRuler ? GO_X_LIM_PROPERTY_NAME_STR : GO_Y_LIM_PROPERTY_NAME_STR);
    if (lim.size() < 2) {
        return;
    }
    const bool logScale
        = stringCheck(xRuler ? GO_X_SCALE_PROPERTY_NAME_STR : GO_Y_SCALE_PROPERTY_NAME_STR,
            GO_PROPERTY_VALUE_LOG_STR);
    const bool reversed
        = stringCheck(xRuler ? GO_X_DIR_PROPERTY_NAME_STR : GO_Y_DIR_PROPERTY_NAME_STR,
            GO_PROPERTY_VALUE_REVERSE_STR);
    // place of a tick along the ruler, from 0 to 1; false outside the limits
    auto fraction = [&](double value, double& result) {
        double low = lim[0];
        double high = lim[1];
        if (logScale) {
            if (!(value > 0.) || !(low > 0.) || !(high > 0.)) {
                return false;
            }
            value = std::log10(value);
            low = std::log10(low);
            high = std::log10(high);
        }
        if (!(high > low)) {
            return false;
        }
        result = (value - low) / (high - low);
        if (reversed) {
            result = 1. - result;
        }
        return result >= -1e-9 && result <= 1. + 1e-9;
    };
    std::vector<double> ticks = findVectorDoubleProperty(
        xRuler ? GO_X_TICK_PROPERTY_NAME_STR : GO_Y_TICK_PROPERTY_NAME_STR);
    std::vector<std::wstring> labels(static_cast<GOStringVectorProperty*>(
        findProperty(
            xRuler ? GO_X_TICK_LABEL_PROPERTY_NAME_STR : GO_Y_TICK_LABEL_PROPERTY_NAME_STR))
            ->data());
    // the labels as they are drawn: the TeX markup of a power is not counted in their width
    const TEXT_INTERPRETER_FORMAT labelFormat
        = rulerTickLabelInterpreter(xRuler ? RULER_AXIS_X : RULER_AXIS_Y);
    const bool texLabels = labelFormat == TEXT_INTERPRETER_FORMAT::TEX_MARKUP;
    // rotation in (-180, 180]
    const double degrees = -std::remainder(
        -findScalarDoubleProperty(xRuler ? GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR
                                         : GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR),
        360.0);
    const double angle = degrees * M_PI / 180.0;
    const double c = std::fabs(std::cos(angle));
    const double s = std::fabs(std::sin(angle));
    const bool flat = degrees == 0.0 || degrees == 180.0;
    const bool upright = std::fabs(degrees) == 90.0;
    const bool turned = !flat && !upright && std::fabs(degrees) < 90.0;
    // the labels left out between the ticks of a crowded datetime ruler still pass its ends
    const std::wstring crowdedFormat
        = xRuler && m_datetimeCrowdedXLabels && isAuto(GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR)
        ? findStringProperty(GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR)
        : std::wstring();
    for (size_t k = 0; !labels.empty() && k < ticks.size(); ++k) {
        double f = 0.;
        std::wstring raw = labels[k % labels.size()];
        if (raw.empty() && !crowdedFormat.empty()) {
            raw = formatDatetimeText(ticks[k], crowdedFormat);
        }
        if (raw.empty() || !fraction(ticks[k], f)) {
            continue;
        }
        double w = 0.;
        double h = 0.;
        TexBlockLayout layout;
        if (labelFormat == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP
            && latexTickLabelLayout(raw, m_font, layout)) {
            // a label set as math takes the room of its whole block
            w = layout.totalWidth;
            h = layout.topAbove + layout.botBelow;
        } else {
            w = goLayoutTextWidth(tickLabelsAsDrawn(labelFormat, raw), m_font);
            // a raised power makes the label taller
            const bool raised = texLabels && raw.find(L'^') != std::wstring::npos;
            h = lineHeight * (raised ? RAISED_TICK_LABEL_HEIGHT : 1.0);
        }
        // box of the label turned about its middle
        const double turnedWidth = w * c + h * s;
        const double turnedHeight = w * s + h * c;
        double low = (level ? turnedWidth : turnedHeight) / 2.;
        double high = low;
        double across = level ? turnedHeight : turnedWidth;
        if (turned && level) {
            // anchored by the top corner of its end: the text hangs on one side of its
            // tick, only that corner passes on the other side
            low = degrees > 0. ? w * c : h * s;
            high = degrees > 0. ? h * s : w * c;
        } else if (!flat && !level && std::fabs(degrees) <= 90.0) {
            // anchored by the middle of its end, against its tick
            across = w * c + h / 2. * s;
            low = (degrees > 0. ? w * s : 0.) + h / 2. * c;
            high = (degrees > 0. ? 0. : w * s) + h / 2. * c;
        }
        lowOverhang = std::max(lowOverhang, low - f * length);
        highOverhang = std::max(highOverhang, high - (1. - f) * length);
        depth = std::max(depth, across + gap);
    }
}
//=============================================================================
bool
GOAxis::rulerLabelAnchor2D(const std::wstring& labelName, GOText* label, double midX, double midY,
    double outX, double outY, double& x, double& y)
{
    const bool xRuler = labelName == GO_X_LABEL_PROPERTY_NAME_STR;
    const bool aligned = !is2D() && alignedTopView();
    if ((!is2D() && !aligned) || isPolarAxes() || !label
        || (!xRuler && labelName != GO_Y_LABEL_PROPERTY_NAME_STR)) {
        return false;
    }
    // the ruler level on the screen has its tick labels across, up or down
    const bool level = std::fabs(outY) > std::fabs(outX);
    const bool swapped = aligned && level != xRuler;
    if (aligned) {
        // the label lies along its ruler and faces it, as on a 2D axes
        setAutoLabelRotation(label, level ? 0.0 : 90.0);
        setAutoLabelAlignmentFacing(label, std::atan2(outY, outX) * 180.0 / M_PI);
    }
    const bool onEdge = xRuler
        ? (stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR)
              || stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR))
        : (stringCheck(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR)
              || stringCheck(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RIGHT_STR));
    if (!onEdge) {
        return false;
    }
    double depth = 0.;
    double lowOverhang = 0.;
    double highOverhang = 0.;
    rulerTickExtent2D(xRuler, depth, lowOverhang, highOverhang, swapped);
    // the side of the text that faces the ruler
    const std::wstring vertical
        = label->findStringProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    const bool levelGap = xRuler != swapped;
    double gap = levelGap ? X_LABEL_GAP_END : Y_LABEL_GAP_END;
    if (vertical == GO_PROPERTY_VALUE_TOP_STR || vertical == GO_PROPERTY_VALUE_CAP_STR) {
        gap = levelGap ? X_LABEL_GAP_ASCENT : Y_LABEL_GAP_ASCENT;
    } else if (vertical == GO_PROPERTY_VALUE_BOTTOM_STR
        || vertical == GO_PROPERTY_VALUE_BASELINE_STR) {
        gap = levelGap ? X_LABEL_GAP_DESCENT : Y_LABEL_GAP_DESCENT;
    }
    if (aligned) {
        gap = levelGap ? ALIGNED_TOP_LABEL_GAP_LEVEL : ALIGNED_TOP_LABEL_GAP_UPRIGHT;
    }
    const double distance = depth > 0. ? depth + gap : BARE_RULER_LABEL_GAP;
    x = midX + outX * distance;
    y = midY + outY * distance;
    return true;
}
//=============================================================================
bool
GOAxis::alignedTopView()
{
    if (is2D() || stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)) {
        return false;
    }
    double azimuth = 0.;
    double elevation = 0.;
    getView(azimuth, elevation);
    const std::vector<double> up = findVectorDoubleProperty(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
    return std::fabs(std::fabs(elevation) - 90.) <= 1e-12 && up.size() >= 3 && up[2] == 0.
        && ((up[0] == 0.) != (up[1] == 0.));
}
//=============================================================================
void
GOAxis::quarterTurnRulerSides(bool& levelSwapped, bool& uprightSwapped)
{
    levelSwapped = false;
    uprightSwapped = false;
    double azimuth = 0.;
    double elevation = 0.;
    getView(azimuth, elevation);
    const std::vector<double> up = findVectorDoubleProperty(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
    if (up.size() < 3) {
        return;
    }
    const bool pastQuarter = std::fabs(azimuth / 90. - std::round(azimuth / 90.)) > 1e-12;
    // the sides taken from above and from below, by the up vector
    const bool above = elevation > 0.;
    if (!pastQuarter) {
    } else if (up[0] < 0. && up[1] == 0.) {
        levelSwapped = true;
        uprightSwapped = !above;
    } else if (up[0] > 0. && up[1] == 0.) {
        uprightSwapped = above;
    } else if (up[0] == 0. && up[1] != 0.) {
        levelSwapped = !above;
    }
    if (stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)) {
        // in perspective the level ruler stays at the bottom and the upright one goes to the
        // right, on a quarter turn and past it from above
        levelSwapped = false;
        uprightSwapped = above || !pastQuarter ? !uprightSwapped : uprightSwapped;
    }
}
//=============================================================================
bool
GOAxis::rulerRightOfBox(bool xRuler)
{
    GOFigure* fig = getParentFigure();
    if (!fig) {
        return false;
    }
    unsigned width;
    unsigned height;
    figureLogicalSize(fig, width, height);
    RenderWeb gc(0, 0, width, height);
    setupProjection(gc, false);
    std::vector<double> limits(getAxisLimits());
    computeAxisEdges(gc, limits);
    const double midX = (limits[0] + limits[1]) / 2.;
    const double midY = (limits[2] + limits[3]) / 2.;
    const double midZ = (limits[4] + limits[5]) / 2.;
    double rulerX = 0.;
    double rulerY = 0.;
    double centerX = 0.;
    double centerY = 0.;
    if (xRuler) {
        gc.toPixels(midX, x1pos[1], x1pos[2], rulerX, rulerY);
    } else {
        gc.toPixels(y1pos[0], midY, y1pos[2], rulerX, rulerY);
    }
    gc.toPixels(midX, midY, midZ, centerX, centerY);
    return rulerX > centerX;
}
//=============================================================================
bool
GOAxis::rulerLabelBoxAnchor(GOText* label, const std::vector<double>& box, double& x, double& y)
{
    const bool xRuler = label && axisTextObject(this, GO_X_LABEL_PROPERTY_NAME_STR) == label;
    const bool yRuler = label && axisTextObject(this, GO_Y_LABEL_PROPERTY_NAME_STR) == label;
    if ((!xRuler && !yRuler) || box.size() < 4) {
        return false;
    }
    if (xRuler) {
        const bool atTop
            = stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR);
        return rulerLabelAnchor2D(GO_X_LABEL_PROPERTY_NAME_STR, label, box[0] + box[2] / 2.,
            atTop ? box[1] + box[3] : box[1], 0., atTop ? 1. : -1., x, y);
    }
    const bool atRight
        = stringCheck(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RIGHT_STR);
    return rulerLabelAnchor2D(GO_Y_LABEL_PROPERTY_NAME_STR, label,
        atRight ? box[0] + box[2] : box[0], box[1] + box[3] / 2., atRight ? 1. : -1., 0., x, y);
}
//=============================================================================
void
GOAxis::labelOrientationChanged()
{
    applyAutoAxisLabelOrientation(this);
    syncUiAxesInnerPosition();
    refitPlotBox();
}
//=============================================================================
// In a 3D view the tick labels and the labels follow the projected box: they are laid out
// as for a paint, on a recorder, and the inset is how far their boxes pass the plot box.
std::vector<double>
GOAxis::tightInsetPixels3D(bool atLayoutBox)
{
    double width = 0;
    double height = 0;
    if (!graphicsParentSizeInPixels(this, getParentFigure(), width, height)) {
        return { 0., 0., 0., 0. };
    }
    // the plot box is measured at the default margins, and put back
    GOFourVectorProperty* positionProperty
        = static_cast<GOFourVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR));
    const std::vector<double> keptPosition = positionProperty->data();
    const bool positionWasModified = positionProperty->isModified();
    std::vector<double> layoutBox;
    // an orthographic camera with an automatic view angle follows the box it is measured in,
    // even placed or aimed by hand
    const bool cameraAuto = isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)
        && !stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR);
    const bool atDefaultBox = atLayoutBox && cameraAuto && defaultPlotBoxInPixels(layoutBox);
    if (atDefaultBox) {
        const std::vector<double> converted
            = convertFromPixelsPixelOrigin(findStringProperty(GO_UNITS_PROPERTY_NAME_STR),
                layoutBox[0], layoutBox[1], layoutBox[2], layoutBox[3], width, height);
        positionProperty->value(converted[0], converted[1], converted[2], converted[3]);
    }
    auto restorePosition = [&]() {
        if (atDefaultBox) {
            positionProperty->value(
                keptPosition[0], keptPosition[1], keptPosition[2], keptPosition[3]);
            if (!positionWasModified) {
                positionProperty->clearModified();
            }
        }
    };
    const GOAxis* outerMeasuredAxis = measuredAxis;
    measuredAxis = this;
    TextBoxRecorder gc(width, height);
    setupProjectionOnly(gc, false);
    // which rulers show and where, as at the start of a paint
    setupAxis(gc);
    // the insets count from the viewport of the view, between whole pixels
    std::vector<double> box = positionFramePixels(gc);
    // Drawing moves the labels: their state is put back, as a paint does. A measure is not
    // a user change either, so the properties it wrote keep their unchanged flag.
    const std::array<std::wstring, 5> written = { GO_POSITION_PROPERTY_NAME_STR,
        GO_UNITS_PROPERTY_NAME_STR, GO_ROTATION_PROPERTY_NAME_STR,
        GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR };
    std::array<AxisLabelState, 3> labelStates
        = { captureAxisLabelState(this, GO_X_LABEL_PROPERTY_NAME_STR),
              captureAxisLabelState(this, GO_Y_LABEL_PROPERTY_NAME_STR),
              captureAxisLabelState(this, GO_Z_LABEL_PROPERTY_NAME_STR) };
    std::array<std::array<bool, 5>, 3> wasChanged {};
    for (size_t k = 0; k < labelStates.size(); ++k) {
        for (size_t p = 0; labelStates[k].text && p < written.size(); ++p) {
            wasChanged[k][p] = labelStates[k].text->hasChanged(written[p]);
        }
    }
    auto forgetMeasureWrites = [&]() {
        for (size_t k = 0; k < labelStates.size(); ++k) {
            for (size_t p = 0; labelStates[k].text && p < written.size(); ++p) {
                if (!wasChanged[k][p]) {
                    labelStates[k].text->clearChanged(written[p]);
                }
            }
        }
    };
    drawTickMarks(gc);
    // a label updates its state when painted: it must not see the placement as a user set
    forgetMeasureWrites();
    // the labels are measured as they are drawn: flat, unless the view stands their ruler up
    applyAutoAxisLabelOrientation(this);
    drawAxisLabels(gc);
    for (const AxisLabelState& labelState : labelStates) {
        restoreAxisLabelState(labelState);
    }
    forgetMeasureWrites();
    measuredAxis = outerMeasuredAxis;
    restorePosition();
    if (box.size() < 4 || !gc.hasText()) {
        return { 0., 0., 0., 0. };
    }
    // the title of a 3D view takes the room of a 2D one above the Position box
    const double top = std::max(gc.top - (box[1] + box[3]), titleStackInsetPixels(this));
    return { std::max(box[0] - gc.left, 0.), std::max(box[1] - gc.bottom, 0.),
        std::max(gc.right - (box[0] + box[2]), 0.), std::max(top, 0.) };
}
//=============================================================================
// AffectAutoLimits == 'off' or Visible == 'off' keeps an object's data out of the automatic limits.
static bool
excludedFromAutoLimits(GraphicsObject* object)
{
    if (object == nullptr) {
        return false;
    }
    return (object->findProperty(GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR, false) != nullptr
               && object->stringCheck(
                   GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR))
        || (object->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false) != nullptr
            && object->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR));
}
//=============================================================================
void
GOAxis::updateLimits(bool x, bool y, bool z, bool a, bool c)
{
    if (!x && !y && !z && !a && !c) {
        return;
    }
    std::vector<double> limits;
    bool first = true;
    GOGObjectsProperty* children
        = static_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    std::vector<int64> handles(children->data());

    std::vector<double> clim(findVectorDoubleProperty(GO_C_LIM_PROPERTY_NAME_STR));

    // CLim auto-scaling is tracked independently of the X/Y/Z extents: only
    // children carrying color-mapped data (a non-degenerate CData range) drive
    // CLim. A child without color data reports a degenerate [v v] range and must
    // not drag CLim toward zero, so the axis keeps its default when no
    // color-mapped child is present.
    bool firstClim = true;
    bool anyExcluded = false;
    double climLo = 0.;
    double climHi = 0.;
    const bool logColor = AxisColorScaleIsLog(this);
    double minPositiveColor = std::numeric_limits<double>::infinity();
    bool nonPositiveColor = false;
    auto foldClim = [&](GraphicsObject* child, const std::vector<double>& child_limits) {
        if (child_limits.size() < 8) {
            return;
        }
        double c0 = child_limits[6];
        double c1 = child_limits[7];
        // constant colour data of a colour-mapped object still sets the limits
        if (c1 < c0 || (c1 == c0 && !(std::isfinite(c0) && isColorMappedObject(child)))) {
            return;
        }
        if (logColor) {
            scanPositiveColorData(child, minPositiveColor, nonPositiveColor);
        }
        if (firstClim) {
            climLo = c0;
            climHi = c1;
            firstClim = false;
        } else {
            climLo = std::min(climLo, c0);
            climHi = std::max(climHi, c1);
        }
    };

    // A 'log' ColorScale starts at the smallest positive value, kept within 4 decades
    // of the largest one; values <= 0 add one decade below and allow 5.
    auto logAutoClimLow = [&](double lo, double hi) {
        if (!logColor || !(hi > 0) || !std::isfinite(minPositiveColor)) {
            return lo;
        }
        return nonPositiveColor ? std::max(minPositiveColor / 10., hi * 1e-5)
                                : std::max(minPositiveColor, hi * 1e-4);
    };
    auto applyAutoClim = [&](double lo, double hi) {
        if (lo == hi) {
            // one colour value v: [v - 1, v + 1], [v / 10, 10 v] on a 'log' scale
            if (logColor && lo != 0.) {
                double a = lo / 10.;
                double b = lo * 10.;
                lo = std::min(a, b);
                hi = std::max(a, b);
            } else {
                lo = lo - 1.;
                hi = hi + 1.;
            }
        }
        std::vector<double> previousClim = findVectorDoubleProperty(GO_C_LIM_PROPERTY_NAME_STR);
        setTwoVectorDefault(GO_C_LIM_PROPERTY_NAME_STR, lo, hi);
        // setTwoVectorDefault writes through the low-level accessor, which does not raise the
        // modified flag. Colour-mapped children (image, surface) rebuild their cached colours only
        // when they see the axes CLim change, so the flag is raised here when the auto value moved.
        // updateChildrenState() consumes it right after and finishAxisUpdate()'s clearAllChanged()
        // clears it in the same pass, so it never flips CLimMode to manual.
        if (previousClim.size() < 2 || previousClim[0] != lo || previousClim[1] != hi) {
            findProperty(GO_C_LIM_PROPERTY_NAME_STR)->setModified(true);
        }
    };

    GOSixVectorProperty* hp
        = static_cast<GOSixVectorProperty*>(findProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR));

    // With exactly one manual X or Y range (Z auto), the auto limits fit the data visible in it.
    std::vector<double> rangeBox;
    std::array<bool, 3> rangeLog
        = { stringCheck(GO_X_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOG_STR),
              stringCheck(GO_Y_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOG_STR),
              stringCheck(GO_Z_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOG_STR) };
    bool xManual = !isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR);
    bool yManual = !isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR);
    if (xManual != yManual && isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR)) {
        const double inf = std::numeric_limits<double>::infinity();
        rangeBox = { -inf, inf, -inf, inf, -inf, inf };
        std::vector<double> manualLim = findVectorDoubleProperty(
            xManual ? GO_X_LIM_PROPERTY_NAME_STR : GO_Y_LIM_PROPERTY_NAME_STR);
        if (manualLim.size() == 2) {
            size_t offset = xManual ? 0 : 2;
            rangeBox[offset] = manualLim[0];
            rangeBox[offset + 1] = manualLim[1];
        }
    }
    bool anyOutside = false;
    // Folds CLim from all the child data, then returns its limits inside rangeBox.
    auto childLimits = [&](GraphicsObject* child) -> std::vector<double> {
        std::vector<double> full(child->getLimits());
        if (hasNoFinitePoint(full)) {
            anyExcluded = true;
            return {};
        }
        if (full.empty()) {
            return full;
        }
        foldClim(child, full);
        if (rangeBox.empty()) {
            leaveOutUnscaledAlpha(child, full);
            return full;
        }
        std::vector<double> visible(child->getLimitsInRange(rangeBox, rangeLog));
        if (visible.empty()) {
            anyOutside = true;
        }
        leaveOutUnscaledAlpha(child, visible);
        return visible;
    };

    for (int i = 0; i < handles.size(); i++) {
        GraphicsObject* fp = findGraphicsObject(handles[i]);
        if (excludedFromAutoLimits(fp)) {
            anyExcluded = true;
            continue;
        }
        std::wstring goType = fp->getType();
        if (goType == GO_PROPERTY_VALUE_HGGROUP_STR || goType == GO_PROPERTY_VALUE_HGTRANSFORM_STR
            || goType == GO_PROPERTY_VALUE_BUBBLE_CLOUD_STR
            || goType == GO_PROPERTY_VALUE_HEATMAP_STR
            || goType == GO_PROPERTY_VALUE_PARALLEL_PLOT_STR) {
            auto childrenHgGroup
                = static_cast<GOGObjectsProperty*>(fp->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
            std::vector<int64> handlesHgGroup(childrenHgGroup->data());
            for (size_t k = 0; k < handlesHgGroup.size(); ++k) {
                GraphicsObject* hp = findGraphicsObject(handlesHgGroup[k]);
                if (excludedFromAutoLimits(hp)) {
                    anyExcluded = true;
                    continue;
                }
                std::vector<double> child_limits(childLimits(hp));
                if (!child_limits.empty()) {
                    if (first) {
                        limits = child_limits;
                        if (hp->getType() == GO_PROPERTY_VALUE_PATCH_STR) {
                            limits[6] = std::min(limits[6], clim[0]);
                            limits[7] = std::max(limits[7], clim[1]);
                        }
                        first = false;
                    } else {
                        for (ompIndexType i = 0;
                            i < (ompIndexType)std::min(limits.size(), child_limits.size());
                            i += 2) {
                            limits[i] = std::min(limits[i], child_limits[i]);
                            limits[i + 1] = std::max(limits[i + 1], child_limits[i + 1]);
                        }
                    }
                }
            }
        } else {
            std::vector<double> child_limits(childLimits(fp));
            if (!child_limits.empty()) {
                if (first) {
                    limits = child_limits;
                    if (goType == GO_PROPERTY_VALUE_PATCH_STR) {
                        limits[6] = std::min(limits[6], clim[0]);
                        limits[7] = std::max(limits[7], clim[1]);
                    }
                    first = false;
                } else {
                    for (ompIndexType i = 0;
                        i < (ompIndexType)std::min(limits.size(), child_limits.size()); i += 2) {
                        limits[i] = std::min(limits[i], child_limits[i]);
                        limits[i + 1] = std::max(limits[i + 1], child_limits[i + 1]);
                    }
                }
            }
        }
    }
    if (first) {
        if (anyExcluded || anyOutside) {
            // No child data is excluded or visible: the automatic limits fall back to the default.
            if (x) {
                setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, 0., 1.);
            }
            if (y) {
                setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, 0., 1.);
            }
            if (z) {
                setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, 0., 1.);
            }
            if (c) {
                applyAutoClim(
                    firstClim ? 0. : logAutoClimLow(climLo, climHi), firstClim ? 1. : climHi);
            }
            if (a) {
                setTwoVectorDefault(GO_A_LIM_PROPERTY_NAME_STR, 0., 1.);
            }
            // The data limits follow: the ones of the children left out are not kept.
            std::vector<double> xl = findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR);
            std::vector<double> yl = findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR);
            std::vector<double> zl = findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR);
            hp->value(xl[0], xl[1], yl[0], yl[1], zl[0], zl[1]);
        }
        return;
    }
    // A dimension left inverted (lower > upper) was constrained by no child: an
    // object that spans it without bounding it, such as a ConstantLine on its
    // non-intercept axis. Keep the current limits for that dimension instead of
    // storing an inverted range. Otherwise a degenerate [v v] range is expanded.
    auto resolveDimensionLimits
        = [&](double& lower, double& upper, const std::wstring& limitProperty) -> bool {
        if (lower > upper) {
            std::vector<double> current(findVectorDoubleProperty(limitProperty));
            if (current.size() == 2) {
                lower = current[0];
                upper = current[1];
            } else {
                lower = 0.0;
                upper = 1.0;
            }
            return false;
        }
        if (upper == lower) {
            double center = lower;
            lower = center - 1.0;
            upper = center + 1.0;
        }
        return true;
    };
    bool applyX = resolveDimensionLimits(limits[0], limits[1], GO_X_LIM_PROPERTY_NAME_STR);
    bool applyY = resolveDimensionLimits(limits[2], limits[3], GO_Y_LIM_PROPERTY_NAME_STR);
    bool applyZ = resolveDimensionLimits(limits[4], limits[5], GO_Z_LIM_PROPERTY_NAME_STR);
    hp->value(limits[0], limits[1], limits[2], limits[3], limits[4], limits[5]);
    if (x && applyX) {
        setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, limits[0], limits[1]);
    }
    if (y && applyY) {
        setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, limits[2], limits[3]);
    }
    if (z && applyZ) {
        setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, limits[4], limits[5]);
    }
    if (c && !firstClim) {
        applyAutoClim(logAutoClimLow(climLo, climHi), climHi);
    } else if (c) {
        // No colour-mapped child is left: CLim falls back to its default.
        applyAutoClim(0., 1.);
    }
    if (a) {
        // no scaled transparency data gives the default range; a single value is widened by one
        if (limits.size() < 10 || !(limits[8] <= limits[9])) {
            setTwoVectorDefault(GO_A_LIM_PROPERTY_NAME_STR, 0., 1.);
        } else if (limits[8] == limits[9]) {
            setTwoVectorDefault(GO_A_LIM_PROPERTY_NAME_STR, limits[8] - 1., limits[9] + 1.);
        } else {
            setTwoVectorDefault(GO_A_LIM_PROPERTY_NAME_STR, limits[8], limits[9]);
        }
    }
}
//=============================================================================
void
GOAxis::syncYAxisRulers()
{
    GOGObjectsProperty* yap
        = static_cast<GOGObjectsProperty*>(findProperty(GO_Y_AXIS_PROPERTY_NAME_STR));
    std::vector<int64> handles = yap->data();
    refreshRulerAutoState(RULER_AXIS_Y);
    for (size_t i = 0; i < handles.size(); ++i) {
        GORuler* ruler = dynamic_cast<GORuler*>(findGraphicsObject(handles[i], false));
        if (ruler) {
            copyAxesStateToRuler(ruler, RULER_AXIS_Y, static_cast<int>(i) + 1);
        }
    }
}
//=============================================================================
void
GOAxis::propagateRulerValueKind(GORuler* ruler, int axisKind)
{
    if (!ruler) {
        return;
    }
    const wchar_t* scaleKindProp = GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR;
    if (axisKind == RULER_AXIS_X) {
        scaleKindProp = GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR;
    } else if (axisKind == RULER_AXIS_Z) {
        scaleKindProp = GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR;
    }
    GOStringProperty* skp = static_cast<GOStringProperty*>(findProperty(scaleKindProp, false));
    int valueKind = RULER_VALUE_NUMERIC;
    const wchar_t* tickProp = axisKind == RULER_AXIS_X
        ? GO_X_TICK_PROPERTY_NAME_STR
        : (axisKind == RULER_AXIS_Y ? GO_Y_TICK_PROPERTY_NAME_STR : GO_Z_TICK_PROPERTY_NAME_STR);
    const wstringVector categories = axisCategoryNames(this, tickProp);
    if (!categories.empty()) {
        valueKind = RULER_VALUE_CATEGORICAL;
        GOStringVectorProperty* names = static_cast<GOStringVectorProperty*>(
            ruler->findProperty(GO_CATEGORIES_PROPERTY_NAME_STR));
        names->data(categories);
        ruler->clearChanged(GO_CATEGORIES_PROPERTY_NAME_STR);
    } else if (skp && skp->isEqual(GO_PROPERTY_VALUE_DATETIME_STR)) {
        valueKind = RULER_VALUE_DATETIME;
    } else if (skp && skp->isEqual(GO_PROPERTY_VALUE_DURATION_STR)) {
        valueKind = RULER_VALUE_DURATION;
    }
    ruler->setValueKind(valueKind);
}
//=============================================================================
void
GOAxis::ensureSingleAxisRuler(const wchar_t* propName, int axisKind)
{
    int64 axisHandle = findGraphicsObjectHandle(this);
    if (axisHandle == -1) {
        return;
    }
    GOGObjectsProperty* ap = static_cast<GOGObjectsProperty*>(findProperty(propName));
    std::vector<int64> handles = ap->data();
    if (handles.empty()) {
        GORuler* ruler = new GORuler;
        int64 rulerHandle = assignGraphicsObject(ruler);
        ruler->linkToAxis(axisHandle, 1, axisKind);
        handles.push_back(rulerHandle);
        ap->data(handles);
    }
}
//=============================================================================
void
GOAxis::syncSingleAxisRuler(const wchar_t* propName, int axisKind)
{
    GOGObjectsProperty* ap = static_cast<GOGObjectsProperty*>(findProperty(propName));
    std::vector<int64> handles = ap->data();
    if (handles.empty()) {
        return;
    }
    GORuler* ruler = dynamic_cast<GORuler*>(findGraphicsObject(handles[0], false));
    if (!ruler) {
        return;
    }
    refreshRulerAutoState(axisKind);
    copyAxesStateToRuler(ruler, axisKind, 1);
}
//=============================================================================
void
GOAxis::copyAxesStateToRuler(GORuler* ruler, int axisKind, int side)
{
    propagateRulerValueKind(ruler, axisKind);
    const std::vector<double> oldLimits
        = ruler->findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR);
    auto copyOne = [&](const wchar_t* rp) {
        std::wstring src = axesPropertyForRulerProperty(axisKind, side, rp);
        GOGenericProperty* sp = findProperty(src, false);
        GOGenericProperty* dp = ruler->findProperty(rp, false);
        if (sp && dp) {
            copyRulerProperty(sp, dp);
            ruler->clearChanged(rp);
        }
    };
    for (const wchar_t* rp : rulerMappedPropertyNames()) {
        copyOne(rp);
    }
    copyOne(GO_LABEL_PROPERTY_NAME_STR);
    copyOne(GO_SECONDARY_LABEL_PROPERTY_NAME_STR);
    // a numeric ruler shows the automatic format of the axes as '%g'
    if (ruler->getValueKind() == RULER_VALUE_NUMERIC
        && ruler->findStringProperty(GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR).empty()) {
        ruler->setStringDefault(GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, L"%g");
        ruler->clearChanged(GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR);
    }
    // the day a datetime ruler starts on, unless one was given
    if (ruler->getValueKind() == RULER_VALUE_DATETIME) {
        GOArrayOfProperty* reference = static_cast<GOArrayOfProperty*>(
            ruler->findProperty(GO_REFERENCE_DATE_PROPERTY_NAME_STR));
        ArrayOf current = reference->data();
        const std::vector<double> lim
            = ruler->findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR);
        if ((current.isEmpty() || current.isDoubleType()) && lim.size() == 2
            && std::isfinite(lim[0])) {
            reference->data(ArrayOf::doubleScalar(std::floor(lim[0])));
        }
    }
    if (!m_quietLimitsChanged) {
        ruler->notifyLimitsChanged(
            oldLimits, ruler->findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR));
    }
}
//=============================================================================
void
GOAxis::syncRulerOverrides()
{
    // The axes TickDir, axis colors and TickLabelInterpreter, set again, apply to every ruler.
    auto toAuto = [this](const wchar_t* name) {
        if (!isAuto(name)) {
            setRestrictedStringDefault(name, GO_PROPERTY_VALUE_AUTO_STR);
            clearChanged(name);
        }
    };
    if (hasChanged(GO_TICK_DIR_PROPERTY_NAME_STR)) {
        toAuto(GO_X_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR);
        toAuto(GO_Y_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR);
        toAuto(GO_Z_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR)) {
        toAuto(GO_X_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR);
        toAuto(GO_Y_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR);
        toAuto(GO_Z_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR);
    }
    static const wchar_t* const colorNames[3] = { GO_X_COLOR_PROPERTY_NAME_STR,
        GO_Y_COLOR_PROPERTY_NAME_STR, GO_Z_COLOR_PROPERTY_NAME_STR };
    static const wchar_t* const colorModeNames[3]
        = { GO_X_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_COLOR_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const alignmentNames[3]
        = { GO_X_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const labelNames[3] = { GO_X_LABEL_PROPERTY_NAME_STR,
        GO_Y_LABEL_PROPERTY_NAME_STR, GO_Z_LABEL_PROPERTY_NAME_STR };
    static const wchar_t* const formatNames[3] = { GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    static const wchar_t* const formatModeNames[3]
        = { GO_X_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const scaleKindNames[3] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    for (int k = 0; k < 3; ++k) {
        // a format given for the labels pins it; an automatic one goes with its ruler kind
        // (an empty one, as a reset gives, is automatic)
        if (hasChanged(formatNames[k]) && !hasChanged(formatModeNames[k])) {
            setRestrictedStringDefault(formatModeNames[k],
                findStringProperty(formatNames[k]).empty() ? GO_PROPERTY_VALUE_AUTO_STR
                                                           : GO_PROPERTY_VALUE_MANUAL_STR);
            clearChanged(formatModeNames[k]);
        } else if (hasChanged(scaleKindNames[k]) && isAuto(formatModeNames[k])
            && stringCheck(scaleKindNames[k], GO_PROPERTY_VALUE_NUMERIC_STR)) {
            setStringDefault(formatNames[k], L"");
        }
        if (hasChanged(colorNames[k])) {
            toAuto(colorModeNames[k]);
        }
        // the label of the ruler takes its alignment, at the matching end of the ruler
        if (hasChanged(alignmentNames[k])) {
            GOText* label = axisTextObject(this, labelNames[k]);
            if (label) {
                label->setRestrictedStringDefault(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR,
                    findStringProperty(alignmentNames[k]));
                // the ruler sets it: the label keeps its alignment mode
                label->clearChanged(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
            }
            clearChanged(alignmentNames[k]);
        }
    }
}
//=============================================================================
void
GOAxis::refreshRulerAutoState(int axisKind)
{
    const int k = rulerAxisIndex(axisKind);
    static const wchar_t* const directionNames[3]
        = { GO_X_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_DIRECTION_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const directionModeNames[3]
        = { GO_X_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_DIRECTION_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const colorNames[3] = { GO_X_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR,
        GO_Z_TICK_LABEL_COLOR_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const interpreterNames[3]
        = { GO_X_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_INTERPRETER_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const minorNames[3] = { GO_X_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR,
        GO_Y_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR,
        GO_Z_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const minorModeNames[3]
        = { GO_X_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_MINOR_TICK_VALUES_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const tickNames[3]
        = { GO_X_TICK_PROPERTY_NAME_STR, GO_Y_TICK_PROPERTY_NAME_STR, GO_Z_TICK_PROPERTY_NAME_STR };
    static const wchar_t* const limNames[3]
        = { GO_X_LIM_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR };
    static const wchar_t* const scaleNames[3] = { GO_X_SCALE_PROPERTY_NAME_STR,
        GO_Y_SCALE_PROPERTY_NAME_STR, GO_Z_SCALE_PROPERTY_NAME_STR };
    if (!rulerTickDirectionManual(axisKind)) {
        const std::wstring direction = findStringProperty(GO_TICK_DIR_PROPERTY_NAME_STR);
        if (!stringCheck(directionNames[k], direction)) {
            setRestrictedStringDefault(directionNames[k], direction);
            clearChanged(directionNames[k]);
        }
    }
    std::vector<double> color = rulerTickLabelColor(axisKind);
    if (color.size() == 3) {
        setThreeVectorDefault(colorNames[k], color[0], color[1], color[2]);
        clearChanged(colorNames[k]);
    }
    static const wchar_t* const interpreterModeNames[3]
        = { GO_X_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_INTERPRETER_MODE_INTERNAL_PROPERTY_NAME_STR };
    if (isAuto(interpreterModeNames[k])) {
        const std::wstring interpreter
            = findStringProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR);
        if (!stringCheck(interpreterNames[k], interpreter)) {
            setRestrictedStringDefault(interpreterNames[k], interpreter);
            clearChanged(interpreterNames[k]);
        }
    }
    if (isAuto(minorModeNames[k])) {
        std::vector<double> lim = findVectorDoubleProperty(limNames[k]);
        std::vector<double> minor;
        if (lim.size() == 2) {
            minor = rulerMinorTicks(axisKind, findVectorDoubleProperty(tickNames[k]), lim[0],
                lim[1], stringCheck(scaleNames[k], GO_PROPERTY_VALUE_LOG_STR));
        }
        static_cast<GOVectorProperty*>(findProperty(minorNames[k]))->data(minor);
        clearChanged(minorNames[k]);
    }
}
//=============================================================================
//=============================================================================
void
GOAxis::handlePlotBoxFlags()
{
    bool xflag = isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR);
    bool yflag = isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR);
    bool zflag = isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR);

    bool darauto = isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    bool pbaauto = isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);

    double azimuth, elevation;
    getView(azimuth, elevation);
    // a top view turned by its azimuth or by an up vector set by hand keeps the 3-D aspect
    bool is2D = elevation == 90 && std::fabs(std::remainder(azimuth, 360.)) < 1e-9
        && isAuto(GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR);

    // Get axis limits and ranges. The automatic 3D X/Y/Z limits are settled
    // generically by recalculateTicks() (nice-number tick grid of the data
    // extent, per ruler); this routine only derives the aspect ratios from those
    // limits and must not re-snap them to a separate grid.
    std::vector<double> limits(getAxisLimits());
    bool depthSortedSurface = axisHasDepthSortedSurface(this);
    double dx = limits[1] - limits[0];
    double dy = limits[3] - limits[2];
    double dz = limits[5] - limits[4];

    if (!(dx > 0)) {
        dx = 1.0;
    }
    if (!(dy > 0)) {
        dy = 1.0;
    }
    if (!(dz > 0)) {
        dz = 1.0;
    }
    bool planar2D = is2D && !depthSortedSurface;

    std::vector<double> dar(findVectorDoubleProperty(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR));
    std::vector<double> pba(findVectorDoubleProperty(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR));

    auto normalizeAspectRatio = [](std::vector<double>& aspect) {
        double minv = std::min(
            { std::max(aspect[0], 1e-12), std::max(aspect[1], 1e-12), std::max(aspect[2], 1e-12) });
        if (minv <= 0) {
            minv = 1.0;
        }
        aspect[0] /= minv;
        aspect[1] /= minv;
        aspect[2] /= minv;
    };
    auto normalizeAspectRatioByFirst = [](std::vector<double>& aspect) {
        double first = std::max(aspect[0], 1e-12);
        aspect[0] /= first;
        aspect[1] /= first;
        aspect[2] /= first;
    };
    // With both ratios fixed, an automatic axis starts from the extent of its data, not
    // from limits an earlier pass stretched and aligned on ticks: each pass would grow them.
    auto fixedAspectBaseLimits = [&]() {
        std::vector<double> base = limits;
        const std::vector<double> data = findVectorDoubleProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR);
        const bool flags[3] = { xflag, yflag, zflag };
        for (int k = 0; k < 3 && data.size() >= 6; ++k) {
            if (flags[k] && std::isfinite(data[2 * k]) && std::isfinite(data[2 * k + 1])
                && data[2 * k + 1] > data[2 * k]) {
                base[2 * k] = data[2 * k];
                base[2 * k + 1] = data[2 * k + 1];
            }
        }
        return base;
    };
    if (is2D) {
        if (darauto && pbaauto) {
            if (planar2D) {
                if (axisHasLimitChildren(this)) {
                    double minrange = std::min({ dx, dy, dz });
                    setThreeVectorDefault(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, dx / minrange,
                        dy / minrange, dz / minrange);
                } else {
                    setThreeVectorDefault(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, 1.0, 1.0, 1.0);
                }
            } else {
                double minrange = std::min({ dx, dy, dz });
                setThreeVectorDefault(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, dx / minrange,
                    dy / minrange, dz / minrange);
            }
            // the box as drawn, between whole pixels: 343 / 434, not 342.3 / 434; a uiaxes
            // reads the plot box inside its outer box as it is
            const bool uiAxes = usesUiAxesLayout();
            std::vector<double> position(getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
            if (uiAxes) {
                position = uiAxesInnerPositionFromOuter(position, uiAxesInsets(this));
            }
            const double width = (position.size() >= 4 && position[2] > 0)
                ? std::max(1.0, uiAxes ? position[2] : wholePixelLength(position[0], position[2]))
                : 1.0;
            const double height = (position.size() >= 4 && position[3] > 0)
                ? std::max(1.0, uiAxes ? position[3] : wholePixelLength(position[1], position[3]))
                : 1.0;
            // a view angle set by hand stops the box stretching to fill the axes
            if (!isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)) {
                setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, 1., 1., 1.);
            } else if (width >= height) {
                double ratio = height / width;
                setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, 1, ratio, ratio);
            } else {
                double ratio = width / height;
                setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, ratio, 1, ratio);
            }
            return;
        }
        normalizeAspectRatio(dar);
        normalizeAspectRatio(pba);

        if (darauto && !pbaauto) {
            setThreeVectorDefault(
                GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, pba[0], pba[1], pba[2]);
            if (planar2D) {
                // the data units of the given box, read with the Z unit set to 1
                const double zUnit = dz / pba[2];
                setThreeVectorDefault(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, dx / pba[0] / zUnit,
                    dy / pba[1] / zUnit, 1.0);
            } else {
                setThreeVectorDefault(
                    GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, dx / pba[0], dy / pba[1], dz / pba[2]);
            }
            return;
        }

        if (!darauto && pbaauto) {
            // the data aspect ratio reads as given; the box takes the shape of the data
            // in those units, its smallest side set to 1
            std::vector<double> boxAspect = { dx / dar[0], dy / dar[1], dz / dar[2] };
            normalizeAspectRatio(boxAspect);
            setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, boxAspect[0],
                boxAspect[1], boxAspect[2]);
            return;
        }

        setThreeVectorDefault(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, dar[0], dar[1], dar[2]);
        setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, pba[0], pba[1], pba[2]);

        // Tight auto-limits are pinned to the data extent. With locked data units
        // (manual DataAspectRatio) the plot box then takes the tightened data-range
        // shape, instead of the limits stretching to keep an earlier plot box aspect.
        // A plot box aspect set in this same pass is kept as given (it is 'axis equal'
        // framing the box to the pixel area before it stretches the limits itself).
        bool allTightLimits = xflag && yflag && zflag
            && !hasChanged(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR)
            && findStringProperty(GO_X_LIMIT_METHOD_PROPERTY_NAME_STR)
                == GO_PROPERTY_VALUE_TIGHT_STR
            && findStringProperty(GO_Y_LIMIT_METHOD_PROPERTY_NAME_STR)
                == GO_PROPERTY_VALUE_TIGHT_STR
            && findStringProperty(GO_Z_LIMIT_METHOD_PROPERTY_NAME_STR)
                == GO_PROPERTY_VALUE_TIGHT_STR;
        if (allTightLimits) {
            std::vector<double> tightPba = { dx / dar[0], dy / dar[1], dz / dar[2] };
            normalizeAspectRatio(tightPba);
            setThreeVectorDefault(
                GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, tightPba[0], tightPba[1], tightPba[2]);
            return;
        }

        bool allAuto = xflag && yflag && zflag;
        bool oneManual = (!xflag && yflag && zflag) || (xflag && !yflag && zflag)
            || (xflag && yflag && !zflag);
        auto aspectRange = [](double scale, double pbaValue, double darValue) {
            return scale * pbaValue * darValue;
        };
        auto scaleFromRange = [](double range, double pbaValue, double darValue) {
            double denom = pbaValue * darValue;
            if (!std::isfinite(denom) || denom <= 0) {
                return 1.0;
            }
            return range / denom;
        };

        // An automatic axis grows about the center of its data (or of its automatic
        // limits when the data has no extent along it, as Z for a 2-D line) to the common
        // scale the box and the data units set. That scale is the one of the axes the
        // data spans: a flat axis, as the hidden Z of a 2-D plot, only follows it.
        if (allAuto) {
            limits = fixedAspectBaseLimits();
            dx = limits[1] - limits[0];
            dy = limits[3] - limits[2];
            dz = limits[5] - limits[4];
            const std::vector<double> data
                = findVectorDoubleProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR);
            const double ranges[3] = { dx, dy, dz };
            double scale = 0.0;
            bool spanned = false;
            for (int k = 0; k < 3; ++k) {
                if ((k < 2 || !planar2D) && data.size() >= 6 && std::isfinite(data[2 * k])
                    && std::isfinite(data[2 * k + 1]) && data[2 * k + 1] > data[2 * k]) {
                    scale = std::max(scale, scaleFromRange(ranges[k], pba[k], dar[k]));
                    spanned = true;
                }
            }
            if (!spanned) {
                scale = std::max({ scaleFromRange(dx, pba[0], dar[0]),
                    scaleFromRange(dy, pba[1], dar[1]), scaleFromRange(dz, pba[2], dar[2]) });
            }
            if (!(scale > 0)) {
                scale = 1.0;
            }
            rerange(limits[0], limits[1], aspectRange(scale, pba[0], dar[0]));
            rerange(limits[2], limits[3], aspectRange(scale, pba[1], dar[1]));
            rerange(limits[4], limits[5], aspectRange(scale, pba[2], dar[2]));
            setAxisLimits(limits);
        } else if (planar2D && !xflag && !yflag && zflag) {
            // both visible limits given: the box takes their shape in data units, its
            // smallest side set to 1, and the box ratio given before gives way. Limits
            // fitted tight to the data ('axis equal') stretch the hidden Z as much as Y.
            const std::vector<double> data
                = findVectorDoubleProperty(GO_DATA_LIMITS_PROPERTY_NAME_STR);
            const bool tightLimits = findStringProperty(GO_X_LIMIT_METHOD_PROPERTY_NAME_STR)
                    == GO_PROPERTY_VALUE_TIGHT_STR
                && findStringProperty(GO_Y_LIMIT_METHOD_PROPERTY_NAME_STR)
                    == GO_PROPERTY_VALUE_TIGHT_STR;
            if (tightLimits && data.size() >= 4 && std::isfinite(data[2]) && std::isfinite(data[3])
                && data[3] > data[2] && dy > data[3] - data[2]) {
                dz *= dy / (data[3] - data[2]);
                rerange(limits[4], limits[5], dz);
                setAxisLimits(limits);
            }
            std::vector<double> boxAspect = { dx / dar[0], dy / dar[1], dz / dar[2] };
            normalizeAspectRatio(boxAspect);
            setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, boxAspect[0],
                boxAspect[1], boxAspect[2]);
        } else if (oneManual) {
            if (!xflag || !yflag) {
                const std::vector<double> base = fixedAspectBaseLimits();
                for (int k = 0; k < 6; ++k) {
                    limits[k] = base[k];
                }
            }
            if (!xflag) {
                double scale = scaleFromRange(dx, pba[0], dar[0]);
                rerange(limits[2], limits[3], aspectRange(scale, pba[1], dar[1]));
                rerange(limits[4], limits[5], aspectRange(scale, pba[2], dar[2]));
            } else if (!yflag) {
                double scale = scaleFromRange(dy, pba[1], dar[1]);
                rerange(limits[0], limits[1], aspectRange(scale, pba[0], dar[0]));
                rerange(limits[4], limits[5], aspectRange(scale, pba[2], dar[2]));
            } else if (!zflag) {
                // Top-down view: Z is the hidden depth, so a manual Z (such as an
                // image's [-1 1]) must not drive the visible box. Keep X and Y at
                // their data extent and give them equal units between themselves.
                double scale = std::max(
                    scaleFromRange(dx, pba[0], dar[0]), scaleFromRange(dy, pba[1], dar[1]));
                rerange(limits[0], limits[1], aspectRange(scale, pba[0], dar[0]));
                rerange(limits[2], limits[3], aspectRange(scale, pba[1], dar[1]));
            }
            setAxisLimits(limits);
        }
    } else {
        if (darauto) {
            if (pbaauto) {
                double minrange = std::min({ dx, dy, dz });
                std::vector<double> autoDar = { dx / minrange, dy / minrange, dz / minrange };
                std::vector<double> position(
                    getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR));
                const double width = position.size() >= 4 && position[2] > 0
                    ? wholePixelLength(position[0], position[2])
                    : 1.0;
                const double height = position.size() >= 4 && position[3] > 0
                    ? wholePixelLength(position[1], position[3])
                    : 1.0;
                // a view angle set by hand stops the box stretching to fill the axes
                std::vector<double> defaultPba = { 1., 1., 1. };
                if (isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)) {
                    const bool posedCamera = !isAuto(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR)
                        || !isAuto(GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR)
                        || !isAuto(GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR);
                    const bool perspective = stringCheck(
                        GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR);
                    if (!posedCamera
                        || !cameraPlotBoxAspect(
                            findVectorDoubleProperty(GO_CAMERA_POSITION_PROPERTY_NAME_STR),
                            findVectorDoubleProperty(GO_CAMERA_TARGET_PROPERTY_NAME_STR),
                            findVectorDoubleProperty(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR),
                            autoDar, limits, perspective, width, height, defaultPba)) {
                        defaultPba = default3DPlotBoxAspect(
                            azimuth, elevation, width, height, perspective);
                    }
                }
                setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, defaultPba[0],
                    defaultPba[1], defaultPba[2]);
                setThreeVectorDefault(
                    GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, autoDar[0], autoDar[1], autoDar[2]);
                return;
            }
            // a given plot box reads, once drawn, with its smallest side set to 1
            normalizeAspectRatio(pba);
            setThreeVectorDefault(
                GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, pba[0], pba[1], pba[2]);
            // the data units of the given box, read with the Z unit set to 1
            dar[0] = dx / pba[0];
            dar[1] = dy / pba[1];
            dar[2] = dz / pba[2];
            setThreeVectorDefault(
                GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, dar[0] / dar[2], dar[1] / dar[2], 1.0);
            return;
        }

        if (pbaauto) {
            normalizeAspectRatio(dar);
            pba[0] = dx / dar[0];
            pba[1] = dy / dar[1];
            pba[2] = dz / dar[2];
            normalizeAspectRatio(pba);
            setThreeVectorDefault(
                GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, pba[0], pba[1], pba[2]);
            return;
        }

        normalizeAspectRatio(dar);
        normalizeAspectRatio(pba);
        setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, pba[0], pba[1], pba[2]);

        int autoCount = (xflag ? 1 : 0) + (yflag ? 1 : 0) + (zflag ? 1 : 0);

        if (autoCount == 0) {
            pba[0] = dx / dar[0];
            pba[1] = dy / dar[1];
            pba[2] = dz / dar[2];
            normalizeAspectRatio(pba);
            setThreeVectorDefault(
                GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, pba[0], pba[1], pba[2]);
            return;
        }

        double scale = -std::numeric_limits<double>::infinity();

        auto updateScale = [&](double dlim, double pba_i, double da_i) {
            double val = dlim / (pba_i * da_i);
            if (val > scale) {
                scale = val;
            }
        };

        const std::vector<double> base = fixedAspectBaseLimits();
        if (autoCount == 3) {
            updateScale(base[1] - base[0], pba[0], dar[0]);
            updateScale(base[3] - base[2], pba[1], dar[1]);
            updateScale(base[5] - base[4], pba[2], dar[2]);
        } else {
            if (!xflag) {
                updateScale(dx, pba[0], dar[0]);
            }
            if (!yflag) {
                updateScale(dy, pba[1], dar[1]);
            }
            if (!zflag) {
                updateScale(dz, pba[2], dar[2]);
            }
        }

        if (!std::isfinite(scale) || scale <= 0) {
            scale = 1.0 / std::min({ pba[0] * dar[0], pba[1] * dar[1], pba[2] * dar[2] });
        }

        const std::vector<double> xlim = { base[0], base[1] };
        const std::vector<double> ylim = { base[2], base[3] };
        const std::vector<double> zlim = { base[4], base[5] };

        if (xflag) {
            double d = scale * pba[0] * dar[0];
            double c = 0.5 * (xlim[0] + xlim[1]);
            setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, c - d / 2.0, c + d / 2.0);
            setRestrictedStringDefault(GO_X_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
        }
        if (yflag) {
            double d = scale * pba[1] * dar[1];
            double c = 0.5 * (ylim[0] + ylim[1]);
            setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, c - d / 2.0, c + d / 2.0);
            setRestrictedStringDefault(GO_Y_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
        }
        if (zflag) {
            double d = scale * pba[2] * dar[2];
            double c = 0.5 * (zlim[0] + zlim[1]);
            setTwoVectorDefault(GO_Z_LIM_PROPERTY_NAME_STR, c - d / 2.0, c + d / 2.0);
            setRestrictedStringDefault(GO_Z_LIM_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
        }
    }
}
//=============================================================================
void
GOAxis::drawLabel(RenderInterface& gc, double dx, double dy, double x2, double y2,
    const std::vector<double>& color, const std::wstring& txt, bool manageDirectDraw,
    double rotation, bool latex)
{
    double angle = atan2(dy, dx) * 180.0 / M_PI;
    RenderInterface::AlignmentFlag xalign = RenderInterface::Min;
    RenderInterface::AlignmentFlag yalign = RenderInterface::Min;
    if (fabs(angle) < 10) {
        xalign = RenderInterface::Min;
        yalign = RenderInterface::Mean;
    } else if (fabs(angle) > 170) {
        xalign = RenderInterface::Max;
        yalign = RenderInterface::Mean;
    } else if ((angle >= 10) && (angle < 80)) {
        xalign = RenderInterface::Min;
        yalign = RenderInterface::Min;
    } else if ((angle >= 80) && (angle < 100)) {
        xalign = RenderInterface::Mean;
        yalign = RenderInterface::Min;
    } else if ((angle >= 100) && (angle < 170)) {
        xalign = RenderInterface::Max;
        yalign = RenderInterface::Min;
    } else if ((angle <= -10) && (angle > -80)) {
        xalign = RenderInterface::Min;
        yalign = RenderInterface::Max;
    } else if ((angle <= -80) && (angle > -100)) {
        xalign = RenderInterface::Mean;
        yalign = RenderInterface::Max;
    } else if ((angle <= -100) && (angle > -170)) {
        xalign = RenderInterface::Max;
        yalign = RenderInterface::Max;
    }
    if (rotation != 0.0) {
        // Anchor the rotated glyph run by the box edge nearest the axis so the
        // label pivots about the tick, matching xtickangle/ytickangle behavior.
        if (fabs(angle - 90.0) < 45.0 || fabs(angle + 90.0) < 45.0) {
            // Ticks below/above a horizontal axis (x-axis case).
            xalign = (rotation > 0.0) ? RenderInterface::Max : RenderInterface::Min;
            yalign = (angle >= 0.0) ? RenderInterface::Min : RenderInterface::Max;
            if (std::fabs(std::remainder(rotation, 180.0)) == 90.0) {
                // at a right angle the label is centred on its tick
                yalign = RenderInterface::Mean;
                if (angle >= 0.0) {
                    xalign = (rotation > 0.0) ? RenderInterface::Min : RenderInterface::Max;
                }
            }
        } else {
            // Ticks left/right of a vertical axis (y-axis case).
            yalign = RenderInterface::Mean;
        }
    }
    if (manageDirectDraw) {
        gc.setupDirectDraw();
    }
    // a 'latex' label is set as math, its whole block placed as one line of text would be
    TexBlockLayout layout;
    if (latex && latexTickLabelLayout(txt, m_font, layout)) {
        drawTexBlockLayout(gc, x2, y2, layout, color, xalign, yalign, rotation);
    } else {
        gc.putText(
            x2, y2, latex ? latexToUnicode(txt) : txt, color, xalign, yalign, m_font, rotation);
    }
    if (manageDirectDraw) {
        gc.releaseDirectDraw();
    }
}
//=============================================================================
// xtickformat/ytickformat/ztickformat helpers: turn a user format (a
// printf-style conversion or a preset keyword) into a tick label string.
namespace {
    //=============================================================================
    std::wstring
    resolveTickFormatPreset(const std::wstring& fmt)
    {
        std::wstring lower;
        lower.reserve(fmt.size());
        for (wchar_t c : fmt) {
            lower.push_back((c >= L'A' && c <= L'Z') ? static_cast<wchar_t>(c - L'A' + L'a') : c);
        }
        if (lower == L"usd") {
            return L"$%,.2f";
        }
        if (lower == L"eur") {
            return L"€%,.2f";
        }
        if (lower == L"gbp") {
            return L"£%,.2f";
        }
        if (lower == L"jpy" || lower == L"yen") {
            return L"¥%,.0f";
        }
        if (lower == L"degrees") {
            return L"%g°";
        }
        if (lower == L"percentage") {
            return L"%g%%";
        }
        return fmt;
    }
    //=============================================================================
    std::string
    insertThousandsSeparators(const std::string& number)
    {
        size_t start = 0;
        if (!number.empty() && (number[0] == '-' || number[0] == '+')) {
            start = 1;
        }
        size_t intEnd = start;
        while (intEnd < number.size() && number[intEnd] >= '0' && number[intEnd] <= '9') {
            intEnd++;
        }
        size_t digitCount = intEnd - start;
        if (digitCount <= 3) {
            return number;
        }
        std::string grouped = number.substr(0, start);
        size_t firstGroup = digitCount % 3;
        if (firstGroup == 0) {
            firstGroup = 3;
        }
        size_t pos = start;
        grouped += number.substr(pos, firstGroup);
        pos += firstGroup;
        while (pos < intEnd) {
            grouped += ',';
            grouped += number.substr(pos, 3);
            pos += 3;
        }
        grouped += number.substr(intEnd);
        return grouped;
    }
    //=============================================================================
    bool
    isFormatFlag(wchar_t c)
    {
        return c == L'-' || c == L'+' || c == L' ' || c == L'0' || c == L'#' || c == L',';
    }
    //=============================================================================
    std::wstring
    formatTickValueWithUserFormat(double value, const std::wstring& userFormat)
    {
        const std::wstring fmt = resolveTickFormatPreset(userFormat);
        std::wstring prefix;
        std::wstring spec;
        std::wstring suffix;
        bool found = false;
        size_t i = 0;
        while (i < fmt.size()) {
            if (fmt[i] == L'%') {
                if (i + 1 < fmt.size() && fmt[i + 1] == L'%') {
                    prefix.push_back(L'%');
                    i += 2;
                    continue;
                }
                size_t j = i + 1;
                while (j < fmt.size() && isFormatFlag(fmt[j])) {
                    j++;
                }
                while (j < fmt.size() && fmt[j] >= L'0' && fmt[j] <= L'9') {
                    j++;
                }
                if (j < fmt.size() && fmt[j] == L'.') {
                    j++;
                    while (j < fmt.size() && fmt[j] >= L'0' && fmt[j] <= L'9') {
                        j++;
                    }
                }
                if (j < fmt.size()) {
                    spec = fmt.substr(i, j - i + 1);
                    suffix = fmt.substr(j + 1);
                    found = true;
                    break;
                }
            }
            prefix.push_back(fmt[i]);
            i++;
        }
        if (!found) {
            return fmt;
        }
        const bool grouping = spec.find(L',') != std::wstring::npos;
        std::string narrowSpec;
        for (wchar_t c : spec) {
            if (c != L',') {
                narrowSpec.push_back(static_cast<char>(c));
            }
        }
        const char conversion = narrowSpec.empty() ? 'f' : narrowSpec.back();
        char buffer[128];
        std::string numberStr;
        if (conversion == 'd' || conversion == 'i' || conversion == 'u' || conversion == 'x'
            || conversion == 'X' || conversion == 'o') {
            narrowSpec.insert(narrowSpec.size() - 1, "ll");
            std::snprintf(buffer, sizeof(buffer), narrowSpec.c_str(),
                static_cast<long long>(std::llround(value)));
            numberStr = buffer;
        } else {
            std::snprintf(buffer, sizeof(buffer), narrowSpec.c_str(), value);
            numberStr = buffer;
        }
        if (grouping) {
            numberStr = insertThousandsSeparators(numberStr);
        }
        std::wstring result = prefix;
        result.append(numberStr.begin(), numberStr.end());
        for (size_t k = 0; k < suffix.size(); k++) {
            if (suffix[k] == L'%' && k + 1 < suffix.size() && suffix[k + 1] == L'%') {
                result.push_back(L'%');
                k++;
            } else {
                result.push_back(suffix[k]);
            }
        }
        return result;
    }
    //=============================================================================
} // namespace
//=============================================================================
void
GOAxis::applyCustomTickLabelFormat(const std::wstring& formatPropertyName,
    const std::vector<double>& tickValues, std::vector<std::wstring>& labels)
{
    const std::wstring fmt = findStringProperty(formatPropertyName);
    if (fmt.empty()) {
        return;
    }
    labels.clear();
    labels.reserve(tickValues.size());
    for (double value : tickValues) {
        labels.push_back(formatTickValueWithUserFormat(value, fmt));
    }
}
//=============================================================================
// Duration rulers take the finest step giving at most ten ticks (nine with clock fields), at
// most ten steps across the limits for a one-unit format, whose labels do not overlap
// (horizontal ruler) or keep two lines apart (vertical one). Clock fields
// step by 1, 2, 5, 15 or 30 seconds, 1, 5, 10, 15 or 30 minutes, 1, 3, 5 or 12 hours, then 1, 2
// or 5 times a power of ten days; a one-unit format by 1, 2 or 5 times a power of ten of its unit.
bool
GOAxis::durationTicks(
    int axisKind, const std::vector<double>& limits, double pixelLength, std::vector<double>& ticks)
{
    const wchar_t* scaleKindNames[] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    const wchar_t* unitNames[] = { GO_X_AXIS_DURATION_UNIT_PROPERTY_NAME_STR,
        GO_Y_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, GO_Z_AXIS_DURATION_UNIT_PROPERTY_NAME_STR };
    const wchar_t* formatNames[] = { GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    const int index = (axisKind == RULER_AXIS_X) ? 0 : ((axisKind == RULER_AXIS_Z) ? 2 : 1);
    if (limits.size() != 2 || !(limits[1] > limits[0]) || !(pixelLength > 0)
        || !stringCheck(scaleKindNames[index], GO_PROPERTY_VALUE_DURATION_STR)) {
        return false;
    }
    const std::wstring format = findStringProperty(formatNames[index]);
    const double storageSeconds = durationSecondsPerUnit(findStringProperty(unitNames[index]));
    const double low = limits[0] * storageSeconds;
    const double high = limits[1] * storageSeconds;
    std::vector<double> steps;
    const bool clock = format.find(L':') != std::wstring::npos;
    const size_t maxTicks = clock ? DURATION_MAX_CLOCK_TICKS : DURATION_MAX_TICKS;
    if (clock) {
        steps = { 1, 2, 5, 15, 30, 60, 300, 600, 900, 1800, 3600, 10800, 18000, 43200 };
        for (double days = 1; days <= 1e9; days *= 10) {
            steps.push_back(days * 86400.);
            steps.push_back(2 * days * 86400.);
            steps.push_back(5 * days * 86400.);
        }
    } else {
        const double unitSeconds = durationSecondsPerUnit(format);
        const double decade
            = std::pow(10.0, std::floor(std::log10((high - low) / unitSeconds)) - 2);
        for (int k = 0; k < 6; ++k) {
            const double power = decade * std::pow(10.0, k);
            for (double factor : { 1., 2., 5. }) {
                steps.push_back(factor * power * unitSeconds);
            }
        }
    }
    const double lineHeight = fontSpecPixelSize(m_font);
    std::vector<double> chosen;
    for (double step : steps) {
        const double first = std::ceil(low / step - 1e-9);
        const double count = std::floor(high / step + 1e-9) - first + 1;
        // a one-unit format allows at most ten steps across the limits, whatever the ticks
        if (count > static_cast<double>(maxTicks)
            || (!clock && (high - low) / step > DURATION_MAX_TICKS + 1e-9)) {
            continue;
        }
        std::vector<double> candidate;
        for (double k = 0; k < count; ++k) {
            candidate.push_back((first + k) * step / storageSeconds);
        }
        if (candidate.empty()) {
            break;
        }
        chosen = candidate;
        const double spacing = step / (high - low) * pixelLength;
        // neighbour labels, centred on their ticks, must not meet
        double needed = 2 * lineHeight;
        if (axisKind == RULER_AXIS_X) {
            std::vector<std::wstring> labels;
            applyDurationTickLabelFormat(axisKind, candidate, labels);
            needed = 0;
            double previous = -1;
            for (const std::wstring& label : labels) {
                const double width = goLayoutTextWidth(label, m_font);
                if (previous >= 0) {
                    needed = std::max(needed, (previous + width) / 2);
                }
                previous = width;
            }
        }
        if (spacing >= needed || candidate.size() < 2) {
            break;
        }
    }
    if (chosen.empty()) {
        return false;
    }
    ticks = chosen;
    return true;
}
//=============================================================================
// Datetime rulers step by calendar units. Of the steps giving two to ten intervals whose
// labels keep apart (a quarter of the widest label between neighbours on a horizontal ruler,
// two lines on a vertical one), the one nearest six and a half intervals is taken. The label
// formats follow the step unless they were given.
bool
GOAxis::datetimeTicks(int axisKind, const std::vector<double>& limits, double pixelLength,
    bool autoTicks, double dayOrigin, std::vector<double>& ticks)
{
    static const wchar_t* const scaleKindNames[3] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    static const wchar_t* const formatNames[3] = { GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    static const wchar_t* const formatModeNames[3]
        = { GO_X_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const secondaryNames[3]
        = { GO_X_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const secondaryModeNames[3]
        = { GO_X_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_SECONDARY_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR };
    const int k = rulerAxisIndex(axisKind);
    if (axisKind == RULER_AXIS_X) {
        m_datetimeCrowdedXLabels = false;
    }
    if (limits.size() != 2 || !(limits[1] > limits[0])
        || !stringCheck(scaleKindNames[k], GO_PROPERTY_VALUE_DATETIME_STR)) {
        return false;
    }
    DatetimeTickStep step {};
    bool crowded = false;
    const double origin = std::isfinite(dayOrigin) ? dayOrigin : limits[0];
    if (!chooseDatetimeStep(axisKind, limits[0], limits[1], pixelLength, origin, step, crowded)) {
        return false;
    }
    const double span = limits[1] - limits[0];
    const bool crossesYear = datetimeCrossesYear(limits[0], limits[1]);
    if (autoTicks) {
        ticks = datetimeTicksForStep(step, limits[0], limits[1], origin);
        if (axisKind == RULER_AXIS_X) {
            m_datetimeCrowdedXLabels = crowded;
        }
    }
    static const wchar_t* const autoFormatNames[3]
        = { GO_X_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_AUTO_FORMAT_INTERNAL_PROPERTY_NAME_STR };
    setStringDefault(autoFormatNames[k], datetimeAutoFormat(step, span, crossesYear));
    clearChanged(autoFormatNames[k]);
    if (isAuto(formatModeNames[k])) {
        setStringDefault(formatNames[k], datetimeAutoLabelFormat(k, step, span, crossesYear));
        clearChanged(formatNames[k]);
    }
    if (isAuto(secondaryModeNames[k])) {
        setStringDefault(secondaryNames[k], datetimeAutoSecondaryFormat(step, span, crossesYear));
        clearChanged(secondaryNames[k]);
    }
    return true;
}
//=============================================================================
std::wstring
GOAxis::datetimeAutoLabelFormat(
    int k, const DatetimeTickStep& step, double spanDays, bool crossesYear)
{
    static const wchar_t* const dataFormatNames[3] = { GO_X_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR,
        GO_Y_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR, GO_Z_AXIS_DATETIME_FORMAT_PROPERTY_NAME_STR };
    return datetimeDataTickFormat(
        findStringProperty(dataFormatNames[k]), datetimeAutoFormat(step, spanDays, crossesYear));
}
//=============================================================================
bool
GOAxis::chooseDatetimeStep(int axisKind, double low, double high, double pixelLength,
    double dayOrigin, DatetimeTickStep& step, bool& crowded)
{
    static const wchar_t* const formatNames[3] = { GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    static const wchar_t* const formatModeNames[3]
        = { GO_X_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_TICK_LABEL_FORMAT_MODE_INTERNAL_PROPERTY_NAME_STR };
    if (!std::isfinite(low) || !std::isfinite(high) || !(high > low)) {
        return false;
    }
    // the finest step that may span the limits
    const std::vector<DatetimeBaseStep>& bases = datetimeBaseSteps();
    size_t index = datetimeBaseStepIndex(low, high);
    step = bases[index].step;
    if (axisKind != RULER_AXIS_X || !(pixelLength > 0)) {
        return true;
    }
    // along x, the ticks must lie at least 1.2 label widths apart: a step too tight shows
    // every other tick, or gives way to the next step; a step leaving fewer than three
    // ticks is never taken, the labels then come closer, and every other label is left
    // out when they come closer than 1.04 label widths
    constexpr double LABEL_ROOM = 1.2;
    constexpr double CROWDED_ROOM = 1.04;
    constexpr size_t MINIMUM_TICKS = 3;
    const int k = rulerAxisIndex(axisKind);
    const bool autoFormat = isAuto(formatModeNames[k]);
    const std::wstring userFormat = findStringProperty(formatNames[k]);
    const double span = high - low;
    const bool crossesYear = datetimeCrossesYear(low, high);
    const double fontPixels = fontSpecPixelSize(m_font);
    double stepRoom = 0.;
    auto labelsFit = [&](const DatetimeTickStep& candidate, size_t& tickCount) {
        const std::vector<double> ticks = datetimeTicksForStep(candidate, low, high, dayOrigin);
        tickCount = ticks.size();
        const std::wstring format
            = autoFormat ? datetimeAutoLabelFormat(k, candidate, span, crossesYear) : userFormat;
        double widest = 0.;
        for (double value : ticks) {
            widest = std::max(widest,
                FontMetrics::textWidthPixels(formatDatetimeText(value, format), m_font.family,
                    fontPixels, m_font.bold, m_font.italic));
        }
        const double spacing = candidate.days() * pixelLength / span;
        return widest > 0. ? spacing / widest : LABEL_ROOM;
    };
    bool haveStep = false;
    for (; index < bases.size(); ++index) {
        const DatetimeBaseStep& base = bases[index];
        size_t tickCount = 0;
        const double room = labelsFit(base.step, tickCount);
        if (haveStep && tickCount < MINIMUM_TICKS) {
            break;
        }
        step = base.step;
        stepRoom = room;
        haveStep = true;
        if (room >= LABEL_ROOM || !base.doubles) {
            break;
        }
        const DatetimeTickStep doubled = datetimeDoubledStep(base.step);
        size_t doubledCount = 0;
        const double doubledRoom = labelsFit(doubled, doubledCount);
        if (doubledCount < MINIMUM_TICKS) {
            break;
        }
        if (doubledRoom >= LABEL_ROOM) {
            step = doubled;
            stepRoom = doubledRoom;
            break;
        }
    }
    crowded = haveStep && stepRoom < CROWDED_ROOM;
    return true;
}
//=============================================================================
bool
GOAxis::applyDatetimeTickLabelFormat(
    int axisKind, const std::vector<double>& tickValues, std::vector<std::wstring>& labels)
{
    static const wchar_t* const scaleKindNames[3] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    static const wchar_t* const formatNames[3] = { GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    const int k = rulerAxisIndex(axisKind);
    if (!stringCheck(scaleKindNames[k], GO_PROPERTY_VALUE_DATETIME_STR)) {
        return false;
    }
    const std::wstring format = findStringProperty(formatNames[k]);
    if (format.empty()) {
        return false;
    }
    labels.clear();
    labels.reserve(tickValues.size());
    const bool everyOther = axisKind == RULER_AXIS_X && m_datetimeCrowdedXLabels;
    for (size_t i = 0; i < tickValues.size(); ++i) {
        labels.push_back((everyOther && (i % 2) == 1) ? std::wstring()
                                                      : formatDatetimeText(tickValues[i], format));
    }
    return true;
}
//=============================================================================
std::wstring
GOAxis::datetimeSecondaryLabel(int axisKind)
{
    static const wchar_t* const scaleKindNames[3] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    static const wchar_t* const secondaryNames[3]
        = { GO_X_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
              GO_Y_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR,
              GO_Z_SECONDARY_LABEL_FORMAT_INTERNAL_PROPERTY_NAME_STR };
    static const wchar_t* const limNames[3]
        = { GO_X_LIM_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR };
    const int k = rulerAxisIndex(axisKind);
    if (!stringCheck(scaleKindNames[k], GO_PROPERTY_VALUE_DATETIME_STR)) {
        return std::wstring();
    }
    const std::wstring format = findStringProperty(secondaryNames[k]);
    const std::vector<double> lim = findVectorDoubleProperty(limNames[k]);
    if (format.empty() || lim.size() != 2) {
        return std::wstring();
    }
    return formatDatetimeText(lim[0], format);
}
//=============================================================================
// Duration axes keep their coordinates in one time unit (XAxisDurationUnit...).
// A one-letter TickLabelFormat ('y', 'd', 'h', 'm', 's') shows the plain number
// in that unit; a colon format ('dd:hh:mm:ss', 'hh:mm:ss', 'mm:ss', 'hh:mm')
// shows clock fields.
bool
GOAxis::applyDurationTickLabelFormat(
    int axisKind, const std::vector<double>& tickValues, std::vector<std::wstring>& labels)
{
    const wchar_t* scaleKindNames[] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    const wchar_t* unitNames[] = { GO_X_AXIS_DURATION_UNIT_PROPERTY_NAME_STR,
        GO_Y_AXIS_DURATION_UNIT_PROPERTY_NAME_STR, GO_Z_AXIS_DURATION_UNIT_PROPERTY_NAME_STR };
    const wchar_t* formatNames[] = { GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_FORMAT_PROPERTY_NAME_STR };
    int index = (axisKind == RULER_AXIS_X) ? 0 : ((axisKind == RULER_AXIS_Z) ? 2 : 1);
    if (!stringCheck(scaleKindNames[index], GO_PROPERTY_VALUE_DURATION_STR)) {
        return false;
    }
    const auto secondsPerUnit = durationSecondsPerUnit;
    const std::wstring fmt = findStringProperty(formatNames[index]);
    const double storageSeconds = secondsPerUnit(findStringProperty(unitNames[index]));
    const bool clock = fmt.find(L':') != std::wstring::npos;
    labels.clear();
    labels.reserve(tickValues.size());
    for (double value : tickValues) {
        double seconds = value * storageSeconds;
        if (!clock) {
            double shown = seconds / secondsPerUnit(fmt);
            if (std::fabs(shown) < 1e-12) {
                shown = 0.0;
            }
            labels.push_back(::fmt::format(L"{:.6g}", shown));
            continue;
        }
        const wchar_t* sign = (seconds < 0) ? L"-" : L"";
        long long total = static_cast<long long>(std::llround(std::fabs(seconds)));
        long long ss = total % 60;
        long long mm = (total / 60) % 60;
        if (fmt == L"mm:ss") {
            labels.push_back(::fmt::format(L"{}{:02}:{:02}", sign, total / 60, ss));
        } else if (fmt == L"hh:mm") {
            labels.push_back(::fmt::format(L"{}{:02}:{:02}", sign, total / 3600, mm));
        } else if (fmt == L"dd:hh:mm:ss") {
            labels.push_back(::fmt::format(
                L"{}{:02}:{:02}:{:02}:{:02}", sign, total / 86400, (total / 3600) % 24, mm, ss));
        } else {
            labels.push_back(::fmt::format(L"{}{:02}:{:02}:{:02}", sign, total / 3600, mm, ss));
        }
    }
    return true;
}
//=============================================================================
// Section timing for GOAxis::paintMe, enabled by setting NELSON_PROFILE_AXIS_PAINT
// to a file path. One line per paint with per-section milliseconds; renderer
// agnostic (works under Qt and Web backends).
namespace {
    class AxisPaintProfiler
    {
    public:
        AxisPaintProfiler()
        {
            if (!profilePath().empty()) {
                m_last = std::chrono::steady_clock::now();
                m_enabled = true;
            }
        }
        void
        section(const char* name)
        {
            if (!m_enabled) {
                return;
            }
            const auto now = std::chrono::steady_clock::now();
            const double ms
                = std::chrono::duration_cast<std::chrono::nanoseconds>(now - m_last).count()
                / 1.0e6;
            m_last = now;
            m_line += fmt::format(" {}={:.3f}", name, ms);
        }
        ~AxisPaintProfiler()
        {
            if (!m_enabled || m_line.empty()) {
                return;
            }
            std::ofstream out(profilePath(), std::ios::binary | std::ios::app);
            if (out.is_open()) {
                out << "axis_paint_ms:" << m_line << '\n';
            }
        }

    private:
        static const std::string&
        profilePath()
        {
            static const std::string path = []() {
#ifdef _MSC_VER
                char* value = nullptr;
                size_t length = 0;
                if (_dupenv_s(&value, &length, "NELSON_PROFILE_AXIS_PAINT") != 0
                    || value == nullptr) {
                    return std::string();
                }
                std::string result(value);
                free(value);
                return result;
#else
                const char* value = std::getenv("NELSON_PROFILE_AXIS_PAINT");
                return value == nullptr ? std::string() : std::string(value);
#endif
            }();
            return path;
        }
        bool m_enabled = false;
        std::string m_line;
        std::chrono::steady_clock::time_point m_last;
    };
    //=============================================================================
} // namespace
//=============================================================================
// Anchor of a flat, side-aligned x or y label of a 3D view, hung from its top: the ruler point a
// quarter of its length from its lower end, moved sideways by the tick and the tick labels and down
// by the tick. An upright or centered label keeps its anchor.
void
GOAxis::flatLabelAnchor3D(RenderInterface& gc, GOText* label, double px1, double py1, double pz1,
    double limmin, double limmax, double unitx, double unity, double unitz, double ticlen,
    double tickLabelWidth, double& anchorX, double& anchorY)
{
    double side = 0.;
    if (label->stringCheck(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR)) {
        side = 1.;
    } else if (label->stringCheck(
                   GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RIGHT_STR)) {
        side = -1.;
    }
    // an automatic alignment ends at the top, whatever it was while drawing
    if (side == 0.
        || !(label->isAuto(GO_VERTICAL_ALIGNMENT_MODE_PROPERTY_NAME_STR)
            || label->stringCheck(
                GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR))) {
        return;
    }
    double lowX, lowY, highX, highY;
    gc.toPixels(limmin * unitx + px1, limmin * unity + py1, limmin * unitz + pz1, lowX, lowY);
    gc.toPixels(limmax * unitx + px1, limmax * unity + py1, limmax * unitz + pz1, highX, highY);
    // a level ruler hangs its label from its lower limit
    const bool minLow = lowY <= highY + EDGE_ON_PIXEL_LENGTH;
    // a quarter of the ruler drawn from its lower end, which a perspective does not keep at a
    // quarter of its limits
    const double startX = minLow ? lowX : highX;
    const double startY = minLow ? lowY : highY;
    const double x = startX + (0.5 - XY_LABEL_ALONG_3D) * ((minLow ? highX : lowX) - startX);
    const double y = startY + (0.5 - XY_LABEL_ALONG_3D) * ((minLow ? highY : lowY) - startY);
    const double fontPixels = fontSpecPixelSize(m_font);
    anchorX = x + side * (ticlen + tickLabelWidth + XY_LABEL_SIDE_EM_3D * fontPixels);
    anchorY = y - (ticlen + XY_LABEL_DROP_EM_3D * fontPixels - XY_LABEL_DROP_BASE_3D);
}
//=============================================================================
// Records the data position of an automatic ruler label of a 3D view: the point under its
// anchor pixel, in the plane parallel to the screen through the middle of its ruler.
void
GOAxis::recordAutoLabelPosition3D(RenderInterface& gc, GraphicsObject* label, double px1,
    double py1, double pz1, double unitx, double unity, double unitz, double anchorX,
    double anchorY)
{
    GOAxis* axis = this;
    GOAxisPixelMapping mapping;
    if (!label || !mapping.initialize(axis, gc)) {
        return;
    }
    // the limits as set, which the mapping puts on the logarithmic and reversed axes
    const std::array<std::vector<double>, 3> limits
        = { axis->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR),
              axis->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR),
              axis->findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR) };
    if (limits[0].size() != 2 || limits[1].size() != 2 || limits[2].size() != 2) {
        return;
    }
    const std::vector<double> low
        = axis->reMap({ limits[0][0], limits[1][0], limits[2][0] }, false);
    const std::vector<double> high
        = axis->reMap({ limits[0][1], limits[1][1], limits[2][1] }, false);
    const double edge[3] = { px1, py1, pz1 };
    const double along[3] = { unitx, unity, unitz };
    // the two ends of the ruler, on the edge of the box it is drawn on
    std::vector<double> start(3, 0.);
    std::vector<double> finish(3, 0.);
    for (size_t k = 0; k < 3; ++k) {
        if (along[k] != 0.) {
            start[k] = limits[k][0];
            finish[k] = limits[k][1];
        } else {
            start[k] = std::fabs(edge[k] - low[k]) <= std::fabs(edge[k] - high[k]) ? limits[k][0]
                                                                                   : limits[k][1];
            finish[k] = start[k];
        }
    }
    // halfway between the depths of its ends once projected, which the perspective divide
    // moves towards the nearer end
    const double startDepth = mapping.dataToWindow(start)[2];
    const double finishDepth = mapping.dataToWindow(finish)[2];
    const double depth
        = stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)
        ? 2. * startDepth * finishDepth / (startDepth + finishDepth)
        : (startDepth + finishDepth) / 2.;
    GOAxisPixelMapping::Vec3 position;
    if (mapping.windowToData(anchorX, anchorY, depth, position)) {
        axis->m_autoLabelPositions3D[label] = { position[0], position[1], position[2] };
    }
}
//=============================================================================
std::vector<double>
GOAxis::projectedBoxPixels(RenderInterface& gc)
{
    return is2D() ? std::vector<double>() : drawnBoxPixels(gc);
}
//=============================================================================
std::vector<double>
GOAxis::drawnBoxPixels(RenderInterface& gc)
{
    // the limits as set, which the mapping puts on the logarithmic and reversed axes
    const std::vector<double> xlim = findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR);
    const std::vector<double> ylim = findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR);
    const std::vector<double> zlim = findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR);
    if (xlim.size() != 2 || ylim.size() != 2 || zlim.size() != 2) {
        return {};
    }
    const std::vector<double> low = reMap({ xlim[0], ylim[0], zlim[0] }, false);
    const std::vector<double> high = reMap({ xlim[1], ylim[1], zlim[1] }, false);
    if (low.size() < 3 || high.size() < 3) {
        return {};
    }
    double left = HUGE_VAL;
    double right = -HUGE_VAL;
    double bottom = HUGE_VAL;
    double top = -HUGE_VAL;
    for (int corner = 0; corner < 8; ++corner) {
        double x, y;
        gc.toPixels(corner & 1 ? high[0] : low[0], corner & 2 ? high[1] : low[1],
            corner & 4 ? high[2] : low[2], x, y);
        if (!std::isfinite(x) || !std::isfinite(y)) {
            return {};
        }
        left = std::min(left, x);
        right = std::max(right, x);
        bottom = std::min(bottom, y);
        top = std::max(top, y);
    }
    return { left, bottom, right - left, top - bottom };
}
//=============================================================================
// The outer end of a z ruler on its side, and the middle of that ruler, in pixels.
void
GOAxis::perspectiveZLabelEdge(RenderInterface& gc, double px1, double py1, double pz1,
    double limmin, double limmax, double unitx, double unity, double unitz, double side,
    double& edgeX, double& edgeY)
{
    double lowX, lowY, highX, highY;
    gc.toPixels(limmin * unitx + px1, limmin * unity + py1, limmin * unitz + pz1, lowX, lowY);
    gc.toPixels(limmax * unitx + px1, limmax * unity + py1, limmax * unitz + pz1, highX, highY);
    edgeX = side < 0 ? std::min(lowX, highX) : std::max(lowX, highX);
    edgeY = (lowY + highY) / 2.;
}
//=============================================================================
bool
GOAxis::autoLabelPosition3D(GraphicsObject* label, std::vector<double>& position)
{
    if (is2D() || !label) {
        return false;
    }
    m_autoLabelPositions3D.erase(label);
    // a measure lays the rulers and their labels out as a paint does
    tightInsetPixels3D();
    auto found = m_autoLabelPositions3D.find(label);
    if (found == m_autoLabelPositions3D.end()) {
        return false;
    }
    position = found->second;
    return true;
}
//=============================================================================
void
GOAxis::drawTickLabels(RenderInterface& gc, const std::vector<double>& color,
    const std::vector<double>& labelColor, double px1, double py1, double pz1, double px2,
    double py2, double pz2, double limmin, double limmax, double unitx, double unity, double unitz,
    const std::vector<double>& maptics, const std::vector<double>& minortics,
    const std::vector<std::wstring>& labels, const std::wstring& labelname, double ticlen,
    double ticdir, bool ticBoth)
{
    AxisPaintProfiler profiler;
    gc.color(color);
    // the labels of a 'latex' ruler come as markup, set as math when they read
    const bool latexLabels
        = rulerTickLabelInterpreter(labelname == GO_X_LABEL_PROPERTY_NAME_STR ? RULER_AXIS_X
                  : labelname == GO_Y_LABEL_PROPERTY_NAME_STR                 ? RULER_AXIS_Y
                                                                              : RULER_AXIS_Z)
        == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP;
    // Scene v2: while capturing, each tick label is recorded at its 3D (mapped)
    // anchor on the box edge and the 2D tick/label drawing is skipped, so the
    // numbers rotate with the box instead of staying pinned in screen space.
    const bool capturingAxes3d = gc.axes3dCaptureActive() && !is2D();
    double tickRotation = 0.0;
    if (labelname == GO_X_LABEL_PROPERTY_NAME_STR) {
        tickRotation = findScalarDoubleProperty(GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    } else if (labelname == GO_Y_LABEL_PROPERTY_NAME_STR) {
        tickRotation = findScalarDoubleProperty(GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    } else if (labelname == GO_Z_LABEL_PROPERTY_NAME_STR) {
        tickRotation = findScalarDoubleProperty(GO_Z_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    }
    // A view along a data axis draws its rulers as 2D ones: their ticks point into the box,
    // unless the box is turned on the screen.
    if (!is2D()) {
        const std::vector<double> box(getAxisLimits());
        double edgeLength = 0.;
        double edgeAngle = 0.;
        bool edgeOn = false;
        bool screenAligned = true;
        const double far[3][3] = { { box[1], box[2], box[4] }, { box[0], box[3], box[4] },
            { box[0], box[2], box[5] } };
        for (const auto& corner : far) {
            getAxisPixelDelta(
                gc, box[0], box[2], box[4], corner[0], corner[1], corner[2], edgeLength, edgeAngle);
            if (edgeLength <= EDGE_ON_PIXEL_LENGTH) {
                edgeOn = true;
            } else if (std::fabs(std::remainder(edgeAngle, 90.)) > SCREEN_ALIGNED_EDGE_DEGREES) {
                screenAligned = false;
            }
        }
        if (edgeOn && screenAligned) {
            ticdir = 1.0;
        }
    }
    double dx1, dy1, dx2, dy2;
    gc.toPixels(limmin * unitx + px1, limmin * unity + py1, limmin * unitz + pz1, dx1, dy1);
    gc.toPixels(limmin * unitx + px2, limmin * unity + py2, limmin * unitz + pz2, dx2, dy2);
    // a 2D ruler at the origin puts its labels below / left of its line, as a bottom / left one;
    // held on the top / right edge (0 above the limits), it is drawn as a top / right one
    if (is2D()) {
        const bool xRuler = isXAxisTickSet(unitx, unity, unitz);
        const bool yRuler = isYAxisTickSet(unitx, unity, unitz);
        if ((xRuler
                && stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ORIGIN_STR))
            || (yRuler
                && stringCheck(
                    GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ORIGIN_STR))) {
            const std::vector<double> box(getAxisLimits());
            double bx1, by1, bx2, by2;
            gc.toPixels(box[0], box[2], box[4], bx1, by1);
            gc.toPixels(xRuler ? box[0] : box[1], xRuler ? box[3] : box[2], box[4], bx2, by2);
            const double high = xRuler ? box[3] : box[1];
            const double side = (0. >= high) ? -1. : 1.;
            dx2 = dx1 + side * (bx2 - bx1);
            dy2 = dy1 + side * (by2 - by1);
        }
    }
    double delx = dx2 - dx1;
    double dely = dy2 - dy1;
    double norm = sqrt(delx * delx + dely * dely);
    // The tick/label offset direction is normally the projected segment toward the opposite
    // parallel box edge. In an edge-on 3D view that segment runs into the screen and collapses to a
    // point (norm ~ 0), e.g. the horizontal ruler under view(90, 0) when the two in-plane data
    // ranges are equal. Fall back to the screen-perpendicular of the axis' own projected direction
    // so labels are still placed just outside the axis line.
    if (norm <= EDGE_ON_PIXEL_LENGTH) {
        norm = 0;
        double ax1, ay1, ax2, ay2;
        gc.toPixels(limmin * unitx + px1, limmin * unity + py1, limmin * unitz + pz1, ax1, ay1);
        gc.toPixels(limmax * unitx + px1, limmax * unity + py1, limmax * unitz + pz1, ax2, ay2);
        double axisdx = ax2 - ax1;
        double axisdy = ay2 - ay1;
        double axislen = sqrt(axisdx * axisdx + axisdy * axisdy);
        if (axislen > EDGE_ON_PIXEL_LENGTH) {
            axisdx /= axislen;
            axisdy /= axislen;
            // Rotate the on-screen axis direction by 90 degrees to get the
            // outward normal, orienting it so the labels sit below/left of the
            // axis (matching the non-degenerate projection).
            delx = axisdy;
            dely = -axisdx;
            if (dely < 0.0) {
                delx = -delx;
                dely = -dely;
            }
            norm = 1.0;
        }
    }
    if (norm > 0) {
        delx /= norm;
        dely /= norm;
        // Tick labels keep the same gap to their ruler whatever the size of the axes.
        const double tickLabelGap = tickLabelGapPixels(m_font);
        bool ticksHandledIn2D = is2D()
            && (isXAxisTickSet(unitx, unity, unitz) || isYAxisTickSet(unitx, unity, unitz));
        if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
            if (ticksHandledIn2D) {
                std::vector<double> limits(getAxisLimits());
                double left;
                double bottom;
                double right;
                double top;
                projected2DPlotBox(gc, limits, left, bottom, right, top,
                    screenHairline(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR),
                        gc.screenPixelRatio()));
                bool xAxis = isXAxisTickSet(unitx, unity, unitz);
                bool drawBox
                    = (static_cast<GOOnOffProperty*>(findProperty(GO_BOX_PROPERTY_NAME_STR)))
                          ->asBool();
                bool axisAtLowEdge = xAxis
                    ? (static_cast<GOTopBottomProperty*>(
                           findProperty(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR)))
                          ->isEqual(GO_PROPERTY_VALUE_BOTTOM_STR)
                    : (static_cast<GOLeftRightProperty*>(
                           findProperty(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR)))
                          ->isEqual(GO_PROPERTY_VALUE_LEFT_STR);
                bool drawLowEdge = drawBox || axisAtLowEdge;
                bool drawHighEdge = drawBox || !axisAtLowEdge;
                // a ruler at the origin carries its ticks on the line through 0 only; held
                // on an edge (0 out of the limits), it is drawn as a ruler on that edge
                if (stringCheck(xAxis ? GO_X_AXIS_LOCATION_PROPERTY_NAME_STR
                                      : GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR,
                        GO_PROPERTY_VALUE_ORIGIN_STR)) {
                    const double low = xAxis ? limits[2] : limits[0];
                    const double high = xAxis ? limits[3] : limits[1];
                    if (0. <= low) {
                        drawLowEdge = true;
                        drawHighEdge = drawBox;
                    } else if (0. >= high) {
                        drawLowEdge = drawBox;
                        drawHighEdge = true;
                    } else {
                        double originX = 0.;
                        double originY = 0.;
                        gc.toPixels(originCrossing(limits[0], limits[1]),
                            originCrossing(limits[2], limits[3]), limits[4], originX, originY);
                        if (screenHairline(
                                findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR),
                                gc.screenPixelRatio())) {
                            originX = pixelCenter(originX, gc.screenPixelRatio());
                            originY = pixelCenter(originY, gc.screenPixelRatio());
                        }
                        if (xAxis) {
                            bottom = originY;
                        } else {
                            left = originX;
                        }
                        drawLowEdge = true;
                        drawHighEdge = false;
                    }
                }
                gc.setupDirectDraw();
                draw2DTickSet(gc, xAxis, minortics, limmin, limmax, ticlen * 0.6, ticdir, left,
                    bottom, right, top, drawLowEdge, drawHighEdge, ticBoth);
                draw2DTickSet(gc, xAxis, maptics, limmin, limmax, ticlen, ticdir, left, bottom,
                    right, top, drawLowEdge, drawHighEdge, ticBoth);
                gc.releaseDirectDraw();
            }
            profiler.section("tl_2dticks");
            struct TickLabelTask
            {
                double x;
                double y;
                std::wstring text;
            };
            std::vector<TickLabelTask> tickLabelTasks;
            std::vector<double> tickSegments;
            // Ticks of a 3D view running almost along their ruler put their labels across it:
            // centred under (or over) the tick, off the ruler by the label gap.
            bool labelsAcross = false;
            double acrossX = 0.;
            double acrossY = 0.;
            if (!is2D()) {
                double rx1, ry1, rx2, ry2;
                gc.toPixels(
                    limmin * unitx + px1, limmin * unity + py1, limmin * unitz + pz1, rx1, ry1);
                gc.toPixels(
                    limmax * unitx + px1, limmax * unity + py1, limmax * unitz + pz1, rx2, ry2);
                const double length = std::hypot(rx2 - rx1, ry2 - ry1);
                const double outward = std::hypot(delx, dely);
                if (length > EDGE_ON_PIXEL_LENGTH && outward > 0.) {
                    const double rdx = (rx2 - rx1) / length;
                    const double rdy = (ry2 - ry1) / length;
                    const double along = std::fabs(rdx * delx + rdy * dely) / outward;
                    if (along > std::cos(ACROSS_TICK_LABEL_ANGLE * M_PI / 180.0)) {
                        labelsAcross = true;
                        acrossX = -rdy;
                        acrossY = rdx;
                        if ((acrossY > 0.) != (-dely > 0.)) {
                            acrossX = -acrossX;
                            acrossY = -acrossY;
                        }
                    }
                }
            }
            if (!ticksHandledIn2D) {
                tickSegments.reserve((minortics.size() + maptics.size()) * 4);
            }
            for (int i = 0; i < minortics.size(); i++) {
                double t = minortics[i];
                double x1, y1, x2, y2;
                gc.toPixels(t * unitx + px1, t * unity + py1, t * unitz + pz1, x1, y1);
                x2 = delx * ticlen * ticdir * 0.6 + x1;
                y2 = dely * ticlen * ticdir * 0.6 + y1;
                if (ticBoth) {
                    x1 -= delx * ticlen * ticdir * 0.6;
                    y1 -= dely * ticlen * ticdir * 0.6;
                }
                if (is2D()) {
                    snapLineToPixelCenters(x1, y1, x2, y2, gc.screenPixelRatio());
                }
                if (!ticksHandledIn2D && ticlen > 0) {
                    appendSegment2D(tickSegments, x1, y1, x2, y2);
                }
            }
            // A 2D ruler crossing the box at the origin leaves its end ticks and the tick
            // under the other origin ruler without a label.
            bool hideOriginLabels = false;
            double hiddenValue = std::nan("");
            if (ticksHandledIn2D) {
                const std::vector<double> limits(getAxisLimits());
                const bool xAxis = isXAxisTickSet(unitx, unity, unitz);
                const auto inside = [](double low, double high) { return low < 0. && 0. < high; };
                const bool selfOrigin = stringCheck(xAxis ? GO_X_AXIS_LOCATION_PROPERTY_NAME_STR
                                                          : GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR,
                    GO_PROPERTY_VALUE_ORIGIN_STR);
                const bool otherOrigin = stringCheck(xAxis ? GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR
                                                           : GO_X_AXIS_LOCATION_PROPERTY_NAME_STR,
                    GO_PROPERTY_VALUE_ORIGIN_STR);
                hideOriginLabels = selfOrigin
                    && (xAxis ? inside(limits[2], limits[3]) : inside(limits[0], limits[1]));
                if (hideOriginLabels && otherOrigin
                    && (xAxis ? inside(limits[0], limits[1]) : inside(limits[2], limits[3]))) {
                    hiddenValue = 0.;
                }
            }
            const double hideTolerance = std::fabs(limmax - limmin) * 1e-9;
            for (int i = 0; i < maptics.size(); i++) {
                double t = maptics[i];
                double x1, y1, x2, y2;
                gc.toPixels(t * unitx + px1, t * unity + py1, t * unitz + pz1, x1, y1);
                x2 = delx * ticlen * ticdir + x1;
                y2 = dely * ticlen * ticdir + y1;
                if (is2D()) {
                    snapLineToPixelCenters(x1, y1, x2, y2, gc.screenPixelRatio());
                }
                if (!ticksHandledIn2D && ticlen > 0) {
                    appendSegment2D(tickSegments, ticBoth ? 2 * x1 - x2 : x1,
                        ticBoth ? 2 * y1 - y2 : y1, x2, y2);
                }
                double x3, y3;
                if (labelsAcross) {
                    const double off = tickLabelGap + (ticdir > 0 ? 0. : ticlen);
                    x3 = acrossX * off + x1;
                    y3 = acrossY * off + y1;
                } else if (ticdir > 0) {
                    x3 = -delx * tickLabelGap + x1;
                    y3 = -dely * tickLabelGap + y1;
                } else {
                    x3 = -delx * tickLabelGap + x2;
                    y3 = -dely * tickLabelGap + y2;
                }
                const bool hiddenLabel = hideOriginLabels
                    && (std::fabs(t - limmin) <= hideTolerance
                        || std::fabs(t - limmax) <= hideTolerance
                        || std::fabs(t - hiddenValue) <= hideTolerance);
                if (!labels.empty() && !hiddenLabel) {
                    tickLabelTasks.push_back({ x3, y3, labels[i % labels.size()] });
                    if (capturingAxes3d) {
                        const std::wstring& label = labels[i % labels.size()];
                        TexBlockLayout mathLayout;
                        if (latexLabels && latexTickLabelLayout(label, m_font, mathLayout)) {
                            gc.axes3dAddMathLabel(texBlockLayoutJson(mathLayout).dump(),
                                latexToUnicode(label), t * unitx + px1, t * unity + py1,
                                t * unitz + pz1, labelColor, fontSpecPixelSize(m_font),
                                tickRotation, "center", "middle");
                        } else {
                            gc.axes3dAddLabel(latexLabels ? latexToUnicode(label) : label,
                                t * unitx + px1, t * unity + py1, t * unitz + pz1, labelColor,
                                fontSpecPixelSize(m_font), tickRotation, "center", "middle");
                        }
                    }
                }
                if (is2D()) {
                    gc.toPixels(t * unitx + px2, t * unity + py2, t * unitz + pz2, x1, y1);
                    x2 = -delx * ticlen * ticdir + x1;
                    y2 = -dely * ticlen * ticdir + y1;
                    snapLineToPixelCenters(x1, y1, x2, y2, gc.screenPixelRatio());
                    if (!ticksHandledIn2D && ticlen > 0) {
                        appendSegment2D(tickSegments, ticBoth ? 2 * x1 - x2 : x1,
                            ticBoth ? 2 * y1 - y2 : y1, x2, y2);
                    }
                }
            }
            profiler.section("tl_tickloop");
            // A ruler of a 3D view lying flatter than 45 degrees hangs its tick labels under
            // or over their ticks, never level with them, however flat the ticks point.
            // across the ruler, a label still reaches out on the side its tick points to
            double labelDx = labelsAcross ? (-delx >= 0. ? 1. : -1.) : -delx;
            double labelDy = labelsAcross ? (acrossY >= 0. ? 1. : -1.) : -dely;
            if (!is2D() && !labelsAcross) {
                double ax1, ay1, ax2, ay2;
                gc.toPixels(
                    limmin * unitx + px1, limmin * unity + py1, limmin * unitz + pz1, ax1, ay1);
                gc.toPixels(
                    limmax * unitx + px1, limmax * unity + py1, limmax * unitz + pz1, ax2, ay2);
                const double flatTicks = std::tan(FLAT_TICK_LABEL_ANGLE * M_PI / 180.0);
                if (std::fabs(ax2 - ax1) >= std::fabs(ay2 - ay1)) {
                    if (std::fabs(labelDy) < std::fabs(labelDx) * flatTicks) {
                        labelDy = (labelDy > 0. ? 1. : -1.) * std::fabs(labelDx) * flatTicks;
                    }
                } else if (labelname == GO_Z_LABEL_PROPERTY_NAME_STR) {
                    // the upright z ruler centres its tick labels on the ends of the ticks,
                    // however steep the ticks point
                    labelDy = 0.;
                }
            }
            if (capturingAxes3d) {
                // Tick labels captured as axes3d above; nothing drawn in 2D.
            } else if (!ticksHandledIn2D) {
                gc.setupDirectDraw();
                gc.lineSegments2D(tickSegments);
                for (const TickLabelTask& task : tickLabelTasks) {
                    drawLabel(gc, labelDx, labelDy, task.x, task.y, labelColor, task.text, false,
                        tickRotation, latexLabels);
                }
                gc.releaseDirectDraw();
            } else if (!tickLabelTasks.empty()) {
                gc.setupDirectDraw();
                for (const TickLabelTask& task : tickLabelTasks) {
                    drawLabel(gc, labelDx, labelDy, task.x, task.y, labelColor, task.text, false,
                        tickRotation, latexLabels);
                }
                gc.releaseDirectDraw();
            }
            if (!is2D() && !capturingAxes3d && !tickLabelTasks.empty()) {
                // The power of ten of a 3D ruler: beside the top of the vertical one, under the
                // outer tick label of the others.
                const int rulerKind = labelname == GO_X_LABEL_PROPERTY_NAME_STR
                    ? RULER_AXIS_X
                    : (labelname == GO_Y_LABEL_PROPERTY_NAME_STR ? RULER_AXIS_Y : RULER_AXIS_Z);
                const std::wstring exponentText = tickExponentLabel(
                    rulerTickExponent(rulerKind), rulerTickLabelInterpreter(rulerKind));
                if (!exponentText.empty()) {
                    size_t outer = 0;
                    for (size_t k = 1; k < tickLabelTasks.size(); ++k) {
                        const TickLabelTask& a = tickLabelTasks[k];
                        const TickLabelTask& b = tickLabelTasks[outer];
                        const bool further = rulerKind == RULER_AXIS_Z ? a.y > b.y
                            : rulerKind == RULER_AXIS_X                ? a.x > b.x
                                                                       : a.x < b.x;
                        if (further) {
                            outer = k;
                        }
                    }
                    const TickLabelTask& task = tickLabelTasks[outer];
                    const double width = goLayoutTextWidth(
                        latexLabels ? latexToUnicode(task.text) : task.text, m_font);
                    const double height = goLayoutLineHeight(m_font);
                    const double angle = std::atan2(-dely, -delx) * 180.0 / M_PI;
                    double left = task.x - width / 2.;
                    if (std::fabs(angle) < 80. || angle <= -170. || angle >= 170.) {
                        left = (std::fabs(angle) > 100.) ? task.x - width : task.x;
                    }
                    double bottom = task.y - height / 2.;
                    if (angle >= 10. && angle <= 170.) {
                        bottom = task.y;
                    } else if (angle <= -10. && angle >= -170.) {
                        bottom = task.y - height;
                    }
                    gc.setupDirectDraw();
                    if (rulerKind == RULER_AXIS_Z) {
                        // right-aligned a point and the growth of the gaps left of the viewport
                        std::vector<double> box(positionFramePixels(gc));
                        const double gap = Z_EXPONENT_GAP_POINTS_3D * 96. / 72.
                            + tickLabelGapGrowthPixels(m_font);
                        gc.putText(box[0] - gap, bottom + height + Z_EXPONENT_RISE_3D, exponentText,
                            labelColor, RenderInterface::Max, RenderInterface::Min, m_font, 0);
                    } else if (rulerKind == RULER_AXIS_X) {
                        gc.putText(left - XY_EXPONENT_SHIFT_3D,
                            bottom - X_EXPONENT_DROP_3D * height, exponentText, labelColor,
                            RenderInterface::Max, RenderInterface::Max, m_font, 0);
                    } else {
                        gc.putText(left + width + XY_EXPONENT_SHIFT_3D,
                            bottom - Y_EXPONENT_DROP_3D * height, exponentText, labelColor,
                            RenderInterface::Max, RenderInterface::Max, m_font, 0);
                    }
                    gc.releaseDirectDraw();
                }
            }
            profiler.section("tl_labeldraw");
        }
        if (!axisTextHasString(this, labelname)) {
            return;
        }
        double maxx, maxy;
        maxTickMetric(gc, labels, maxx, maxy, latexLabels);
        double x1, x2, x3, y1, y2, y3;
        double meanval = (limmin + limmax) / 2.0;
        gc.toPixels(meanval * unitx + px1, meanval * unity + py1, meanval * unitz + pz1, x1, y1);
        x2 = delx * ticlen * ticdir + x1;
        y2 = dely * ticlen * ticdir + y1;
        if (ticdir > 0) {
            x3 = -delx * tickLabelGap + x1;
            y3 = -dely * tickLabelGap + y1;
        } else {
            x3 = -delx * tickLabelGap + x2;
            y3 = -dely * tickLabelGap + y2;
        }
        double lx, ly;
        if (delx != 0) {
            lx = fabs(maxx / delx);
        } else {
            lx = 1e10;
        }
        if (dely != 0) {
            ly = fabs(maxy / dely);
        } else {
            ly = 1e10;
        }

        double lmax = std::min(lx, ly);
        GOGObjectsProperty* lbl = static_cast<GOGObjectsProperty*>(findProperty(labelname));
        if (!lbl->data().empty()) {
            GOText* fp = static_cast<GOText*>(findGraphicsObject(lbl->data()[0]));
            double xl1 = 0.;
            double yl1 = 0.;
            // A label keeps the place the user gave it. A 2D ruler on a box edge places its
            // label at a fixed gap; another ruler follows the projected box.
            const bool placedByUser = !fp->isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)
                && fp->userAnchorPixels(gc, xl1, yl1);
            // LabelHorizontalAlignment of the ruler moves its label to the matching limit
            const std::wstring along = findStringProperty(labelname == GO_X_LABEL_PROPERTY_NAME_STR
                    ? GO_X_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR
                    : (labelname == GO_Y_LABEL_PROPERTY_NAME_STR
                              ? GO_Y_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR
                              : GO_Z_LABEL_HORIZONTAL_ALIGNMENT_INTERNAL_PROPERTY_NAME_STR));
            double alongX = x1;
            double alongY = y1;
            if (along != GO_PROPERTY_VALUE_CENTER_STR) {
                const double t = along == GO_PROPERTY_VALUE_LEFT_STR ? limmin : limmax;
                gc.toPixels(t * unitx + px1, t * unity + py1, t * unitz + pz1, alongX, alongY);
            }
            if (!placedByUser
                && !rulerLabelAnchor2D(labelname, fp, alongX, alongY, -delx, -dely, xl1, yl1)) {
                double axx1, axy1, axx2, axy2;
                gc.toPixels(0, 0, 0, axx1, axy1);
                gc.toPixels(unitx, unity, unitz, axx2, axy2);
                double angle = atan2(axy2 - axy1, axx2 - axx1) * 180.0 / M_PI;
                if (angle < -90) {
                    angle += 180;
                }
                if (angle > 90) {
                    angle -= 180;
                }
                GOScalarProperty* sp = static_cast<GOScalarProperty*>(
                    fp->findProperty(GO_ROTATION_PROPERTY_NAME_STR));
                double origx, origy;
                gc.toPixels(meanval * unitx + (px1 + px2) / 2.0,
                    meanval * unity + (py1 + py2) / 2.0, meanval * unitz + (pz1 + pz2) / 2.0, origx,
                    origy);
                double meanx, meany;
                gc.toPixels(meanval * unitx + px1, meanval * unity + py1, meanval * unitz + pz1,
                    meanx, meany);
                xl1 = x3 - lmax * delx;
                yl1 = y3 - lmax * dely;
                double angle2 = atan2(y3 - origy, x3 - origx) * 180.0 / M_PI;
                if ((angle == 90) && (angle2 > -90)) {
                    angle = -90;
                }
                if (angle2 == 180) {
                    angle2 = -180;
                }
                if ((angle == -90) && (angle2 == -180)) {
                    angle = 90;
                }
                if (labelname == GO_Z_LABEL_PROPERTY_NAME_STR && angle == -90) {
                    angle = 90;
                }
                if (labelname != GO_Z_LABEL_PROPERTY_NAME_STR) {
                    // the x and y labels stay level, upright once their ruler is nearly
                    // vertical on the screen, as the view orients them
                    std::wstring horizontalAlignment;
                    inPlaneLabelOrientationFromScreen(
                        axx2 - axx1, axy2 - axy1, angle, horizontalAlignment);
                } else {
                    // the z label reads upwards, even along a ruler a perspective leans
                    angle = 90;
                }
                if (fp->isAuto(GO_VERTICAL_ALIGNMENT_MODE_PROPERTY_NAME_STR)) {
                    // an upright x or y label faces its ruler: its top on the right side of
                    // the box, its bottom on the left one
                    bool top = fabs(angle) != 90
                        ? angle2 < 0
                        : labelname != GO_Z_LABEL_PROPERTY_NAME_STR && x3 > origx;
                    (static_cast<GOAlignVertProperty*>(
                         fp->findProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR)))
                        ->data(top ? GO_PROPERTY_VALUE_TOP_STR : GO_PROPERTY_VALUE_BOTTOM_STR);
                }
                if (fp->isAuto(GO_ROTATION_MODE_PROPERTY_NAME_STR)) {
                    sp->data(angle);
                }
                // a fixed gap past the tick labels, away from the middle of the box face
                const double away = std::hypot(x3 - origx, y3 - origy);
                if (away > EDGE_ON_PIXEL_LENGTH) {
                    xl1 += (x3 - origx) / away * XY_LABEL_GAP_3D;
                    yl1 += (y3 - origy) / away * XY_LABEL_GAP_3D;
                }
                if (labelname == GO_Z_LABEL_PROPERTY_NAME_STR) {
                    // the label of the vertical ruler stays level with its middle, past its
                    // widest tick label as if the ticks were level
                    double widest = 0.;
                    for (const std::wstring& label : labels) {
                        widest = std::max(widest, goLayoutTextWidth(label, m_font));
                    }
                    const double side = x3 < x1 ? -1. : 1.;
                    double edgeX = x1;
                    double edgeY = y1;
                    if (stringCheck(
                            GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)) {
                        // in perspective the ruler leans: the label keeps its distance from
                        // the outer end of the ruler, level with the middle of the ruler drawn
                        perspectiveZLabelEdge(gc, px1, py1, pz1, limmin, limmax, unitx, unity,
                            unitz, side, edgeX, edgeY);
                    }
                    const double reach = side
                        * (std::hypot(x3 - x1, y3 - y1) + widest + Z_LABEL_GAP_POINTS_3D * 96. / 72.
                            + tickLabelGapGrowthPixels(m_font));
                    xl1 = edgeX + reach;
                    yl1 = edgeY;
                } else {
                    flatLabelAnchor3D(gc, fp, px1, py1, pz1, limmin, limmax, unitx, unity, unitz,
                        ticlen, maxx, xl1, yl1);
                    if (fabs(angle) == 90) {
                        // an upright label keeps its distance from the side of the box as
                        // drawn, which a perspective puts past a ruler on the far face
                        const std::vector<double> box = drawnBoxPixels(gc);
                        if (box.size() == 4) {
                            xl1 += (x1 > box[0] + box[2] / 2. ? box[0] + box[2] : box[0]) - x1;
                        }
                    }
                }
                recordAutoLabelPosition3D(gc, fp, px1, py1, pz1, unitx, unity, unitz, xl1, yl1);
            } else if (!placedByUser && !is2D()) {
                // a ruler of an aligned top view, placed as on a 2D axes
                recordAutoLabelPosition3D(gc, fp, px1, py1, pz1, unitx, unity, unitz, xl1, yl1);
            }
            GOThreeVectorProperty* gp = static_cast<GOThreeVectorProperty*>(
                fp->findProperty(GO_POSITION_PROPERTY_NAME_STR));
            std::vector<double> outerpos(
                getPropertyVectorAsPixels(gc, GO_OUTER_POSITION_PROPERTY_NAME_STR));
            double xnorm, ynorm;
            xnorm = (xl1 - outerpos[0]) / outerpos[2];
            ynorm = (yl1 - outerpos[1]) / outerpos[3];
            gp->value(xnorm, ynorm, 0.0);
        }
    }
}
//=============================================================================
void
GOAxis::drawAxisLabels(RenderInterface& gc)
{
    // a hidden polar axes keeps its title, not the labels of its rulers
    const bool rulerLabels
        = !isPolarAxes() || stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    bool hasXLabel
        = rulerLabels && xvisible && axisTextHasString(this, GO_X_LABEL_PROPERTY_NAME_STR);
    bool hasYLabel
        = rulerLabels && yvisible && axisTextHasString(this, GO_Y_LABEL_PROPERTY_NAME_STR);
    bool hasZLabel = zvisible && axisTextHasString(this, GO_Z_LABEL_PROPERTY_NAME_STR);
    bool hasTitle = axisTextHasString(this, GO_TITLE_PROPERTY_NAME_STR);
    bool hasSubtitle = axisTextHasString(this, GO_SUBTITLE_PROPERTY_NAME_STR);
    if (!hasXLabel && !hasYLabel && !hasZLabel && !hasTitle && !hasSubtitle) {
        return;
    }
    gc.lookAt(0, 0, 1, 0.0, 0.0, 0, 0, 1, 0);
    gc.project(0, 1, 0, 1, -1, 1);
    std::vector<double> outerpos(
        getPropertyVectorAsPixels(gc, GO_OUTER_POSITION_PROPERTY_NAME_STR));
    const double outerLeft = std::round(outerpos[0]);
    const double outerBottom = std::round(outerpos[1]);
    gc.viewport(outerLeft, outerBottom, std::round(outerpos[0] + outerpos[2]) - outerLeft,
        std::round(outerpos[1] + outerpos[3]) - outerBottom);
    // Axis decorations are positioned relative to the projected outer box. In
    // 3-D a camera rotation can legitimately move a title a few pixels above
    // that box; keep the data clip for plotted children, but let decorations
    // use the complete figure frame just like the desktop painter does.
    // Without this, the top of titles such as "A smooth surface" is clipped
    // after a rotation in the shared WebView/WebAssembly renderer.
    gc.clipToEntireFrame();
    GOGObjectsProperty* lbl;
    const int64_t partHandle = findGraphicsObjectHandle(this);
    std::wstring xdir(findStringProperty(GO_X_DIR_PROPERTY_NAME_STR));
    std::wstring ydir(findStringProperty(GO_Y_DIR_PROPERTY_NAME_STR));
    setStringDefault(GO_X_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setStringDefault(GO_Y_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    gc.axesPart(partHandle, AxesPartLabelX);
    if (hasXLabel) {
        lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_X_LABEL_PROPERTY_NAME_STR));
        if (!lbl->data().empty()) {
            GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
            GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
            if (fv) {
                if (fv->data() == GO_PROPERTY_VALUE_ON_STR) {
                    fp->paintMe(gc);
                }
            }
        }
    }
    gc.axesPart(partHandle, AxesPartLabelY);
    if (hasYLabel) {
        lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_Y_LABEL_PROPERTY_NAME_STR));
        if (!lbl->data().empty()) {
            GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
            GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
            if (fv) {
                if (fv->data() == GO_PROPERTY_VALUE_ON_STR) {
                    fp->paintMe(gc);
                }
            }
        }
    }
    gc.axesPart(partHandle, AxesPartLabelZ);
    if (hasZLabel) {
        lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_Z_LABEL_PROPERTY_NAME_STR));
        if (!lbl->data().empty()) {
            GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
            GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
            if (fv) {
                if (fv->data() == GO_PROPERTY_VALUE_ON_STR) {
                    fp->paintMe(gc);
                }
            }
        }
    }
    gc.axesPart(partHandle, AxesPartTitle);
    setupProjection(gc);
    lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_TITLE_PROPERTY_NAME_STR));
    if (hasTitle && !lbl->data().empty()) {
        GraphicsObject* fp = findGraphicsObject(lbl->data()[0], false);
        if (fp) {
            GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
            GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
            if (fv) {
                if (fv->data() == GO_PROPERTY_VALUE_ON_STR) {
                    fp->paintMe(gc);
                }
            }
        }
    }
    lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_SUBTITLE_PROPERTY_NAME_STR));
    if (hasSubtitle && !lbl->data().empty()) {
        GraphicsObject* fp = findGraphicsObject(lbl->data()[0], false);
        if (fp) {
            GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
            GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
            if (fv) {
                if (fv->data() == GO_PROPERTY_VALUE_ON_STR) {
                    fp->paintMe(gc);
                }
            }
        }
    }
    setupProjection(gc);
    gc.axesPart(partHandle, AxesPartNone);
    setStringDefault(GO_X_DIR_PROPERTY_NAME_STR, xdir);
    setStringDefault(GO_Y_DIR_PROPERTY_NAME_STR, ydir);
}
//=============================================================================
void
GOAxis::drawTickMarks(RenderInterface& gc)
{
    const bool xshown = xvisible && rulerVisible(RULER_AXIS_X);
    const bool yshown = yvisible && rulerVisible(RULER_AXIS_Y);
    const bool zshown = zvisible && rulerVisible(RULER_AXIS_Z);
    AxisPaintProfiler profiler;
    const int64_t partHandle = findGraphicsObjectHandle(this);
    GOVectorProperty* hp = nullptr;
    hp = static_cast<GOVectorProperty*>(findProperty(GO_X_TICK_PROPERTY_NAME_STR));
    std::vector<double> xticks(hp->data());
    hp = static_cast<GOVectorProperty*>(findProperty(GO_Y_TICK_PROPERTY_NAME_STR));
    std::vector<double> yticks(hp->data());
    hp = static_cast<GOVectorProperty*>(findProperty(GO_Z_TICK_PROPERTY_NAME_STR));
    std::vector<double> zticks(hp->data());
    gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
    GOColorProperty* xc = static_cast<GOColorProperty*>(findProperty(GO_X_COLOR_PROPERTY_NAME_STR));
    GOColorProperty* yc = static_cast<GOColorProperty*>(findProperty(GO_Y_COLOR_PROPERTY_NAME_STR));
    GOColorProperty* zc = static_cast<GOColorProperty*>(findProperty(GO_Z_COLOR_PROPERTY_NAME_STR));

    std::vector<double> position(getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR));
    double maxlen = std::max(position[2], position[3]);
    GOTwoVectorProperty* kp
        = static_cast<GOTwoVectorProperty*>(findProperty(GO_TICK_LENGTH_PROPERTY_NAME_STR));
    std::vector<double> ticklen(kp->data());
    double ticlen;
    if (is2D()) {
        ticlen = std::round(maxlen * ticklen[0]);
    } else {
        // a share of the longest of the projected axis lines, not of the axes rectangle, kept
        // fractional: the tick labels and the labels follow it
        std::vector<double> box(getAxisLimits());
        double longest = 0.0;
        double edgeLength = 0.0;
        double edgeAngle = 0.0;
        getAxisPixelDelta(
            gc, box[0], box[2], box[4], box[1], box[2], box[4], edgeLength, edgeAngle);
        longest = std::max(longest, edgeLength);
        getAxisPixelDelta(
            gc, box[0], box[2], box[4], box[0], box[3], box[4], edgeLength, edgeAngle);
        longest = std::max(longest, edgeLength);
        getAxisPixelDelta(
            gc, box[0], box[2], box[4], box[0], box[2], box[5], edgeLength, edgeAngle);
        longest = std::max(longest, edgeLength);
        ticlen = longest * ticklen[1];
    }
    // in 2D a tick shorter than half a pixel is not drawn; in 3D a nonzero one takes a pixel
    if (!is2D()) {
        ticlen = ticklen[1] > 0 ? std::max(1., ticlen) : 0.;
    }
    // Direction and length of the ticks of a ruler: its own direction once set on the ruler,
    // else the axes one.
    auto tickStyle = [&](int axisKind, double& dir, double& len, bool& both) {
        len = ticlen;
        both = false;
        const std::wstring direction = rulerTickDirection(axisKind);
        if (isAuto(GO_TICK_DIR_MODE_PROPERTY_NAME_STR) && !rulerTickDirectionManual(axisKind)) {
            dir = is2D() ? 1 : -1;
        } else if (direction == GO_PROPERTY_VALUE_IN_STR) {
            dir = 1;
        } else if (direction == GO_PROPERTY_VALUE_NONE_STR) {
            // no tick marks: the labels sit where inward ticks would put them
            dir = 1;
            len = 0;
        } else {
            // 'out', and 'both' whose outer half places the labels like 'out'
            dir = -1;
            both = direction == GO_PROPERTY_VALUE_BOTH_STR;
        }
    };
    // The tick labels of a ruler as drawn, with its interpreter; the 'latex' ones stay markup,
    // set as math when drawn.
    auto drawnLabels = [this](const wchar_t* name, TEXT_INTERPRETER_FORMAT format) {
        const std::vector<std::wstring>& labels
            = static_cast<GOStringVectorProperty*>(findProperty(name))->data();
        return format == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP ? labels
                                                               : tickLabelsAsDrawn(format, labels);
    };
    const TEXT_INTERPRETER_FORMAT xTextFormat = rulerTickLabelInterpreter(RULER_AXIS_X);
    const TEXT_INTERPRETER_FORMAT yTextFormat = rulerTickLabelInterpreter(RULER_AXIS_Y);
    const TEXT_INTERPRETER_FORMAT zTextFormat = rulerTickLabelInterpreter(RULER_AXIS_Z);
    std::vector<std::wstring> xlabeltxt
        = drawnLabels(GO_X_TICK_LABEL_PROPERTY_NAME_STR, xTextFormat);
    std::vector<std::wstring> ylabeltxt
        = drawnLabels(GO_Y_TICK_LABEL_PROPERTY_NAME_STR, yTextFormat);
    std::vector<std::wstring> zlabeltxt
        = drawnLabels(GO_Z_TICK_LABEL_PROPERTY_NAME_STR, zTextFormat);

    std::vector<double> limits(getAxisLimits());
    GOLinearLogProperty* xScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_X_SCALE_PROPERTY_NAME_STR));
    GOLinearLogProperty* yScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_Y_SCALE_PROPERTY_NAME_STR));
    GOLinearLogProperty* zScaleProperty
        = static_cast<GOLinearLogProperty*>(findProperty(GO_Z_SCALE_PROPERTY_NAME_STR));
    bool xLogScale = xScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    bool yLogScale = yScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    bool zLogScale = zScaleProperty->isEqual(GO_PROPERTY_VALUE_LOG_STR);
    // a manual label goes with the tick of its index, shown or not
    if (!isAuto(GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        xlabeltxt = labelsOfVisibleTicks(xticks, limits[0], limits[1], xLogScale, xlabeltxt);
    }
    if (!isAuto(GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        ylabeltxt = labelsOfVisibleTicks(yticks, limits[2], limits[3], yLogScale, ylabeltxt);
    }
    if (!isAuto(GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        zlabeltxt = labelsOfVisibleTicks(zticks, limits[4], limits[5], zLogScale, zlabeltxt);
    }
    xticks = getVisibleTicks(xticks, limits[0], limits[1], xLogScale);
    yticks = getVisibleTicks(yticks, limits[2], limits[3], yLogScale);
    zticks = getVisibleTicks(zticks, limits[4], limits[5], zLogScale);
    gc.setLineStyle(L"-");
    profiler.section("ticks_prep");

    if (xshown) {
        int xCommonExponent = rulerTickExponent(RULER_AXIS_X);
        std::vector<double> mapticks;
        mapticks.reserve(xticks.size());
        for (size_t i = 0; i < xticks.size(); i++) {
            mapticks.push_back(mapX(xticks[i]));
        }
        std::vector<double> minorticks;
        if ((static_cast<GOOnOffProperty*>(findProperty(GO_X_MINOR_TICK_PROPERTY_NAME_STR)))
                ->asBool()) {
            double low = xLogScale ? std::pow(10.0, limits[0]) : limits[0];
            double high = xLogScale ? std::pow(10.0, limits[1]) : limits[1];
            for (double tick : rulerMinorTicks(RULER_AXIS_X, xticks, low, high, xLogScale)) {
                minorticks.push_back(mapX(tick));
            }
        }
        double dir, len;
        bool both;
        tickStyle(RULER_AXIS_X, dir, len, both);
        const std::vector<double> labelColor = rulerTickLabelColor(RULER_AXIS_X);
        gc.axesPart(partHandle, AxesPartTicksX);
        drawTickLabels(gc, xc->data(), labelColor, 0, x1pos[1], x1pos[2], 0, x2pos[1], x2pos[2],
            limits[0], limits[1], 1, 0, 0, mapticks, minorticks, xlabeltxt,
            GO_X_LABEL_PROPERTY_NAME_STR, len, dir, both);
        profiler.section("x_labels");
        if (is2D()) {
            // the unit of a duration ruler, the date of a datetime one
            std::wstring unit
                = durationUnitLabel(findStringProperty(GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR),
                    findStringProperty(GO_X_TICK_LABEL_FORMAT_PROPERTY_NAME_STR));
            const bool xAtTop
                = stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR);
            double inset = 0.;
            if (unit.empty()) {
                // the date ends short of the ruler by most of a character
                unit = datetimeSecondaryLabel(RULER_AXIS_X);
                inset = DATETIME_SECONDARY_INSET_EM * fontSpecPixelSize(m_font);
            }
            std::wstring secondary;
            std::vector<double> secondaryColor;
            if (userSecondaryLabel(this, RULER_AXIS_X, secondary, secondaryColor)) {
                draw2DRulerEndText(gc, true, tickLabelsAsDrawn(xTextFormat, secondary),
                    secondaryColor, limits, m_font, 0., xAtTop);
            } else if (unit.empty()) {
                draw2DTickExponent(
                    gc, true, xCommonExponent, xTextFormat, labelColor, limits, m_font, xAtTop);
            } else {
                draw2DRulerEndText(gc, true, unit, labelColor, limits, m_font, inset, xAtTop);
            }
        }
        profiler.section("x_exponent");
    }
    if (yshown) {
        int yCommonExponent = rulerTickExponent(RULER_AXIS_Y);
        std::vector<double> mapticks;
        mapticks.reserve(yticks.size());
        for (size_t i = 0; i < yticks.size(); i++) {
            mapticks.push_back(mapY(yticks[i]));
        }
        std::vector<double> minorticks;
        if ((static_cast<GOOnOffProperty*>(findProperty(GO_Y_MINOR_TICK_PROPERTY_NAME_STR)))
                ->asBool()) {
            double low = yLogScale ? std::pow(10.0, limits[2]) : limits[2];
            double high = yLogScale ? std::pow(10.0, limits[3]) : limits[3];
            for (double tick : rulerMinorTicks(RULER_AXIS_Y, yticks, low, high, yLogScale)) {
                minorticks.push_back(mapY(tick));
            }
        }
        double dir, len;
        bool both;
        tickStyle(RULER_AXIS_Y, dir, len, both);
        const std::vector<double> labelColor = rulerTickLabelColor(RULER_AXIS_Y);
        gc.axesPart(partHandle, AxesPartTicksY);
        drawTickLabels(gc, yc->data(), labelColor, y1pos[0], 0, y1pos[2], y2pos[0], 0, y2pos[2],
            limits[2], limits[3], 0, 1, 0, mapticks, minorticks, ylabeltxt,
            GO_Y_LABEL_PROPERTY_NAME_STR, len, dir, both);
        profiler.section("y_labels");
        if (is2D()) {
            // the unit of a duration ruler, the date of a datetime one
            std::wstring unit
                = durationUnitLabel(findStringProperty(GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR),
                    findStringProperty(GO_Y_TICK_LABEL_FORMAT_PROPERTY_NAME_STR));
            if (unit.empty()) {
                unit = datetimeSecondaryLabel(RULER_AXIS_Y);
            }
            std::wstring secondary;
            std::vector<double> secondaryColor;
            if (userSecondaryLabel(this, RULER_AXIS_Y, secondary, secondaryColor)) {
                draw2DRulerEndText(gc, false, tickLabelsAsDrawn(yTextFormat, secondary),
                    secondaryColor, limits, m_font);
            } else if (unit.empty()) {
                draw2DTickExponent(
                    gc, false, yCommonExponent, yTextFormat, labelColor, limits, m_font, false);
            } else {
                draw2DRulerEndText(gc, false, unit, labelColor, limits, m_font);
            }
        }
        profiler.section("y_exponent");
    }
    if (zshown) {
        std::vector<double> mapticks;
        mapticks.reserve(zticks.size());
        for (size_t i = 0; i < zticks.size(); i++) {
            mapticks.push_back(mapZ(zticks[i]));
        }
        std::vector<double> minorticks;
        if ((static_cast<GOOnOffProperty*>(findProperty(GO_Z_MINOR_TICK_PROPERTY_NAME_STR)))
                ->asBool()) {
            double low = zLogScale ? std::pow(10.0, limits[4]) : limits[4];
            double high = zLogScale ? std::pow(10.0, limits[5]) : limits[5];
            for (double tick : rulerMinorTicks(RULER_AXIS_Z, zticks, low, high, zLogScale)) {
                minorticks.push_back(mapZ(tick));
            }
        }
        double dir, len;
        bool both;
        tickStyle(RULER_AXIS_Z, dir, len, both);
        gc.axesPart(partHandle, AxesPartTicksZ);
        drawTickLabels(gc, zc->data(), rulerTickLabelColor(RULER_AXIS_Z), z1pos[0], z1pos[1], 0,
            z2pos[0], z2pos[1], 0, limits[4], limits[5], 0, 0, 1, mapticks, minorticks, zlabeltxt,
            GO_Z_LABEL_PROPERTY_NAME_STR, len, dir, both);
    }
    gc.axesPart(partHandle, AxesPartNone);
}
//=============================================================================
// Hands the backend what the background, grids, axis lines and ticks are drawn from.
void
GOAxis::reportDecorations(RenderInterface& gc)
{
    RenderAxesDecorations decorations;
    decorations.handle = findGraphicsObjectHandle(this);
    GOColorProperty* background
        = static_cast<GOColorProperty*>(findProperty(GO_COLOR_PROPERTY_NAME_STR));
    decorations.hasBackground = !background->isNone();
    if (decorations.hasBackground) {
        decorations.background = background->data();
    }
    static const wchar_t* const tickNames[3]
        = { GO_X_TICK_PROPERTY_NAME_STR, GO_Y_TICK_PROPERTY_NAME_STR, GO_Z_TICK_PROPERTY_NAME_STR };
    static const wchar_t* const scaleNames[3] = { GO_X_SCALE_PROPERTY_NAME_STR,
        GO_Y_SCALE_PROPERTY_NAME_STR, GO_Z_SCALE_PROPERTY_NAME_STR };
    static const wchar_t* const colorNames[3] = { GO_X_COLOR_PROPERTY_NAME_STR,
        GO_Y_COLOR_PROPERTY_NAME_STR, GO_Z_COLOR_PROPERTY_NAME_STR };
    static const wchar_t* const gridNames[3]
        = { GO_X_GRID_PROPERTY_NAME_STR, GO_Y_GRID_PROPERTY_NAME_STR, GO_Z_GRID_PROPERTY_NAME_STR };
    static const wchar_t* const minorGridNames[3] = { GO_X_MINOR_GRID_PROPERTY_NAME_STR,
        GO_Y_MINOR_GRID_PROPERTY_NAME_STR, GO_Z_MINOR_GRID_PROPERTY_NAME_STR };
    static const wchar_t* const minorTickNames[3] = { GO_X_MINOR_TICK_PROPERTY_NAME_STR,
        GO_Y_MINOR_TICK_PROPERTY_NAME_STR, GO_Z_MINOR_TICK_PROPERTY_NAME_STR };
    static const wchar_t* const tickLabelNames[3] = { GO_X_TICK_LABEL_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_PROPERTY_NAME_STR };
    static const wchar_t* const tickLabelModeNames[3] = { GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR };
    static const wchar_t* const labelNames[3] = { GO_X_LABEL_PROPERTY_NAME_STR,
        GO_Y_LABEL_PROPERTY_NAME_STR, GO_Z_LABEL_PROPERTY_NAME_STR };
    static const wchar_t* const rotationNames[3] = { GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR,
        GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, GO_Z_TICK_LABEL_ROTATION_PROPERTY_NAME_STR };
    std::vector<double> limits(getAxisLimits());
    for (int k = 0; k < 3; ++k) {
        RenderAxesRuler& ruler = decorations.rulers[k];
        const bool logScale = static_cast<GOLinearLogProperty*>(findProperty(scaleNames[k]))
                                  ->isEqual(GO_PROPERTY_VALUE_LOG_STR);
        auto mapTick = [&](double value) {
            return k == 0 ? mapX(value) : (k == 1 ? mapY(value) : mapZ(value));
        };
        const std::vector<double>& allTicks
            = static_cast<GOVectorProperty*>(findProperty(tickNames[k]))->data();
        const std::vector<double> ticks
            = getVisibleTicks(allTicks, limits[2 * k], limits[2 * k + 1], logScale);
        ruler.ticks.reserve(ticks.size());
        for (double tick : ticks) {
            ruler.ticks.push_back(mapTick(tick));
        }
        ruler.grid = static_cast<GOOnOffProperty*>(findProperty(gridNames[k]))->asBool();
        ruler.minorGrid = ticks.size() > 1
            && static_cast<GOOnOffProperty*>(findProperty(minorGridNames[k]))->asBool();
        ruler.minorTick = static_cast<GOOnOffProperty*>(findProperty(minorTickNames[k]))->asBool();
        if (ruler.minorGrid || ruler.minorTick) {
            const double low = logScale ? std::pow(10.0, limits[2 * k]) : limits[2 * k];
            const double high = logScale ? std::pow(10.0, limits[2 * k + 1]) : limits[2 * k + 1];
            const int axisKind = k == 0 ? RULER_AXIS_X : (k == 1 ? RULER_AXIS_Y : RULER_AXIS_Z);
            for (double tick : rulerMinorTicks(axisKind, ticks, low, high, logScale)) {
                ruler.minorTicks.push_back(mapTick(tick));
            }
        }
        std::vector<std::wstring> labels
            = static_cast<GOStringVectorProperty*>(findProperty(tickLabelNames[k]))->data();
        if (!isAuto(tickLabelModeNames[k])) {
            // a manual label goes with the tick of its index, shown or not
            labels = labelsOfVisibleTicks(
                allTicks, limits[2 * k], limits[2 * k + 1], logScale, labels);
        }
        ruler.labels
            = tickLabelsAsDrawn(rulerTickLabelInterpreter(
                                    k == 0 ? RULER_AXIS_X : (k == 1 ? RULER_AXIS_Y : RULER_AXIS_Z)),
                labels);
        ruler.color = static_cast<GOColorProperty*>(findProperty(colorNames[k]))->data();
        ruler.hasLabel = axisTextHasString(this, labelNames[k]);
        ruler.labelRotation = findScalarDoubleProperty(rotationNames[k]);
        GOText* label = ruler.hasLabel ? axisTextObject(this, labelNames[k]) : nullptr;
        if (label) {
            ruler.labelPlain = label->plainPaint(ruler.labelFont, ruler.labelText);
            ruler.labelHorizontalAuto
                = label->isAuto(GO_HORIZONTAL_ALIGNMENT_MODE_PROPERTY_NAME_STR);
            const std::wstring alignment
                = label->findStringProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
            ruler.labelHorizontalAlignment = alignment == GO_PROPERTY_VALUE_LEFT_STR
                ? 0
                : (alignment == GO_PROPERTY_VALUE_CENTER_STR ? 1 : 2);
        }
    }
    decorations.xAxisAtBottom
        = static_cast<GOTopBottomProperty*>(findProperty(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR))
              ->isEqual(GO_PROPERTY_VALUE_BOTTOM_STR);
    decorations.yAxisAtLeft
        = static_cast<GOLeftRightProperty*>(findProperty(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR))
              ->isEqual(GO_PROPERTY_VALUE_LEFT_STR);
    decorations.box
        = static_cast<GOOnOffProperty*>(findProperty(GO_BOX_PROPERTY_NAME_STR))->asBool();
    decorations.boxFull = stringCheck(GO_BOX_STYLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FULL_STR);
    decorations.lineWidth = findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR);
    const std::vector<double> backgroundColor
        = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    decorations.gridColor = withAlpha(findVectorDoubleProperty(GO_GRID_COLOR_PROPERTY_NAME_STR),
        findScalarDoubleProperty(GO_GRID_ALPHA_PROPERTY_NAME_STR), backgroundColor);
    decorations.minorGridColor
        = withAlpha(findVectorDoubleProperty(GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR),
            findScalarDoubleProperty(GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR), backgroundColor);
    decorations.gridLineWidth = findScalarDoubleProperty(GO_GRID_LINE_WIDTH_PROPERTY_NAME_STR);
    decorations.minorGridLineWidth
        = findScalarDoubleProperty(GO_MINOR_GRID_LINE_WIDTH_PROPERTY_NAME_STR);
    decorations.gridLineStyle
        = static_cast<GOLineStyleProperty*>(findProperty(GO_GRID_LINE_STYLE_PROPERTY_NAME_STR))
              ->data();
    decorations.minorGridLineStyle = static_cast<GOLineStyleProperty*>(
        findProperty(GO_MINOR_GRID_LINE_STYLE_PROPERTY_NAME_STR))
                                         ->data();
    const std::vector<double> tickLength
        = static_cast<GOTwoVectorProperty*>(findProperty(GO_TICK_LENGTH_PROPERTY_NAME_STR))->data();
    decorations.tickLength[0] = tickLength[0];
    decorations.tickLength[1] = tickLength[1];
    if (!isAuto(GO_TICK_DIR_MODE_PROPERTY_NAME_STR)) {
        decorations.tickDirection
            = stringCheck(GO_TICK_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_IN_STR) ? 1 : -1;
        if (stringCheck(GO_TICK_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR)) {
            decorations.tickLength[0] = 0;
            decorations.tickLength[1] = 0;
        }
    }
    decorations.font = m_font;
    const std::vector<double> outerPosition
        = getPropertyVectorAsPixels(gc, GO_OUTER_POSITION_PROPERTY_NAME_STR);
    for (size_t k = 0; k < 4 && k < outerPosition.size(); ++k) {
        decorations.outerPosition[k] = outerPosition[k];
    }
    gc.axesDecorations(decorations);
}
//=============================================================================
RenderClipBox
GOAxis::computeChildrenClipBox()
{
    RenderClipBox box;
    if (!stringCheck(GO_CLIPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        return box;
    }
    std::vector<double> xlims(findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR));
    std::vector<double> ylims(findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR));
    std::vector<double> zlims(findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR));
    if (xlims.size() < 2 || ylims.size() < 2) {
        return box;
    }
    double mx0 = mapX(xlims[0], false);
    double mx1 = mapX(xlims[1], false);
    double my0 = mapY(ylims[0], false);
    double my1 = mapY(ylims[1], false);
    if (!std::isfinite(mx0) || !std::isfinite(mx1) || !std::isfinite(my0) || !std::isfinite(my1)) {
        return box;
    }
    box.xmin = std::min(mx0, mx1);
    box.xmax = std::max(mx0, mx1);
    box.ymin = std::min(my0, my1);
    box.ymax = std::max(my0, my1);
    // ClippingStyle 'rectangle' clips to the projected x/y rectangle only (no depth clip);
    // '3dbox' (default) clips to the full 3D axes volume.
    bool rectangleClip
        = stringCheck(GO_CLIPPING_STYLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RECTANGLE_STR);
    if (is2D() || zlims.size() < 2 || rectangleClip) {
        // 2D content lives on the z == 0 plane; keep the depth range wide enough
        // that it never clips in z, but bounded (a huge range would blow up the
        // clip epsilon, which is derived from the box extent, and disable the
        // x / y clipping entirely).
        double pad = std::max(std::abs(box.xmax - box.xmin), std::abs(box.ymax - box.ymin)) + 1.0;
        box.zmin = -pad;
        box.zmax = pad;
    } else {
        double mz0 = mapZ(zlims[0], false);
        double mz1 = mapZ(zlims[1], false);
        if (!std::isfinite(mz0) || !std::isfinite(mz1)) {
            return box;
        }
        box.zmin = std::min(mz0, mz1);
        box.zmax = std::max(mz0, mz1);
    }
    box.enabled = true;
    return box;
}
//=============================================================================
// The look of a selection: the blue of frames and square handles, and the round
// markers put on the points of a selected chart.
static constexpr double SELECTION_BLUE[3] = { 22. / 255., 86. / 255., 167. / 255. };
static constexpr double SELECTION_MARKER_GRAY = 211. / 255.;
static constexpr double SELECTION_MARKER_RADIUS = 4.5;
static constexpr double SELECTION_HANDLE_HALF = 4.0;
// Above this number of points, the markers of a selected chart are spread over them.
static constexpr size_t SELECTION_MAX_MARKERS = 16;
//=============================================================================
// A box in pixels and its eight square handles, at the corners and the middles of
// its sides: white inside, blue edge.
static void
drawSelectionFrame(RenderInterface& gc, double left, double bottom, double right, double top,
    double frameWidth, bool sides)
{
    gc.setLineStyle(L"-");
    gc.color(SELECTION_BLUE[0], SELECTION_BLUE[1], SELECTION_BLUE[2]);
    gc.lineWidth(frameWidth);
    gc.rect(left, bottom, right, top);
    gc.lineWidth(1.0);
    const double s = SELECTION_HANDLE_HALF;
    const double midX = (left + right) / 2.;
    const double midY = (bottom + top) / 2.;
    for (double cx : { left, midX, right }) {
        for (double cy : { bottom, midY, top }) {
            if ((cx == midX || cy == midY) && (!sides || (cx == midX && cy == midY))) {
                continue;
            }
            gc.color(1.0, 1.0, 1.0);
            gc.rectFill(cx - s, cy - s, cx + s, cy + s);
            gc.color(SELECTION_BLUE[0], SELECTION_BLUE[1], SELECTION_BLUE[2]);
            gc.rect(cx - s, cy - s, cx + s, cy + s);
        }
    }
}
//=============================================================================
// The values of a numeric data property, whether it is held as a vector or an array.
static std::vector<double>
selectionData(GraphicsObject* object, const std::wstring& name)
{
    GOGenericProperty* property = object->findProperty(name, false);
    if (auto* vector = dynamic_cast<GOVectorProperty*>(property)) {
        return vector->data();
    }
    auto* array = dynamic_cast<GOArrayOfProperty*>(property);
    if (!array) {
        return {};
    }
    ArrayOf value = array->data();
    if (!value.isNumeric() || value.isComplex() || value.isSparse() || value.isEmpty()) {
        return {};
    }
    value.promoteType(NLS_DOUBLE);
    const auto* values = static_cast<const double*>(value.dataPointer());
    return std::vector<double>(values, values + value.elementCount());
}
//=============================================================================
// x and y of a surface may be the vectors of the columns and the rows of z: one value
// per point of z then.
static void
expandSurfaceGrid(GraphicsObject* object, std::vector<double>& x, std::vector<double>& y,
    const std::vector<double>& z)
{
    auto* zProperty = dynamic_cast<GOArrayOfProperty*>(
        object->findProperty(GO_Z_DATA_PROPERTY_NAME_STR, false));
    const size_t rows = zProperty ? zProperty->data().rows() : 0;
    const size_t columns = rows ? z.size() / rows : 0;
    if (!rows || x.size() != columns || y.size() != rows || x.size() == z.size()) {
        return;
    }
    std::vector<double> gx(z.size()), gy(z.size());
    for (size_t c = 0; c < columns; c++) {
        for (size_t r = 0; r < rows; r++) {
            gx[c * rows + r] = x[c];
            gy[c * rows + r] = y[r];
        }
    }
    x.swap(gx);
    y.swap(gy);
}
//=============================================================================
// A surface has a marker at the first, middle and last rows and columns of its grid,
// nine at most.
static bool
surfaceSelectionPoints(GraphicsObject* object, const std::vector<double>& x,
    const std::vector<double>& y, const std::vector<double>& z, std::vector<double>& xs,
    std::vector<double>& ys, std::vector<double>& zs)
{
    auto* zProperty = dynamic_cast<GOArrayOfProperty*>(
        object->findProperty(GO_Z_DATA_PROPERTY_NAME_STR, false));
    const size_t rows = zProperty ? zProperty->data().rows() : 0;
    const size_t columns = rows ? z.size() / rows : 0;
    if (!rows || !columns || x.size() != z.size() || y.size() != z.size()) {
        return false;
    }
    auto picks = [](size_t count) {
        std::vector<size_t> result = { 0 };
        for (size_t pick : { count / 2, count - 1 }) {
            if (pick != result.back()) {
                result.push_back(pick);
            }
        }
        return result;
    };
    for (size_t r : picks(rows)) {
        for (size_t c : picks(columns)) {
            const size_t k = c * rows + r;
            if (std::isfinite(x[k]) && std::isfinite(y[k]) && std::isfinite(z[k])) {
                xs.push_back(x[k]);
                ys.push_back(y[k]);
                zs.push_back(z[k]);
            }
        }
    }
    return true;
}
//=============================================================================
// One marker at the top and one at the base of each bar.
static void
barSelectionPoints(GraphicsObject* object, std::vector<double>& xs, std::vector<double>& ys,
    std::vector<double>& zs)
{
    std::vector<double> x = selectionData(object, GO_X_END_POINTS_PROPERTY_NAME_STR);
    std::vector<double> y = selectionData(object, GO_Y_END_POINTS_PROPERTY_NAME_STR);
    double base = object->findScalarDoubleProperty(GO_BASE_VALUE_PROPERTY_NAME_STR);
    bool horizontal = object->findProperty(GO_HORIZONTAL_PROPERTY_NAME_STR, false) != nullptr
        && object->stringCheck(GO_HORIZONTAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    for (size_t k = 0; k < std::min(x.size(), y.size()); k++) {
        for (double value : { y[k], base }) {
            xs.push_back(horizontal ? value : x[k]);
            ys.push_back(horizontal ? x[k] : value);
            zs.push_back(0.);
        }
    }
}
//=============================================================================
// One marker at each corner of the box of the points.
static void
boxSelectionPoints(const std::vector<double>& x, const std::vector<double>& y,
    const std::vector<double>& z, std::vector<double>& xs, std::vector<double>& ys,
    std::vector<double>& zs)
{
    double box[5] = { HUGE_VAL, -HUGE_VAL, HUGE_VAL, -HUGE_VAL, HUGE_VAL };
    for (size_t k = 0; k < x.size(); k++) {
        if (std::isfinite(x[k]) && std::isfinite(y[k])) {
            box[0] = std::min(box[0], x[k]);
            box[1] = std::max(box[1], x[k]);
            box[2] = std::min(box[2], y[k]);
            box[3] = std::max(box[3], y[k]);
            box[4] = std::min(box[4], z[k]);
        }
    }
    if (!std::isfinite(box[0])) {
        return;
    }
    for (double cx : { box[0], box[1] }) {
        for (double cy : { box[2], box[3] }) {
            xs.push_back(cx);
            ys.push_back(cy);
            zs.push_back(box[4]);
        }
    }
}
//=============================================================================
// The points of a selected chart that get a marker: every point up to
// SELECTION_MAX_MARKERS, else that many spread from the first to the last; a bar
// has one at the top and one at the base of each bar, a scatter one at each corner
// of the box of its points.
static void
selectionMarkerPoints(GraphicsObject* object, std::vector<double>& xs, std::vector<double>& ys,
    std::vector<double>& zs)
{
    if (object->isType(GO_PROPERTY_VALUE_BAR_STR)) {
        barSelectionPoints(object, xs, ys, zs);
        return;
    }
    std::vector<double> x = selectionData(object, GO_X_DATA_PROPERTY_NAME_STR);
    std::vector<double> y = selectionData(object, GO_Y_DATA_PROPERTY_NAME_STR);
    std::vector<double> z = selectionData(object, GO_Z_DATA_PROPERTY_NAME_STR);
    if (object->isType(GO_PROPERTY_VALUE_SURFACE_STR) && !z.empty()) {
        expandSurfaceGrid(object, x, y, z);
        if (surfaceSelectionPoints(object, x, y, z, xs, ys, zs)) {
            return;
        }
    }
    if (x.empty() && !y.empty()) {
        for (size_t k = 0; k < y.size(); k++) {
            x.push_back(static_cast<double>(k + 1));
        }
    }
    if (x.size() != y.size() || x.empty()) {
        return;
    }
    if (z.size() != y.size()) {
        z.assign(y.size(), 0.);
    }
    if (object->isType(GO_PROPERTY_VALUE_SCATTER_STR)) {
        boxSelectionPoints(x, y, z, xs, ys, zs);
        return;
    }
    std::vector<size_t> finite;
    for (size_t k = 0; k < x.size(); k++) {
        if (std::isfinite(x[k]) && std::isfinite(y[k]) && std::isfinite(z[k])) {
            finite.push_back(k);
        }
    }
    const size_t n = finite.size();
    const size_t count = std::min(n, SELECTION_MAX_MARKERS);
    for (size_t m = 0; m < count; m++) {
        size_t pick = count > 1
            ? static_cast<size_t>(std::lround(static_cast<double>(m) * (n - 1) / (count - 1)))
            : 0;
        size_t k = finite[pick];
        xs.push_back(x[k]);
        ys.push_back(y[k]);
        zs.push_back(z[k]);
    }
}
//=============================================================================
// The box [xmin xmax ymin ymax], in pixels, of a text in data units from its Extent.
static bool
textSelectionBox(GOAxis* axis, RenderInterface& gc, GraphicsObject* object, double box[4])
{
    auto* text = dynamic_cast<GOText*>(object);
    if (!text || !object->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR)) {
        return false;
    }
    std::vector<double> extent = text->computeExtent();
    std::vector<double> position = object->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (extent.size() != 4) {
        return false;
    }
    double z = position.size() == 3 ? position[2] : 0.;
    std::vector<double> xs = { extent[0], extent[0] + extent[2] };
    std::vector<double> ys = { extent[1], extent[1] + extent[3] };
    std::vector<double> zs = { z, z };
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    if (mx.size() != 2) {
        return false;
    }
    double u[2], v[2];
    for (size_t i = 0; i < 2; i++) {
        bool clipped = false;
        gc.toPixels(mx[i], my[i], mz[i], u[i], v[i], clipped);
    }
    // the frame takes in the margin around the text
    double margin = object->findScalarDoubleProperty(GO_MARGIN_PROPERTY_NAME_STR);
    margin = std::isfinite(margin) ? margin : 0.;
    box[0] = std::min(u[0], u[1]) - margin;
    box[1] = std::max(u[0], u[1]) + margin;
    box[2] = std::min(v[0], v[1]) - margin;
    box[3] = std::max(v[0], v[1]) + margin;
    return std::isfinite(box[0]) && std::isfinite(box[1]) && std::isfinite(box[2])
        && std::isfinite(box[3]);
}
//=============================================================================
// Selected == 'on' (and SelectionHighlight == 'on'): a text gets a frame with eight
// handles around its box, a chart round markers on its points (gray inside, black
// edge), any other object markers at the corners of its box.
static void
drawSelectionHandles(GOAxis* axis, RenderInterface& gc, GraphicsObject* object)
{
    GOFigure* figure = axis->getParentFigure();
    if (figure == nullptr) {
        return;
    }
    double box[4];
    if (textSelectionBox(axis, gc, object, box)) {
        GOSelectionMark mark;
        mark.frame = true;
        mark.x0 = box[0];
        mark.y0 = box[2];
        mark.x1 = box[1];
        mark.y1 = box[3];
        mark.handle = findGraphicsObjectHandle(object);
        mark.resizable = false;
        figure->addSelectionMark(mark, gc);
        return;
    }
    std::vector<double> xs, ys, zs;
    selectionMarkerPoints(object, xs, ys, zs);
    if (xs.empty()) {
        std::vector<double> lims = object->getLimits();
        if (lims.size() < 4) {
            return;
        }
        double z = lims.size() >= 6 ? lims[4] : 0.0;
        for (double x : { lims[0], lims[1] }) {
            for (double y : { lims[2], lims[3] }) {
                xs.push_back(x);
                ys.push_back(y);
                zs.push_back(z);
            }
        }
    }
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    // in pixels with the projection of the axes
    for (size_t i = 0; i < mx.size(); i++) {
        GOSelectionMark mark;
        bool clipped = false;
        gc.toPixels(mx[i], my[i], mz[i], mark.x0, mark.y0, clipped);
        if (std::isfinite(mark.x0) && std::isfinite(mark.y0)) {
            figure->addSelectionMark(mark, gc);
        }
    }
}
//=============================================================================
// A selected axes: a frame around its Position box with eight handles.
static void
markAxesSelection(
    GOFigure* figure, GOAxis* axis, const std::vector<double>& box, RenderInterface& gc)
{
    if (figure == nullptr || box.size() != 4) {
        return;
    }
    GOSelectionMark mark;
    mark.handle = findGraphicsObjectHandle(axis);
    mark.frame = true;
    mark.x0 = box[0];
    mark.y0 = box[1];
    mark.x1 = box[0] + box[2];
    mark.y1 = box[1] + box[3];
    mark.width = 2.0;
    figure->addSelectionMark(mark, gc);
}
//=============================================================================
// One mark, in pixels of the frame moved by (dx, dy).
static void
paintSelectionMark(RenderInterface& gc, const GOSelectionMark& mark, double dx, double dy)
{
    if (mark.frame) {
        drawSelectionFrame(
            gc, mark.x0 - dx, mark.y0 - dy, mark.x1 - dx, mark.y1 - dy, mark.width, mark.sides);
        return;
    }
    gc.lineWidth(1.5);
    gc.color(SELECTION_MARKER_GRAY, SELECTION_MARKER_GRAY, SELECTION_MARKER_GRAY);
    gc.circleFill(mark.x0 - dx, mark.y0 - dy, SELECTION_MARKER_RADIUS);
    gc.color(0.0, 0.0, 0.0);
    gc.circle(mark.x0 - dx, mark.y0 - dy, SELECTION_MARKER_RADIUS);
}
//=============================================================================
void
GOAxis::paintSelectionMarks(GOFigure* figure, RenderInterface& gc)
{
    if (figure == nullptr || figure->selectionMarks().empty()) {
        return;
    }
    gc.setupDirectDraw();
    gc.clearClipBox();
    gc.beginTopLayer();
    gc.setLineStyle(L"-");
    for (const GOSelectionMark& mark : figure->selectionMarks()) {
        if (!mark.clipped) {
            paintSelectionMark(gc, mark, 0., 0.);
        }
    }
    gc.releaseDirectDraw();
    // the marks of the objects of a ui container, cut to what the container shows
    for (const GOSelectionMark& mark : figure->selectionMarks()) {
        if (!mark.clipped
            || !gc.pushRegion(mark.clip[0], mark.clip[1], mark.clip[2], mark.clip[3])) {
            continue;
        }
        gc.setupDirectDraw();
        gc.setLineStyle(L"-");
        paintSelectionMark(gc, mark, mark.clip[0], mark.clip[1]);
        gc.releaseDirectDraw();
        gc.popRegion();
    }
}
//=============================================================================
void
GOAxis::drawChildren(RenderInterface& gc)
{
    GOGObjectsProperty* children
        = static_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    std::vector<int64> handles(children->data());
    // SortMethod 'depth' paints children back-to-front by projected depth (3D only);
    // 'childorder' (default) keeps the Children order.
    if (!renderedAs2D()
        && stringCheck(GO_SORT_METHOD_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DEPTH_STR)) {
        std::vector<std::pair<double, int64>> ordered;
        ordered.reserve(handles.size());
        for (int64 h : handles) {
            GraphicsObject* fp = findGraphicsObject(h, false);
            double depth = -HUGE_VAL;
            if (fp) {
                std::vector<double> lims = fp->getLimits();
                if (lims.size() >= 4) {
                    std::vector<double> cx = { (lims[0] + lims[1]) * 0.5 };
                    std::vector<double> cy = { (lims[2] + lims[3]) * 0.5 };
                    std::vector<double> cz = { lims.size() >= 6 ? (lims[4] + lims[5]) * 0.5 : 0.0 };
                    std::vector<double> mx, my, mz;
                    reMap(cx, cy, cz, mx, my, mz);
                    if (mx.size() == 1) {
                        double u = 0, v = 0, c = 0;
                        bool clipped = false;
                        gc.toPixels(mx[0], my[0], mz[0], u, v, c, clipped);
                        depth = c;
                    }
                }
            }
            ordered.push_back({ depth, h });
        }
        // larger NDC z (farther) first so nearer children paint on top
        std::stable_sort(ordered.begin(), ordered.end(),
            [](const std::pair<double, int64>& a, const std::pair<double, int64>& b) {
                return a.first > b.first;
            });
        for (size_t i = 0; i < handles.size(); ++i) {
            handles[i] = ordered[i].second;
        }
    }
    // the regions (xregion, yregion, polar regions) on the bottom layer are painted
    // under the data, but over the lines of the polar grid, as the axes grid
    auto firstPainted = std::stable_partition(handles.begin(), handles.end(), [](int64 h) {
        GraphicsObject* fp = findGraphicsObject(h, false);
        return fp && fp->isType(GO_PROPERTY_VALUE_LINE_STR) && isPolarGridObject(fp);
    });
    std::stable_partition(firstPainted, handles.end(), [](int64 h) {
        GraphicsObject* fp = findGraphicsObject(h, false);
        return fp
            && (fp->isType(GO_PROPERTY_VALUE_CONSTANTREGION_STR)
                || fp->isType(GO_PROPERTY_VALUE_POLARREGION_STR))
            && fp->stringCheck(GO_LAYER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR);
    });
    RenderLightingScene lightingScene;
    lightingScene.ambientLightColor
        = findVectorDoubleProperty(GO_AMBIENT_LIGHT_COLOR_PROPERTY_NAME_STR);
    for (auto h : handles) {
        GraphicsObject* fp = findGraphicsObject(h, false);
        if (!fp || !fp->isType(GO_PROPERTY_VALUE_LIGHT_STR)
            || fp->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            continue;
        }
        RenderLight light;
        light.color = fp->findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
        light.position = fp->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        light.isLocal = fp->stringCheck(GO_STYLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOCAL_STR);
        lightingScene.lights.push_back(light);
    }
    bool surfaceGroup = false;
    for (auto h : handles) {
        GraphicsObject* fp = findGraphicsObject(h, false);
        if (!fp || fp->isType(GO_PROPERTY_VALUE_LIGHT_STR)
            || fp->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            continue;
        }
        if (fp->isType(GO_PROPERTY_VALUE_SURFACE_STR)
            || fp->isType(GO_PROPERTY_VALUE_FUNCTION_SURFACE_STR)
            || fp->isType(GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR)
            || fp->isType(GO_PROPERTY_VALUE_PATCH_STR) || fp->isType(GO_PROPERTY_VALUE_LINE_STR)
            || fp->isType(GO_PROPERTY_VALUE_STAIR_STR)
            || fp->isType(GO_PROPERTY_VALUE_SCATTER_STR)) {
            surfaceGroup = !renderedAs2D();
            break;
        }
    }

    lightingScene.enabled = !lightingScene.lights.empty();
    gc.setLightingScene(lightingScene);
    RenderClipBox dataClip = computeChildrenClipBox();
    // A flat cartesian axes sent to a live page keeps data past its limits for a local pan.
    const double clipMargin = gc.flatDataClipMargin();
    if (dataClip.enabled && clipMargin > 0 && renderedAs2D() && !isPolarAxes()) {
        const double padX = clipMargin * (dataClip.xmax - dataClip.xmin);
        const double padY = clipMargin * (dataClip.ymax - dataClip.ymin);
        dataClip.xmin -= padX;
        dataClip.xmax += padX;
        dataClip.ymin -= padY;
        dataClip.ymax += padY;
    }
    if (dataClip.enabled) {
        gc.setDataClipBox(dataClip);
    }
    if (surfaceGroup) {
        gc.beginSurfaceGroup();
    }
    bool hidePolarGrid
        = isPolarAxes() && stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    for (auto h : handles) {
        GraphicsObject* fp = findGraphicsObject(h, false);
        if (fp) {
            if (fp->isType(GO_PROPERTY_VALUE_LIGHT_STR)
                || (hidePolarGrid && isPolarGridObject(fp))) {
                continue;
            }
            // Clipping 'off' lets an object draw outside the axes limits: drop the
            // data clip around its own paint, then restore it for the next child.
            bool unclip = dataClip.enabled
                && fp->findProperty(GO_CLIPPING_PROPERTY_NAME_STR, false) != nullptr
                && fp->stringCheck(GO_CLIPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
            if (unclip) {
                gc.clearDataClipBox();
            }
            fp->paintMe(gc);
            if (unclip) {
                gc.setDataClipBox(dataClip);
            }
            if (fp->findProperty(GO_SELECTED_PROPERTY_NAME_STR, false) != nullptr
                && fp->stringCheck(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
                && highlightsSelection(fp)) {
                drawSelectionHandles(this, gc, fp);
            }
        }
    }
    if (surfaceGroup) {
        gc.endSurfaceGroup();
    }
    if (dataClip.enabled) {
        gc.clearDataClipBox();
    }
    // Flush deferred 2-D children under this axes' own clip so each is clipped to
    // its own axes (a Visible 'off' axes never flushes otherwise); 3-D keeps deferring.
    if (renderedAs2D()) {
        gc.flushDeferred();
    }
    gc.setLightingScene(RenderLightingScene());
}
//=============================================================================
void
GOAxis::updateUnits()
{
    if (hasChanged(GO_UNITS_PROPERTY_NAME_STR)) {
        GOUnitsProperty* unitsProperty = (GOUnitsProperty*)findProperty(GO_UNITS_PROPERTY_NAME_STR);
        std::wstring previousUnits = unitsProperty->getPreviousUnits();
        std::wstring currentUnits = unitsProperty->data();

        double width = 0;
        double height = 0;
        axesParentLogicalSizeInPixels(this, width, height);

        // The default margins of the plot box are shares of the outer box in normalized
        // units. They become lengths when the units change, and stay so.
        const bool wasNormalized = previousUnits == GO_PROPERTY_VALUE_NORMALIZED_STR;
        const bool isNormalized = currentUnits == GO_PROPERTY_VALUE_NORMALIZED_STR;
        if (isNormalized) {
            m_plotBoxMarginPixels.clear();
        } else if (wasNormalized && width > 0 && height > 0) {
            double outerWidth = width;
            double outerHeight = height;
            std::vector<double> outer
                = findVectorDoubleProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR);
            // Outside legends and colorbars took room in it: the lengths are counted on the outer
            // box as it was before them.
            std::vector<double> layoutBase;
            if (axesLayoutBaseOuterPosition(this, layoutBase)) {
                outer = layoutBase;
            }
            // an outer box set along with the units is already in the new ones
            if (!hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR) && outer.size() >= 4
                && outer[2] > 0. && outer[3] > 0.) {
                outerWidth *= outer[2];
                outerHeight *= outer[3];
            }
            m_plotBoxMarginPixels
                = { PLOT_BOX_LEFT_MARGIN * outerWidth, PLOT_BOX_BOTTOM_MARGIN * outerHeight,
                      PLOT_BOX_RIGHT_MARGIN * outerWidth, PLOT_BOX_TOP_MARGIN * outerHeight };
        }
        // the boxes a layout of outside legends or colorbars kept for this axes follow too
        axesLayoutUnitsChanged(this, previousUnits, currentUnits, width, height);
        syncPositionUnitsTriplet(this, previousUnits, currentUnits, width, height, true);
        clearChanged(GO_UNITS_PROPERTY_NAME_STR);
    }
}
//=============================================================================
void
GOAxis::updateState()
{
    // Once up to date, a tile tells its tiled layout, whose bands follow the decorations of
    // its tiles.
    struct TileNotifier
    {
        GOAxis* axis;
        const int& depth;
        ~TileNotifier()
        {
            if (depth == 0) {
                try {
                    GOTiledChartLayout::tileStateUpdated(axis);
                } catch (...) {
                }
            }
        }
    } tileNotifier { this, m_updateDepth };
    // A decoration laying out from inside this update (the repaint runs the
    // legends) must not re-enter it: it marks the axes dirty instead.
    struct UpdateDepthGuard
    {
        int& depth;
        explicit UpdateDepthGuard(int& d) : depth(d) { ++depth; }
        ~UpdateDepthGuard() { --depth; }
    } updateDepthGuard(m_updateDepth);
    ensureTextSubObjects();
    ensureYAxisRulers();
    ensureSingleAxisRuler(GO_X_AXIS_PROPERTY_NAME_STR, RULER_AXIS_X);
    ensureSingleAxisRuler(GO_Z_AXIS_PROPERTY_NAME_STR, RULER_AXIS_Z);
    if (axisHasOnlyVisibleChanged(this)) {
        syncAxisLabelVisibility(this);
        clearChanged(GO_VISIBLE_PROPERTY_NAME_STR);
        GOFigure* fig = getParentFigure();
        if (fig) {
            fig->setRenderingStateInvalid(true);
            if (!fig->isDrawLater()) {
                fig->repaint();
            }
        }
        return;
    }
    updateUnits();
    {
        std::vector<double> colorOrder = findVectorDoubleProperty(GO_COLOR_ORDER_PROPERTY_NAME_STR);
        wstringVector lineStyleOrder
            = findStringVectorProperty(GO_LINE_STYLE_ORDER_PROPERTY_NAME_STR);
        if (m_seriesOrdersApplied
            && (colorOrder != m_appliedColorOrder || lineStyleOrder != m_appliedLineStyleOrder
                || hasChanged(GO_LINE_STYLE_CYCLING_METHOD_PROPERTY_NAME_STR))) {
            applySeriesCycleOrders(this, colorOrder, lineStyleOrder,
                findStringProperty(GO_LINE_STYLE_CYCLING_METHOD_PROPERTY_NAME_STR));
        }
        m_appliedColorOrder = std::move(colorOrder);
        m_appliedLineStyleOrder = std::move(lineStyleOrder);
        m_seriesOrdersApplied = true;
        // cycle indices set by the user: the next series follow them with SeriesIndex 0
        if (hasChanged(GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR)
            || hasChanged(GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR)) {
            m_seriesCycleManual = true;
            m_pendingSeriesClaims.clear();
        }
        refreshNextSeriesIndex();
    }
    GOStringProperty* typeProperty
        = static_cast<GOStringProperty*>(findProperty(GO_TYPE_PROPERTY_NAME_STR));
    typeProperty->data(stringCheck(GO_POLAR_AXES_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
            ? GO_PROPERTY_VALUE_POLAR_AXES_STR
            : GO_PROPERTY_VALUE_AXES_STR);
    bool positionOrInnerPositionChanged = hasChanged(GO_POSITION_PROPERTY_NAME_STR)
        || hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR);
    bool outerPositionChanged = hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    if (outerPositionChanged && !m_layoutOuterPosition) {
        m_outerPositionFromUser = true;
    }
    m_layoutOuterPosition = false;
    bool uiAxesPositionHandled = syncUiAxesPositionProperties(this);
    if (!uiAxesPositionHandled) {
        syncOuterDrivenPositionTriplet(this);
        if (!outerPositionChanged) {
            if (syncInnerDrivenPositionTriplet(this) && !isPolarAxes()) {
                updateOuterPositionFromPosition();
            }
        }
    }
    // A direct PositionConstraint set selects which position drives the layout:
    // 'innerposition' pins Position (PositionMode manual), 'outerposition' lets
    // the outer box drive it (auto). Position/OuterPosition sets already set the
    // mode themselves, so only react when the constraint changed on its own.
    if (hasChanged(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR) && !positionOrInnerPositionChanged
        && !outerPositionChanged) {
        if (stringCheck(
                GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_INNERPOSITION_STR)) {
            toManual(GO_POSITION_MODE_PROPERTY_NAME_STR);
        } else if (stringCheck(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR,
                       GO_PROPERTY_VALUE_OUTERPOSITION_STR)) {
            toAuto(GO_POSITION_MODE_PROPERTY_NAME_STR);
        }
    }
    std::vector<std::wstring> tset;
    tset.reserve(11);
    convertAxisFontUnits(this);
    bool autoFontSizeChanged = applyAutoFontSize();
    if (autoFontSizeChanged || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        followAxesFontSizeInDecorations(this);
    }
    bool titleReferenceChanged
        = hasChanged(GO_TITLE_PROPERTY_NAME_STR) || hasChanged(GO_SUBTITLE_PROPERTY_NAME_STR);
    bool labelReferenceChanged = hasChanged(GO_X_LABEL_PROPERTY_NAME_STR)
        || hasChanged(GO_Y_LABEL_PROPERTY_NAME_STR) || hasChanged(GO_Z_LABEL_PROPERTY_NAME_STR);
    bool titleFontChanged = titleReferenceChanged || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)
        || hasChanged(GO_TITLE_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR)
        || hasChanged(GO_TITLE_FONT_WEIGHT_PROPERTY_NAME_STR)
        || hasChanged(GO_SUBTITLE_FONT_WEIGHT_PROPERTY_NAME_STR)
        || hasChanged(GO_FONT_NAME_PROPERTY_NAME_STR)
        || hasChanged(GO_FONT_ANGLE_PROPERTY_NAME_STR);
    // Axes font size, name and angle win; multipliers and weights reach auto texts only.
    AxisTextFontSync titleSync;
    titleSync.size = titleReferenceChanged || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR);
    titleSync.autoSize = hasChanged(GO_TITLE_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR);
    titleSync.weight = titleReferenceChanged;
    titleSync.autoWeight = hasChanged(GO_TITLE_FONT_WEIGHT_PROPERTY_NAME_STR)
        || hasChanged(GO_SUBTITLE_FONT_WEIGHT_PROPERTY_NAME_STR);
    titleSync.name = hasChanged(GO_FONT_NAME_PROPERTY_NAME_STR);
    titleSync.angle = hasChanged(GO_FONT_ANGLE_PROPERTY_NAME_STR);
    AxisTextFontSync labelSync;
    labelSync.size = labelReferenceChanged || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR);
    labelSync.autoSize = hasChanged(GO_LABEL_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR);
    labelSync.weight = hasChanged(GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    labelSync.name = titleSync.name;
    labelSync.angle = titleSync.angle;
    syncAxisLabelColors(this);
    auto enableLogMinorTick
        = [this](const std::wstring& scaleName, const std::wstring& minorTickName) {
              if (hasChanged(scaleName) && !hasChanged(minorTickName)
                  && stringCheck(scaleName, GO_PROPERTY_VALUE_LOG_STR)) {
                  setRestrictedStringDefault(minorTickName, GO_PROPERTY_VALUE_ON_STR);
                  clearChanged(minorTickName);
              }
          };
    enableLogMinorTick(GO_X_SCALE_PROPERTY_NAME_STR, GO_X_MINOR_TICK_PROPERTY_NAME_STR);
    enableLogMinorTick(GO_Y_SCALE_PROPERTY_NAME_STR, GO_Y_MINOR_TICK_PROPERTY_NAME_STR);
    enableLogMinorTick(GO_Z_SCALE_PROPERTY_NAME_STR, GO_Z_MINOR_TICK_PROPERTY_NAME_STR);
    // On a log-scaled axis the minor grid follows the major grid: turning the
    // grid on displays the faint dotted decade minor grid as well, and turning
    // it off removes it. This tracks the grid/scale transition only, so an
    // explicit minor-grid choice made in the same update still wins.
    auto coupleLogMinorGrid = [this](const std::wstring& scaleName, const std::wstring& gridName,
                                  const std::wstring& minorGridName) {
        if (!hasChanged(minorGridName) && (hasChanged(gridName) || hasChanged(scaleName))
            && stringCheck(scaleName, GO_PROPERTY_VALUE_LOG_STR)) {
            bool gridOn = (static_cast<GOOnOffProperty*>(findProperty(gridName)))->asBool();
            setRestrictedStringDefault(
                minorGridName, gridOn ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR);
            clearChanged(minorGridName);
        }
    };
    coupleLogMinorGrid(GO_X_SCALE_PROPERTY_NAME_STR, GO_X_GRID_PROPERTY_NAME_STR,
        GO_X_MINOR_GRID_PROPERTY_NAME_STR);
    coupleLogMinorGrid(GO_Y_SCALE_PROPERTY_NAME_STR, GO_Y_GRID_PROPERTY_NAME_STR,
        GO_Y_MINOR_GRID_PROPERTY_NAME_STR);
    coupleLogMinorGrid(GO_Z_SCALE_PROPERTY_NAME_STR, GO_Z_GRID_PROPERTY_NAME_STR,
        GO_Z_MINOR_GRID_PROPERTY_NAME_STR);
    if (hasChanged(GO_X_LIM_PROPERTY_NAME_STR)) {
        toManual(GO_X_LIM_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Y_LIM_PROPERTY_NAME_STR)) {
        toManual(GO_Y_LIM_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Z_LIM_PROPERTY_NAME_STR)) {
        toManual(GO_Z_LIM_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_A_LIM_PROPERTY_NAME_STR)) {
        toManual(GO_A_LIM_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_C_LIM_PROPERTY_NAME_STR)) {
        toManual(GO_C_LIM_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_X_TICK_PROPERTY_NAME_STR)) {
        toManual(GO_X_TICK_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Y_TICK_PROPERTY_NAME_STR)) {
        toManual(GO_Y_TICK_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Z_TICK_PROPERTY_NAME_STR)) {
        toManual(GO_Z_TICK_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_X_TICK_LABEL_PROPERTY_NAME_STR)) {
        toManual(GO_X_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Y_TICK_LABEL_PROPERTY_NAME_STR)) {
        toManual(GO_Y_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Z_TICK_LABEL_PROPERTY_NAME_STR)) {
        toManual(GO_Z_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    }
    bool thetaAxisUnitsChanged = hasChanged(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR);
    bool thetaLimChanged = hasChanged(GO_THETA_LIM_PROPERTY_NAME_STR);
    bool thetaTickChanged = hasChanged(GO_THETA_TICK_PROPERTY_NAME_STR);
    bool thetaTickLabelChanged = hasChanged(GO_THETA_TICK_LABEL_PROPERTY_NAME_STR);
    if (thetaAxisUnitsChanged) {
        bool toRadians
            = stringCheck(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RADIANS_STR);
        if (!thetaLimChanged) {
            std::vector<double> thetaLim = convertThetaUnits(
                findVectorDoubleProperty(GO_THETA_LIM_PROPERTY_NAME_STR), toRadians);
            if (thetaLim.size() >= 2) {
                setTwoVectorDefault(GO_THETA_LIM_PROPERTY_NAME_STR, thetaLim[0], thetaLim[1]);
            }
        }
        if (!thetaTickChanged) {
            setVectorDoubleDefault(GO_THETA_TICK_PROPERTY_NAME_STR,
                convertThetaUnits(
                    findVectorDoubleProperty(GO_THETA_TICK_PROPERTY_NAME_STR), toRadians));
        }
        if (!thetaTickLabelChanged && isAuto(GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
            static_cast<GOStringVectorProperty*>(
                findProperty(GO_THETA_TICK_LABEL_PROPERTY_NAME_STR))
                ->data(
                    formatThetaTickLabels(findVectorDoubleProperty(GO_THETA_TICK_PROPERTY_NAME_STR),
                        findVectorDoubleProperty(GO_THETA_LIM_PROPERTY_NAME_STR), toRadians));
        }
    }
    if (hasChanged(GO_R_LIM_PROPERTY_NAME_STR) && !hasChanged(GO_R_LIM_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_R_LIM_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_R_TICK_PROPERTY_NAME_STR) && !hasChanged(GO_R_TICK_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_R_TICK_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_R_TICK_LABEL_PROPERTY_NAME_STR)
        && !hasChanged(GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_THETA_LIM_PROPERTY_NAME_STR)
        && !hasChanged(GO_THETA_LIM_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_THETA_LIM_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_THETA_TICK_PROPERTY_NAME_STR)
        && !hasChanged(GO_THETA_TICK_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_THETA_TICK_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_THETA_TICK_LABEL_PROPERTY_NAME_STR)
        && !hasChanged(GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR);
    }
    if (positionOrInnerPositionChanged) {
        toManual(GO_POSITION_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_CAMERA_VIEW_ANGLE_PROPERTY_NAME_STR)) {
        toManual(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        toManual(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_GRID_ALPHA_PROPERTY_NAME_STR)) {
        toManual(GO_GRID_ALPHA_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_GRID_COLOR_PROPERTY_NAME_STR)) {
        toManual(GO_GRID_COLOR_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_GRID_LINE_WIDTH_PROPERTY_NAME_STR)) {
        toManual(GO_GRID_LINE_WIDTH_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR)) {
        toManual(GO_MINOR_GRID_ALPHA_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR)) {
        toManual(GO_MINOR_GRID_COLOR_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_MINOR_GRID_LINE_WIDTH_PROPERTY_NAME_STR)) {
        toManual(GO_MINOR_GRID_LINE_WIDTH_MODE_PROPERTY_NAME_STR);
    }
    // Line widths go back to the default when their mode is set to auto (alpha and color keep).
    for (const std::wstring& widthName : { std::wstring(GO_GRID_LINE_WIDTH_PROPERTY_NAME_STR),
             std::wstring(GO_MINOR_GRID_LINE_WIDTH_PROPERTY_NAME_STR) }) {
        if (isAuto(widthName + L"Mode") && findScalarDoubleProperty(widthName) != 0.5) {
            setScalarDoubleDefault(widthName, 0.5);
            clearChanged(widthName);
        }
    }
    if (hasChanged(GO_TICK_DIR_PROPERTY_NAME_STR)
        && !hasChanged(GO_TICK_DIR_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_TICK_DIR_MODE_PROPERTY_NAME_STR);
    }
    if (isAuto(GO_TICK_DIR_MODE_PROPERTY_NAME_STR)) {
        std::wstring autoTickDir = is2D() ? GO_PROPERTY_VALUE_IN_STR : GO_PROPERTY_VALUE_OUT_STR;
        if (!stringCheck(GO_TICK_DIR_PROPERTY_NAME_STR, autoTickDir)) {
            setRestrictedStringDefault(GO_TICK_DIR_PROPERTY_NAME_STR, autoTickDir);
            clearChanged(GO_TICK_DIR_PROPERTY_NAME_STR);
        }
    }
    syncRulerOverrides();
    if (hasChanged(GO_X_COLOR_PROPERTY_NAME_STR)) {
        toManual(GO_X_COLOR_MODE_PROPERTY_NAME_STR);
        syncAxisLabelColor(this, GO_X_LABEL_PROPERTY_NAME_STR, GO_X_COLOR_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Y_COLOR_PROPERTY_NAME_STR)) {
        toManual(GO_Y_COLOR_MODE_PROPERTY_NAME_STR);
        syncAxisLabelColor(this, GO_Y_LABEL_PROPERTY_NAME_STR, GO_Y_COLOR_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Z_COLOR_PROPERTY_NAME_STR)) {
        toManual(GO_Z_COLOR_MODE_PROPERTY_NAME_STR);
        syncAxisLabelColor(this, GO_Z_LABEL_PROPERTY_NAME_STR, GO_Z_COLOR_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_X_TICK_LABEL_ROTATION_PROPERTY_NAME_STR)) {
        toManual(GO_X_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Y_TICK_LABEL_ROTATION_PROPERTY_NAME_STR)) {
        toManual(GO_Y_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Z_TICK_LABEL_ROTATION_PROPERTY_NAME_STR)) {
        toManual(GO_Z_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);
    }
    tset.push_back(GO_FONT_ANGLE_PROPERTY_NAME_STR);
    tset.push_back(GO_FONT_NAME_PROPERTY_NAME_STR);
    tset.push_back(GO_FONT_SIZE_PROPERTY_NAME_STR);
    tset.push_back(GO_FONT_UNITS_PROPERTY_NAME_STR);
    tset.push_back(GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    tset.push_back(GO_X_TICK_LABEL_PROPERTY_NAME_STR);
    tset.push_back(GO_Y_TICK_LABEL_PROPERTY_NAME_STR);
    tset.push_back(GO_Z_TICK_LABEL_PROPERTY_NAME_STR);
    tset.push_back(GO_X_COLOR_PROPERTY_NAME_STR);
    tset.push_back(GO_Y_COLOR_PROPERTY_NAME_STR);
    tset.push_back(GO_Z_COLOR_PROPERTY_NAME_STR);
    if (hasChanged(tset) || autoFontSizeChanged) {
        updateAxisFont();
        clearChanged(tset);
    }

    if (hasChanged(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR)) {
        toManual(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR)) {
        toManual(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    }

    syncAxisTitleTexts(this, titleSync);
    syncAxisLabelTexts(this, labelSync);
    applyAutoAxisLabelOrientation(this);

    auto updateChildrenState = [this]() {
        GOGObjectsProperty* children
            = static_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
        std::vector<int64> handles(children->data());
        for (int i = 0; i < handles.size(); i++) {
            GraphicsObject* fp = findGraphicsObject(handles[i]);
            fp->updateState();
        }
    };

    auto finishAxisUpdate = [this]() {
        m_settledPosition = findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        syncUiAxesInnerPosition();
        // a colorbar ruler follows the color scale of its axes
        const bool viewChanged
            = hasChanged(GO_VIEW_PROPERTY_NAME_STR) || hasChanged(GO_COLOR_SCALE_PROPERTY_NAME_STR);
        clearAllChanged();
        if (viewChanged) {
            updatePeerColorBars(this);
        }
        GOFigure* fig = getParentFigure();
        if (fig) {
            fig->setRenderingStateInvalid(true);
            if (!fig->isDrawLater()) {
                fig->repaint();
            }
        }
    };

    bool polarAxes = isPolarAxes();
    if (polarAxes) {
        if (outerPositionChanged) {
            rePackFigure(false);
            // The default box holds no title room yet: reserve it from scratch.
            m_titleRepackShrink = 0.0;
            std::fill(std::begin(m_polarLabelShrink), std::end(m_polarLabelShrink), 0.0);
            rePackTitleArea();
            std::vector<double> position = findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
            if (position.size() == 4) {
                setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, position[0], position[1],
                    position[2], position[3]);
                clearChanged(GO_INNER_POSITION_PROPERTY_NAME_STR);
            }
        }
        fitPolarBoxToThetaLabels();
        syncPolarRulerLabelLayout();
        handlePlotBoxFlags();
        updateCamera();
        updateChildrenState();
        m_stateDirty = false;
        finishAxisUpdate();
        return;
    }

    bool xflag = isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR);
    bool yflag = isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR);
    bool zflag = isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR);
    bool aflag = isAuto(GO_A_LIM_MODE_PROPERTY_NAME_STR);
    bool cflag = isAuto(GO_C_LIM_MODE_PROPERTY_NAME_STR);
    updateLimits(xflag, yflag, zflag, aflag, cflag);

    handlePlotBoxFlags();

    updateCamera();

    updateChildrenState();

    if (hasChanged(GO_VISIBLE_PROPERTY_NAME_STR)) {
        bool isVisible = stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);

        GOGObjectsProperty* lbl;
        if (xvisible) {
            lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_X_LABEL_PROPERTY_NAME_STR));
            if (!lbl->data().empty()) {
                GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
                GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                    fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
                if (fv) {
                    fv->data(isVisible ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR);
                }
            }
        }
        if (yvisible) {
            lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_Y_LABEL_PROPERTY_NAME_STR));
            if (!lbl->data().empty()) {
                GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
                GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                    fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
                if (fv) {
                    fv->data(isVisible ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR);
                }
            }
        }
        if (zvisible) {
            lbl = static_cast<GOGObjectsProperty*>(findProperty(GO_Z_LABEL_PROPERTY_NAME_STR));
            if (!lbl->data().empty()) {
                GraphicsObject* fp = findGraphicsObject(lbl->data()[0]);
                GOOnOffProperty* fv = static_cast<GOOnOffProperty*>(
                    fp->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false));
                if (fv) {
                    fv->data(isVisible ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR);
                }
            }
        }
    }

    bool titleLayoutChanged = titleReferenceChanged || titleFontChanged || autoFontSizeChanged
        || hasChanged(GO_TITLE_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    rePackFigure(titleLayoutChanged);
    if (outerPositionChanged && !uiAxesPositionHandled) {
        std::vector<double> position = findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (position.size() == 4) {
            setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, position[0], position[1],
                position[2], position[3]);
            clearChanged(GO_INNER_POSITION_PROPERTY_NAME_STR);
        }
    }
    recalculateTicks();
    handlePlotBoxFlags();
    updateCamera();
    rePackFigure(titleLayoutChanged);
    recalculateTicks();
    handlePlotBoxFlags();
    retickFixedAspectLimits();
    updateCamera();
    rePackFigure(titleLayoutChanged);
    if (isDualYAxis()) {
        updateSecondaryYLimits();
    }
    syncYAxisRulers();
    syncSingleAxisRuler(GO_X_AXIS_PROPERTY_NAME_STR, RULER_AXIS_X);
    syncSingleAxisRuler(GO_Z_AXIS_PROPERTY_NAME_STR, RULER_AXIS_Z);
    m_stateDirty = false;
    finishAxisUpdate();
}
//=============================================================================
bool
GOAxis::rolledCameraRulers(double widthPx, double heightPx, double lengthPx[3], double angleDeg[3],
    const double* plotBoxAspect)
{
    // A camera whose up vector was turned off the Z axis (camorbit, camroll) shows the box
    // turned on the screen: the rulers are measured as that camera sees them.
    if (isAuto(GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR)) {
        return false;
    }
    const std::vector<double> position
        = findVectorDoubleProperty(GO_CAMERA_POSITION_PROPERTY_NAME_STR);
    const std::vector<double> target = findVectorDoubleProperty(GO_CAMERA_TARGET_PROPERTY_NAME_STR);
    const std::vector<double> up = findVectorDoubleProperty(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
    const std::vector<double> dar
        = findVectorDoubleProperty(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR);
    if (position.size() < 3 || target.size() < 3 || up.size() < 3 || dar.size() < 3
        || !(dar[0] > 0 && dar[1] > 0 && dar[2] > 0)) {
        return false;
    }
    double toward[3];
    double scaledUp[3];
    for (int k = 0; k < 3; ++k) {
        toward[k] = (position[k] - target[k]) / dar[k];
        scaledUp[k] = up[k] / dar[k];
    }
    // an up vector in the plane of Z and the line of sight leaves the screen untilted
    const double tilt = scaledUp[0] * toward[1] - scaledUp[1] * toward[0];
    const double reach = std::sqrt(scaledUp[0] * scaledUp[0] + scaledUp[1] * scaledUp[1]
                             + scaledUp[2] * scaledUp[2])
        * std::sqrt(toward[0] * toward[0] + toward[1] * toward[1] + toward[2] * toward[2]);
    if (!(reach > 0) || std::fabs(tilt) <= 1e-9 * reach) {
        return false;
    }
    return rolledReferenceRulers(
        toward, scaledUp, widthPx, heightPx, lengthPx, angleDeg, plotBoxAspect);
}
//=============================================================================
void
GOAxis::retickFixedAspectLimits()
{
    // In 2-D, with both aspect ratios fixed, the box and the data units move the automatic
    // limits after the ticks were chosen: the ticks are chosen again for the limits drawn.
    double azimuth = 0.0;
    double elevation = 0.0;
    getView(azimuth, elevation);
    if (elevation != 90 || isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        || isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR) || isPolarAxes()) {
        return;
    }
    const std::wstring limitModes[3] = { GO_X_LIM_MODE_PROPERTY_NAME_STR,
        GO_Y_LIM_MODE_PROPERTY_NAME_STR, GO_Z_LIM_MODE_PROPERTY_NAME_STR };
    bool wasAuto[3] = { false, false, false };
    bool anyAuto = false;
    for (int k = 0; k < 3; ++k) {
        wasAuto[k] = isAuto(limitModes[k]);
        anyAuto = anyAuto || wasAuto[k];
    }
    if (!anyAuto) {
        return;
    }
    for (int k = 0; k < 3; ++k) {
        if (wasAuto[k]) {
            setRestrictedStringDefault(limitModes[k], GO_PROPERTY_VALUE_MANUAL_STR);
        }
    }
    recalculateTicks();
    for (int k = 0; k < 3; ++k) {
        if (wasAuto[k]) {
            setRestrictedStringDefault(limitModes[k], GO_PROPERTY_VALUE_AUTO_STR);
        }
    }
}
//=============================================================================
void
GOAxis::markStateDirty()
{
    m_stateDirty = true;
}
//=============================================================================
void
GOAxis::syncUiAxesInnerPosition()
{
    if (!usesUiAxesLayout()
        || !stringCheck(
            GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR)) {
        return;
    }
    std::vector<double> outerPosition
        = axisPropertyVectorAsPixels(this, GO_POSITION_PROPERTY_NAME_STR);
    const std::vector<double> innerPosition
        = uiAxesInnerPositionFromOuter(outerPosition, uiAxesInsets(this));
    setAxisPropertyVectorFromPixels(this, GO_INNER_POSITION_PROPERTY_NAME_STR, innerPosition);
    // an automatic 2D box reads the shape of the plot box once its texts are measured
    if (innerPosition.size() == 4 && innerPosition[2] > 0 && innerPosition[3] > 0 && is2D()
        && isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        && isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)) {
        const double width = innerPosition[2];
        const double height = innerPosition[3];
        if (width >= height) {
            setThreeVectorDefault(
                GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, 1, height / width, height / width);
        } else {
            setThreeVectorDefault(
                GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, width / height, 1, width / height);
        }
        clearChanged(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR);
    }
}
//=============================================================================
void
GOAxis::releaseUserOuterPosition()
{
    // a subplot axes keeps the outer box of its grid cell
    std::vector<double> grid = findVectorDoubleProperty(GO_SUBPLOT_GRID_INTERNAL_PROPERTY_NAME_STR);
    if (grid.size() == 2 && grid[0] >= 1 && grid[1] >= 1) {
        return;
    }
    m_outerPositionFromUser = false;
}
//=============================================================================
void
GOAxis::requestLayoutUpdate()
{
    if (m_updateDepth > 0) {
        markStateDirty();
        return;
    }
    updateState();
}
//=============================================================================
void
GOAxis::setLayoutOuterPosition(const std::vector<double>& outerPosition)
{
    if (outerPosition.size() < 4) {
        return;
    }
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, outerPosition[0], outerPosition[1],
        outerPosition[2], outerPosition[3]);
    m_layoutOuterPosition = true;
}
//=============================================================================
void
GOAxis::setLayoutPosition(const std::vector<double>& position)
{
    if (position.size() < 4) {
        return;
    }
    for (const std::wstring& name :
        { GO_POSITION_PROPERTY_NAME_STR, GO_INNER_POSITION_PROPERTY_NAME_STR }) {
        auto* hp = static_cast<GOFourVectorProperty*>(findProperty(name, false));
        if (hp) {
            hp->value(position[0], position[1], position[2], position[3]);
            hp->clearModified();
        }
    }
}
//=============================================================================
std::vector<double>
GOAxis::layoutUnitsToPixels(const std::vector<double>& values)
{
    return unitsReinterpret(values);
}
//=============================================================================
void
GOAxis::markTextReachedByUser(const std::wstring& propertyName)
{
    GOText* text = axisTextObject(this, propertyName);
    if (text) {
        text->markReachedByUser();
    }
}
//=============================================================================
void
GOAxis::settleShownLabelFonts()
{
    if (!usesUiAxesLayout()) {
        return;
    }
    for (const std::wstring& name : { GO_X_LABEL_PROPERTY_NAME_STR, GO_Y_LABEL_PROPERTY_NAME_STR,
             GO_Z_LABEL_PROPERTY_NAME_STR }) {
        GOText* text = axisTextObject(this, name);
        if (text && text->isReachedByUser()) {
            text->settleFontSize();
        }
    }
}
//=============================================================================
bool
GOAxis::usesUiAxesLayout()
{
    return dynamic_cast<GOUIAxes*>(this) != nullptr;
}
//=============================================================================
void
GOAxis::updateStateIfDirty()
{
    // a text read back from inside this update takes the state as it is
    if (m_stateDirty && m_updateDepth == 0) {
        updateState();
    }
}
//=============================================================================
void
GOAxis::setupPickProjection(RenderInterface& gc)
{
    setupProjectionOnly(gc, false);
    reportCamera(gc);
}
//=============================================================================
void
GOAxis::setupProjectionOnly(RenderInterface& gc, bool updateLimits)
{
    setupProjection(gc, updateLimits);
}
//=============================================================================
void
GOAxis::paintMe(RenderInterface& gc)
{
    if (getParentFigure() == NULL) {
        return;
    }
    // Children attached since the last recompute only marked the axes dirty, to
    // keep object creation O(N). Fold their contribution in now, once, before
    // anything reads the limits/ticks for drawing.
    updateStateIfDirty();
    AxisPaintProfiler profiler;
    setupProjection(gc);
    reportCamera(gc);
    gc.clearDepthBuffer();
    profiler.section("projection");
    // Scene v2: a standalone export records this 3D axes' base transform and
    // decoration geometry so the offline replayer rotates the whole box with the
    // surface. The 2D box/grid/tick primitives are then suppressed for this axes.
    const bool captureAxes3d = gc.axes3dCaptureActive() && !is2D();
    if (captureAxes3d) {
        std::vector<double> axLimits(getAxisLimits());
        const double boxCentre[3] = { (axLimits[0] + axLimits[1]) * 0.5,
            (axLimits[2] + axLimits[3]) * 0.5, (axLimits[4] + axLimits[5]) * 0.5 };
        gc.axes3dBeginAxes(findGraphicsObjectHandle(this), boxCentre);
    }
    bool isPolarAxes = stringCheck(GO_POLAR_AXES_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    bool isVisible = stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    if (isPolarAxes || isVisible) {
        setupAxis(gc);
    }
    const int64_t partHandle = findGraphicsObjectHandle(this);
    if (isVisible && !isPolarAxes) {
        reportDecorations(gc);
    }
    profiler.section("setup_axis");
    if (isPolarAxes) {
        // A hidden polaraxes keeps its data and title, not its disc, grid or labels.
        if (isVisible) {
            drawPolarBackground(gc);
        }
        layoutPolarGridLabels(this);
        drawChildren(gc);
        // The title/subtitle follow the current size and theta labels; their own Visible decides.
        syncTitleTextLayout();
        syncPolarRulerLabelLayout();
        drawAxisLabels(gc);
        drawDataTips(gc);
        m_box = getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR);
        markViewStateReady();
        return;
    }
    // Layer 'top' (2-D) paints the grid over the data instead of under it.
    bool gridOnTop
        = renderedAs2D() && stringCheck(GO_LAYER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR);
    if (isVisible) {
        // The 2D box silhouette does not rotate, so it is dropped while capturing;
        // the box edges are emitted as axes3d by drawAxisLines below.
        if (!captureAxes3d) {
            gc.axesPart(partHandle, AxesPartBackground);
            drawBox(gc);
        }
        if (!gridOnTop) {
            if (captureAxes3d) {
                gc.axes3dSetCategory(2);
            }
            gc.axesPart(partHandle, AxesPartGrid);
            drawGridLines(gc);
            drawMinorGridLines(gc);
            if (captureAxes3d) {
                gc.axes3dSetCategory(0);
            }
        }
        gc.axesPart(partHandle, AxesPartNone);
    }
    profiler.section("box_grid");

    // Layer 'bottom' (2-D) also keeps the axis lines and tick marks under the data: a line
    // drawn on a limit covers the frame.
    const bool decorationsUnder = isVisible && renderedAs2D() && !gridOnTop && !captureAxes3d;
    bool preserveAxisLabelState = false;
    std::array<AxisLabelState, 3> labelStates;
    auto saveAxisLabelStates = [&]() {
        preserveAxisLabelState = axisTextHasString(this, GO_X_LABEL_PROPERTY_NAME_STR)
            || axisTextHasString(this, GO_Y_LABEL_PROPERTY_NAME_STR)
            || axisTextHasString(this, GO_Z_LABEL_PROPERTY_NAME_STR);
        if (preserveAxisLabelState) {
            labelStates = { captureAxisLabelState(this, GO_X_LABEL_PROPERTY_NAME_STR),
                captureAxisLabelState(this, GO_Y_LABEL_PROPERTY_NAME_STR),
                captureAxisLabelState(this, GO_Z_LABEL_PROPERTY_NAME_STR) };
        }
    };
    if (decorationsUnder) {
        gc.axesPart(partHandle, AxesPartLines);
        drawAxisLines(gc);
        gc.axesPart(partHandle, AxesPartNone);
        saveAxisLabelStates();
        drawTickMarks(gc);
    }

    bool depthSortedAxisLines = isVisible && !renderedAs2D() && axisHasDepthSortedSurface(this);
    if (depthSortedAxisLines) {
        gc.beginSurfaceGroup();
    }
    // Category 3 while painting children: a 3D line child is captured as a line-only
    // WebGlMesh so it rotates with the box. Surfaces already emit their own mesh.
    if (captureAxes3d) {
        gc.axes3dSetCategory(3);
    }
    gc.axesPart(partHandle, AxesPartChildren);
    drawChildren(gc);
    gc.axesPart(partHandle, AxesPartNone);
    if (captureAxes3d) {
        gc.axes3dSetCategory(0);
    }
    profiler.section("children");

    if (isVisible && gridOnTop) {
        // Push the data into the frame first so the grid, drawn next, lands on top.
        gc.flushDeferred();
        gc.axesPart(partHandle, AxesPartGrid);
        drawGridLines(gc);
        drawMinorGridLines(gc);
        gc.axesPart(partHandle, AxesPartNone);
    }

    if (!isVisible) {
        // An axes with hidden decorations (e.g. after 'axis off', as done by pie)
        // still displays a Title/Subtitle/label whose own 'Visible' is 'on'.
        drawAxisLabels(gc);
        drawDataTips(gc);
        m_box = getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR);
        markViewStateReady();
        return;
    }

    if (!decorationsUnder) {
        if (captureAxes3d) {
            gc.axes3dSetCategory(1);
        }
        gc.axesPart(partHandle, AxesPartLines);
        drawAxisLines(gc);
        gc.axesPart(partHandle, AxesPartNone);
        if (captureAxes3d) {
            gc.axes3dSetCategory(0);
        }
    }
    if (depthSortedAxisLines) {
        gc.endSurfaceGroup();
    }
    profiler.section("axis_lines");
    if (!renderedAs2D()) {
        gc.depth(false);
    }
    if (!decorationsUnder) {
        saveAxisLabelStates();
        // While capturing, drawTickLabels records the tick numbers at their 3D anchors
        // and skips the 2D tick/label drawing, so the numbers rotate with the box.
        drawTickMarks(gc);
    }
    profiler.section("tick_marks");
    // the tick marks placed the labels, which update their state when painted
    if (preserveAxisLabelState) {
        for (const AxisLabelState& labelState : labelStates) {
            forgetAxisLabelPlacement(labelState);
        }
    }
    drawAxisLabels(gc);
    profiler.section("axis_labels");
    if (preserveAxisLabelState) {
        for (const AxisLabelState& labelState : labelStates) {
            restoreAxisLabelState(labelState);
        }
    }
    drawDataTips(gc);
    if (!renderedAs2D()) {
        gc.depth(true);
    }

    if (isVisible && !isPolarAxes && is2D() && isDualYAxis()) {
        drawSecondaryYRuler(gc);
    }

    m_box = getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR);
    if (stringCheck(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
        && highlightsSelection(this)) {
        markAxesSelection(getParentFigure(), this, m_box, gc);
    }
    syncUiAxesInnerPosition();
    settleShownLabelFonts();
    markViewStateReady();
    profiler.section("finish");
}
//=============================================================================
// The data tips of the series sit over the data and the decorations of the axes.
void
GOAxis::drawDataTips(RenderInterface& gc)
{
    auto* children = static_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    GODataTip::paintDataTipsOf(children->data(), gc);
}
//=============================================================================
std::vector<double>
GOAxis::getPropertyVectorAsPixels(RenderInterface& gc, const std::wstring& name)
{
    GOFourVectorProperty* hp = (GOFourVectorProperty*)findProperty(name);
    std::vector<double> position = reInterpUnits(gc, hp->data());
    if (name == GO_POSITION_PROPERTY_NAME_STR && usesUiAxesLayout()) {
        // Position is the outer box of a uiaxes: the viewport is its plot box
        double scaleX, scaleY;
        logicalToSurfaceScale(this, gc.width(), gc.height(), scaleX, scaleY);
        return uiAxesInnerPositionFromOuter(position, uiAxesInsets(this), scaleX, scaleY);
    }
    return position;
}
//=============================================================================
std::vector<double>
GOAxis::reInterpUnits(RenderInterface& gc, std::vector<double> a)
{
    double width = gc.width();
    double height = gc.height();
    GOUnitsProperty* hp = (GOUnitsProperty*)findProperty(GO_UNITS_PROPERTY_NAME_STR);
    if (hp->isEqual(GO_PROPERTY_VALUE_NORMALIZED_STR)) {
        for (int i = 0; i < a.size(); i += 2) {
            a[i] *= width;
            a[i + 1] *= height;
        }
        return a;
    } else if (hp->isEqual(GO_PROPERTY_VALUE_PIXELS_STR)
        || hp->isEqual(GO_PROPERTY_VALUE_POINTS_STR) || hp->isEqual(GO_PROPERTY_VALUE_INCHES_STR)
        || hp->isEqual(GO_PROPERTY_VALUE_CENTIMETERS_STR)) {
        bool points = hp->isEqual(GO_PROPERTY_VALUE_POINTS_STR);
        double absolutePixels = 0.;
        if (hp->isEqual(GO_PROPERTY_VALUE_INCHES_STR)) {
            absolutePixels = 96.;
        } else if (hp->isEqual(GO_PROPERTY_VALUE_CENTIMETERS_STR)) {
            absolutePixels = 96. / 2.54;
        }
        double scale[2];
        logicalToSurfaceScale(this, width, height, scale[0], scale[1]);
        for (size_t i = 0; i < a.size(); i++) {
            // The first pixel is at 1 in pixel units: the origin is shifted back to 0.
            const double origin = (!points && absolutePixels == 0. && i < 2) ? 1. : 0.;
            double value = a[i] - origin;
            if (points) {
                value = gc.pointsToPixels(a[i]);
            } else if (absolutePixels != 0.) {
                value = a[i] * absolutePixels;
            }
            a[i] = value * scale[i % 2];
        }
        return a;
    } else if (hp->isEqual(GO_PROPERTY_VALUE_CHARACTERS_STR)) {
        double scale[2];
        logicalToSurfaceScale(this, width, height, scale[0], scale[1]);
        for (size_t i = 0; i + 1 < a.size(); i += 2) {
            auto [x, y] = convertToPixels(hp->data(), a[i], a[i + 1], width, height);
            a[i] = x * scale[0];
            a[i + 1] = y * scale[1];
        }
        return a;
    } else {
        Error(L"Nelson:axes:invalidUnits", L"Units not supported:%s", hp->data());
    }
    return a;
}
//=============================================================================
std::vector<double>
GOAxis::unitsReinterpret(std::vector<double> a)
{
    double width = 0;
    double height = 0;
    graphicsParentSizeInPixels(this, getParentFigure(), width, height);
    GOUnitsProperty* hp = static_cast<GOUnitsProperty*>(findProperty(GO_UNITS_PROPERTY_NAME_STR));
    if (hp->isEqual(GO_PROPERTY_VALUE_NORMALIZED_STR)) {
        for (size_t i = 0; i < a.size(); i += 2) {
            a[i] *= width;
            a[i + 1] *= height;
        }
    } else if (hp->isEqual(GO_PROPERTY_VALUE_PIXELS_STR)) {
        // The first pixel is at 1 in pixel units: the origin is shifted back to 0.
        for (size_t i = 0; i < a.size() && i < 2; ++i) {
            a[i] -= 1.;
        }
        return a;
    } else if (hp->isEqual(GO_PROPERTY_VALUE_POINTS_STR)) {
        for (double& value : a) {
            value = pointsToPixels(value);
        }
        return a;
    } else if (hp->isEqual(GO_PROPERTY_VALUE_INCHES_STR)
        || hp->isEqual(GO_PROPERTY_VALUE_CENTIMETERS_STR)) {
        const double pixelsPerUnit = hp->isEqual(GO_PROPERTY_VALUE_INCHES_STR) ? 96. : 96. / 2.54;
        for (double& value : a) {
            value *= pixelsPerUnit;
        }
        return a;
    } else if (hp->isEqual(GO_PROPERTY_VALUE_CHARACTERS_STR)) {
        for (size_t i = 0; i + 1 < a.size(); i += 2) {
            auto [x, y] = convertToPixels(hp->data(), a[i], a[i + 1], width, height);
            a[i] = x;
            a[i + 1] = y;
        }
        return a;
    } else {
        Error(L"Nelson:axes:invalidUnits", L"Units not supported:%s", hp->data());
    }
    return a;
}
//=============================================================================
bool
GOAxis::is2D()
{
    double azimuth;
    double elevation;
    getView(azimuth, elevation);
    // a perspective camera looking straight down still shows the box in depth; a top view
    // turned by its azimuth or by an up vector set by hand is a 3-D view
    return std::fabs(elevation - 90.) < 1e-9 && std::fabs(std::remainder(azimuth, 360.)) < 1e-9
        && isAuto(GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR)
        && !stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR);
}
//=============================================================================
std::vector<double>
GOAxis::positionFramePixels(RenderInterface& gc, bool wholePixels)
{
    std::vector<double> box = getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR);
    if (box.size() >= 4 && (wholePixels || !renderedAs2D())) {
        box = { wholePixel(box[0]), wholePixel(box[1]), wholePixelLength(box[0], box[2]),
            wholePixelLength(box[1], box[3]) };
    }
    return box;
}
//=============================================================================
std::vector<double>
GOAxis::textFramePixels(RenderInterface& gc, bool wholePixels)
{
    std::vector<double> box = positionFramePixels(gc, wholePixels);
    const bool fixedAspect = !isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR)
        || !isAuto(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    if (box.size() >= 4 && (fixedAspect || !renderedAs2D())) {
        // the texts count from the box drawn, which a perspective, a fixed aspect or a
        // camera that does not frame the box keeps off the sides of the Position box
        const std::vector<double> drawn = drawnBoxPixels(gc);
        if (drawn.size() >= 4) {
            bool same = true;
            for (size_t k = 0; k < 4; ++k) {
                same = same && std::fabs(drawn[k] - box[k]) < 1e-6;
            }
            if (!same) {
                return drawn;
            }
        }
    }
    return box;
}
//=============================================================================
bool
GOAxis::renderedAs2D()
{
    // Like is2D(), but follows the actual camera when CameraPosition and CameraTarget are posed
    // manually. Setting those does not refresh View (azimuth/elevation), so an obliquely posed
    // camera can leave View at the default top-down [0 90]; is2D() would then report 2D and force
    // the orthographic, data-extent-coupled path for a genuine 3D perspective scene. is2D() stays
    // View-based because axis layout, ticks and labels key off the declared View. Projection, depth
    // sorting and camera transform use this function instead. A scene is 2D here only when the
    // camera looks straight down +z onto the xy-plane (the elevation == 90 case of is2D()).
    //
    // A manual CameraPosition alone also poses the camera: the automatic CameraTarget is the
    // centre of the data box (kept current by updateCamera), so the viewing direction is
    // target - position whether or not the target was set by hand. Only an automatic position
    // is derived from View, so only then does View describe the real camera.
    if (stringCheck(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR)) {
        GOThreeVectorProperty* cameraPositionVector = static_cast<GOThreeVectorProperty*>(
            findProperty(GO_CAMERA_POSITION_PROPERTY_NAME_STR));
        GOThreeVectorProperty* cameraTargetVector
            = static_cast<GOThreeVectorProperty*>(findProperty(GO_CAMERA_TARGET_PROPERTY_NAME_STR));
        std::vector<double> pos = cameraPositionVector->data();
        std::vector<double> tgt = cameraTargetVector->data();
        if (pos.size() >= 3 && tgt.size() >= 3) {
            double dx = pos[0] - tgt[0];
            double dy = pos[1] - tgt[1];
            double dz = pos[2] - tgt[2];
            double horizontal = std::sqrt(dx * dx + dy * dy);
            return dz > 0 && horizontal <= 1e-9 * std::fabs(dz)
                && !stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR);
        }
    }
    return is2D();
}
//=============================================================================
std::vector<double>
GOAxis::getAxisLimits()
{
    std::vector<double> lims;
    lims.reserve(6);
    double xLimMin;
    double xLimMax;
    computeAxisLimits(GO_X_LIM_PROPERTY_NAME_STR, 0, 1, xLimMin, xLimMax);
    GOLinearLogProperty* sp
        = static_cast<GOLinearLogProperty*>(findProperty(GO_X_SCALE_PROPERTY_NAME_STR));
    if (sp->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        lims.push_back(xLimMin);
        lims.push_back(xLimMax);
    } else {
        lims.push_back(tickLog(xLimMin));
        lims.push_back(tickLog(xLimMax));
    }
    double yLimMin;
    double yLimMax;
    computeAxisLimits(GO_Y_LIM_PROPERTY_NAME_STR, 2, 3, yLimMin, yLimMax);
    sp = static_cast<GOLinearLogProperty*>(findProperty(GO_Y_SCALE_PROPERTY_NAME_STR));
    if (sp->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        lims.push_back(yLimMin);
        lims.push_back(yLimMax);
    } else {
        lims.push_back(tickLog(yLimMin));
        lims.push_back(tickLog(yLimMax));
    }

    double zLimMin;
    double zLimMax;
    computeAxisLimits(GO_Z_LIM_PROPERTY_NAME_STR, 4, 5, zLimMin, zLimMax);
    sp = static_cast<GOLinearLogProperty*>(findProperty(GO_Z_SCALE_PROPERTY_NAME_STR));
    if (sp->isEqual(GO_PROPERTY_VALUE_LINEAR_STR)) {
        lims.push_back(zLimMin);
        lims.push_back(zLimMax);
    } else {
        lims.push_back(tickLog(zLimMin));
        lims.push_back(tickLog(zLimMax));
    }
    return lims;
}
//=============================================================================
bool
GOAxis::setupPerspectiveProjection(RenderInterface& gc, double zMappedMin, double zMappedMax,
    bool angleSpansWidth, const std::vector<double>& position, double stretch)
{
    double viewAngle = findScalarDoubleProperty(GO_CAMERA_VIEW_ANGLE_PROPERTY_NAME_STR);
    if (!std::isfinite(viewAngle) || viewAngle <= 0 || viewAngle >= 180) {
        viewAngle = DEFAULT_CAMERA_VIEW_ANGLE;
    }
    // View space looks down -z, so a point's distance from the camera is -zview:
    // the farthest data point is at -zMappedMin, the closest at -zMappedMax.
    double farDist = -zMappedMin;
    double nearDist = -zMappedMax;
    if (!std::isfinite(farDist) || farDist <= 0) {
        // Whole scene is at or behind the camera: keep the orthographic path.
        return false;
    }
    if (!std::isfinite(nearDist) || nearDist <= 0) {
        // Camera sits inside the data box: clamp the near plane in front of it.
        nearDist = farDist * 1e-3;
    }
    nearDist *= (1.0 - PROJECTION_CLIP_MARGIN);
    farDist *= (1.0 + PROJECTION_CLIP_MARGIN);
    if (nearDist < farDist * 1e-6) {
        nearDist = farDist * 1e-6;
    }
    if (!(farDist > nearDist)) {
        return false;
    }
    double aspect = (position.size() >= 4 && std::isfinite(position[3]) && position[3] > 0)
        ? position[2] / position[3]
        : 1.0;
    double tanHalfAngle = std::tan(viewAngle * M_PI / 360.0);
    // The automatic angle spans the limiting extent of the data box, which is the width when the
    // box is relatively wider than the viewport; the frustum is defined by its height, so convert
    // through the aspect. A manual angle is the vertical field of view.
    if (angleSpansWidth && isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)) {
        tanHalfAngle /= aspect;
    }
    double halfHeight = nearDist * tanHalfAngle;
    double halfWidth = halfHeight * aspect;
    if (stretch > 0 && std::isfinite(stretch)) {
        // the angle spans the height of the box; the width keeps the ratio of the box seen
        // orthographically, so the view stretches to the axes box
        tanHalfAngle = std::tan(viewAngle * M_PI / 360.0);
        halfHeight = nearDist * tanHalfAngle;
        halfWidth = nearDist * tanHalfAngle * stretch;
    }
    if (!std::isfinite(halfHeight) || halfHeight <= 0 || !std::isfinite(halfWidth)
        || halfWidth <= 0) {
        return false;
    }
    finishProjectionViewport(
        gc, position, -halfWidth, halfWidth, -halfHeight, halfHeight, nearDist, farDist, true);
    return true;
}
//=============================================================================
void
GOAxis::getView(double& azimuth, double& elevation)
{
    GOTwoVectorProperty* viewProperty
        = static_cast<GOTwoVectorProperty*>(findProperty(GO_VIEW_PROPERTY_NAME_STR));
    azimuth = viewProperty->data()[0];
    elevation = viewProperty->data()[1];
}
//=============================================================================
void
GOAxis::getNormalizedView(double& azimuth, double& elevation)
{
    GOTwoVectorProperty* viewProperty
        = static_cast<GOTwoVectorProperty*>(findProperty(GO_VIEW_PROPERTY_NAME_STR));
    azimuth = viewProperty->data()[0];
    elevation = viewProperty->data()[1];

    if (elevation > 180.0) {
        elevation -= 360.0;
    } else if (elevation < -180.0) {
        elevation += 360.0;
    }

    if (azimuth > 180.0) {
        azimuth -= 360.0;
    } else if (azimuth < -180.0) {
        azimuth += 360.0;
    }
}
//=============================================================================
void
GOAxis::setView(double azimuth, double elevation)
{
    GOTwoVectorProperty* viewProperty
        = static_cast<GOTwoVectorProperty*>(findProperty(GO_VIEW_PROPERTY_NAME_STR));
    viewProperty->value(azimuth, elevation);
    // flagged like a View set through set(): the next update sees the change
    viewProperty->setModified(true);
}
//=============================================================================
void
GOAxis::resetCameraModes()
{
    for (const wchar_t* mode :
        { GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR, GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR,
            GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR }) {
        setRestrictedStringDefault(mode, GO_PROPERTY_VALUE_AUTO_STR);
    }
    for (const wchar_t* name : { GO_CAMERA_POSITION_PROPERTY_NAME_STR,
             GO_CAMERA_TARGET_PROPERTY_NAME_STR, GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR }) {
        clearChanged(name);
    }
}
//=============================================================================
void
GOAxis::rotateCamera(
    double previousMouseX, double currentMouseX, double previousMouseY, double currentMouseY)
{
    GOTwoVectorProperty* viewProperty
        = static_cast<GOTwoVectorProperty*>(findProperty(GO_VIEW_PROPERTY_NAME_STR));
    double azimuth = viewProperty->data()[0];
    double elevation = viewProperty->data()[1];

    azimuth += (previousMouseX - currentMouseX);
    elevation += (currentMouseY - previousMouseY);
    setView(azimuth, elevation);
}
//=============================================================================
void
GOAxis::updateInteractionState()
{
    updateCamera();
    // The rulers of a 3D view change length with the view, and so do their automatic limits
    // and ticks.
    if (!is2D()) {
        recalculateTicks();
        handlePlotBoxFlags();
        // the room the decorations take moves with the view too
        if (fitPlotBoxToDecorations()) {
            recalculateTicks();
        }
        updateCamera();
    }
    // The title/subtitle carry a data-space Position that depends on the current view (2D top
    // branch vs oblique 3D branch). A view change reaches here without the full updateState()
    // layout, so the stored Position would still belong to the previous view and land inside the
    // box, off-center. Re-run the title layout so the immediate repaint uses a consistent Position.
    syncTitleTextLayout();
    // For the same reason, re-derive the x/y/z label Rotation and alignment from the new view.
    applyAutoAxisLabelOrientation(this);
    // A view turned 3D gives the ZLabel its size.
    syncAxisLabelTexts(this, AxisTextFontSync());
    // View stays flagged: the full update that follows moves the outside colorbars
    if (isAuto(GO_CAMERA_TARGET_MODE_PROPERTY_NAME_STR)) {
        clearChanged(GO_CAMERA_TARGET_PROPERTY_NAME_STR);
    }
    if (isAuto(GO_CAMERA_POSITION_MODE_PROPERTY_NAME_STR)) {
        clearChanged(GO_CAMERA_POSITION_PROPERTY_NAME_STR);
    }
    if (isAuto(GO_CAMERA_UP_VECTOR_MODE_PROPERTY_NAME_STR)) {
        clearChanged(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
    }
    if (isAuto(GO_CAMERA_VIEW_ANGLE_MODE_PROPERTY_NAME_STR)) {
        clearChanged(GO_CAMERA_VIEW_ANGLE_PROPERTY_NAME_STR);
    }
    GOFigure* fig = getParentFigure();
    if (fig) {
        fig->setRenderingStateInvalid(true);
        GOFigureHost* host = fig->getHost();
        if (!fig->isDrawLater() && host && !host->isHeadlessHost()) {
            fig->repaint();
        }
    }
}
//=============================================================================
// Mirrors an axes property onto its ruler. A categorical position axis stores
// its Limits/TickValues as a categorical (class) value; the numeric ruler must
// receive only the underlying numeric positions, so the categorical class value
// is never handed to the ruler's double-typed property (tick text is mirrored
// separately through TickLabels).
static void
copyRulerProperty(GOGenericProperty* sp, GOGenericProperty* dp)
{
    ArrayOf value = sp->get();
    if (value.isClassType()) {
        GOVectorProperty* srcVec = dynamic_cast<GOVectorProperty*>(sp);
        GOVectorProperty* dstVec = dynamic_cast<GOVectorProperty*>(dp);
        if (srcVec != nullptr && dstVec != nullptr) {
            dstVec->data(srcVec->data());
            return;
        }
    }
    dp->set(value);
}
//=============================================================================
bool
hasNoFinitePoint(const std::vector<double>& childLimits)
{
    // All-NaN data report inverted X, Y and Z ranges: such a child sets no limit.
    return childLimits.size() >= 6 && childLimits[0] > childLimits[1]
        && childLimits[2] > childLimits[3] && childLimits[4] > childLimits[5];
}
//=============================================================================
// A bar position edge sets the auto limit as is: only data edges snap to the ticks.
static void
collectBarPositionEdges(GraphicsObject* object, bool yRuler, double& lo, double& hi, int depth)
{
    auto* children = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children || depth > 8) {
        return;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (!child || excludedFromAutoLimits(child)) {
            continue;
        }
        if (child->isType(GO_PROPERTY_VALUE_BAR_STR)) {
            bool horizontal
                = child->stringCheck(GO_HORIZONTAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            std::vector<double> lims = child->getLimits();
            if (horizontal == yRuler && lims.size() >= 4) {
                lo = std::min(lo, lims[yRuler ? 2 : 0]);
                hi = std::max(hi, lims[yRuler ? 3 : 1]);
            }
        } else if (child->isType(GO_PROPERTY_VALUE_HGGROUP_STR)
            || child->isType(GO_PROPERTY_VALUE_HGTRANSFORM_STR)) {
            collectBarPositionEdges(child, yRuler, lo, hi, depth + 1);
        }
    }
}
//=============================================================================
static void
keepBarEdges(GOAxis* axis, bool yRuler, const std::vector<double>& dataLimits, double& start,
    double& stop, std::vector<double>& ticks, std::vector<std::wstring>& labels)
{
    double lo = std::numeric_limits<double>::infinity();
    double hi = -std::numeric_limits<double>::infinity();
    collectBarPositionEdges(axis, yRuler, lo, hi, 0);
    size_t k = yRuler ? 2 : 0;
    if (!std::isfinite(lo) || dataLimits.size() < k + 2) {
        return;
    }
    double tolerance = 1e-12 * std::max(1., std::fabs(dataLimits[k + 1] - dataLimits[k]));
    bool changed = false;
    if (std::fabs(lo - dataLimits[k]) <= tolerance && dataLimits[k] > start) {
        start = dataLimits[k];
        changed = true;
    }
    if (std::fabs(hi - dataLimits[k + 1]) <= tolerance && dataLimits[k + 1] < stop) {
        stop = dataLimits[k + 1];
        changed = true;
    }
    if (!changed) {
        return;
    }
    std::vector<double> keptTicks;
    std::vector<std::wstring> keptLabels;
    bool withLabels = labels.size() == ticks.size();
    for (size_t i = 0; i < ticks.size(); ++i) {
        if (ticks[i] >= start - tolerance && ticks[i] <= stop + tolerance) {
            keptTicks.push_back(ticks[i]);
            if (withLabels) {
                keptLabels.push_back(labels[i]);
            }
        }
    }
    ticks = keptTicks;
    if (withLabels) {
        labels = keptLabels;
    }
}
//=============================================================================
// Polar layout maps font points to pixels at a fixed 96 dpi, so the title and
// theta-label geometry matches the reference on any display. The on-screen
// pointsToPixels follows the display dpi (RenderHelpers), which would shift the
// layout on a screen that is not 96 dpi, while the figure box is a fixed pixel
// canvas; the axes layout manager converts points the same fixed way.
static double
polarPointsToPixels(double points)
{
    return points * 96.0 / 72.0;
}
//=============================================================================
// Gap from the disc to the box of a theta label: a fifth of the font size, plus up to 2 points
// as the font grows from 8 to 10 points (measured on the reference).
static double
polarThetaLabelGapPixels(double fontPoints)
{
    const double extra = std::min(
        POLAR_THETA_LABEL_GAP_MAX_POINTS, std::max(0., fontPoints - POLAR_THETA_LABEL_GAP_FROM));
    return polarPointsToPixels(POLAR_THETA_LABEL_GAP_FONT * fontPoints + extra);
}
//=============================================================================
// Data Y of a polar title bottom: 1.1 px plus 0.22 px per point of the font size of the axes
// above the box of the highest theta label (measured on the reference).
static double
polarTitleDataYPosition(GOAxis* axis, const std::vector<double>& limits, bool aboveSubtitle)
{
    double scale = polarPixelsPerDataUnit(axis, limits);
    if (!(scale > 0)) {
        double yRange = limits[3] - limits[2];
        return limits[3] + 0.06 * (std::isfinite(yRange) && yRange > 0 ? yRange : 1.0);
    }
    double topPixels = 0.0;
    double radius = polarDiscRadius(axis, limits);
    const TEXT_INTERPRETER_FORMAT format = static_cast<GOTextInterpreterProperty*>(
        axis->findProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR))
                                               ->getAsEnum();
    auto* children = static_cast<GOGObjectsProperty*>(
        axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children) {
        for (int64 handle : children->data()) {
            GraphicsObject* child = findGraphicsObject(handle, false);
            if (!isPolarThetaLabel(child, radius)
                || child->findStringProperty(GO_STRING_PROPERTY_NAME_STR).empty()) {
                continue;
            }
            std::vector<double> position
                = child->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
            const double fontPoints = fontSizeInPoints(child);
            if (position.size() < 2 || !std::isfinite(position[1]) || !std::isfinite(fontPoints)) {
                continue;
            }
            // the label is only read: its box is measured from its string and font
            const FontSpec font
                = makeGOFontSpec(child->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR), false,
                    fontPoints, child->findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR),
                    child->findStringProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR));
            double width = 0.;
            double lineAbove = 0.;
            polarLabelSize(child->findStringProperty(GO_STRING_PROPERTY_NAME_STR), format, font,
                width, lineAbove);
            if (child->stringCheck(
                    GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MIDDLE_STR)) {
                lineAbove *= 0.5;
            } else if (child->stringCheck(
                           GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR)) {
                lineAbove = 0.0;
            }
            double top = (position[1] - limits[3]) * scale + lineAbove;
            topPixels = std::max(topPixels, top);
        }
    }
    const double axisPoints = fontSizeInPoints(axis);
    double offsetPixels = topPixels + POLAR_TITLE_LABEL_GAP_BASE
        + POLAR_TITLE_LABEL_GAP_PER_POINT * (std::isfinite(axisPoints) ? axisPoints : 0.);
    if (aboveSubtitle) {
        GOText* subtitle = axisTextObject(axis, GO_SUBTITLE_PROPERTY_NAME_STR);
        double fontSize
            = fontSizeInPoints(subtitle ? static_cast<GraphicsObject*>(subtitle) : axis);
        // The title sits one subtitle line higher.
        offsetPixels += 1.3 * polarPointsToPixels(fontSize);
    }
    return limits[3] + offsetPixels / scale;
}
//=============================================================================
static double
polarDiscRadius(GOAxis* axis, const std::vector<double>& limits)
{
    std::vector<double> rLim(axis->findVectorDoubleProperty(GO_R_LIM_PROPERTY_NAME_STR));
    double radius = 0.;
    if (rLim.size() >= 2) {
        radius = std::max(std::fabs(rLim[0]), std::fabs(rLim[1]));
    }
    if ((radius <= 0 || !std::isfinite(radius)) && limits.size() >= 4) {
        radius = std::max(std::max(std::fabs(limits[0]), std::fabs(limits[1])),
            std::max(std::fabs(limits[2]), std::fabs(limits[3])));
    }
    return radius;
}
//=============================================================================
// Pixels per data unit; DataAspectRatio [1 1 1] makes it the same on both axes.
static double
polarPixelsPerDataUnit(GOAxis* axis, const std::vector<double>& limits)
{
    if (limits.size() < 4) {
        return 0.;
    }
    double xRange = limits[1] - limits[0];
    double yRange = limits[3] - limits[2];
    std::vector<double> box = axisPropertyVectorAsPixels(axis, GO_POSITION_PROPERTY_NAME_STR);
    if (box.size() < 4 || !(xRange > 0) || !(yRange > 0) || !(box[2] > 0) || !(box[3] > 0)) {
        return 0.;
    }
    return std::min(box[2] / xRange, box[3] / yRange);
}
//=============================================================================
static bool
isPolarGridText(GraphicsObject* object)
{
    return object && object->isType(GO_PROPERTY_VALUE_TEXT_STR)
        && object->findStringProperty(GO_TAG_PROPERTY_NAME_STR) == L"__nelson_polar_grid__";
}
//=============================================================================
// Radial labels lie inside the disc, theta labels outside it.
static bool
isPolarThetaLabel(GraphicsObject* object, double radius)
{
    if (!isPolarGridText(object) || !(radius > 0)) {
        return false;
    }
    std::vector<double> position = object->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    return position.size() >= 2 && std::hypot(position[0], position[1]) > radius * (1. + 1e-9);
}
//=============================================================================
// Grid labels use the axes font; theta labels sit a fixed pixel gap outside the disc.
static void
layoutPolarGridLabels(GOAxis* axis)
{
    auto* children = static_cast<GOGObjectsProperty*>(
        axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    std::vector<double> xLimits(axis->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR));
    std::vector<double> yLimits(axis->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR));
    if (xLimits.size() < 2 || yLimits.size() < 2) {
        return;
    }
    std::vector<double> limits = { xLimits[0], xLimits[1], yLimits[0], yLimits[1] };
    double radius = polarDiscRadius(axis, limits);
    double scale = polarPixelsPerDataUnit(axis, limits);
    double fontSize = fontSizeInPoints(axis);
    std::wstring fontName = axis->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    const std::wstring interpreter
        = axis->findStringProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR);
    double gapPixels = polarThetaLabelGapPixels(fontSize);
    // Labels near the vertical axis are centred, those near the horizontal one middled.
    const double centreLimit = std::sin(POLAR_LABEL_CENTRE_DEGREES * M_PI / 180.);
    const double middleLimit = std::sin(POLAR_LABEL_MIDDLE_DEGREES * M_PI / 180.) + 1e-9;
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (!isPolarGridText(child)) {
            continue;
        }
        GOText* text = static_cast<GOText*>(child);
        if (std::isfinite(fontSize)
            && text->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR) != fontSize) {
            text->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontSize);
            markTextFontChanged(text, GO_FONT_SIZE_PROPERTY_NAME_STR);
        }
        if (!fontName.empty()
            && text->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR) != fontName) {
            text->setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, fontName);
            markTextFontChanged(text, GO_FONT_NAME_PROPERTY_NAME_STR);
        }
        // the labels read their markup with the TickLabelInterpreter of the axes
        if (!interpreter.empty()
            && text->findStringProperty(GO_INTERPRETER_PROPERTY_NAME_STR) != interpreter) {
            text->setRestrictedStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR, interpreter);
            markTextFontChanged(text, GO_INTERPRETER_PROPERTY_NAME_STR);
        }
        std::vector<double> position
            = text->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (position.size() < 3 || !(scale > 0) || !std::isfinite(gapPixels)
            || !isPolarThetaLabel(text, radius)) {
            continue;
        }
        double angle = std::atan2(position[1], position[0]);
        double c = std::cos(angle);
        double s = std::sin(angle);
        double anchor = radius + gapPixels / scale;
        double x = anchor * c;
        double y = anchor * s;
        if (std::fabs(x - position[0]) > 1e-12 * anchor
            || std::fabs(y - position[1]) > 1e-12 * anchor) {
            text->setThreeVectorDefault(GO_POSITION_PROPERTY_NAME_STR, x, y, position[2]);
        }
        std::wstring horizontal = std::fabs(c) < centreLimit
            ? GO_PROPERTY_VALUE_CENTER_STR
            : (c > 0 ? GO_PROPERTY_VALUE_LEFT_STR : GO_PROPERTY_VALUE_RIGHT_STR);
        std::wstring vertical = std::fabs(s) <= middleLimit
            ? GO_PROPERTY_VALUE_MIDDLE_STR
            : (s > 0 ? GO_PROPERTY_VALUE_BOTTOM_STR : GO_PROPERTY_VALUE_TOP_STR);
        if (!text->stringCheck(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, horizontal)) {
            text->setRestrictedStringDefault(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, horizontal);
        }
        if (!text->stringCheck(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, vertical)) {
            text->setRestrictedStringDefault(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, vertical);
        }
    }
}
//=============================================================================
// Width and height of a theta label as its text draws it: a 'latex' or 'tex' block, or a line.
static void
polarLabelSize(const std::wstring& label, TEXT_INTERPRETER_FORMAT format, const FontSpec& font,
    double& width, double& height)
{
    TexBlockLayout layout;
    if (format == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP
        && latexTickLabelLayout(label, font, layout)) {
        width = layout.totalWidth;
        height = layout.topAbove + layout.botBelow;
        return;
    }
    if (format == TEXT_INTERPRETER_FORMAT::TEX_MARKUP && texUsesRunLayout(label)) {
        layout = buildTexBlockLayout(texToRuns(label), font);
        width = layout.totalWidth;
        height = layout.topAbove + layout.botBelow;
        return;
    }
    width = goLayoutTextWidth(tickLabelsAsDrawn(format, label), font);
    height = goLayoutLineHeight(font);
}
//=============================================================================
// Room [left bottom right top], in pixels, the theta labels take past the Position box: each
// sits a gap out of the disc, aligned away from it, its string measured in the font of the axes
// with its TickLabelInterpreter. The labels are only read: they may be drawn meanwhile.
static std::vector<double>
polarThetaLabelInsetPixels(GOAxis* axis, const FontSpec& font)
{
    std::vector<double> inset(4, 0.);
    const TEXT_INTERPRETER_FORMAT format = static_cast<GOTextInterpreterProperty*>(
        axis->findProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR))
                                               ->getAsEnum();
    auto* children = static_cast<GOGObjectsProperty*>(
        axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    std::vector<double> box = axisPropertyVectorAsPixels(axis, GO_POSITION_PROPERTY_NAME_STR);
    std::vector<double> xLimits(axis->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR));
    std::vector<double> yLimits(axis->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR));
    if (!children || box.size() < 4 || xLimits.size() < 2 || yLimits.size() < 2) {
        return inset;
    }
    std::vector<double> limits = { xLimits[0], xLimits[1], yLimits[0], yLimits[1] };
    const double radius = polarDiscRadius(axis, limits);
    const double scale = polarPixelsPerDataUnit(axis, limits);
    const double gap = polarThetaLabelGapPixels(fontSizeInPoints(axis));
    if (!(radius > 0.) || !(scale > 0.) || !std::isfinite(gap)) {
        return inset;
    }
    const double reach = radius * scale + gap;
    const double centreX = box[0] + box[2] / 2. - (limits[0] + limits[1]) / 2. * scale;
    const double centreY = box[1] + box[3] / 2. - (limits[2] + limits[3]) / 2. * scale;
    const double centreLimit = std::sin(POLAR_LABEL_CENTRE_DEGREES * M_PI / 180.);
    const double middleLimit = std::sin(POLAR_LABEL_MIDDLE_DEGREES * M_PI / 180.) + 1e-9;
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (!isPolarThetaLabel(child, radius)
            || child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)
            || child->findStringProperty(GO_STRING_PROPERTY_NAME_STR).empty()) {
            continue;
        }
        const std::vector<double> position
            = child->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (position.size() < 2) {
            continue;
        }
        double w = 0.;
        double h = 0.;
        polarLabelSize(child->findStringProperty(GO_STRING_PROPERTY_NAME_STR), format, font, w, h);
        const double angle = std::atan2(position[1], position[0]);
        const double c = std::cos(angle);
        const double s = std::sin(angle);
        const double x = centreX + reach * c;
        const double y = centreY + reach * s;
        const double left = std::fabs(c) < centreLimit ? x - w / 2. : (c > 0 ? x : x - w);
        const double bottom = std::fabs(s) <= middleLimit ? y - h / 2. : (s > 0 ? y : y - h);
        inset[0] = std::max(inset[0], box[0] - left);
        inset[1] = std::max(inset[1], box[1] - bottom);
        inset[2] = std::max(inset[2], left + w - (box[0] + box[2]));
        inset[3] = std::max(inset[3], bottom + h - (box[1] + box[3]));
    }
    return inset;
}
//=============================================================================
// Grid lines, ticks and labels that polarRefresh builds for a polar axes.
static bool
isPolarGridObject(GraphicsObject* object)
{
    return object && object->findProperty(GO_TAG_PROPERTY_NAME_STR, false)
        && object->findStringProperty(GO_TAG_PROPERTY_NAME_STR) == L"__nelson_polar_grid__";
}
//=============================================================================
// Handles of polar titles/subtitles that their hidden axes turned off.
static std::unordered_set<int64>&
polarTitlesHiddenByAxes()
{
    static std::unordered_set<int64> handles;
    return handles;
}
//=============================================================================
// Room above a polar box for the top theta label and the title stack, in pixels.
// The title takes 1.29 em, a subtitle 1.385 em more (measured on the reference).
static double
polarTitleTopMargin(GOAxis* axis, double boxWidth, double boxHeight)
{
    auto textPixels = [axis](const std::wstring& name) {
        GOText* text = axisTextObject(axis, name);
        if (!text || !axisTextHasString(axis, name)) {
            return 0.;
        }
        double pixels = polarPointsToPixels(fontSizeInPoints(text));
        return std::isfinite(pixels) ? pixels : 0.;
    };
    double titlePixels = textPixels(GO_TITLE_PROPERTY_NAME_STR);
    double subtitlePixels = textPixels(GO_SUBTITLE_PROPERTY_NAME_STR);
    double stack
        = titlePixels > 0. ? 1.29 * titlePixels + 1.385 * subtitlePixels : 1.29 * subtitlePixels;
    double fontPixels = polarPointsToPixels(fontSizeInPoints(axis));
    if (!std::isfinite(fontPixels)) {
        fontPixels = 0.;
    }
    double labelPixels
        = POLAR_THETA_LABEL_ROOM_BASE + POLAR_THETA_LABEL_ROOM_EM * fontPixels + 1.14 * fontPixels;
    // A disc limited by the box width leaves free room above it.
    double slack = std::max(0., (boxHeight - std::min(boxWidth, boxHeight)) * 0.5);
    return std::max(0., labelPixels + 0.55 + stack - slack);
}
//=============================================================================
static void
syncAxisLabelColors(GOAxis* axis)
{
    // An axis color always paints its label, even one colored by the user.
    const std::pair<const wchar_t*, const wchar_t*> labels[] = {
        { GO_X_LABEL_PROPERTY_NAME_STR, GO_X_COLOR_PROPERTY_NAME_STR },
        { GO_Y_LABEL_PROPERTY_NAME_STR, GO_Y_COLOR_PROPERTY_NAME_STR },
        { GO_Z_LABEL_PROPERTY_NAME_STR, GO_Z_COLOR_PROPERTY_NAME_STR },
    };
    for (const auto& entry : labels) {
        GOText* text = axisTextObject(axis, entry.first);
        if (!text || !axis->hasChanged(entry.second)) {
            continue;
        }
        std::vector<double> color = axis->findVectorDoubleProperty(entry.second);
        if (color.size() == 3) {
            text->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, color[0], color[1], color[2]);
        }
    }
}
//=============================================================================
static void
markAxisTextFontWritten(GOText* text, const std::wstring& name, const std::wstring& modeName)
{
    markTextFontChanged(text, name);
    if (!modeName.empty()) {
        text->setRestrictedStringDefault(modeName, GO_PROPERTY_VALUE_AUTO_STR);
        markTextFontChanged(text, modeName);
    }
}
//=============================================================================
static void
syncAxisTextFont(GOAxis* axis, GOText* text, const AxisTextFontSync& sync, double fontSize,
    const std::wstring& fontWeight)
{
    bool written = false;
    // The size is written in the text's own font units.
    std::wstring axisUnits = axis->findStringProperty(GO_FONT_UNITS_PROPERTY_NAME_STR);
    std::wstring textUnits = text->findStringProperty(GO_FONT_UNITS_PROPERTY_NAME_STR);
    if (axisUnits != textUnits && (sync.size || sync.autoSize)) {
        fontSize
            = convertFontSizeUnits(fontSize, axisUnits, textUnits, fontUnitsReferenceHeight(axis));
    }
    bool autoSize = sync.autoSize && text->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)
        && text->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR) != fontSize;
    if (sync.size || autoSize) {
        text->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontSize);
        markAxisTextFontWritten(
            text, GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
        written = true;
    }
    if (sync.weight || (sync.autoWeight && text->isAuto(GO_FONT_WEIGHT_MODE_PROPERTY_NAME_STR))) {
        text->setRestrictedStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, fontWeight);
        markAxisTextFontWritten(
            text, GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_FONT_WEIGHT_MODE_PROPERTY_NAME_STR);
        written = true;
    }
    if (sync.name) {
        text->setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR,
            axis->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
        markAxisTextFontWritten(
            text, GO_FONT_NAME_PROPERTY_NAME_STR, GO_FONT_NAME_MODE_PROPERTY_NAME_STR);
        written = true;
    }
    if (sync.angle) {
        text->setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR,
            axis->findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR));
        markAxisTextFontWritten(
            text, GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_FONT_ANGLE_MODE_PROPERTY_NAME_STR);
        written = true;
    }
    if (written) {
        // Apply it now; the written mode tells the text this is not a user value.
        text->updateState();
    }
}
//=============================================================================
static void
convertAxisFontUnits(GOAxis* axis)
{
    auto* units = static_cast<GOFontUnitsProperty*>(
        axis->findProperty(GO_FONT_UNITS_PROPERTY_NAME_STR, false));
    auto* size = dynamic_cast<GOFontSizeProperty*>(
        axis->findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR, false));
    if (!units || !size) {
        return;
    }
    std::wstring from = units->takePendingFrom();
    if (from.empty()) {
        return;
    }
    std::wstring to = units->data();
    double height = fontUnitsReferenceHeight(axis);
    // A FontSize given after FontUnits in the same set is already in the new units.
    if (size->getSetOrder() < units->getSetOrder()) {
        size->data(convertFontSizeUnits(size->data(), from, to, height));
    }
    bool is3D = !axis->is2D();
    for (const std::wstring& name :
        { GO_TITLE_PROPERTY_NAME_STR, GO_SUBTITLE_PROPERTY_NAME_STR, GO_X_LABEL_PROPERTY_NAME_STR,
            GO_Y_LABEL_PROPERTY_NAME_STR, GO_Z_LABEL_PROPERTY_NAME_STR }) {
        GOText* text = axisTextObject(axis, name);
        if (!text) {
            continue;
        }
        // Ruler labels keep points until the user sets their font units.
        bool rulerLabel = name == GO_X_LABEL_PROPERTY_NAME_STR
            || name == GO_Y_LABEL_PROPERTY_NAME_STR
            || (is3D && name == GO_Z_LABEL_PROPERTY_NAME_STR);
        if (rulerLabel && text->isAuto(GO_FONT_UNITS_MODE_PROPERTY_NAME_STR)) {
            continue;
        }
        // A title the user never reached does not exist yet for the reference: it keeps
        // points. The texts of a uiaxes are born with the units of their axes.
        bool isTitle = name == GO_TITLE_PROPERTY_NAME_STR || name == GO_SUBTITLE_PROPERTY_NAME_STR;
        bool uiAxes = axis->usesUiAxesLayout();
        if (isTitle && !uiAxes && !text->isReachedByUser()) {
            continue;
        }
        std::wstring textUnits = text->findStringProperty(GO_FONT_UNITS_PROPERTY_NAME_STR);
        double textSize = text->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
        double newSize = convertFontSizeUnits(textSize, textUnits, to, height);
        // No ruler sizes the z label of a 2D uiaxes: it has the size of the axes.
        if (uiAxes && !isTitle && !rulerLabel
            && text->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
            newSize = size->data();
        }
        text->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, newSize);
        text->setRestrictedStringDefault(GO_FONT_UNITS_PROPERTY_NAME_STR, to);
        // Marking the modes too keeps them as they are.
        markTextFontChanged(text, GO_FONT_SIZE_PROPERTY_NAME_STR);
        markTextFontChanged(text, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
        markTextFontChanged(text, GO_FONT_UNITS_PROPERTY_NAME_STR);
        markTextFontChanged(text, GO_FONT_UNITS_MODE_PROPERTY_NAME_STR);
        text->updateState();
    }
}
//=============================================================================

//=============================================================================
static double
autoFontSizeForBox(double baseFontSize, double widthPixels, double heightPixels)
{
    // The height counts as a 1.25x wider box; the smaller side drives the shrink.
    double size = std::min(widthPixels, heightPixels * AUTO_FONT_HEIGHT_TO_WIDTH);
    double ratio = (size - AUTO_FONT_MIN_WIDTH) / (AUTO_FONT_FULL_WIDTH - AUTO_FONT_MIN_WIDTH);
    ratio = std::clamp(ratio, 0.0, 1.0);
    double scale = AUTO_FONT_MIN_SCALE + (1.0 - AUTO_FONT_MIN_SCALE) * ratio;
    // Rounded to the nearest half point.
    return std::round(baseFontSize * scale * 2.0) / 2.0;
}
//=============================================================================
double
GOAxis::autoFontSizeForOuterBox(double baseFontSize, double outerWidth, double outerHeight)
{
    return autoFontSizeForBox(
        baseFontSize, DEFAULT_PLOT_BOX_WIDTH * outerWidth, DEFAULT_PLOT_BOX_HEIGHT * outerHeight);
}
//=============================================================================
double
GOAxis::autoFontSizeForPlotBox(double baseFontSize, double boxWidth, double boxHeight)
{
    return autoFontSizeForBox(baseFontSize, boxWidth, boxHeight);
}
//=============================================================================
static void
followAutoFontSize(GOAxis* axis, double previousFontSize, double fontSize)
{
    // Title and labels still sized from the previous axes size follow the new one.
    const std::pair<const wchar_t*, const wchar_t*> texts[] = {
        { GO_TITLE_PROPERTY_NAME_STR, GO_TITLE_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR },
        { GO_SUBTITLE_PROPERTY_NAME_STR, GO_TITLE_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR },
        { GO_X_LABEL_PROPERTY_NAME_STR, GO_LABEL_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR },
        { GO_Y_LABEL_PROPERTY_NAME_STR, GO_LABEL_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR },
        { GO_Z_LABEL_PROPERTY_NAME_STR, GO_LABEL_FONT_SIZE_MULTIPLIER_PROPERTY_NAME_STR },
    };
    for (const auto& entry : texts) {
        GOText* text = axisTextObject(axis, entry.first);
        if (!text || !text->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
            continue;
        }
        double multiplier = axis->findScalarDoubleProperty(entry.second);
        double current = text->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
        if (std::fabs(current - previousFontSize * multiplier) > 1e-9) {
            continue;
        }
        text->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontSize * multiplier);
        markAxisTextFontWritten(
            text, GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
        text->updateState();
    }
}
//=============================================================================
bool
GOAxis::applyAutoFontSize()
{
    // uiaxes keep their size whatever the box.
    if (usesUiAxesLayout() || !isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)
        || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)
        || !stringCheck(GO_FONT_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POINTS_STR)) {
        return false;
    }
    // The auto size starts from the user default (container or root) or the factory size.
    double baseFontSize = AXES_FACTORY_FONT_SIZE;
    ArrayOf userDefault;
    if (!isPolarAxes() && findUserDefaultFor(this, GO_FONT_SIZE_PROPERTY_NAME_STR, userDefault)
        && userDefault.isNumeric() && userDefault.isScalar()) {
        double value = userDefault.asDoubleScalar();
        if (std::isfinite(value) && value > 0) {
            baseFontSize = value;
        }
    }
    double fontSize = plotBoxAutoFontSize(baseFontSize);
    double previousFontSize = findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    if (fontSize <= 0 || fontSize == previousFontSize) {
        return false;
    }
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontSize);
    followAutoFontSize(this, previousFontSize, fontSize);
    return true;
}
//=============================================================================
double
GOAxis::plotBoxAutoFontSize(double baseFontSize)
{
    std::vector<double> box = getPropertyVectorAsPixels(GO_POSITION_PROPERTY_NAME_STR);
    if (box.size() < 4 || !std::isfinite(box[2]) || !std::isfinite(box[3])) {
        return 0.0;
    }
    // A subplot grid cell or an outer box counts as the default plot box inside it.
    std::vector<double> grid = findVectorDoubleProperty(GO_SUBPLOT_GRID_INTERNAL_PROPERTY_NAME_STR);
    if (grid.size() == 2 && grid[0] >= 1 && grid[1] >= 1) {
        double parentWidth = 0;
        double parentHeight = 0;
        graphicsParentSizeInPixels(this, getParentFigure(), parentWidth, parentHeight);
        box[2] = DEFAULT_PLOT_BOX_WIDTH * parentWidth / grid[1];
        box[3] = DEFAULT_PLOT_BOX_HEIGHT * parentHeight / grid[0];
    } else if (stringCheck(
                   GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR)) {
        // Room taken by outside legends and colorbars does not count.
        std::vector<double> outer;
        if (axesLayoutBaseOuterPosition(this, outer)) {
            outer = layoutUnitsToPixels(outer);
        } else {
            outer = getPropertyVectorAsPixels(GO_OUTER_POSITION_PROPERTY_NAME_STR);
        }
        if (outer.size() >= 4 && std::isfinite(outer[2]) && std::isfinite(outer[3])) {
            box[2] = DEFAULT_PLOT_BOX_WIDTH * outer[2];
            box[3] = DEFAULT_PLOT_BOX_HEIGHT * outer[3];
        }
    }
    return autoFontSizeForBox(baseFontSize, box[2], box[3]);
}
//=============================================================================
std::vector<double>
GOAxis::getPropertyVectorAsPixels(const std::wstring& name)
{
    GOFourVectorProperty* hp = static_cast<GOFourVectorProperty*>(findProperty(name));
    return (unitsReinterpret(hp->data()));
}
//=============================================================================
// The room an outside colorbar takes depends on a 2-D or 3-D view, and its ruler on
// the color scale; a hidden figure is never painted: its colorbars follow here.
static void
updatePeerColorBars(GOAxis* axis)
{
    int64 holderHandle = HANDLE_UNASSIGNED_OBJECT;
    GraphicsObject* holder = axesDecorationHolder(axis, holderHandle);
    auto* children = holder ? dynamic_cast<GOGObjectsProperty*>(
                                  holder->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false))
                            : nullptr;
    if (!children) {
        return;
    }
    const int64 axisHandle = findGraphicsObjectHandle(axis);
    const std::vector<int64> handles(children->data());
    for (int64 handle : handles) {
        auto* colorBar = dynamic_cast<GOColorBar*>(findGraphicsObject(handle, false));
        if (colorBar && colorBar->getPeerAxesHandle() == axisHandle) {
            colorBar->updateState();
        }
    }
}
//=============================================================================
// Seconds in one unit of a duration axis: 'y' (365.2425 days), 'd', 'h', 'm', else 's'.
static double
durationSecondsPerUnit(const std::wstring& unit)
{
    if (unit == L"y") {
        return 365.2425 * 86400.0;
    }
    if (unit == L"d") {
        return 86400.0;
    }
    if (unit == L"h") {
        return 3600.0;
    }
    if (unit == L"m") {
        return 60.0;
    }
    return 1.0;
}
//=============================================================================
// Automatic limits of a duration ruler: the data range, 2.5 % of it past each end.
static void
padDurationLimits(double low, double high, double& start, double& stop)
{
    const double span = high - low;
    if (!std::isfinite(span) || span <= 0) {
        return;
    }
    start = low - 0.025 * span;
    stop = high + 0.025 * span;
}
//=============================================================================
// Automatic limits of a categorical ruler: the data range, half a category past each end;
// data on a single category spans the category and one on each side.
static void
padCategoricalLimits(double low, double high, double& start, double& stop)
{
    if (!std::isfinite(low) || !std::isfinite(high) || high < low) {
        return;
    }
    const double margin = high > low ? 0.5 : 1.5;
    start = low - margin;
    stop = high + margin;
}
//=============================================================================
static void
trimBarMargins(GOAxis* axis, bool yRuler, double& low, double& high)
{
    double limitLow = std::numeric_limits<double>::infinity();
    double limitHigh = -std::numeric_limits<double>::infinity();
    double edgeLow = limitLow;
    double edgeHigh = limitHigh;
    collectBarEdges(axis, yRuler, limitLow, limitHigh, edgeLow, edgeHigh, 0);
    const double tolerance = 1e-12 * std::max(1., std::fabs(high - low));
    if (std::isfinite(limitLow) && std::fabs(limitLow - low) <= tolerance) {
        low = edgeLow;
    }
    if (std::isfinite(limitHigh) && std::fabs(limitHigh - high) <= tolerance) {
        high = edgeHigh;
    }
}
//=============================================================================
static void
collectBarEdges(GraphicsObject* object, bool yRuler, double& limitLow, double& limitHigh,
    double& edgeLow, double& edgeHigh, int depth)
{
    auto* children = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children || depth > 8) {
        return;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (!child || excludedFromAutoLimits(child)) {
            continue;
        }
        if (child->isType(GO_PROPERTY_VALUE_BAR_STR)) {
            bool horizontal
                = child->stringCheck(GO_HORIZONTAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            std::vector<double> lims = child->getLimits();
            if (horizontal == yRuler && lims.size() >= 4) {
                const double margin = static_cast<GOBar*>(child)->positionMargin();
                const size_t k = yRuler ? 2 : 0;
                limitLow = std::min(limitLow, lims[k]);
                limitHigh = std::max(limitHigh, lims[k + 1]);
                edgeLow = std::min(edgeLow, lims[k] + margin);
                edgeHigh = std::max(edgeHigh, lims[k + 1] - margin);
            }
        } else if (child->isType(GO_PROPERTY_VALUE_HGGROUP_STR)
            || child->isType(GO_PROPERTY_VALUE_HGTRANSFORM_STR)) {
            collectBarEdges(child, yRuler, limitLow, limitHigh, edgeLow, edgeHigh, depth + 1);
        }
    }
}
//=============================================================================
// Unit shown at the end of a duration ruler with a one-unit format ('' otherwise).
static std::wstring
durationUnitLabel(const std::wstring& scaleKind, const std::wstring& format)
{
    if (scaleKind != GO_PROPERTY_VALUE_DURATION_STR) {
        return L"";
    }
    if (format == L"s") {
        return L"sec";
    }
    if (format == L"m") {
        return L"min";
    }
    if (format == L"h") {
        return L"hr";
    }
    if (format == L"d") {
        return L"days";
    }
    if (format == L"y") {
        return L"yrs";
    }
    return L"";
}
//=============================================================================
static int
rulerAxisIndex(int axisKind)
{
    return (axisKind == RULER_AXIS_X) ? 0 : ((axisKind == RULER_AXIS_Z) ? 2 : 1);
}
//=============================================================================
static const wchar_t*
rulerScaleKindProperty(int axisKind)
{
    static const wchar_t* const scaleKinds[3] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    return scaleKinds[rulerAxisIndex(axisKind)];
}
//=============================================================================
//=============================================================================
static wstringVector
axisCategoryNames(GOAxis* axis, const wchar_t* tickProperty)
{
    // an axis holding a categorical tick value shows categories
    GOCategoricalVectorProperty* ticks
        = dynamic_cast<GOCategoricalVectorProperty*>(axis->findProperty(tickProperty, false));
    return ticks && ticks->hasCategoricalValue() ? ticks->categoryNames() : wstringVector();
}
//=============================================================================
static std::vector<double>
categoryCodes(size_t count)
{
    std::vector<double> codes(count);
    for (size_t k = 0; k < count; ++k) {
        codes[k] = static_cast<double>(k + 1);
    }
    return codes;
}
//=============================================================================
static wstringVector
categoryLabels(const wstringVector& categories, const std::vector<double>& ticks)
{
    // a tick at code k shows the name of category k
    wstringVector labels;
    labels.reserve(ticks.size());
    for (double tick : ticks) {
        const double code = std::round(tick);
        labels.push_back(code >= 1 && code <= static_cast<double>(categories.size())
                    && std::fabs(tick - code) < 1e-9
                ? categories[static_cast<size_t>(code) - 1]
                : std::wstring());
    }
    return labels;
}
//=============================================================================
static size_t
seriesCycleColorCount(GraphicsObject* axis)
{
    return std::max<size_t>(
        axis->findVectorDoubleProperty(GO_COLOR_ORDER_PROPERTY_NAME_STR).size() / 3, 1);
}
//=============================================================================
static size_t
seriesCycleStyleCount(GraphicsObject* axis)
{
    return std::max<size_t>(
        axis->findStringVectorProperty(GO_LINE_STYLE_ORDER_PROPERTY_NAME_STR).size(), 1);
}
//=============================================================================
static double
seriesCycleIndex(GraphicsObject* axis, const wchar_t* name)
{
    return static_cast<GOScalarPositiveIntegerValueProperty*>(axis->findProperty(name))->data();
}
//=============================================================================
// position of an index in a cycle of count entries: 1..count
static size_t
seriesCycleSlot(double index, size_t count)
{
    const auto value = static_cast<long long>(std::floor(index));
    if (value < 1) {
        return 1;
    }
    return static_cast<size_t>((value - 1) % static_cast<long long>(count)) + 1;
}
//=============================================================================
double
GOAxis::nextSeriesIndex()
{
    if (m_seriesCycleManual) {
        return 0.;
    }
    const size_t colors = seriesCycleColorCount(this);
    const size_t styles = seriesCycleStyleCount(this);
    const size_t color
        = seriesCycleSlot(seriesCycleIndex(this, GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR), colors);
    const double styleIndex = seriesCycleIndex(this, GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR);
    const std::wstring method = findStringProperty(GO_LINE_STYLE_CYCLING_METHOD_PROPERTY_NAME_STR);
    if (method == L"beforecolor") {
        return static_cast<double>((color - 1) * styles + seriesCycleSlot(styleIndex, styles));
    }
    if (method == L"withcolor") {
        // first index showing both the color and the line style
        const size_t style = seriesCycleSlot(styleIndex, styles);
        for (size_t k = 1; k <= colors * styles; ++k) {
            if ((k - 1) % colors + 1 == color && (k - 1) % styles + 1 == style) {
                return static_cast<double>(k);
            }
        }
        return 1.;
    }
    // aftercolor: the line style index keeps counting the rounds of colors
    const double rounds = std::max(std::floor(styleIndex), 1.) - 1.;
    return rounds * static_cast<double>(colors) + static_cast<double>(color);
}
//=============================================================================
void
GOAxis::refreshNextSeriesIndex()
{
    auto* next = dynamic_cast<GOScalarProperty*>(
        findProperty(GO_NEXT_SERIES_INDEX_PROPERTY_NAME_STR, false));
    if (next != nullptr) {
        next->data(nextSeriesIndex());
        next->clearModified();
    }
}
//=============================================================================
void
GOAxis::setSeriesCycleIndices(double colorIndex, double styleIndex)
{
    // the cycle moves on by itself: the indices are not a user choice
    setScalarPositiveIntegerValueDefault(GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR, colorIndex);
    setScalarPositiveIntegerValueDefault(GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR, styleIndex);
    clearChanged(GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR);
    clearChanged(GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR);
    refreshNextSeriesIndex();
}
//=============================================================================
double
GOAxis::claimSeriesIndex()
{
    const double seriesIndex = nextSeriesIndex();
    const double colorIndex = seriesCycleIndex(this, GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR);
    const double styleIndex = seriesCycleIndex(this, GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR);
    m_pendingSeriesClaims.push_back({ seriesIndex, colorIndex, styleIndex });
    const size_t colors = seriesCycleColorCount(this);
    const size_t styles = seriesCycleStyleCount(this);
    size_t color = seriesCycleSlot(colorIndex, colors);
    double nextStyle = styleIndex;
    const std::wstring method = findStringProperty(GO_LINE_STYLE_CYCLING_METHOD_PROPERTY_NAME_STR);
    if (method == L"beforecolor") {
        const size_t style = seriesCycleSlot(styleIndex, styles);
        if (style >= styles) {
            nextStyle = 1.;
            color = color % colors + 1;
        } else {
            nextStyle = static_cast<double>(style + 1);
        }
    } else if (method == L"withcolor") {
        nextStyle = static_cast<double>(seriesCycleSlot(styleIndex, styles) % styles + 1);
        color = color % colors + 1;
    } else if (color >= colors) {
        color = 1;
        nextStyle = std::max(std::floor(styleIndex), 1.) + 1.;
    } else {
        color = color + 1;
    }
    setSeriesCycleIndices(static_cast<double>(color), nextStyle);
    return seriesIndex;
}
//=============================================================================
void
GOAxis::assignSeriesIndex(GraphicsObject* series)
{
    GOGenericProperty* property = series->findProperty(GO_SERIES_INDEX_PROPERTY_NAME_STR, false);
    if (property == nullptr) {
        return;
    }
    if (property->isModified()) {
        // given by the caller: a color reserved for this series is not used
        if (!m_pendingSeriesClaims.empty()) {
            const SeriesClaim claim = m_pendingSeriesClaims.front();
            m_pendingSeriesClaims.pop_front();
            setSeriesCycleIndices(claim.colorIndex, claim.styleIndex);
        }
        return;
    }
    double seriesIndex = 0.;
    if (!m_pendingSeriesClaims.empty()) {
        seriesIndex = m_pendingSeriesClaims.front().seriesIndex;
        m_pendingSeriesClaims.pop_front();
    } else {
        seriesIndex = claimSeriesIndex();
        m_pendingSeriesClaims.pop_back();
    }
    if (auto* typed = dynamic_cast<GOSeriesIndexProperty*>(property)) {
        typed->setValue(seriesIndex);
    } else {
        property->set(ArrayOf::doubleScalar(seriesIndex));
    }
    property->clearModified();
}
//=============================================================================
std::vector<double>
GOAxis::colorOrderColor(double seriesIndex)
{
    const std::vector<double> colorOrder
        = findVectorDoubleProperty(GO_COLOR_ORDER_PROPERTY_NAME_STR);
    const size_t rows = colorOrder.size() / 3;
    if (rows == 0 || !std::isfinite(seriesIndex) || seriesIndex < 1) {
        return {};
    }
    const size_t row = (static_cast<size_t>(seriesIndex) - 1) % rows;
    return { colorOrder[row * 3], colorOrder[row * 3 + 1], colorOrder[row * 3 + 2] };
}
//=============================================================================
void
GOAxis::resetSeriesCycle(double colorIndex)
{
    m_pendingSeriesClaims.clear();
    m_seriesCycleManual = false;
    setSeriesCycleIndices(colorIndex, 1.);
}
//=============================================================================
bool
GOAxis::takesSeriesIndex(GraphicsObject* object)
{
    // text, patch, rectangle, constant lines and animated lines keep no place in the cycle
    static const std::unordered_set<std::wstring> seriesTypes
        = { GO_PROPERTY_VALUE_LINE_STR, GO_PROPERTY_VALUE_SCATTER_STR, GO_PROPERTY_VALUE_BAR_STR,
              GO_PROPERTY_VALUE_AREA_STR, GO_PROPERTY_VALUE_STEM_STR, GO_PROPERTY_VALUE_STAIR_STR,
              GO_PROPERTY_VALUE_HISTOGRAM_STR, GO_PROPERTY_VALUE_HISTOGRAM2_STR,
              GO_PROPERTY_VALUE_ERRORBAR_STR, GO_PROPERTY_VALUE_QUIVER_STR,
              GO_PROPERTY_VALUE_FUNCTION_LINE_STR, GO_PROPERTY_VALUE_IMPLICIT_FUNCTION_LINE_STR,
              GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_LINE_STR, GO_PROPERTY_VALUE_VIOLIN_PLOT_STR,
              L"bubblechart", L"boxchart", L"swarmchart", L"polarhistogram" };
    // hidden handles are the decorations drawn by the charts themselves (polar grid...)
    return object != nullptr && seriesTypes.count(object->getType()) > 0
        && !object->stringCheck(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
static bool
axisHasFunctionPlot(GOAxis* axis)
{
    return objectTreeContainsType(axis, GO_PROPERTY_VALUE_FUNCTION_LINE_STR)
        || objectTreeContainsType(axis, GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_LINE_STR)
        || objectTreeContainsType(axis, GO_PROPERTY_VALUE_IMPLICIT_FUNCTION_LINE_STR)
        || objectTreeContainsType(axis, GO_PROPERTY_VALUE_FUNCTION_SURFACE_STR)
        || objectTreeContainsType(axis, GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR);
}
//=============================================================================
static bool
isColorMappedObject(GraphicsObject* object)
{
    if (object->isType(GO_PROPERTY_VALUE_SURFACE_STR)
        || object->isType(GO_PROPERTY_VALUE_FUNCTION_SURFACE_STR)
        || object->isType(GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR)
        || object->isType(GO_PROPERTY_VALUE_PATCH_STR)) {
        return true;
    }
    return object->isType(GO_PROPERTY_VALUE_IMAGE_STR)
        && object->stringCheck(GO_C_DATA_MAPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_SCALED_STR);
}
//=============================================================================
static void
snapFunctionPlotLimits(double& low, double& high)
{
    if (!std::isfinite(low) || !std::isfinite(high) || !(high > low)) {
        return;
    }
    // aligned on the power of ten below the extent, an end within 1 % of the aligned
    // extent moves to the aligned value
    double unit = std::pow(10., std::floor(std::log10(high - low)));
    double lowAligned = std::floor(low / unit) * unit;
    double highAligned = std::ceil(high / unit) * unit;
    double tolerance = 0.01 * (highAligned - lowAligned);
    if (low - lowAligned < tolerance) {
        low = lowAligned;
    }
    if (highAligned - high < tolerance) {
        high = highAligned;
    }
}
//=============================================================================
// Lowest value drawn along the ruler (0 x, 1 y, 2 z) by the objects under object: their
// data as given (the data limits stop at manual limits), the data a histogram bins along it.
static void
lowestRulerData(GraphicsObject* object, int index, double& lowest, int depth)
{
    if (!object || depth > 32) {
        return;
    }
    ArrayOf data;
    if (object->getType() == GO_PROPERTY_VALUE_HISTOGRAM_STR) {
        const bool horizontal = object->findStringProperty(GO_ORIENTATION_PROPERTY_NAME_STR)
            == GO_PROPERTY_VALUE_HORIZONTAL_STR;
        if ((horizontal ? 1 : 0) == index) {
            data = object->findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
        }
    } else if (depth > 0) {
        const wchar_t* dataNames[3] = { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR,
            GO_Z_DATA_PROPERTY_NAME_STR };
        GOGenericProperty* property = object->findProperty(dataNames[index], false);
        if (property != nullptr) {
            data = property->get();
        }
    }
    if (!data.isEmpty() && (data.isNumeric() || data.isLogical()) && !data.isSparse()) {
        data.promoteType(NLS_DOUBLE);
        const auto* values = static_cast<const double*>(data.dataPointer());
        for (indexType k = 0; k < data.elementCount(); ++k) {
            if (std::isfinite(values[k]) && !(values[k] >= lowest)) {
                lowest = values[k];
            }
        }
    }
    if (object->getType() == GO_PROPERTY_VALUE_HISTOGRAM_STR) {
        return;
    }
    auto* children = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    for (int64 handle : children->data()) {
        if (handle >= HANDLE_OFFSET_OBJECT) {
            lowestRulerData(findGraphicsObject(handle, false), index, lowest, depth + 1);
        }
    }
}
//=============================================================================
static double
datetimeDayOrigin(GraphicsObject* axis, int index, const std::vector<double>& dataLimits)
{
    double lowest = std::nan("");
    // the walk over the data is only for a datetime ruler
    if (index < 0 || index > 2
        || !axis->stringCheck(
            rulerScaleKindProperty(
                index == 0 ? RULER_AXIS_X : (index == 1 ? RULER_AXIS_Y : RULER_AXIS_Z)),
            GO_PROPERTY_VALUE_DATETIME_STR)) {
        return lowest;
    }
    lowestRulerData(axis, index, lowest, 0);
    if (std::isfinite(lowest)) {
        return lowest;
    }
    const size_t position = static_cast<size_t>(2 * index);
    if (position < dataLimits.size() && std::isfinite(dataLimits[position])) {
        return dataLimits[position];
    }
    return std::nan("");
}
//=============================================================================
// A tick label as it is drawn: the 'tex' and 'latex' markup turned into Unicode text.
static std::wstring
tickLabelsAsDrawn(TEXT_INTERPRETER_FORMAT format, const std::wstring& label)
{
    if (format == TEXT_INTERPRETER_FORMAT::TEX_MARKUP) {
        return texToUnicode(label);
    }
    if (format == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP) {
        return latexToUnicode(label);
    }
    return label;
}
//=============================================================================
// A 'latex' tick label set as math in the font size of the ruler: false when it is empty,
// holds several lines or does not read, then drawn as text.
static bool
latexTickLabelLayout(const std::wstring& label, const FontSpec& font, TexBlockLayout& layout)
{
    return !label.empty() && label.find(L'\n') == std::wstring::npos
        && buildLatexBlockLayout(label, font, layout);
}
//=============================================================================
static std::vector<std::wstring>
tickLabelsAsDrawn(TEXT_INTERPRETER_FORMAT format, const std::vector<std::wstring>& labels)
{
    if (format == TEXT_INTERPRETER_FORMAT::TEX_MARKUP) {
        return texToUnicode(labels);
    }
    if (format == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP) {
        return latexToUnicode(labels);
    }
    return labels;
}
//=============================================================================
// The labels of the ticks within the limits, the label of a tick being the one of its index.
static std::vector<std::wstring>
labelsOfVisibleTicks(const std::vector<double>& ticks, double lowerLimit, double upperLimit,
    bool logarithmic, const std::vector<std::wstring>& labels)
{
    if (labels.empty()) {
        return labels;
    }
    std::vector<std::wstring> shown;
    shown.reserve(ticks.size());
    for (size_t k = 0; k < ticks.size(); ++k) {
        if (!getVisibleTicks({ ticks[k] }, lowerLimit, upperLimit, logarithmic).empty()) {
            shown.push_back(labels[k % labels.size()]);
        }
    }
    return shown;
}
//=============================================================================
// Widest r and theta tick labels of a polar axes and the height of a label line, in pixels.
static void
polarTickLabelExtents(GOAxis* axis, const FontSpec& font, double radius, double& rWidest,
    double& thetaWidest, double& height)
{
    const TEXT_INTERPRETER_FORMAT format = static_cast<GOTextInterpreterProperty*>(
        axis->findProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR))
                                               ->getAsEnum();
    height = goLayoutLineHeight(font);
    auto* children = static_cast<GOGObjectsProperty*>(
        axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (!isPolarGridText(child)
            || child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            continue;
        }
        const std::wstring label = child->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
        if (label.empty()) {
            continue;
        }
        double w = 0.;
        double h = 0.;
        polarLabelSize(label, format, font, w, h);
        if (isPolarThetaLabel(child, radius)) {
            thetaWidest = std::max(thetaWidest, w);
        } else {
            rWidest = std::max(rWidest, w);
        }
    }
}
//=============================================================================
// Screen angle, in degrees counterclockwise from the right, of a theta value in degrees.
static double
polarScreenDegrees(GOAxis* axis, double thetaDegrees)
{
    double zero = 0.;
    if (polarPropertyIs(
            axis, GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR)) {
        zero = 90.;
    } else if (polarPropertyIs(
                   axis, GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR)) {
        zero = 180.;
    } else if (polarPropertyIs(
                   axis, GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR)) {
        zero = 270.;
    }
    const double sign
        = polarPropertyIs(axis, GO_THETA_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CLOCKWISE_STR)
        ? -1.
        : 1.;
    return zero + sign * thetaDegrees;
}
//=============================================================================
// False when the axes does not have the property: a polar plain axes lacks the grid ones.
static bool
polarPropertyIs(GOAxis* axis, const std::wstring& name, const std::wstring& value)
{
    return axis->findProperty(name, false) != nullptr && axis->stringCheck(name, value);
}
//=============================================================================
// Places a ruler label of a polar axes at an offset in pixels from the centre of the disc,
// unless its position or rotation was given.
static void
placePolarRulerLabel(GOAxis* axis, const std::wstring& labelName, double xPixels, double yPixels,
    double scale, double rotation, const std::wstring& verticalAlignment)
{
    GOText* text = axisTextObject(axis, labelName);
    if (!text) {
        return;
    }
    if (text->isAuto(GO_ROTATION_MODE_PROPERTY_NAME_STR)
        && text->findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR) != rotation) {
        text->setScalarDoubleDefault(GO_ROTATION_PROPERTY_NAME_STR, rotation);
    }
    if (!text->isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    text->setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR);
    const std::vector<double> position
        = text->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    const double x = xPixels / scale;
    const double y = yPixels / scale;
    if (position.size() < 3 || position[0] != x || position[1] != y || position[2] != 0.) {
        text->setThreeVectorDefault(GO_POSITION_PROPERTY_NAME_STR, x, y, 0.);
    }
    if (!text->stringCheck(
            GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR)) {
        text->setRestrictedStringDefault(
            GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR);
    }
    if (!text->stringCheck(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, verticalAlignment)) {
        text->setRestrictedStringDefault(
            GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, verticalAlignment);
    }
}
//=============================================================================
// Only scaled transparency data sets ALim; a scatter uses it only when an alpha is 'flat'.
static void
leaveOutUnscaledAlpha(GraphicsObject* child, std::vector<double>& limits)
{
    if (limits.size() < 10) {
        return;
    }
    bool counts = false;
    if (child->haveProperty(GO_ALPHA_DATA_MAPPING_PROPERTY_NAME_STR)
        && child->stringCheck(
            GO_ALPHA_DATA_MAPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_SCALED_STR)) {
        const std::wstring type = child->getType();
        if (type == GO_PROPERTY_VALUE_SURFACE_STR || type == GO_PROPERTY_VALUE_IMAGE_STR) {
            counts = !child->findArrayOfProperty(GO_ALPHA_DATA_PROPERTY_NAME_STR).isEmpty();
        } else if (type == GO_PROPERTY_VALUE_PATCH_STR) {
            counts = !child->findArrayOfProperty(GO_FACE_VERTEX_ALPHA_DATA_PROPERTY_NAME_STR)
                          .isEmpty();
        } else if (type == GO_PROPERTY_VALUE_SCATTER_STR) {
            auto* faceAlpha = static_cast<GOScalarAlphaProperty*>(
                child->findProperty(GO_MARKER_FACE_ALPHA_PROPERTY_NAME_STR, false));
            auto* edgeAlpha = static_cast<GOScalarAlphaProperty*>(
                child->findProperty(GO_MARKER_EDGE_ALPHA_PROPERTY_NAME_STR, false));
            counts = !child->findVectorDoubleProperty(GO_ALPHA_DATA_PROPERTY_NAME_STR).empty()
                && ((faceAlpha != nullptr && faceAlpha->isFlat())
                    || (edgeAlpha != nullptr && edgeAlpha->isFlat()));
        }
    }
    if (!counts) {
        limits[8] = std::numeric_limits<double>::infinity();
        limits[9] = -std::numeric_limits<double>::infinity();
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
