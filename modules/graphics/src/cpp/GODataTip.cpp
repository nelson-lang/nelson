//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cwctype>
#include <array>
#include <cmath>
#include <limits>
#include "GODataTip.hpp"
#include "GOAxis.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GOFontSpecHelpers.hpp"
#include "TexToUnicode.hpp"
#include "GODefaultContextMenu.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static int64 currentDataTip = 0;
static std::uint64_t dataTipCount = 0;
//=============================================================================
// colors and lengths measured on the reference rendering at 96 pixels per inch
static const std::vector<double> EDGE_COLOR = { 0.49, 0.49, 0.49 };
static const std::vector<double> CURRENT_EDGE_COLOR = { 0.255, 0.604, 0.882 };
static const std::vector<double> LABEL_COLOR = { 0.25, 0.25, 0.25 };
static const std::vector<double> VALUE_COLOR = { 0.086, 0.337, 0.655 };
static const std::vector<double> MARKER_COLOR = { 0.15, 0.15, 0.15 };
static const std::vector<double> MARKER_RING_COLOR = { 0.894, 0.894, 0.773 };
static constexpr double MARKER_RADIUS = 2.5;
static constexpr double CORNER_GAP = 1.0;
// a row is 1.25 times the font size; the box adds 6.5 pixels above and below its rows,
// and 4 pixels plus 0.3 font size on each side; a value starts 0.55 font size past its
// label
static constexpr double ROW_HEIGHT = 1.25;
static constexpr double PAD_Y = 6.5;
static constexpr double PAD_X = 4.0;
static constexpr double PAD_X_FONT = 0.3;
static constexpr double LABEL_GAP_FONT = 0.55;
// the panel of DisplayStyle 'window', in pixels, and the points of its text
static constexpr double WINDOW_WIDTH = 206.;
static constexpr double WINDOW_HEIGHT = 63.;
static constexpr double WINDOW_TITLE_HEIGHT = 15.;
static constexpr double WINDOW_PAD_X = 5.;
static constexpr double WINDOW_ROW_HEIGHT = 13.;
static constexpr double WINDOW_PAD_Y = 1.;
static constexpr double WINDOW_RIGHT_MARGIN = 4.;
static constexpr double WINDOW_BOTTOM_MARGIN = 2.;
static constexpr double WINDOW_FONT_SIZE = 8.;
static const std::vector<double> WINDOW_TITLE_COLOR = { 0.96, 0.96, 0.96 };
static const std::vector<double> WINDOW_EDGE_COLOR = { 0.49, 0.49, 0.49 };
static const std::vector<double> WINDOW_TEXT_COLOR = { 0.13, 0.13, 0.13 };
//=============================================================================
// Data values -> fractions of the axes limits (log10 on a log axis), weighted by the
// plot box aspect ratio: distances there are as the eye sees them.
struct AxisFractions
{
    double low[3] = { 0., 0., 0. };
    double span[3] = { 1., 1., 1. };
    double weight[3] = { 1., 1., 1. };
    bool log[3] = { false, false, false };
    double
    operator()(int k, double value) const
    {
        if (log[k]) {
            if (!(value > 0.)) {
                return std::numeric_limits<double>::quiet_NaN();
            }
            value = std::log10(value);
        }
        // a flat range puts everything at 0
        return weight[k] == 0. ? 0. : (value - low[k]) / span[k] * weight[k];
    }
};
static AxisFractions
axisFractions(GOAxis* axis);
//=============================================================================
static std::vector<std::wstring>
spaceSeparatedWords(const std::wstring& text, bool wideSpaces);
//=============================================================================
static double
wordsWidth(const std::vector<std::wstring>& words, const FontSpec& font, double space);
//=============================================================================
static double
dataIndexOf(GraphicsObject* tip);
//=============================================================================
static void
paintMarker(RenderInterface& gc, double px, double py);
//=============================================================================
static bool
insideLimits(GOAxis* axis, double x, double y, double z, bool threeD, bool polar);
//=============================================================================
GODataTip::GODataTip()
{
    constructProperties();
    setupDefaults();
    m_order = ++dataTipCount;
}
//=============================================================================
GODataTip::~GODataTip()
{
    if (currentDataTip != 0 && findGraphicsObject(currentDataTip, false) == this) {
        currentDataTip = 0;
    }
}
//=============================================================================
std::wstring
GODataTip::getType()
{
    return GO_PROPERTY_VALUE_DATATIP_STR;
}
//=============================================================================
void
GODataTip::constructProperties()
{
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_NORTHEAST_STR, GO_PROPERTY_VALUE_NORTHWEST_STR,
                         GO_PROPERTY_VALUE_SOUTHEAST_STR, GO_PROPERTY_VALUE_SOUTHWEST_STR }),
        GO_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SNAP_TO_DATA_VERTEX_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_MODE_TIP_INTERNAL_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOScalarPositiveIntegerValueProperty, GO_DATA_INDEX_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_INTERPOLATION_FACTOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOTextInterpreterProperty, GO_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_LOCATION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_FONT_NAME_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_FONT_ANGLE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_INTERPRETER_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_CONTENT_PROPERTY_NAME_STR, false);
    registerProperty(
        new GOArrayOfProperty, GO_UPDATE_FCN_TEXT_INTERNAL_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOScalarProperty, GO_X_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_Y_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_Z_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_THETA_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_R_PROPERTY_NAME_STR);

    registerBaseProperties(this);
    registerStandardContainerProperties(this);

    registerCommonProperties(this);
    unregisterProperty(GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    registerProperty(new GODefaultContextMenuProperty(this, GO_PROPERTY_VALUE_DATATIP_STR),
        GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GODataTip::setupDefaults()
{
    setRestrictedStringDefault(GO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORTHEAST_STR);
    setRestrictedStringDefault(GO_SNAP_TO_DATA_VERTEX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_MODE_TIP_INTERNAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setScalarPositiveIntegerValueDefault(GO_DATA_INDEX_PROPERTY_NAME_STR, 1.);
    setScalarDoubleDefault(GO_INTERPOLATION_FACTOR_PROPERTY_NAME_STR, 0.);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10.);
    setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    for (const wchar_t* mode : { GO_LOCATION_MODE_PROPERTY_NAME_STR,
             GO_FONT_SIZE_MODE_PROPERTY_NAME_STR, GO_FONT_NAME_MODE_PROPERTY_NAME_STR,
             GO_FONT_ANGLE_MODE_PROPERTY_NAME_STR, GO_INTERPRETER_MODE_PROPERTY_NAME_STR }) {
        setRestrictedStringDefault(mode, GO_PROPERTY_VALUE_AUTO_STR);
    }
    static_cast<GOArrayOfProperty*>(findProperty(GO_CONTENT_PROPERTY_NAME_STR))
        ->data(ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(wstringVector()));
    static_cast<GOArrayOfProperty*>(findProperty(GO_UPDATE_FCN_TEXT_INTERNAL_PROPERTY_NAME_STR))
        ->data(ArrayOf::empty());
    for (const wchar_t* name : { GO_X_PROPERTY_NAME_STR, GO_Y_PROPERTY_NAME_STR,
             GO_Z_PROPERTY_NAME_STR, GO_THETA_PROPERTY_NAME_STR, GO_R_PROPERTY_NAME_STR }) {
        setScalarDoubleDefault(name, 0.);
    }
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATATIP_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATATIP_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);

    initializeCommonProperties(this);
    clearAllChanged();
}
//=============================================================================
GraphicsObject*
GODataTip::series()
{
    auto* parent
        = dynamic_cast<GOGObjectsProperty*>(findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    if (parent == nullptr || parent->data().empty()) {
        return nullptr;
    }
    return findGraphicsObject(parent->data()[0], false);
}
//=============================================================================
void
GODataTip::setCurrent(int64 handle)
{
    currentDataTip = handle;
}
//=============================================================================
int64
GODataTip::current()
{
    return currentDataTip;
}
//=============================================================================
wstringVector
GODataTip::getVisibleFieldnames()
{
    wstringVector names = GraphicsObject::getVisibleFieldnames();
    GraphicsObject* owner = series();
    DataTipPoints* points = (owner != nullptr && !owner->isType(GO_PROPERTY_VALUE_IMAGE_STR))
        ? sharedDataTipPoints(owner)
        : nullptr;
    const bool polar = points != nullptr && points->polar;
    const std::vector<std::wstring> hidden = polar
        ? std::vector<std::wstring> { GO_X_PROPERTY_NAME_STR, GO_Y_PROPERTY_NAME_STR }
        : std::vector<std::wstring> { GO_THETA_PROPERTY_NAME_STR, GO_R_PROPERTY_NAME_STR };
    names.erase(std::remove_if(names.begin(), names.end(),
                    [&hidden](const std::wstring& name) {
                        return std::find(hidden.begin(), hidden.end(), name) != hidden.end();
                    }),
        names.end());
    return names;
}
//=============================================================================
void
GODataTip::updateState()
{
    if (hasChanged(GO_LOCATION_PROPERTY_NAME_STR)
        && !hasChanged(GO_LOCATION_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_LOCATION_MODE_PROPERTY_NAME_STR);
    }
    const std::pair<const wchar_t*, const wchar_t*> fonts[]
        = { { GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR },
              { GO_FONT_NAME_PROPERTY_NAME_STR, GO_FONT_NAME_MODE_PROPERTY_NAME_STR },
              { GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_FONT_ANGLE_MODE_PROPERTY_NAME_STR },
              { GO_INTERPRETER_PROPERTY_NAME_STR, GO_INTERPRETER_MODE_PROPERTY_NAME_STR } };
    for (const auto& [name, mode] : fonts) {
        if (hasChanged(name) && !hasChanged(mode)) {
            toManual(mode);
        }
    }
    const bool positionGiven = hasChanged(GO_X_PROPERTY_NAME_STR)
        || hasChanged(GO_Y_PROPERTY_NAME_STR) || hasChanged(GO_Z_PROPERTY_NAME_STR);
    const bool polarGiven
        = hasChanged(GO_THETA_PROPERTY_NAME_STR) || hasChanged(GO_R_PROPERTY_NAME_STR);
    // a tip that moves drops the text an UpdateFcn gave for its former point
    const bool moved = positionGiven || polarGiven || hasChanged(GO_DATA_INDEX_PROPERTY_NAME_STR)
        || hasChanged(GO_INTERPOLATION_FACTOR_PROPERTY_NAME_STR)
        || hasChanged(GO_SNAP_TO_DATA_VERTEX_PROPERTY_NAME_STR);
    if (moved && !hasChanged(GO_UPDATE_FCN_TEXT_INTERNAL_PROPERTY_NAME_STR)) {
        static_cast<GOArrayOfProperty*>(findProperty(GO_UPDATE_FCN_TEXT_INTERNAL_PROPERTY_NAME_STR))
            ->data(ArrayOf::empty());
    }
    if (polarGiven && !hasChanged(GO_DATA_INDEX_PROPERTY_NAME_STR)) {
        moveToPolar(findScalarDoubleProperty(GO_THETA_PROPERTY_NAME_STR),
            findScalarDoubleProperty(GO_R_PROPERTY_NAME_STR));
    } else if (positionGiven && !hasChanged(GO_DATA_INDEX_PROPERTY_NAME_STR)) {
        moveTo(findScalarDoubleProperty(GO_X_PROPERTY_NAME_STR),
            findScalarDoubleProperty(GO_Y_PROPERTY_NAME_STR),
            findScalarDoubleProperty(GO_Z_PROPERTY_NAME_STR), true);
    }
    refresh();
    clearAllChanged();
}
//=============================================================================
void
GODataTip::copyTemplateFonts()
{
    GraphicsObject* owner = series();
    GraphicsObject* tipTemplate = owner ? dataTipTemplateOf(owner) : nullptr;
    if (tipTemplate == nullptr) {
        return;
    }
    auto has = [tipTemplate](const wchar_t* name) {
        return tipTemplate->findProperty(name, false) != nullptr;
    };
    if (isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR) && has(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR,
            tipTemplate->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
    }
    if (isAuto(GO_FONT_NAME_MODE_PROPERTY_NAME_STR) && has(GO_FONT_NAME_PROPERTY_NAME_STR)) {
        setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR,
            tipTemplate->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
    }
    if (isAuto(GO_FONT_ANGLE_MODE_PROPERTY_NAME_STR) && has(GO_FONT_ANGLE_PROPERTY_NAME_STR)) {
        setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR,
            tipTemplate->findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR));
    }
    if (isAuto(GO_INTERPRETER_MODE_PROPERTY_NAME_STR) && has(GO_INTERPRETER_PROPERTY_NAME_STR)) {
        setRestrictedStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR,
            tipTemplate->findStringProperty(GO_INTERPRETER_PROPERTY_NAME_STR));
    }
}
//=============================================================================
bool
GODataTip::pointAt(
    const DataTipPoints& points, size_t index, double fraction, double& x, double& y, double& z)
{
    if (index >= points.xs.size()) {
        return false;
    }
    x = points.xs[index];
    y = points.ys[index];
    z = points.zs[index];
    if (fraction != 0. && index + 1 < points.xs.size()) {
        x += fraction * (points.xs[index + 1] - x);
        y += fraction * (points.ys[index + 1] - y);
        z += fraction * (points.zs[index + 1] - z);
    }
    return true;
}
//=============================================================================
void
GODataTip::refresh()
{
    copyTemplateFonts();
    Location where;
    if (!locate(series(), where)) {
        return;
    }
    setScalarDoubleDefault(GO_X_PROPERTY_NAME_STR, where.x);
    setScalarDoubleDefault(GO_Y_PROPERTY_NAME_STR, where.y);
    setScalarDoubleDefault(GO_Z_PROPERTY_NAME_STR, where.threeD ? where.z : 0.);
    if (where.polar) {
        setScalarDoubleDefault(GO_THETA_PROPERTY_NAME_STR, where.thetaDegrees);
        setScalarDoubleDefault(GO_R_PROPERTY_NAME_STR, where.radius);
    }
    wstringVector content;
    content.reserve(where.rows.size());
    for (const auto& [label, value] : where.rows) {
        content.push_back(value.empty() ? label : label + L" " + value);
    }
    static_cast<GOArrayOfProperty*>(findProperty(GO_CONTENT_PROPERTY_NAME_STR))
        ->data(ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(content));
}
//=============================================================================
// An index past the data reads its last point. An image reads its pixel grid rather
// than a list of every pixel.
bool
GODataTip::locate(GraphicsObject* owner, Location& where)
{
    if (owner == nullptr) {
        return false;
    }
    auto clampedIndex = [this](size_t count) {
        double index = dataIndexOf(this);
        if (index > static_cast<double>(count)) {
            index = static_cast<double>(count);
            setScalarPositiveIntegerValueDefault(GO_DATA_INDEX_PROPERTY_NAME_STR, index);
        }
        return static_cast<size_t>(std::max(1., index)) - 1;
    };
    if (owner->isType(GO_PROPERTY_VALUE_IMAGE_STR)) {
        std::vector<double> columns;
        std::vector<double> rows;
        if (!imagePixelCenters(owner, columns, rows)) {
            return false;
        }
        const size_t at = clampedIndex(columns.size() * rows.size());
        where.x = columns[at / rows.size()];
        where.y = rows[at % rows.size()];
        where.rows = imageDataTipRowTexts(owner, at, where.x, where.y);
        applyUpdateFcnText(where.rows);
        return true;
    }
    DataTipPoints* shared = sharedDataTipPoints(owner);
    if (shared == nullptr) {
        return false;
    }
    DataTipPoints& points = *shared;
    const size_t at = clampedIndex(points.xs.size());
    const bool snapped
        = stringCheck(GO_SNAP_TO_DATA_VERTEX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    const double fraction
        = snapped ? 0. : findScalarDoubleProperty(GO_INTERPOLATION_FACTOR_PROPERTY_NAME_STR);
    if (!pointAt(points, at, fraction, where.x, where.y, where.z)) {
        return false;
    }
    where.threeD = points.threeD;
    if (points.polar && at < points.thetas.size() && at < points.radii.size()) {
        double theta = points.thetas[at];
        double radius = points.radii[at];
        if (fraction != 0. && at + 1 < points.thetas.size() && at + 1 < points.radii.size()) {
            theta += fraction * (points.thetas[at + 1] - theta);
            radius += fraction * (points.radii[at + 1] - radius);
        }
        constexpr double pi = 3.141592653589793238462643383279502884;
        where.polar = true;
        where.thetaDegrees = theta * 180. / pi;
        where.radius = radius;
    }
    // the rows read the values at the tip, between two points when it lies between them;
    // the shared points get them for that time only
    const bool hasX = at < points.xs.size();
    const bool hasY = at < points.ys.size();
    const bool hasZ = at < points.zs.size();
    const double savedX = hasX ? points.xs[at] : 0.;
    const double savedY = hasY ? points.ys[at] : 0.;
    const double savedZ = hasZ ? points.zs[at] : 0.;
    auto restore = [&]() {
        if (hasX) {
            points.xs[at] = savedX;
        }
        if (hasY) {
            points.ys[at] = savedY;
        }
        if (hasZ) {
            points.zs[at] = savedZ;
        }
    };
    if (hasX) {
        points.xs[at] = where.x;
    }
    if (hasY) {
        points.ys[at] = where.y;
    }
    if (hasZ) {
        points.zs[at] = where.z;
    }
    bool customRows = false;
    try {
        where.rows = dataTipRowTexts(owner, at, points.xs, points.ys, points.zs, customRows);
    } catch (...) {
        restore();
        throw;
    }
    restore();
    applyUpdateFcnText(where.rows);
    return true;
}
//=============================================================================
void
GODataTip::applyUpdateFcnText(std::vector<DataTipRowText>& rows)
{
    const ArrayOf text = static_cast<GOArrayOfProperty*>(
        findProperty(GO_UPDATE_FCN_TEXT_INTERNAL_PROPERTY_NAME_STR))
                             ->data();
    if (!text.isCell() || text.isEmpty()) {
        return;
    }
    // each line of the text is a row of its own, without a value
    rows.clear();
    const auto* lines = static_cast<const ArrayOf*>(text.dataPointer());
    for (indexType k = 0; k < text.elementCount(); ++k) {
        rows.emplace_back(
            lines[k].isRowVectorCharacterArray() ? lines[k].asWideString() : L"", L"");
    }
}
//=============================================================================
void
GODataTip::moveTo(double x, double y, double z, bool useZ)
{
    GraphicsObject* owner = series();
    GOAxis* axis = owner ? owner->getParentAxis() : nullptr;
    if (owner == nullptr || axis == nullptr) {
        return;
    }
    const AxisFractions scaled = axisFractions(axis);
    if (owner->isType(GO_PROPERTY_VALUE_IMAGE_STR)) {
        // the nearest column, then the nearest row, of the pixel grid
        std::vector<double> columns;
        std::vector<double> rows;
        if (!imagePixelCenters(owner, columns, rows)) {
            return;
        }
        auto nearest = [&](int k, const std::vector<double>& centers, double value) {
            const double target = scaled(k, value);
            size_t best = 0;
            double bestDistance = std::numeric_limits<double>::infinity();
            for (size_t i = 0; i < centers.size(); ++i) {
                const double d = std::fabs(scaled(k, centers[i]) - target);
                if (d < bestDistance) {
                    bestDistance = d;
                    best = i;
                }
            }
            return best;
        };
        const size_t index = nearest(0, columns, x) * rows.size() + nearest(1, rows, y);
        setScalarPositiveIntegerValueDefault(
            GO_DATA_INDEX_PROPERTY_NAME_STR, static_cast<double>(index + 1));
        setScalarDoubleDefault(GO_INTERPOLATION_FACTOR_PROPERTY_NAME_STR, 0.);
        return;
    }
    const DataTipPoints* shared = sharedDataTipPoints(owner);
    if (shared == nullptr) {
        return;
    }
    const DataTipPoints& points = *shared;
    const bool withZ = useZ && points.threeD;
    const double target[3] = { scaled(0, x), scaled(1, y), withZ ? scaled(2, z) : 0. };
    // scaled on the fly: a large series needs no second array
    const size_t count = std::min(points.xs.size(), points.ys.size());
    auto placedAt = [&](size_t i) -> std::array<double, 3> {
        return { scaled(0, points.xs[i]), scaled(1, points.ys[i]),
            withZ && i < points.zs.size() ? scaled(2, points.zs[i]) : 0. };
    };
    auto distance2 = [&](const std::array<double, 3>& p) {
        double sum = 0.;
        for (int k = 0; k < 3; ++k) {
            sum += (p[k] - target[k]) * (p[k] - target[k]);
        }
        return std::isfinite(sum) ? sum : std::numeric_limits<double>::infinity();
    };
    size_t best = 0;
    double bestDistance = std::numeric_limits<double>::infinity();
    for (size_t i = 0; i < count; ++i) {
        const double d = distance2(placedAt(i));
        if (d < bestDistance) {
            bestDistance = d;
            best = i;
        }
    }
    double fraction = 0.;
    const bool snapped
        = stringCheck(GO_SNAP_TO_DATA_VERTEX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    if (!snapped && owner->isType(GO_PROPERTY_VALUE_LINE_STR)) {
        // the nearest point of the segments of the line
        for (size_t i = 0; i + 1 < count; ++i) {
            const std::array<double, 3> from = placedAt(i);
            const std::array<double, 3> to = placedAt(i + 1);
            double length2 = 0.;
            double along = 0.;
            for (int k = 0; k < 3; ++k) {
                const double d = to[k] - from[k];
                length2 += d * d;
                along += (target[k] - from[k]) * d;
            }
            if (!(length2 > 0.) || !std::isfinite(length2)) {
                continue;
            }
            const double t = std::clamp(along / length2, 0., 1.);
            std::array<double, 3> q;
            for (int k = 0; k < 3; ++k) {
                q[k] = from[k] + t * (to[k] - from[k]);
            }
            const double d = distance2(q);
            if (d < bestDistance) {
                bestDistance = d;
                best = i;
                fraction = t;
            }
        }
        if (fraction >= 1.) {
            ++best;
            fraction = 0.;
        }
    }
    if (std::isfinite(bestDistance)) {
        setScalarPositiveIntegerValueDefault(
            GO_DATA_INDEX_PROPERTY_NAME_STR, static_cast<double>(best + 1));
        setScalarDoubleDefault(GO_INTERPOLATION_FACTOR_PROPERTY_NAME_STR, fraction);
    }
}
//=============================================================================
void
GODataTip::moveToPolar(double thetaDegrees, double radius)
{
    GraphicsObject* owner = series();
    DataTipPoints points;
    if (owner == nullptr || !dataTipPoints(owner, points) || !points.polar) {
        return;
    }
    constexpr double pi = 3.141592653589793238462643383279502884;
    const double theta = thetaDegrees * pi / 180.;
    const double tx = radius * std::cos(theta);
    const double ty = radius * std::sin(theta);
    const size_t count = std::min(points.thetas.size(), points.radii.size());
    size_t best = 0;
    double bestDistance = std::numeric_limits<double>::infinity();
    for (size_t i = 0; i < count; ++i) {
        const double dx = points.radii[i] * std::cos(points.thetas[i]) - tx;
        const double dy = points.radii[i] * std::sin(points.thetas[i]) - ty;
        const double d = dx * dx + dy * dy;
        if (std::isfinite(d) && d < bestDistance) {
            bestDistance = d;
            best = i;
        }
    }
    if (std::isfinite(bestDistance)) {
        setScalarPositiveIntegerValueDefault(
            GO_DATA_INDEX_PROPERTY_NAME_STR, static_cast<double>(best + 1));
        setScalarDoubleDefault(GO_INTERPOLATION_FACTOR_PROPERTY_NAME_STR, 0.);
    }
}
//=============================================================================
void
GODataTip::paintDataTipsOf(const std::vector<int64>& children, RenderInterface& gc)
{
    // the tips are children of their series, which may sit in a group
    for (int64 handle : children) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr) {
            continue;
        }
        if (auto* tip = dynamic_cast<GODataTip*>(child)) {
            tip->paintMe(gc);
            continue;
        }
        auto* grandChildren = dynamic_cast<GOGObjectsProperty*>(
            child->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (grandChildren != nullptr && !grandChildren->data().empty()
            && !child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            paintDataTipsOf(grandChildren->data(), gc);
        }
    }
}
//=============================================================================
void
GODataTip::visibleDataTipsOf(const std::vector<int64>& children, std::vector<GODataTip*>& tips)
{
    for (int64 handle : children) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr
            || child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            continue;
        }
        if (auto* tip = dynamic_cast<GODataTip*>(child)) {
            tips.push_back(tip);
            continue;
        }
        auto* grandChildren = dynamic_cast<GOGObjectsProperty*>(
            child->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (grandChildren != nullptr && !grandChildren->data().empty()) {
            visibleDataTipsOf(grandChildren->data(), tips);
        }
    }
}
//=============================================================================
bool
GODataTip::pointPixel(RenderInterface& gc, double& px, double& py)
{
    GraphicsObject* owner = series();
    GOAxis* axis = owner ? owner->getParentAxis() : nullptr;
    GOFigure* figure = getParentFigure();
    if (figure != nullptr && figure->interactionMode().dataTipWindow
        && (windowTipOf(figure) != this || !isModeTip())) {
        return false;
    }
    Location where;
    return axis != nullptr && locate(owner, where)
        && insideLimits(axis, where.x, where.y, where.z, where.threeD, where.polar)
        && pixelOf(axis, gc, where, px, py);
}
//=============================================================================
bool
GODataTip::pixelOf(GOAxis* axis, RenderInterface& gc, const Location& where, double& px, double& py)
{
    std::vector<double> mx, my, mz;
    axis->reMap(std::vector<double> { where.x }, std::vector<double> { where.y },
        std::vector<double> { where.threeD ? where.z : 0. }, mx, my, mz);
    if (mx.empty()) {
        return false;
    }
    bool clipped = false;
    gc.toPixels(mx[0], my[0], mz[0], px, py, clipped);
    return std::isfinite(px) && std::isfinite(py);
}
//=============================================================================
bool
GODataTip::labelBox(RenderInterface& gc, std::vector<double>& box)
{
    BoxLayout layout;
    if (!layoutBox(gc, layout) || layout.panel) {
        return false;
    }
    box = { layout.left, layout.bottom, layout.width, layout.height };
    return true;
}
//=============================================================================
bool
GODataTip::isModeTip()
{
    return stringCheck(GO_MODE_TIP_INTERNAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
GODataTip*
GODataTip::windowTipOf(GOFigure* figure)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        figure->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return nullptr;
    }
    std::vector<GODataTip*> tips;
    visibleDataTipsOf(children->data(), tips);
    GODataTip* newest = nullptr;
    GODataTip* newestOfMode = nullptr;
    for (GODataTip* tip : tips) {
        if (newest == nullptr || tip->m_order > newest->m_order) {
            newest = tip;
        }
        if (tip->isModeTip() && (newestOfMode == nullptr || tip->m_order > newestOfMode->m_order)) {
            newestOfMode = tip;
        }
    }
    return newestOfMode != nullptr ? newestOfMode : newest;
}
//=============================================================================
bool
GODataTip::layoutBox(RenderInterface& gc, BoxLayout& layout)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return false;
    }
    copyTemplateFonts();
    GOFigure* figure = getParentFigure();
    if (figure != nullptr && figure->interactionMode().dataTipWindow) {
        return layoutWindowPanel(gc, figure, layout);
    }
    GraphicsObject* owner = series();
    GOAxis* axis = owner ? owner->getParentAxis() : nullptr;
    Location where;
    double px = 0., py = 0.;
    if (axis == nullptr || !locate(owner, where)
        || !insideLimits(axis, where.x, where.y, where.z, where.threeD, where.polar)
        || !pixelOf(axis, gc, where, px, py)) {
        return false;
    }
    // on the center of a pixel, so the edges of the box stay sharp
    px = std::floor(px) + 0.5;
    py = std::round(py) + 0.5;
    std::vector<DataTipRowText>& rows = where.rows;
    layout.labelFont.family = findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    layout.labelFont.pointSizeF = findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    double rowsWidth = 0.;
    layoutRows(rows, layout, rowsWidth);
    const double rowHeight = layout.rowHeight;
    const double padX = layout.padX;
    const double width = 2. * padX + rowsWidth;
    const double height = 2. * PAD_Y + rowHeight * static_cast<double>(rows.size());
    // the corner of the box on the point; an automatic location turns the box toward the
    // inside of the axes when it would leave them
    std::wstring location = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
    if (isAuto(GO_LOCATION_MODE_PROPERTY_NAME_STR)) {
        const std::vector<double> box
            = axis->getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR);
        if (box.size() == 4) {
            const bool fitsRight = px + width <= box[0] + box[2] + 0.5;
            const bool fitsUp = py + height <= box[1] + box[3] + 0.5;
            const bool fitsLeft = px - width >= box[0] - 0.5;
            const bool fitsDown = py - height >= box[1] - 0.5;
            const bool east = fitsRight || !fitsLeft;
            const bool north = fitsUp || !fitsDown;
            location = north
                ? (east ? GO_PROPERTY_VALUE_NORTHEAST_STR : GO_PROPERTY_VALUE_NORTHWEST_STR)
                : (east ? GO_PROPERTY_VALUE_SOUTHEAST_STR : GO_PROPERTY_VALUE_SOUTHWEST_STR);
            // Location reads the side chosen, and stays automatic
            static_cast<GOStringProperty*>(findProperty(GO_LOCATION_PROPERTY_NAME_STR))
                ->data(location);
        }
    }
    const bool east = location == GO_PROPERTY_VALUE_NORTHEAST_STR
        || location == GO_PROPERTY_VALUE_SOUTHEAST_STR;
    const bool north = location == GO_PROPERTY_VALUE_NORTHEAST_STR
        || location == GO_PROPERTY_VALUE_NORTHWEST_STR;
    // the box keeps one pixel off the point
    layout.px = px;
    layout.py = py;
    layout.left = east ? px + CORNER_GAP : px - CORNER_GAP - width;
    layout.bottom = north ? py + CORNER_GAP : py - CORNER_GAP - height;
    layout.width = width;
    layout.height = height;
    layout.east = east;
    return true;
}
//=============================================================================
// The words and widths of the rows, in the font family and size set in the layout.
void
GODataTip::layoutRows(std::vector<DataTipRowText>& rows, BoxLayout& layout, double& rowsWidth)
{
    const bool tex = stringCheck(GO_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    FontSpec& labelFont = layout.labelFont;
    labelFont.italic = stringCheck(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ITALIC_STR);
    labelFont.antialias = true;
    FontSpec& valueFont = layout.valueFont;
    valueFont = labelFont;
    valueFont.setWeight(FontSpec::WeightBold);
    const double fontPixels = fontSpecPixelSize(labelFont);
    // a row reads its label, then its value; the rows line up on the side of the point
    // with the TeX interpreter, a space between two words is as wide as that gap
    const double gap = LABEL_GAP_FONT * fontPixels;
    rowsWidth = 0.;
    for (auto& [label, value] : rows) {
        if (tex) {
            label = texToUnicode(label);
        }
        // a row without a value, as an UpdateFcn writes them, reads as one piece of text
        layout.labelWords.push_back(
            value.empty() ? std::vector<std::wstring> { label } : spaceSeparatedWords(label, tex));
        layout.valueWords.push_back(spaceSeparatedWords(value, tex));
        const double labelWidth = label.empty()
            ? 0.
            : wordsWidth(layout.labelWords.back(), labelFont, gap) + (value.empty() ? 0. : gap);
        layout.labelWidths.push_back(labelWidth);
        layout.rowWidths.push_back(
            labelWidth + wordsWidth(layout.valueWords.back(), valueFont, gap));
        rowsWidth = std::max(rowsWidth, layout.rowWidths.back());
    }
    layout.gap = gap;
    layout.rowHeight = ROW_HEIGHT * fontPixels;
    layout.padX = PAD_X + PAD_X_FONT * fontPixels;
}
//=============================================================================
// DisplayStyle 'window': the tip of the figure the panel reads, in its lower right corner.
// A tip of the mode shows its point and its rows under the type of its chart; without
// one, the panel asks for a click.
bool
GODataTip::layoutWindowPanel(RenderInterface& gc, GOFigure* figure, BoxLayout& layout)
{
    if (windowTipOf(figure) != this) {
        return false;
    }
    layout.panel = true;
    layout.east = true;
    layout.markerHidden = true;
    std::vector<DataTipRowText> rows;
    GraphicsObject* owner = series();
    GOAxis* axis = owner ? owner->getParentAxis() : nullptr;
    Location where;
    if (isModeTip() && axis != nullptr && locate(owner, where)) {
        // the panel writes each row as plain text, its label and value joined by a colon
        for (const DataTipRowText& row : where.rows) {
            rows.emplace_back(row.second.empty() ? row.first : row.first + L": " + row.second, L"");
        }
        std::wstring type = owner->getType();
        if (!type.empty()) {
            type[0] = std::towupper(type[0]);
        }
        layout.title = L"Type: " + type;
        double px = 0., py = 0.;
        if (insideLimits(axis, where.x, where.y, where.z, where.threeD, where.polar)
            && pixelOf(axis, gc, where, px, py)) {
            layout.px = std::floor(px) + 0.5;
            layout.py = std::round(py) + 0.5;
            layout.markerHidden = false;
        }
    } else {
        rows.emplace_back(L"Mouse Click on Plotted Data...", L"");
    }
    layout.labelFont.family = findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    layout.labelFont.pointSizeF = WINDOW_FONT_SIZE;
    double rowsWidth = 0.;
    layoutRows(rows, layout, rowsWidth);
    layout.padX = WINDOW_PAD_X;
    layout.rowHeight = WINDOW_ROW_HEIGHT;
    const double rowsHeight = layout.rowHeight * static_cast<double>(rows.size());
    layout.width = std::max(WINDOW_WIDTH, 2. * WINDOW_PAD_X + rowsWidth);
    layout.height = std::max(WINDOW_HEIGHT, WINDOW_TITLE_HEIGHT + 2. * WINDOW_PAD_Y + rowsHeight);
    layout.left = std::max(0., figure->getWidth() - WINDOW_RIGHT_MARGIN - layout.width);
    layout.bottom = WINDOW_BOTTOM_MARGIN;
    return true;
}
//=============================================================================
void
GODataTip::paintWindowPanelOf(GOFigure* figure, RenderInterface& gc)
{
    if (figure == nullptr || !figure->interactionMode().dataTipWindow) {
        return;
    }
    GODataTip* tip = windowTipOf(figure);
    BoxLayout layout;
    if (tip == nullptr || !tip->layoutBox(gc, layout) || !layout.panel) {
        return;
    }
    gc.setupDirectDraw();
    gc.clearClipBox();
    gc.beginTopLayer();
    gc.setLineStyle(L"-");
    tip->paintWindowPanel(gc, layout);
    gc.releaseDirectDraw();
}
//=============================================================================
void
GODataTip::paintWindowPanel(RenderInterface& gc, const BoxLayout& layout)
{
    const double left = layout.left;
    const double bottom = layout.bottom;
    const double right = left + layout.width;
    const double top = bottom + layout.height;
    const double titleBottom = top - WINDOW_TITLE_HEIGHT;
    gc.color(WINDOW_TITLE_COLOR);
    gc.rectFill(left, titleBottom, right, top);
    gc.color(std::vector<double> { 1., 1., 1. });
    gc.rectFill(left, bottom, right, titleBottom);
    gc.color(WINDOW_EDGE_COLOR);
    gc.lineWidth(1.0);
    gc.rect(left, bottom, right, top);
    // the button that closes the panel, at the right of its title bar
    const double button = WINDOW_TITLE_HEIGHT;
    gc.rect(right - button, titleBottom, right, top);
    FontSpec small = layout.labelFont;
    gc.putText(right - button / 2., titleBottom + button / 2., L"x", WINDOW_TEXT_COLOR,
        RenderInterface::Mean, RenderInterface::Mean, small, 0.);
    if (!layout.title.empty()) {
        gc.putText((left + right - button) / 2., titleBottom + button / 2., layout.title,
            WINDOW_TEXT_COLOR, RenderInterface::Mean, RenderInterface::Mean, small, 0.);
    }
    double rowTop = titleBottom - WINDOW_PAD_Y;
    for (size_t k = 0; k < layout.rowWidths.size(); ++k) {
        const double middle = rowTop - layout.rowHeight / 2.;
        double x = left + layout.padX;
        for (const std::wstring& word : layout.labelWords[k]) {
            if (!word.empty()) {
                gc.putText(x, middle, word, WINDOW_TEXT_COLOR, RenderInterface::Min,
                    RenderInterface::Mean, layout.labelFont, 0.);
            }
            x += goLayoutTextWidth(word, layout.labelFont) + layout.gap;
        }
        x = left + layout.padX + layout.labelWidths[k];
        for (const std::wstring& word : layout.valueWords[k]) {
            if (!word.empty()) {
                gc.putText(x, middle, word, VALUE_COLOR, RenderInterface::Min,
                    RenderInterface::Mean, layout.valueFont, 0.);
            }
            x += goLayoutTextWidth(word, layout.valueFont) + layout.gap;
        }
        rowTop -= layout.rowHeight;
    }
}
//=============================================================================
void
GODataTip::paintMe(RenderInterface& gc)
{
    BoxLayout layout;
    if (!layoutBox(gc, layout)) {
        return;
    }
    const double px = layout.px;
    const double py = layout.py;
    const double left = layout.left;
    const double bottom = layout.bottom;
    const double width = layout.width;
    const double height = layout.height;
    const double rowHeight = layout.rowHeight;
    gc.setupDirectDraw();
    gc.clearClipBox();
    gc.setLineStyle(L"-");
    if (layout.panel) {
        // the figure paints the panel itself, over its axes
        if (!layout.markerHidden) {
            paintMarker(gc, px, py);
        }
        gc.releaseDirectDraw();
        return;
    }
    gc.color(std::vector<double> { 1., 1., 1. });
    gc.rectFill(left, bottom, left + width, bottom + height);
    const bool highlighted = findGraphicsObjectHandle(this) == currentDataTip;
    gc.color(highlighted ? CURRENT_EDGE_COLOR : EDGE_COLOR);
    gc.lineWidth(1.0);
    gc.rect(left, bottom, left + width, bottom + height);
    double rowTop = bottom + height - PAD_Y;
    for (size_t k = 0; k < layout.rowWidths.size(); ++k) {
        const double rowLeft
            = layout.east ? left + layout.padX : left + width - layout.padX - layout.rowWidths[k];
        const double middle = rowTop - rowHeight / 2.;
        auto putWords = [&](double x, const std::vector<std::wstring>& words,
                            const std::vector<double>& color, const FontSpec& font) {
            for (const std::wstring& word : words) {
                if (!word.empty()) {
                    gc.putText(x, middle, word, color, RenderInterface::Min, RenderInterface::Mean,
                        font, 0.);
                }
                x += goLayoutTextWidth(word, font) + layout.gap;
            }
        };
        putWords(rowLeft, layout.labelWords[k], LABEL_COLOR, layout.labelFont);
        putWords(
            rowLeft + layout.labelWidths[k], layout.valueWords[k], VALUE_COLOR, layout.valueFont);
        rowTop -= rowHeight;
    }
    paintMarker(gc, px, py);
    gc.releaseDirectDraw();
}
//=============================================================================
static void
paintMarker(RenderInterface& gc, double px, double py)
{
    gc.color(MARKER_RING_COLOR);
    gc.circleFill(px, py, MARKER_RADIUS + 1.);
    gc.color(MARKER_COLOR);
    gc.circleFill(px, py, MARKER_RADIUS);
}
//=============================================================================
// A tip whose point lies outside the limits of its axes is not drawn.
static bool
insideLimits(GOAxis* axis, double x, double y, double z, bool threeD, bool polar)
{
    if (polar) {
        return true;
    }
    const double values[3] = { x, y, z };
    const wchar_t* names[3]
        = { GO_X_LIM_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR };
    const int dimensions = threeD ? 3 : 2;
    for (int k = 0; k < dimensions; ++k) {
        const std::vector<double> limits = axis->findVectorDoubleProperty(names[k]);
        if (limits.size() != 2) {
            continue;
        }
        // a hair of slack: a point on an edge stays
        const double slack = 1e-9 * std::max(1., std::abs(limits[1] - limits[0]));
        if (values[k] < std::min(limits[0], limits[1]) - slack
            || values[k] > std::max(limits[0], limits[1]) + slack) {
            return false;
        }
    }
    return true;
}
//=============================================================================
// The words of a row drawn one by one when its spaces are wide; the whole text otherwise.
static std::vector<std::wstring>
spaceSeparatedWords(const std::wstring& text, bool wideSpaces)
{
    if (!wideSpaces) {
        return { text };
    }
    std::vector<std::wstring> words(1);
    for (wchar_t c : text) {
        if (c == L' ') {
            words.emplace_back();
        } else {
            words.back().push_back(c);
        }
    }
    return words;
}
//=============================================================================
static double
wordsWidth(const std::vector<std::wstring>& words, const FontSpec& font, double space)
{
    double width = 0.;
    for (const std::wstring& word : words) {
        width += goLayoutTextWidth(word, font);
    }
    return width + space * static_cast<double>(words.size() - 1);
}
//=============================================================================
// The share of the limits of axis k (0 x, 1 y, 2 z) a value lies at, in decades along a
// logarithmic axis.
static AxisFractions
axisFractions(GOAxis* axis)
{
    static const wchar_t* const limNames[3]
        = { GO_X_LIM_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR };
    static const wchar_t* const scaleNames[3] = { GO_X_SCALE_PROPERTY_NAME_STR,
        GO_Y_SCALE_PROPERTY_NAME_STR, GO_Z_SCALE_PROPERTY_NAME_STR };
    AxisFractions fractions;
    const std::vector<double> aspect
        = axis->findVectorDoubleProperty(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR);
    for (int k = 0; k < 3; ++k) {
        fractions.weight[k] = aspect.size() == 3 && aspect[k] > 0 ? aspect[k] : 1.;
        const std::vector<double> lim = axis->findVectorDoubleProperty(limNames[k]);
        if (lim.size() != 2) {
            // the values themselves
            fractions.low[k] = 0.;
            fractions.span[k] = 1.;
            continue;
        }
        double low = lim[0], high = lim[1];
        if (axis->stringCheck(scaleNames[k], GO_PROPERTY_VALUE_LOG_STR) && low > 0. && high > 0.) {
            fractions.log[k] = true;
            low = std::log10(low);
            high = std::log10(high);
        }
        fractions.low[k] = low;
        if (high > low) {
            fractions.span[k] = high - low;
        } else {
            // a flat range puts everything at 0
            fractions.weight[k] = 0.;
        }
    }
    return fractions;
}
//=============================================================================
static double
dataIndexOf(GraphicsObject* tip)
{
    return static_cast<GOScalarPositiveIntegerValueProperty*>(
        tip->findProperty(GO_DATA_INDEX_PROPERTY_NAME_STR))
        ->data();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
