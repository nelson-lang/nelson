//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <utility>
#include <algorithm>
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOLineSeries.hpp"
#include "GOLimitsInRange.hpp"
#include "GOList.hpp"
#include "GraphicsObject.hpp"
#include "GOAxis.hpp"
#include "GOSymbolProperty.hpp"
#include "GOAutoFlatColorProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOArrayOfProperty.hpp"
#include "MinMaxHelpers.hpp"
#include "RenderHelpers.hpp"
#include "GOCallbackProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GOHelpers.hpp"
#include "GOBrushData.hpp"
#include "GOVariableProperty.hpp"
#include <cmath>
//=============================================================================
namespace Nelson {
//=============================================================================
// Read the ThetaZeroLocation / ThetaDir convention from the parent polar axes.
// A polar-flagged plain axes may not carry these, so every read is guarded and
// falls back to the default (zero to the right, counterclockwise).
void
polarAngleConvention(GraphicsObject* go, double& zeroOffset, double& dirSign)
{
    constexpr double pi = 3.141592653589793238462643383279502884;
    zeroOffset = 0.0;
    dirSign = 1.0;
    GOAxis* axis = go->getParentAxis();
    if (!axis) {
        return;
    }
    GOGenericProperty* zeroProp
        = axis->findProperty(GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, false);
    if (zeroProp) {
        std::wstring location = zeroProp->get().asWideString();
        if (location == GO_PROPERTY_VALUE_TOP_STR) {
            zeroOffset = pi / 2.0;
        } else if (location == GO_PROPERTY_VALUE_LEFT_STR) {
            zeroOffset = pi;
        } else if (location == GO_PROPERTY_VALUE_BOTTOM_STR) {
            zeroOffset = -pi / 2.0;
        }
    }
    GOGenericProperty* dirProp = axis->findProperty(GO_THETA_DIR_PROPERTY_NAME_STR, false);
    if (dirProp && dirProp->get().asWideString() == GO_PROPERTY_VALUE_CLOCKWISE_STR) {
        dirSign = -1.0;
    }
}
//=============================================================================
// Read the RDir convention from the parent polar axes. 'reverse' mirrors each
// radius about the RLim span, so r=RLim(1) sits at the outer edge. Guarded: a
// polar-flagged plain axes may carry neither RDir nor RLim.
void
polarRadialConvention(GraphicsObject* go, bool& reverse, double& rSpanSum)
{
    reverse = false;
    rSpanSum = 0.0;
    GOAxis* axis = go->getParentAxis();
    if (!axis) {
        return;
    }
    GOGenericProperty* dirProp = axis->findProperty(GO_R_DIR_PROPERTY_NAME_STR, false);
    if (!dirProp || dirProp->get().asWideString() != GO_PROPERTY_VALUE_REVERSE_STR) {
        return;
    }
    std::vector<double> rLim(axis->findVectorDoubleProperty(GO_R_LIM_PROPERTY_NAME_STR));
    if (rLim.size() >= 2) {
        reverse = true;
        rSpanSum = rLim[0] + rLim[1];
    }
}
//=============================================================================
bool
buildPolarLineData(GraphicsObject* go, std::vector<double>& xs, std::vector<double>& ys)
{
    if (go->findProperty(GO_THETA_DATA_PROPERTY_NAME_STR, false) == nullptr
        || go->findProperty(GO_R_DATA_PROPERTY_NAME_STR, false) == nullptr) {
        return false;
    }
    std::vector<double> theta(go->findVectorDoubleProperty(GO_THETA_DATA_PROPERTY_NAME_STR));
    std::vector<double> radius(go->findVectorDoubleProperty(GO_R_DATA_PROPERTY_NAME_STR));
    if (theta.empty() || theta.size() != radius.size()) {
        return false;
    }
    double zeroOffset = 0.0;
    double dirSign = 1.0;
    polarAngleConvention(go, zeroOffset, dirSign);
    bool reverse = false;
    double rSpanSum = 0.0;
    polarRadialConvention(go, reverse, rSpanSum);
    xs.resize(theta.size());
    ys.resize(theta.size());
    OMP_PARALLEL_FOR_LOOP(theta.size())
    for (ompIndexType i = 0; i < (ompIndexType)theta.size(); i++) {
        double angle = zeroOffset + dirSign * theta[i];
        double value = radius[i];
        if (reverse) {
            value = rSpanSum - value;
        }
        if (std::isfinite(value) && value < 0) {
            constexpr double pi = 3.141592653589793238462643383279502884;
            angle += pi;
            value = -value;
        }
        xs[i] = value * std::cos(angle);
        ys[i] = value * std::sin(angle);
    }
    return true;
}
//=============================================================================
static std::vector<double>
resolvedRestrictedColor(
    GOAutoFlatColorProperty* property, const std::vector<double>& automaticColor)
{
    if (!property || property->isEqual(GO_PROPERTY_VALUE_AUTO_STR)
        || property->isEqual(GO_PROPERTY_VALUE_FLAT_STR)) {
        return automaticColor;
    }
    if (property->isEqual(GO_PROPERTY_VALUE_NONE_STR)) {
        return { -1, -1, -1 };
    }
    return property->colorSpec();
}
//=============================================================================
std::wstring
GOLineSeries::getType()
{
    return _type.empty() ? GO_PROPERTY_VALUE_LINE_STR : _type;
}
//=============================================================================
wstringVector
GOLineSeries::getVisibleFieldnames()
{
    wstringVector fieldnames = GraphicsObject::getVisibleFieldnames();
    // RData/ThetaData are exposed on a Line only for a polar axes (polarplot). Cartesian
    // lines (plot, compass, feather) share this class but hide them. They stay usable
    // through findProperty, which drives the polar-data machinery. Types with a dedicated
    // Type (stair, functionline, ...) use the static mask instead.
    if (getType() == GO_PROPERTY_VALUE_LINE_STR) {
        GOAxis* axis = getParentAxis();
        const bool polar = axis && axis->isPolarAxes();
        if (!polar) {
            static const wstringVector polarLineProps
                = { GO_R_DATA_PROPERTY_NAME_STR, GO_R_DATA_MODE_PROPERTY_NAME_STR,
                      GO_R_DATA_SOURCE_PROPERTY_NAME_STR, GO_R_VARIABLE_PROPERTY_NAME_STR,
                      GO_THETA_DATA_PROPERTY_NAME_STR, GO_THETA_DATA_MODE_PROPERTY_NAME_STR,
                      GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR, GO_THETA_VARIABLE_PROPERTY_NAME_STR };
            fieldnames.erase(std::remove_if(fieldnames.begin(), fieldnames.end(),
                                 [](const std::wstring& name) {
                                     return std::find(
                                                polarLineProps.begin(), polarLineProps.end(), name)
                                         != polarLineProps.end();
                                 }),
                fieldnames.end());
        }
    }
    return fieldnames;
}
//=============================================================================
GOLineSeries::GOLineSeries() : GOLineSeries(GO_PROPERTY_VALUE_LINE_STR) { }
//=============================================================================
GOLineSeries::GOLineSeries(const std::wstring& type) : _type(type)
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOLineSeries::~GOLineSeries() { }
//=============================================================================
void
GOLineSeries::constructProperties()
{
    registerBaseProperties(this);
    registerStandardContainerProperties(this);

    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerBrushDataProperty(this);
    registerProperty(new GOStringProperty, GO_DISPLAY_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleProperty, GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOSymbolProperty, GO_MARKER_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_MARKER_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_X_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Y_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_Z_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_X_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_Y_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_Z_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_X_DATA_SOURCE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_Y_DATA_SOURCE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_Z_DATA_SOURCE_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_X_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_Y_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_Z_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_PRIMITIVE_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOVectorProperty, GO_THETA_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_THETA_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_R_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_DATA_MODE_PROPERTY_NAME_STR);
    registerCommonProperties(this);
    sortProperties();
}
//=============================================================================
void
GOLineSeries::setupDefaults()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_PRIMITIVE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 0, 0.4470, 0.7410);
    setRestrictedStringDefault(GO_LINE_STYLE_PROPERTY_NAME_STR, L"-");
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setRestrictedStringDefault(GO_MARKER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR);
    setRestrictedStringColorDefault(
        GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR, -1, -1, -1);
    setRestrictedStringColorDefault(
        GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR, -1, -1, -1);
    setScalarDoubleDefault(GO_MARKER_SIZE_PROPERTY_NAME_STR, 6);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_X_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setRestrictedStringDefault(GO_Y_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setRestrictedStringDefault(GO_Z_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_X_DATA_SOURCE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_DATA_SOURCE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Z_DATA_SOURCE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_X_VARIABLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_VARIABLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Z_VARIABLE_PROPERTY_NAME_STR, L"");
    setRestrictedStringDefault(GO_THETA_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setRestrictedStringDefault(GO_R_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    initializeCommonProperties(this);

    /*
    GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR, GO_Z_DATA_PROPERTY_NAME_STR
    voluntary not initialized (empty is the default here)
    */
}
//=============================================================================
static void
refreshFloorProjection(GOLineSeries* projection)
{
    if (!projection->stringCheck(GO_TAG_PROPERTY_NAME_STR, L"__web_floor_projection__")) {
        return;
    }
    const ArrayOf sourceValue = projection->findProperty(GO_USER_DATA_PROPERTY_NAME_STR)->get();
    auto* source = sourceValue.isGraphicsObject() && sourceValue.isScalar()
        ? dynamic_cast<GOLineSeries*>(
              findGraphicsObject(sourceValue.asGraphicsObjectScalar(), false))
        : nullptr;
    auto* axis = dynamic_cast<GOAxis*>(projection->getParentAxis());
    if (source == nullptr || source == projection || axis == nullptr) {
        projection->setStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
        return;
    }
    for (const auto* name : { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR }) {
        projection->findProperty(name)->set(source->findProperty(name)->get());
    }
    const auto xs = source->findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR);
    const auto limits = axis->findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR);
    auto* zs
        = static_cast<GOVectorProperty*>(projection->findProperty(GO_Z_DATA_PROPERTY_NAME_STR));
    zs->data(std::vector<double>(xs.size(), limits.empty() ? 0.0 : limits[0]));
    projection->findProperty(GO_VISIBLE_PROPERTY_NAME_STR)
        ->set(source->findProperty(GO_VISIBLE_PROPERTY_NAME_STR)->get());
}
//=============================================================================
void
GOLineSeries::updateState()
{
    refreshFloorProjection(this);
    // A color (line style, marker) set without its mode leaves the axes order cycle.
    if (hasChanged(GO_COLOR_PROPERTY_NAME_STR) && !hasChanged(GO_COLOR_MODE_PROPERTY_NAME_STR)
        && findProperty(GO_COLOR_MODE_PROPERTY_NAME_STR, false)) {
        toManual(GO_COLOR_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_LINE_STYLE_PROPERTY_NAME_STR)
        && !hasChanged(GO_LINE_STYLE_MODE_PROPERTY_NAME_STR)
        && findProperty(GO_LINE_STYLE_MODE_PROPERTY_NAME_STR, false)) {
        toManual(GO_LINE_STYLE_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_MARKER_PROPERTY_NAME_STR) && !hasChanged(GO_MARKER_MODE_PROPERTY_NAME_STR)
        && findProperty(GO_MARKER_MODE_PROPERTY_NAME_STR, false)) {
        toManual(GO_MARKER_MODE_PROPERTY_NAME_STR);
    }
    for (const wchar_t* name : { GO_COLOR_PROPERTY_NAME_STR, GO_COLOR_MODE_PROPERTY_NAME_STR,
             GO_LINE_STYLE_PROPERTY_NAME_STR, GO_LINE_STYLE_MODE_PROPERTY_NAME_STR,
             GO_MARKER_PROPERTY_NAME_STR, GO_MARKER_MODE_PROPERTY_NAME_STR }) {
        if (findProperty(name, false)) {
            clearChanged(name);
        }
    }
    // the data flags are not cleared here (derived series read them after this update): a
    // flag counts only while some vector data changed since the last update, so a pan or a
    // zoom does not scan the data again
    const bool dataMoved = vectorPropertyRevision() != seenDataRevision;
    bool xDataChanged = dataMoved && hasChanged(GO_X_DATA_PROPERTY_NAME_STR);
    bool yDataChanged = dataMoved && hasChanged(GO_Y_DATA_PROPERTY_NAME_STR);
    bool zDataChanged = dataMoved && hasChanged(GO_Z_DATA_PROPERTY_NAME_STR);
    bool thetaDataChanged = dataMoved && hasChanged(GO_THETA_DATA_PROPERTY_NAME_STR);
    bool rDataChanged = dataMoved && hasChanged(GO_R_DATA_PROPERTY_NAME_STR);

    if (xDataChanged || yDataChanged || zDataChanged || thetaDataChanged || rDataChanged) {
        limitsDirty = true;
    }

    // the data are read in place: copies of a large line cost more than the rest of the update
    const size_t count = static_cast<GOVectorProperty*>(findProperty(GO_Y_DATA_PROPERTY_NAME_STR))
                             ->values()
                             .size();
    // X in auto mode is 1..N, rebuilt only when the number of points or the data changed
    if (isAuto(GO_X_DATA_MODE_PROPERTY_NAME_STR)) {
        GOVectorProperty* sp
            = static_cast<GOVectorProperty*>(findProperty(GO_X_DATA_PROPERTY_NAME_STR));
        if (xDataChanged || yDataChanged || hasChanged(GO_X_DATA_MODE_PROPERTY_NAME_STR)
            || sp->values().size() != count) {
            std::vector<double> xs(count);
            for (size_t i = 0; i < count; ++i) {
                xs[i] = (static_cast<double>(i) + 1.0);
            }
            sp->data(xs);
        }
    }
    // MarkerIndices follows the number of points until it is set
    auto* markerIndices = dynamic_cast<GOArrayOfProperty*>(
        findProperty(GO_MARKER_INDICES_PROPERTY_NAME_STR, false));
    if (markerIndices) {
        if (hasChanged(GO_MARKER_INDICES_PROPERTY_NAME_STR)) {
            markerIndicesManual = true;
            clearChanged(GO_MARKER_INDICES_PROPERTY_NAME_STR);
        }
        if (!markerIndicesManual && markerIndices->data().elementCount() != count) {
            double* values = static_cast<double*>(
                ArrayOf::allocateArrayOf(NLS_DOUBLE, count, stringVector(), false));
            for (size_t k = 0; k < count; ++k) {
                values[k] = static_cast<double>(k + 1);
            }
            markerIndices->data(ArrayOf(NLS_DOUBLE, Dimensions(1, count), values));
            clearChanged(GO_MARKER_INDICES_PROPERTY_NAME_STR);
        }
    }
    seenDataRevision = vectorPropertyRevision();
}
//=============================================================================
void
GOLineSeries::paintMe(RenderInterface& gc)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    double width(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
    gc.lineWidth(width);
    GOColorProperty* lc = (GOColorProperty*)findProperty(GO_COLOR_PROPERTY_NAME_STR);
    // the data are read in place; only polar data are converted to a copy, and no Z reads 0
    std::vector<double> polarXs;
    std::vector<double> polarYs;
    const bool polar = buildPolarLineData(this, polarXs, polarYs);
    const std::vector<double>& xs = polar
        ? polarXs
        : static_cast<GOVectorProperty*>(findProperty(GO_X_DATA_PROPERTY_NAME_STR))->values();
    const std::vector<double>& ys = polar
        ? polarYs
        : static_cast<GOVectorProperty*>(findProperty(GO_Y_DATA_PROPERTY_NAME_STR))->values();
    const std::vector<double>& zs
        = static_cast<GOVectorProperty*>(findProperty(GO_Z_DATA_PROPERTY_NAME_STR))->values();
    if (xs.size() != ys.size() || (!zs.empty() && zs.size() != ys.size())) {
        return;
    }
    std::wstring lineStyle = findStringProperty(GO_LINE_STYLE_PROPERTY_NAME_STR);
    RenderInterface::SymbolType typ
        = StringToSymbol(findStringProperty(GO_MARKER_PROPERTY_NAME_STR));
    // brushed points are drawn over the line and its markers
    const std::vector<bool> brushed = brushedPoints(this, xs.size());
    std::vector<double> mxs, mys, mzs;
    GOAxis* parent = static_cast<GOAxis*>(getParentAxis());
    if (parent) {
        // a clipped plain curve with sorted x only maps the points that can be seen
        size_t first = 0;
        size_t last = xs.size();
        if (!polar && typ == RenderInterface::None && brushed.empty() && parent->is2D()
            && stringCheck(GO_CLIPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
            const std::vector<double> xlim
                = parent->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR);
            if (xlim.size() == 2 && !sortedVisibleWindow(xs, xlim[0], xlim[1], first, last)) {
                first = 0;
                last = xs.size();
            }
        }
        parent->reMap(xs.data() + first, ys.data() + first,
            zs.empty() ? nullptr : zs.data() + first, last - first, mxs, mys, mzs);
        GOStringProperty* align = dynamic_cast<GOStringProperty*>(
            findProperty(GO_ALIGN_VERTEX_CENTERS_PROPERTY_NAME_STR, false));
        if (align && align->isEqual(GO_PROPERTY_VALUE_ON_STR) && parent->is2D()) {
            AlignVerticesToPixelCenters(gc, mxs, mys, mzs);
        }
    }
    if (!brushed.empty()) {
        if (!lc->isNone() && lineStyle != GO_PROPERTY_VALUE_NONE_STR) {
            gc.color(lc->data());
            gc.setLineStyle(lineStyle);
            gc.lineSeries(mxs, mys, mzs);
        }
    } else if (!lc->isNone() && lineStyle != GO_PROPERTY_VALUE_NONE_STR) {
        gc.color(lc->data());
        gc.setLineStyle(lineStyle);
        if (typ == RenderInterface::None) {
            // Nothing else reads the mapped points: hand them over without a copy.
            gc.lineSeries(std::move(mxs), std::move(mys), std::move(mzs));
            return;
        }
        gc.lineSeries(mxs, mys, mzs);
    }
    std::vector<double> edgeColor = resolvedRestrictedColor(
        static_cast<GOAutoFlatColorProperty*>(findProperty(GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR)),
        lc->data());
    std::vector<double> faceColor = resolvedRestrictedColor(
        static_cast<GOAutoFlatColorProperty*>(findProperty(GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR)),
        { -1, -1, -1 });
    double sze = findScalarDoubleProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR);
    if (markerIndicesManual) {
        // markers only at the listed points, indices past the data are ignored
        ArrayOf indices(findArrayOfProperty(GO_MARKER_INDICES_PROPERTY_NAME_STR));
        std::vector<double> kxs;
        std::vector<double> kys;
        std::vector<double> kzs;
        if (!indices.isEmpty() && indices.isNumeric()) {
            indices.promoteType(NLS_DOUBLE);
            const double* p = static_cast<const double*>(indices.dataPointer());
            for (indexType k = 0; k < indices.elementCount(); ++k) {
                double index = p[k];
                if (index >= 1. && index <= static_cast<double>(mxs.size())
                    && index == std::floor(index)) {
                    size_t i = static_cast<size_t>(index) - 1;
                    kxs.push_back(mxs[i]);
                    kys.push_back(mys[i]);
                    kzs.push_back(mzs[i]);
                }
            }
        }
        DrawMarkersAtPoints(gc, typ, kxs, kys, kzs, sze, edgeColor, faceColor, width);
    } else {
        DrawMarkersAtPoints(gc, typ, mxs, mys, mzs, sze, edgeColor, faceColor, width);
    }
    if (!brushed.empty()) {
        paintBrushedLine(gc, brushed, brushColor(this), mxs, mys, mzs);
    }
}
//=============================================================================
std::vector<double>
GOLineSeries::getLimits()
{
    if (stringCheck(GO_TAG_PROPERTY_NAME_STR, L"__web_floor_projection__")) {
        return {};
    }
    if (!limitsDirty) {
        return limits;
    }
    const std::vector<double>& zs
        = static_cast<GOVectorProperty*>(findProperty(GO_Z_DATA_PROPERTY_NAME_STR))->values();
    limits.resize(0);
    limits.reserve(12);
    // the data are read in place; only polar data are converted to a copy
    std::vector<double> xs;
    std::vector<double> ys;
    if (buildPolarLineData(this, xs, ys)) {
        appendPointsExtent(limits, xs, ys, zs);
    } else {
        appendPointsExtent(limits,
            static_cast<GOVectorProperty*>(findProperty(GO_X_DATA_PROPERTY_NAME_STR))->values(),
            static_cast<GOVectorProperty*>(findProperty(GO_Y_DATA_PROPERTY_NAME_STR))->values(),
            zs);
    }
    limits.push_back(0);
    limits.push_back(0);
    limits.push_back(0);
    limits.push_back(0);
    limitsDirty = false;
    return limits;
}
//=============================================================================
std::vector<double>
GOLineSeries::getLimitsInRange(const std::vector<double>& box, const std::array<bool, 3>& logScale)
{
    std::vector<double> full(getLimits());
    if (full.empty()) {
        return full;
    }
    const std::vector<double>& zs
        = static_cast<GOVectorProperty*>(findProperty(GO_Z_DATA_PROPERTY_NAME_STR))->values();
    LimitsRange range(box, logScale);
    LimitsInRangeAccumulator visible(range);
    std::vector<double> xs;
    std::vector<double> ys;
    if (buildPolarLineData(this, xs, ys)) {
        visible.addPolyline(xs, ys, zs);
    } else {
        visible.addPolyline(
            static_cast<GOVectorProperty*>(findProperty(GO_X_DATA_PROPERTY_NAME_STR))->values(),
            static_cast<GOVectorProperty*>(findProperty(GO_Y_DATA_PROPERTY_NAME_STR))->values(),
            zs);
    }
    return visible.result(full);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
