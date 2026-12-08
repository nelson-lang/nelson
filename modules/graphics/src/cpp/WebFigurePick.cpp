//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
// SPDX-License-Identifier: LGPL-3.0-or-later
//=============================================================================
#include "WebFigureBridgeExports.hpp"
#include "WebFigureAxesMetadata.hpp"
#include "GOFigureMouseEvents.hpp"
#include "GOFigure.hpp"
#include "GOFiguresManager.hpp"
#include "GOFigureHost.hpp"
#include "GOAxis.hpp"
#include "GOHelpers.hpp"
#include "GOLineSeries.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "RenderWeb.hpp"
#include "WebFigureRenderMutex.hpp"
#include "StringHelpers.hpp"
#include "characters_encoding.hpp"
#include <nlohmann/json.hpp>
#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <utility>
#include <limits>
//=============================================================================
namespace {
std::vector<double>
numericData(Nelson::GraphicsObject* object, const std::wstring& name)
{
    auto* property = object->findProperty(name, false);
    if (property == nullptr) {
        return {};
    }
    Nelson::ArrayOf value = property->get();
    if (!value.isNumeric() || value.isComplex()) {
        return {};
    }
    value.promoteType(Nelson::NLS_DOUBLE);
    const auto* data = static_cast<const double*>(value.dataPointer());
    return value.isEmpty() ? std::vector<double>()
                           : std::vector<double>(data, data + value.elementCount());
}
//=============================================================================
Nelson::GOAxis*
parentAxes(Nelson::GraphicsObject* object)
{
    while (object != nullptr) {
        if (auto* axis = dynamic_cast<Nelson::GOAxis*>(object)) {
            return axis;
        }
        auto* property = dynamic_cast<Nelson::GOGObjectsProperty*>(
            object->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
        const auto parents = property ? property->data() : std::vector<Nelson::int64>();
        object = parents.empty() ? nullptr : Nelson::findGraphicsObject(parents[0], false);
    }
    return nullptr;
}
//=============================================================================
// A value in a data tip row Format: 'auto', 'usd', 'percentage', 'degrees' or a
// format with one numeric conversion (anything else falls back to 'auto').
std::string
formatTipValue(double value, const std::string& format)
{
    char buffer[128];
    auto print = [&](const char* pattern, auto argument) {
        std::snprintf(buffer, sizeof(buffer), pattern, argument);
        return std::string(buffer);
    };
    if (format == "usd") {
        return value < 0 ? "-$" + print("%.2f", -value) : "$" + print("%.2f", value);
    }
    if (format == "percentage") {
        return print("%g", value) + "%";
    }
    if (format == "degrees") {
        return print("%g", value) + "\u00b0";
    }
    int conversions = 0;
    char conversion = 0;
    for (size_t k = 0; k < format.size(); ++k) {
        if (format[k] != '%') {
            continue;
        }
        if (k + 1 < format.size() && format[k + 1] == '%') {
            ++k;
            continue;
        }
        size_t end = k + 1;
        while (end < format.size() && std::strchr("-+ #0123456789.", format[end]) != nullptr) {
            ++end;
        }
        conversion = end < format.size() ? format[end] : 0;
        ++conversions;
        k = end;
    }
    if (format != "auto" && conversions == 1 && conversion != 0) {
        if (std::strchr("eEfgG", conversion) != nullptr) {
            return print(format.c_str(), value);
        }
        if (std::strchr("di", conversion) != nullptr) {
            return print(format.c_str(), static_cast<int>(std::llround(value)));
        }
    }
    return print("%.7g", value);
}
//=============================================================================
std::string
tipCellText(const Nelson::ArrayOf& element, const std::string& format)
{
    if (element.isRowVectorCharacterArray() || element.isScalarStringArray()) {
        return Nelson::wstring_to_utf8(Nelson::ArrayOf(element).asWideString());
    }
    if ((element.isNumeric() || element.isLogical()) && element.isScalar()
        && !element.isComplex()) {
        return formatTipValue(Nelson::ArrayOf(element).asDoubleScalar(), format);
    }
    return std::string();
}
//=============================================================================
// The text of one data tip row at data point `index` (0-based) of `count` points.
std::string
tipRowText(Nelson::GraphicsObject* object, const Nelson::ArrayOf& rowValue,
    const std::string& format, size_t index, size_t count, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs)
{
    if (rowValue.isRowVectorCharacterArray()) {
        const std::wstring name = Nelson::ArrayOf(rowValue).asWideString();
        const std::vector<double>* known = nullptr;
        if (Nelson::StringHelpers::iequals(name, GO_X_DATA_PROPERTY_NAME_STR)) {
            known = &xs;
        } else if (Nelson::StringHelpers::iequals(name, GO_Y_DATA_PROPERTY_NAME_STR)) {
            known = &ys;
        } else if (Nelson::StringHelpers::iequals(name, GO_Z_DATA_PROPERTY_NAME_STR)) {
            known = &zs;
        }
        const std::vector<double> values = known ? *known : numericData(object, name);
        if (values.size() == count) {
            return formatTipValue(values[index], format);
        }
        return values.size() == 1 ? formatTipValue(values[0], format) : std::string();
    }
    if (rowValue.elementCount() != count && !rowValue.isScalar()) {
        return std::string();
    }
    const size_t at = rowValue.isScalar() ? 0 : index;
    if (rowValue.isCell()) {
        const auto* elements = static_cast<const Nelson::ArrayOf*>(rowValue.dataPointer());
        return tipCellText(elements[at], format);
    }
    if (rowValue.isStringArray()) {
        const auto* elements = static_cast<const Nelson::ArrayOf*>(rowValue.dataPointer());
        return elements[at].isRowVectorCharacterArray()
            ? Nelson::wstring_to_utf8(Nelson::ArrayOf(elements[at]).asWideString())
            : std::string();
    }
    if ((rowValue.isNumeric() || rowValue.isLogical()) && !rowValue.isComplex()) {
        Nelson::ArrayOf values(rowValue);
        values.promoteType(Nelson::NLS_DOUBLE);
        return formatTipValue(static_cast<const double*>(values.dataPointer())[at], format);
    }
    return std::string();
}
//=============================================================================
// Rows set on the DataTipTemplate of the series replace the X/Y/Z lines of the tip.
nlohmann::json
dataTipRowsJson(Nelson::GraphicsObject* object, size_t index, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs)
{
    auto* templateProperty = dynamic_cast<Nelson::GOGObjectsProperty*>(
        object->findProperty(GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR, false));
    Nelson::GraphicsObject* tipTemplate = (templateProperty && !templateProperty->data().empty())
        ? Nelson::findGraphicsObject(templateProperty->data()[0], false)
        : nullptr;
    auto* rowsProperty = tipTemplate
        ? tipTemplate->findProperty(GO_DATA_TIP_ROWS_PROPERTY_NAME_STR, false)
        : nullptr;
    if (rowsProperty == nullptr) {
        return nullptr;
    }
    const Nelson::ArrayOf rows = rowsProperty->get();
    if (rows.isEmpty() || !rows.isClassType()) {
        return nullptr;
    }
    nlohmann::json result = nlohmann::json::array();
    try {
        const Nelson::ArrayOfVector labels = rows.fieldAsList("Label");
        const Nelson::ArrayOfVector values = rows.fieldAsList("Value");
        const Nelson::ArrayOfVector formats = rows.fieldAsList("Format");
        // datetime, duration and categorical values come as their text
        Nelson::ArrayOfVector texts;
        if (rows.isField("ValueText")) {
            texts = rows.fieldAsList("ValueText");
        }
        for (size_t k = 0; k < labels.size() && k < values.size() && k < formats.size(); ++k) {
            const std::string format = formats[k].isRowVectorCharacterArray()
                ? Nelson::wstring_to_utf8(Nelson::ArrayOf(formats[k]).asWideString())
                : std::string("auto");
            result.push_back(
                { { "label",
                      labels[k].isRowVectorCharacterArray()
                          ? Nelson::wstring_to_utf8(Nelson::ArrayOf(labels[k]).asWideString())
                          : std::string() },
                    { "value",
                        tipRowText(object,
                            (values[k].isClassType() && k < texts.size() && texts[k].isCell()
                                && !texts[k].isEmpty())
                                ? texts[k]
                                : values[k],
                            format, index, xs.size(), xs, ys, zs) } });
        }
    } catch (...) {
        return nullptr;
    }
    return result;
}
//=============================================================================
// DatatipsPlacementMethod 'interpolate' of the axes places the tip of a line on its segments.
bool
interpolatesTips(Nelson::GraphicsObject* axis, Nelson::GraphicsObject* object)
{
    if (object->getType() != L"line") {
        return false;
    }
    const Nelson::ArrayOf method = Nelson::axesInteractionOption(axis, "DatatipsPlacementMethod");
    return (method.isRowVectorCharacterArray() || method.isScalarStringArray())
        && method.asWideString() == L"interpolate";
}
//=============================================================================
// Data value at fraction t between a and b, along a logarithmic axis in decades.
double
interpolatedValue(double a, double b, double t, bool logarithmic)
{
    if (logarithmic && a > 0 && b > 0) {
        return std::pow(10.0, std::log10(a) + t * (std::log10(b) - std::log10(a)));
    }
    return a + t * (b - a);
}
//=============================================================================
// Nearest point of the segments of a line to the pointer, in pixels, when nearer than
// `best` (the distance to the nearest vertex): its segment, its fraction along that
// segment and its pixel.
bool
nearestSegmentPoint(Nelson::RenderWeb& renderer, double pixelX, double pixelY,
    const std::vector<double>& mx, const std::vector<double>& my, const std::vector<double>& mz,
    double best, size_t& segment, double& fraction, double& px, double& py)
{
    bool found = false;
    for (size_t i = 0; i + 1 < mx.size(); ++i) {
        double ax = 0, ay = 0, bx = 0, by = 0, depth = 0;
        bool clippedA = false, clippedB = false;
        renderer.toPixels(mx[i], my[i], mz[i], ax, ay, depth, clippedA);
        renderer.toPixels(mx[i + 1], my[i + 1], mz[i + 1], bx, by, depth, clippedB);
        const double length2 = (bx - ax) * (bx - ax) + (by - ay) * (by - ay);
        if (clippedA || clippedB || !std::isfinite(length2) || length2 == 0) {
            continue;
        }
        const double t = std::clamp(
            ((pixelX - ax) * (bx - ax) + (pixelY - ay) * (by - ay)) / length2, 0.0, 1.0);
        const double qx = ax + t * (bx - ax);
        const double qy = ay + t * (by - ay);
        const double distance = std::hypot(qx - pixelX, qy - pixelY);
        if (distance < best) {
            best = distance;
            segment = i;
            fraction = t;
            px = qx;
            py = qy;
            found = true;
        }
    }
    return found;
}
//=============================================================================
// Data values of a cartesian line at `fraction` of `segment`, written at the start of the
// segment (the index of an interpolated tip).
void
interpolateCartesianTip(Nelson::GraphicsObject* axis, size_t segment, double fraction,
    std::vector<double>& xs, std::vector<double>& ys, std::vector<double>& zs)
{
    xs[segment] = interpolatedValue(xs[segment], xs[segment + 1], fraction,
        axis->findStringProperty(GO_X_SCALE_PROPERTY_NAME_STR) == L"log");
    ys[segment] = interpolatedValue(ys[segment], ys[segment + 1], fraction,
        axis->findStringProperty(GO_Y_SCALE_PROPERTY_NAME_STR) == L"log");
    zs[segment] = interpolatedValue(zs[segment], zs[segment + 1], fraction,
        axis->findStringProperty(GO_Z_SCALE_PROPERTY_NAME_STR) == L"log");
}
//=============================================================================
// Theta (in the ThetaAxisUnits of the axes) and r of a polar line at `fraction` of the
// segment from vertex `index` (0 for the vertex itself). r goes linearly along the drawn
// chord; theta is weighted by the drawn radii of the ends (xs, ys: drawn coordinates):
// w = t * r2 / ((1 - t) * r1 + t * r2).
void
setPolarPosition(Nelson::GraphicsObject* axis, Nelson::GraphicsObject* object, size_t index,
    double fraction, const std::vector<double>& xs, const std::vector<double>& ys,
    nlohmann::json& result)
{
    const auto thetas = numericData(object, GO_THETA_DATA_PROPERTY_NAME_STR);
    const auto radii = numericData(object, GO_R_DATA_PROPERTY_NAME_STR);
    if (index >= thetas.size() || index >= radii.size()) {
        return;
    }
    double theta = thetas[index];
    double radius = radii[index];
    if (fraction > 0 && index + 1 < thetas.size() && index + 1 < radii.size()
        && index + 1 < xs.size()) {
        const double r1 = std::hypot(xs[index], ys[index]);
        const double r2 = std::hypot(xs[index + 1], ys[index + 1]);
        const double weight = (1 - fraction) * r1 + fraction * r2;
        const double w = weight > 0 ? fraction * r2 / weight : fraction;
        theta += (thetas[index + 1] - thetas[index]) * w;
        radius += (radii[index + 1] - radii[index]) * fraction;
    }
    constexpr double pi = 3.141592653589793238462643383279502884;
    const bool degrees = !axis->stringCheck(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, L"radians");
    result["position"] = { degrees ? theta * 180.0 / pi : theta, radius };
    result["labels"] = { "Theta", "R" };
}
//=============================================================================
nlohmann::json
pickPoint(
    Nelson::GOFigure* figure, double x, double y, Nelson::int64 selected = 0, double sample = 0)
{
    const auto picked = selected > 0 ? selected : Nelson::pickObjectAtPixel(figure, x, y);
    auto* object = Nelson::findGraphicsObject(picked, false);
    auto* axis = parentAxes(object);
    nlohmann::json result = { { "found", false } };
    if (object == nullptr || axis == nullptr || axis->getParentFigure() != figure
        || object->findStringProperty(GO_VISIBLE_PROPERTY_NAME_STR) != L"on") {
        return result;
    }
    result["objectHandle"] = picked;
    result["axesHandle"] = Nelson::findGraphicsObjectHandle(axis);
    auto xs = numericData(object, GO_X_DATA_PROPERTY_NAME_STR);
    auto ys = numericData(object, GO_Y_DATA_PROPERTY_NAME_STR);
    auto zs = numericData(object, GO_Z_DATA_PROPERTY_NAME_STR);
    // a line of a polar axes is picked where it is drawn and reported as theta and r
    const bool polar = Nelson::buildPolarLineData(object, xs, ys);
    if (polar) {
        zs.clear();
    }
    if (xs.empty() || ys.empty()) {
        return result;
    }
    if (!zs.empty() && xs.size() * ys.size() == zs.size()
        && (xs.size() != zs.size() || ys.size() != zs.size())) {
        const auto gridX = xs;
        const auto gridY = ys;
        xs.resize(zs.size());
        ys.resize(zs.size());
        for (size_t i = 0; i < zs.size(); ++i) {
            xs[i] = gridX[i / gridY.size()];
            ys[i] = gridY[i % gridY.size()];
        }
    }
    if (xs.size() != ys.size()) {
        return result;
    }
    if (zs.size() != xs.size()) {
        zs.assign(xs.size(), 0.0);
    }
    Nelson::RenderWeb renderer(0, 0, figure->getWidth(), figure->getHeight());
    axis->setupProjectionOnly(renderer, false);
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    double best = std::numeric_limits<double>::infinity();
    size_t index = 0;
    const double pixelX = x * figure->getRenderScale();
    const double pixelY = y * figure->getRenderScale();
    for (size_t i = 0; i < mx.size(); ++i) {
        if (selected > 0
            && i != static_cast<size_t>(std::clamp(sample, 1.0, double(mx.size())) - 1)) {
            continue;
        }
        double px = 0, py = 0, depth = 0;
        bool clipped = false;
        renderer.toPixels(mx[i], my[i], mz[i], px, py, depth, clipped);
        const double distance = std::hypot(px - pixelX, py - pixelY);
        if (!clipped && std::isfinite(distance) && distance < best) {
            best = distance;
            index = i;
        }
    }
    if (std::isfinite(best)) {
        result["found"] = true;
        result["count"] = xs.size();
        double px = 0, py = 0, depth = 0;
        bool clipped = false;
        renderer.toPixels(mx[index], my[index], mz[index], px, py, depth, clipped);
        // DatatipsPlacementMethod 'interpolate': the tip goes to the nearest point of the
        // segments when nearer than the vertex; its index is the start of the segment
        double fraction = 0;
        size_t segment = 0;
        if (selected == 0 && interpolatesTips(axis, object)
            && nearestSegmentPoint(renderer, pixelX, pixelY, mx, my, mz,
                std::hypot(px - pixelX, py - pixelY), segment, fraction, px, py)) {
            index = segment;
            if (!polar) {
                interpolateCartesianTip(axis, segment, fraction, xs, ys, zs);
            }
        }
        result["index"] = index + 1;
        result["position"] = { xs[index], ys[index], zs[index] };
        if (polar) {
            setPolarPosition(axis, object, index, fraction, xs, ys, result);
        }
        result["pixel"] = { px, py };
        nlohmann::json rows = dataTipRowsJson(object, index, xs, ys, zs);
        if (!rows.is_null()) {
            result["rows"] = std::move(rows);
        }
    }
    return result;
}
//=============================================================================
} // namespace
//=============================================================================
extern "C" NLSGRAPHICS_IMPEXP bool
nlsWebGuiInspectDataPoint(int64_t handle, int64_t object, double sample,
    void (*sink)(void*, const char*, int), void* context)
{
    const std::lock_guard<std::recursive_mutex> lock(Nelson::webFigureRenderMutex());
    auto* host = Nelson::getFigure(handle);
    auto* figure = host ? host->hostFigure() : nullptr;
    if (!figure || !std::isfinite(sample)) {
        return false;
    }
    const std::string result = pickPoint(figure, 0, 0, object, std::round(sample)).dump();
    sink(context, result.data(), static_cast<int>(result.size()));
    return true;
}
//=============================================================================
extern "C" NLSGRAPHICS_IMPEXP bool
nlsWebGuiPickDataPoint(
    int64_t handle, double x, double y, void (*sink)(void*, const char*, int), void* context)
{
    const std::lock_guard<std::recursive_mutex> lock(Nelson::webFigureRenderMutex());
    auto* host = Nelson::getFigure(handle);
    auto* figure = host ? host->hostFigure() : nullptr;
    if (figure == nullptr || !std::isfinite(x) || !std::isfinite(y)) {
        return false;
    }
    const std::string result = pickPoint(figure, x, y).dump();
    sink(context, result.data(), static_cast<int>(result.size()));
    return true;
}
//=============================================================================
