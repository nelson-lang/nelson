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
#include <cstdio>
#include <cstring>
#include <limits>
#include <tuple>
#include "DataTipModel.hpp"
#include "GOAxis.hpp"
#include "RenderHelpers.hpp"
#include "GOHelpers.hpp"
#include "GOAxisDatetimeTicks.hpp"
#include "GOPrivateFunctions.hpp"
#include "Evaluator.hpp"
#include "NelsonConfiguration.hpp"
#include "GOLineSeries.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOVectorProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "StringHelpers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::vector<double>
numericData(GraphicsObject* object, const std::wstring& name);
//=============================================================================
static bool
pointsFromVectorsOnly(GraphicsObject* series);
//=============================================================================
static std::string
groupThousands(const std::string& digits);
//=============================================================================
static std::wstring
tipCellText(const ArrayOf& element, const std::string& format);
//=============================================================================
static std::wstring
tipRowText(GraphicsObject* object, const ArrayOf& rowValue, const std::string& format, size_t index,
    const std::vector<double>& xs, const std::vector<double>& ys, const std::vector<double>& zs);
//=============================================================================
static std::vector<DataTipRowText>
defaultRowTexts(GraphicsObject* series, size_t index, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs);
//=============================================================================
static std::wstring
axisValueText(GraphicsObject* series, int k, double value, const std::string& format);
//=============================================================================
static bool
functionRowValues(GraphicsObject* series, const ArrayOf& function, ArrayOf& values);
//=============================================================================
static bool
namedRowText(GraphicsObject* series, const std::wstring& name, const std::string& format,
    size_t index, std::wstring& text);
//=============================================================================
static bool
isPolarSeries(GraphicsObject* series);
//=============================================================================
static bool
imagePoints(GraphicsObject* image, DataTipPoints& points);
//=============================================================================
bool
supportsDataTips(GraphicsObject* series)
{
    if (series == nullptr) {
        return false;
    }
    // an image has no template: its rows are fixed
    if (series->isType(GO_PROPERTY_VALUE_IMAGE_STR)) {
        return true;
    }
    static const wchar_t* const types[] = { GO_PROPERTY_VALUE_LINE_STR, GO_PROPERTY_VALUE_STAIR_STR,
        GO_PROPERTY_VALUE_STEM_STR, GO_PROPERTY_VALUE_SCATTER_STR,
        GO_PROPERTY_VALUE_BUBBLE_CHART_STR, GO_PROPERTY_VALUE_BAR_STR, GO_PROPERTY_VALUE_AREA_STR,
        GO_PROPERTY_VALUE_SURFACE_STR, GO_PROPERTY_VALUE_PATCH_STR, GO_PROPERTY_VALUE_ERRORBAR_STR,
        GO_PROPERTY_VALUE_HISTOGRAM_STR, GO_PROPERTY_VALUE_CONTOUR_STR };
    for (const wchar_t* type : types) {
        if (series->isType(type)) {
            return series->findProperty(GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR, false) != nullptr;
        }
    }
    return false;
}
//=============================================================================
bool
dataTipPoints(GraphicsObject* series, DataTipPoints& points)
{
    points = DataTipPoints();
    if (series == nullptr) {
        return false;
    }
    if (series->isType(GO_PROPERTY_VALUE_IMAGE_STR)) {
        return imagePoints(series, points);
    }
    if (series->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)) {
        // a bin is picked at the middle of the end of its bar
        const std::vector<double> edges = numericData(series, GO_BIN_EDGES_PROPERTY_NAME_STR);
        const std::vector<double> counts = numericData(series, GO_VALUES_PROPERTY_NAME_STR);
        if (edges.size() < 2 || counts.size() + 1 != edges.size()) {
            return false;
        }
        for (size_t k = 0; k < counts.size(); ++k) {
            points.xs.push_back((edges[k] + edges[k + 1]) / 2.);
            points.ys.push_back(counts[k]);
        }
        if (series->stringCheck(GO_ORIENTATION_PROPERTY_NAME_STR, L"horizontal")) {
            std::swap(points.xs, points.ys);
        }
        points.zs.assign(points.xs.size(), 0.0);
        return true;
    }
    points.xs = numericData(series, GO_X_DATA_PROPERTY_NAME_STR);
    points.ys = numericData(series, GO_Y_DATA_PROPERTY_NAME_STR);
    points.zs = numericData(series, GO_Z_DATA_PROPERTY_NAME_STR);
    points.polar = buildPolarLineData(series, points.xs, points.ys);
    if (points.polar) {
        points.zs.clear();
        points.thetas = numericData(series, GO_THETA_DATA_PROPERTY_NAME_STR);
        points.radii = numericData(series, GO_R_DATA_PROPERTY_NAME_STR);
    }
    // a line given its y values only counts its points
    if (points.xs.empty() && !points.ys.empty()) {
        points.xs.resize(points.ys.size());
        for (size_t k = 0; k < points.xs.size(); ++k) {
            points.xs[k] = static_cast<double>(k + 1);
        }
    }
    if (points.xs.empty() || points.ys.empty()) {
        return false;
    }
    // surface data: one x per column, one y per row
    if (!points.zs.empty() && points.xs.size() * points.ys.size() == points.zs.size()
        && (points.xs.size() != points.zs.size() || points.ys.size() != points.zs.size())) {
        const std::vector<double> gridX = points.xs;
        const std::vector<double> gridY = points.ys;
        points.xs.resize(points.zs.size());
        points.ys.resize(points.zs.size());
        for (size_t i = 0; i < points.zs.size(); ++i) {
            points.xs[i] = gridX[i / gridY.size()];
            points.ys[i] = gridY[i % gridY.size()];
        }
    }
    if (points.xs.size() != points.ys.size()) {
        return false;
    }
    points.threeD = points.zs.size() == points.xs.size();
    if (!points.threeD) {
        points.zs.assign(points.xs.size(), 0.0);
    }
    return true;
}
//=============================================================================
std::string
formatDataTipValue(double value, const std::string& format)
{
    char buffer[128];
    auto print = [&](const char* pattern, auto argument) {
        std::snprintf(buffer, sizeof(buffer), pattern, argument);
        return std::string(buffer);
    };
    if (std::isnan(value)) {
        return "NaN";
    }
    if (std::isinf(value)) {
        return value < 0 ? "-Inf" : "Inf";
    }
    struct Currency
    {
        const char* name;
        const char* symbol;
        bool cents;
    };
    static const Currency currencies[] = { { "usd", "$", true }, { "eur", "\xE2\x82\xAC", true },
        { "gbp", "\xC2\xA3", true }, { "jpy", "\xC2\xA5", false } };
    for (const Currency& currency : currencies) {
        if (format == currency.name) {
            const std::string digits = currency.cents ? print("%.2f", std::fabs(value))
                                                      : print("%.0f", std::fabs(value));
            return std::string(value < 0 ? "-" : "") + currency.symbol + groupThousands(digits);
        }
    }
    if (format == "percentage") {
        return print("%g", value) + "%";
    }
    if (format == "degrees") {
        return print("%g", value) + "\xC2\xB0";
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
    // six significant digits; a large value is written in full rather than with an exponent
    std::string text = print("%g", value);
    if (text.find("e+") != std::string::npos) {
        text = print("%.0f", std::strtod(text.c_str(), nullptr));
    }
    return text;
}
//=============================================================================
GraphicsObject*
dataTipTemplateOf(GraphicsObject* series)
{
    auto* templateProperty = series ? dynamic_cast<GOGObjectsProperty*>(series->findProperty(
                                          GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR, false))
                                    : nullptr;
    return (templateProperty && !templateProperty->data().empty())
        ? findGraphicsObject(templateProperty->data()[0], false)
        : nullptr;
}
//=============================================================================
// the last series read; a large one is copied once, not at each step of a data tip
static GraphicsObject* cachedSeries = nullptr;
static uint64_t cachedRevision = 0;
static bool cacheValid = false;
static DataTipPoints cached;
//=============================================================================
void
forgetSharedDataTipPoints(GraphicsObject* series)
{
    if (series == cachedSeries) {
        cacheValid = false;
        cachedSeries = nullptr;
        cached = DataTipPoints();
    }
}
//=============================================================================
DataTipPoints*
sharedDataTipPoints(GraphicsObject* series)
{
    static DataTipPoints scratch;
    if (series == nullptr) {
        return nullptr;
    }
    const bool cacheable = pointsFromVectorsOnly(series);
    if (cacheable && cacheValid && series == cachedSeries
        && cachedRevision == vectorPropertyRevision()) {
        return &cached;
    }
    DataTipPoints points;
    if (!dataTipPoints(series, points)) {
        cacheValid = false;
        return nullptr;
    }
    if (!cacheable || points.polar) {
        scratch = std::move(points);
        return &scratch;
    }
    cached = std::move(points);
    cachedSeries = series;
    cachedRevision = vectorPropertyRevision();
    cacheValid = true;
    return &cached;
}
//=============================================================================
std::vector<DataTipRowText>
dataTipRowTexts(GraphicsObject* series, size_t index, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs, bool& customRows)
{
    customRows = false;
    if (series != nullptr && series->isType(GO_PROPERTY_VALUE_IMAGE_STR)) {
        return index < xs.size() && index < ys.size()
            ? imageDataTipRowTexts(series, index, xs[index], ys[index])
            : std::vector<DataTipRowText>();
    }
    GraphicsObject* tipTemplate = dataTipTemplateOf(series);
    GOGenericProperty* rowsProperty = tipTemplate
        ? tipTemplate->findProperty(GO_DATA_TIP_ROWS_PROPERTY_NAME_STR, false)
        : nullptr;
    ArrayOf rows = rowsProperty ? rowsProperty->get() : ArrayOf();
    if (rowsProperty == nullptr || rows.isEmpty() || !rows.isClassType()) {
        return defaultRowTexts(series, index, xs, ys, zs);
    }
    std::vector<DataTipRowText> result;
    try {
        const ArrayOfVector labels = rows.fieldAsList("Label");
        const ArrayOfVector values = rows.fieldAsList("Value");
        const ArrayOfVector formats = rows.fieldAsList("Format");
        // datetime, duration and categorical values come as their text
        ArrayOfVector texts;
        if (rows.isField("ValueText")) {
            texts = rows.fieldAsList("ValueText");
        }
        for (size_t k = 0; k < labels.size() && k < values.size() && k < formats.size(); ++k) {
            const std::string format = formats[k].isRowVectorCharacterArray()
                ? wstring_to_utf8(ArrayOf(formats[k]).asWideString())
                : std::string("auto");
            const bool hasText = k < texts.size() && texts[k].isCell() && !texts[k].isEmpty();
            const ArrayOf& value = hasText ? texts[k] : values[k];
            result.push_back(
                { labels[k].isRowVectorCharacterArray() ? ArrayOf(labels[k]).asWideString()
                                                        : std::wstring(),
                    tipRowText(series, value, format, index, xs, ys, zs) });
        }
    } catch (...) {
        return defaultRowTexts(series, index, xs, ys, zs);
    }
    customRows = true;
    return result;
}
//=============================================================================
static std::vector<double>
numericData(GraphicsObject* object, const std::wstring& name)
{
    auto* property = object->findProperty(name, false);
    if (property == nullptr) {
        return {};
    }
    // the values of a vector property are doubles already: one copy, not two
    if (auto* vector = dynamic_cast<GOVectorProperty*>(property)) {
        return vector->data();
    }
    ArrayOf value = property->get();
    if (!(value.isNumeric() || value.isLogical()) || value.isComplex() || value.isSparse()) {
        return {};
    }
    value.promoteType(NLS_DOUBLE);
    const auto* data = static_cast<const double*>(value.dataPointer());
    return value.isEmpty() ? std::vector<double>()
                           : std::vector<double>(data, data + value.elementCount());
}
//=============================================================================
static std::string
groupThousands(const std::string& digits)
{
    const size_t point = digits.find('.');
    std::string whole = digits.substr(0, point);
    const std::string rest = point == std::string::npos ? std::string() : digits.substr(point);
    for (int k = static_cast<int>(whole.size()) - 3; k > 0; k -= 3) {
        whole.insert(static_cast<size_t>(k), ",");
    }
    return whole + rest;
}
//=============================================================================
static std::wstring
tipCellText(const ArrayOf& element, const std::string& format)
{
    if (element.isRowVectorCharacterArray() || element.isScalarStringArray()) {
        return ArrayOf(element).asWideString();
    }
    if ((element.isNumeric() || element.isLogical()) && element.isScalar()
        && !element.isComplex()) {
        return utf8_to_wstring(formatDataTipValue(ArrayOf(element).asDoubleScalar(), format));
    }
    return std::wstring();
}
//=============================================================================
static std::wstring
tipRowText(GraphicsObject* object, const ArrayOf& rowValue, const std::string& format, size_t index,
    const std::vector<double>& xs, const std::vector<double>& ys, const std::vector<double>& zs)
{
    const size_t count = xs.size();
    if (rowValue.isRowVectorCharacterArray()) {
        const std::wstring name = ArrayOf(rowValue).asWideString();
        const std::vector<double>* known = nullptr;
        int k = -1;
        if (StringHelpers::iequals(name, GO_X_DATA_PROPERTY_NAME_STR)) {
            known = &xs;
            k = 0;
        } else if (StringHelpers::iequals(name, GO_Y_DATA_PROPERTY_NAME_STR)) {
            known = &ys;
            k = 1;
        } else if (StringHelpers::iequals(name, GO_Z_DATA_PROPERTY_NAME_STR)) {
            known = &zs;
            k = 2;
        }
        std::wstring text;
        if (k < 0 && namedRowText(object, name, format, index, text)) {
            return text;
        }
        // the data of the series is read in place, other data is fetched
        std::vector<double> fetched;
        if (known == nullptr) {
            fetched = numericData(object, name);
        }
        const std::vector<double>& values = known ? *known : fetched;
        if (index < values.size() && values.size() == count) {
            return k < 0 ? utf8_to_wstring(formatDataTipValue(values[index], format))
                         : axisValueText(object, k, values[index], format);
        }
        return values.size() == 1 ? utf8_to_wstring(formatDataTipValue(values[0], format))
                                  : std::wstring();
    }
    if (rowValue.isFunctionHandle()) {
        ArrayOf values;
        return functionRowValues(object, rowValue, values)
            ? tipRowText(object, values, format, index, xs, ys, zs)
            : std::wstring();
    }
    if (rowValue.elementCount() != count && !rowValue.isScalar()) {
        return std::wstring();
    }
    const size_t at = rowValue.isScalar() ? 0 : index;
    if (rowValue.isCell()) {
        const auto* elements = static_cast<const ArrayOf*>(rowValue.dataPointer());
        return tipCellText(elements[at], format);
    }
    if (rowValue.isStringArray()) {
        const auto* elements = static_cast<const ArrayOf*>(rowValue.dataPointer());
        return elements[at].isRowVectorCharacterArray() ? ArrayOf(elements[at]).asWideString()
                                                        : std::wstring();
    }
    if ((rowValue.isNumeric() || rowValue.isLogical()) && !rowValue.isComplex()) {
        ArrayOf values(rowValue);
        values.promoteType(NLS_DOUBLE);
        return utf8_to_wstring(
            formatDataTipValue(static_cast<const double*>(values.dataPointer())[at], format));
    }
    return std::wstring();
}
//=============================================================================
// The default rows, each read like a row of the template naming that data.
static std::vector<DataTipRowText>
defaultRowTexts(GraphicsObject* series, size_t index, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs)
{
    std::vector<DataTipRowText> rows;
    for (const auto& [label, name] : defaultDataTipRowSpecs(series)) {
        rows.push_back({ label,
            tipRowText(series, ArrayOf::characterArray(name), "auto", index, xs, ys, zs) });
    }
    return rows;
}
//=============================================================================
// A value along axis k (0 x, 1 y, 2 z) of the axes of a series: a date on a datetime
// ruler, read in the 'auto' format.
static std::wstring
axisValueText(GraphicsObject* series, int k, double value, const std::string& format)
{
    static const wchar_t* const kinds[3] = { GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR,
        GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR, GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR };
    GOAxis* axis = series->getParentAxis();
    if (format == "auto" && std::isfinite(value) && axis != nullptr
        && axis->findProperty(kinds[k], false) != nullptr
        && axis->stringCheck(kinds[k], L"datetime")) {
        return formatDatetimeText(value, L"MMM dd, uuuu, HH:mm");
    }
    return utf8_to_wstring(formatDataTipValue(value, format));
}
//=============================================================================
// The values of a row given as a function of the x data, or of the x and y data.
static bool
functionRowValues(GraphicsObject* series, const ArrayOf& function, ArrayOf& values)
{
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    FunctionDefPtr funcDef = nullptr;
    GOGenericProperty* xData = series->findProperty(GO_X_DATA_PROPERTY_NAME_STR, false);
    GOGenericProperty* yData = series->findProperty(GO_Y_DATA_PROPERTY_NAME_STR, false);
    if (eval == nullptr || xData == nullptr || yData == nullptr
        || !lookupGraphicsPrivateFunction(eval, "dataTipFunctionValues", funcDef)) {
        return false;
    }
    try {
        ArrayOfVector inputs;
        inputs << function << xData->get() << yData->get();
        ArrayOfVector outputs = funcDef->evaluateFunction(eval, inputs, 1);
        if (outputs.empty() || outputs[0].isFunctionHandle()) {
            return false;
        }
        values = outputs[0];
        return true;
    } catch (...) {
        return false;
    }
}
//=============================================================================
std::vector<std::pair<std::wstring, std::wstring>>
defaultDataTipRowSpecs(GraphicsObject* series)
{
    std::vector<std::pair<std::wstring, std::wstring>> rows;
    if (series == nullptr) {
        return rows;
    }
    if (isPolarSeries(series)) {
        return { { L"Theta", GO_THETA_DATA_PROPERTY_NAME_STR },
            { L"R", GO_R_DATA_PROPERTY_NAME_STR } };
    }
    if (series->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)) {
        return { { L"Value", L"BinCount" }, { L"Bin edges", GO_BIN_EDGES_PROPERTY_NAME_STR } };
    }
    rows = { { L"X", GO_X_DATA_PROPERTY_NAME_STR }, { L"Y", GO_Y_DATA_PROPERTY_NAME_STR } };
    GOGenericProperty* zData = series->findProperty(GO_Z_DATA_PROPERTY_NAME_STR, false);
    if (series->isType(GO_PROPERTY_VALUE_CONTOUR_STR)) {
        rows.push_back({ L"Level", GO_Z_DATA_PROPERTY_NAME_STR });
    } else if (zData != nullptr && !zData->get().isEmpty()) {
        rows.push_back({ L"Z", GO_Z_DATA_PROPERTY_NAME_STR });
    }
    if (series->isType(GO_PROPERTY_VALUE_BUBBLE_CHART_STR)) {
        rows.push_back({ L"Size", GO_SIZE_DATA_PROPERTY_NAME_STR });
    }
    if (series->isType(GO_PROPERTY_VALUE_ERRORBAR_STR)) {
        // the deltas of the bars drawn, lower then upper
        for (const auto& [label, lower, upper] :
            { std::tuple<const wchar_t*, const wchar_t*, const wchar_t*> { L"Y Delta",
                  GO_Y_NEGATIVE_DELTA_PROPERTY_NAME_STR, GO_Y_POSITIVE_DELTA_PROPERTY_NAME_STR },
                { L"X Delta", GO_X_NEGATIVE_DELTA_PROPERTY_NAME_STR,
                    GO_X_POSITIVE_DELTA_PROPERTY_NAME_STR } }) {
            if (!numericData(series, lower).empty() || !numericData(series, upper).empty()) {
                rows.push_back({ label, label });
            }
        }
    }
    return rows;
}
//=============================================================================
// A series drawn in a polar axes from its theta and r data.
static bool
isPolarSeries(GraphicsObject* series)
{
    GOAxis* axis = series->getParentAxis();
    return axis != nullptr && axis->isPolarAxes()
        && series->findProperty(GO_THETA_DATA_PROPERTY_NAME_STR, false) != nullptr
        && !numericData(series, GO_THETA_DATA_PROPERTY_NAME_STR).empty();
}
//=============================================================================
// The rows whose value is not the data property of that name at the point: the angle of
// a polar series in the units of its axes, the count and the edges of a bin, the deltas of
// an error bar.
static bool
namedRowText(GraphicsObject* series, const std::wstring& name, const std::string& format,
    size_t index, std::wstring& text)
{
    auto valueAt = [index](const std::vector<double>& values) {
        return values.size() == 1
            ? values[0]
            : (index < values.size() ? values[index] : std::numeric_limits<double>::quiet_NaN());
    };
    auto pair = [&format](double low, double high) {
        return L"[" + utf8_to_wstring(formatDataTipValue(low, format)) + L" "
            + utf8_to_wstring(formatDataTipValue(high, format)) + L"]";
    };
    if (StringHelpers::iequals(name, GO_THETA_DATA_PROPERTY_NAME_STR)) {
        const std::vector<double> thetas = numericData(series, GO_THETA_DATA_PROPERTY_NAME_STR);
        if (index >= thetas.size()) {
            return false;
        }
        GOAxis* axis = series->getParentAxis();
        const bool radians = axis != nullptr
            && axis->findProperty(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, false) != nullptr
            && axis->stringCheck(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, L"radians");
        constexpr double pi = 3.141592653589793238462643383279502884;
        text = utf8_to_wstring(
            formatDataTipValue(radians ? thetas[index] : thetas[index] * 180. / pi, format));
        return true;
    }
    if (series->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)) {
        if (name == L"BinCount") {
            text = utf8_to_wstring(formatDataTipValue(
                valueAt(numericData(series, GO_VALUES_PROPERTY_NAME_STR)), format));
            return true;
        }
        if (StringHelpers::iequals(name, GO_BIN_EDGES_PROPERTY_NAME_STR)) {
            const std::vector<double> edges = numericData(series, GO_BIN_EDGES_PROPERTY_NAME_STR);
            if (index + 1 >= edges.size()) {
                return false;
            }
            text = pair(edges[index], edges[index + 1]);
            return true;
        }
    }
    if (series->isType(GO_PROPERTY_VALUE_ERRORBAR_STR)
        && (name == L"Y Delta" || name == L"X Delta")) {
        const bool y = name == L"Y Delta";
        const double lower = valueAt(numericData(series,
            y ? GO_Y_NEGATIVE_DELTA_PROPERTY_NAME_STR : GO_X_NEGATIVE_DELTA_PROPERTY_NAME_STR));
        const double upper = valueAt(numericData(series,
            y ? GO_Y_POSITIVE_DELTA_PROPERTY_NAME_STR : GO_X_POSITIVE_DELTA_PROPERTY_NAME_STR));
        text = pair(std::isnan(lower) ? lower : -lower, upper);
        return true;
    }
    return false;
}
//=============================================================================
// XData and YData give the centers of the first and last columns and rows.
bool
imagePixelCenters(GraphicsObject* image, std::vector<double>& columns, std::vector<double>& rows)
{
    const ArrayOf cdata = image->findArrayOfProperty(GO_C_DATA_PROPERTY_NAME_STR);
    if (cdata.isEmpty() || !(cdata.isNumeric() || cdata.isLogical())) {
        return false;
    }
    auto centers = [](std::vector<double> span, size_t count) {
        std::vector<double> result(count, 1.);
        if (span.empty()) {
            span = { 1., static_cast<double>(count) };
        }
        const double first = span.front();
        const double step = span.size() > 1 && count > 1
            ? (span.back() - first) / static_cast<double>(count - 1)
            : 1.;
        for (size_t k = 0; k < count; ++k) {
            result[k] = first + static_cast<double>(k) * step;
        }
        return result;
    };
    columns = centers(
        numericData(image, GO_X_DATA_PROPERTY_NAME_STR), static_cast<size_t>(cdata.columns()));
    rows = centers(
        numericData(image, GO_Y_DATA_PROPERTY_NAME_STR), static_cast<size_t>(cdata.rows()));
    return true;
}
//=============================================================================
// The pixel centers of an image, column by column.
static bool
imagePoints(GraphicsObject* image, DataTipPoints& points)
{
    std::vector<double> xc;
    std::vector<double> yc;
    if (!imagePixelCenters(image, xc, yc)) {
        return false;
    }
    const size_t rows = yc.size();
    const size_t columns = xc.size();
    points.xs.resize(rows * columns);
    points.ys.resize(rows * columns);
    for (size_t i = 0; i < rows * columns; ++i) {
        points.xs[i] = xc[i / rows];
        points.ys[i] = yc[i % rows];
    }
    points.zs.assign(points.xs.size(), 0.0);
    return true;
}
//=============================================================================
static double
cdataElement(const ArrayOf& cdata, size_t index)
{
    const void* data = cdata.dataPointer();
    switch (cdata.dataClass()) {
    case NLS_DOUBLE:
        return static_cast<const double*>(data)[index];
    case NLS_SINGLE:
        return static_cast<const float*>(data)[index];
    case NLS_LOGICAL:
        return static_cast<const logical*>(data)[index];
    case NLS_UINT8:
        return static_cast<const uint8*>(data)[index];
    case NLS_INT8:
        return static_cast<const int8*>(data)[index];
    case NLS_UINT16:
        return static_cast<const uint16*>(data)[index];
    case NLS_INT16:
        return static_cast<const int16*>(data)[index];
    case NLS_UINT32:
        return static_cast<const uint32*>(data)[index];
    case NLS_INT32:
        return static_cast<const int32*>(data)[index];
    case NLS_UINT64:
        return static_cast<double>(static_cast<const uint64*>(data)[index]);
    case NLS_INT64:
        return static_cast<double>(static_cast<const int64*>(data)[index]);
    default:
        return std::numeric_limits<double>::quiet_NaN();
    }
}
//=============================================================================
// The colormap entry an indexed pixel is drawn with, read as the 8-bit color shown.
static std::vector<double>
mappedPixelColor(GraphicsObject* image, const ArrayOf& cdata, double value)
{
    GOAxis* axis = image->getParentAxis();
    if (axis == nullptr) {
        return {};
    }
    const std::vector<double> cmap = axis->findVectorDoubleProperty(GO_COLOR_MAP_PROPERTY_NAME_STR);
    const std::vector<double> clim = axis->findVectorDoubleProperty(GO_C_LIM_PROPERTY_NAME_STR);
    const size_t length = cmap.size() / 3;
    if (length < 1) {
        return {};
    }
    auto entry = [length](double position) {
        if (!(position > 0.)) {
            return size_t(0);
        }
        return position >= static_cast<double>(length - 1) ? length - 1
                                                           : static_cast<size_t>(position);
    };
    size_t row = 0;
    if (image->stringCheck(GO_C_DATA_MAPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DIRECT_STR)) {
        const bool fromOne = !(cdata.isIntegerType() || cdata.isLogical());
        row = entry(fromOne ? value - 1. : value);
    } else if (clim.size() >= 2) {
        const double low = std::min(clim[0], clim[1]);
        const double high = std::max(clim[0], clim[1]);
        const bool logScale = AxisColorScaleIsLog(axis);
        const double logLow = ColorScaleValue(low, true);
        const double logHigh = ColorScaleValue(high, true);
        double scaled = 0.;
        if (high > low) {
            scaled = logScale && std::isfinite(logLow) && logHigh > logLow
                ? (ColorScaleValue(value, true) - logLow) / (logHigh - logLow)
                : (value - low) / (high - low);
        }
        row = entry(scaled * static_cast<double>(length));
    }
    std::vector<double> rgb(3);
    for (size_t k = 0; k < 3; ++k) {
        rgb[k] = std::floor(std::clamp(255. * cmap[row * 3 + k], 0., 255.)) / 255.;
    }
    return rgb;
}
//=============================================================================
static std::wstring
bracketedValues(const std::vector<double>& values)
{
    std::wstring text = L"[";
    for (size_t k = 0; k < values.size(); ++k) {
        text += (k > 0 ? L" " : L"") + utf8_to_wstring(formatDataTipValue(values[k], "auto"));
    }
    return text + L"]";
}
//=============================================================================
// An image tip reads the pixel center, the index of an indexed pixel and its color.
std::vector<DataTipRowText>
imageDataTipRowTexts(GraphicsObject* image, size_t index, double x, double y)
{
    const ArrayOf cdata = image->findArrayOfProperty(GO_C_DATA_PROPERTY_NAME_STR);
    std::vector<DataTipRowText> rows = { { L"[X,Y]", bracketedValues({ x, y }) } };
    const size_t count = static_cast<size_t>(cdata.rows() * cdata.columns());
    if (index >= count) {
        return rows;
    }
    const bool trueColor = cdata.dimensions().length() == 3 && cdata.dimensionLength(2) == 3;
    if (trueColor) {
        rows.push_back({ L"[R,G,B]",
            bracketedValues({ cdataElement(cdata, index), cdataElement(cdata, index + count),
                cdataElement(cdata, index + 2 * count) }) });
        return rows;
    }
    const double value = cdataElement(cdata, index);
    rows.push_back({ L"Index", utf8_to_wstring(formatDataTipValue(value, "auto")) });
    const std::vector<double> rgb = mappedPixelColor(image, cdata, value);
    if (!rgb.empty()) {
        rows.push_back({ L"[R,G,B]", bracketedValues(rgb) });
    }
    return rows;
}
//=============================================================================
// Points read from vector properties alone (lines, scatter, stem...): their revision tells
// when they change. Images and histograms are read again each time.
bool
pointsFromVectorsOnly(GraphicsObject* series)
{
    // polar points also depend on the axes: they are never kept (see points.polar)
    if (series->isType(GO_PROPERTY_VALUE_IMAGE_STR)
        || series->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)) {
        return false;
    }
    for (const wchar_t* name :
        { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR, GO_Z_DATA_PROPERTY_NAME_STR }) {
        GOGenericProperty* property = series->findProperty(name, false);
        if (property != nullptr && dynamic_cast<GOVectorProperty*>(property) == nullptr) {
            return false;
        }
    }
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
