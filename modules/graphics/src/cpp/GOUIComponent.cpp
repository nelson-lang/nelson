//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _CRT_SECURE_NO_WARNINGS
#define FMT_HEADER_ONLY
#include <fmt/format.h>
#include <fmt/xchar.h>
#include <limits>
#include <map>
#include <cmath>
#include <unordered_set>
#include <cstdio>
#include <cstdlib>
#include "GOUIComponent.h"
#include "GOCommonProperties.hpp"
#include "GOChartDecorators.hpp"
#include "GOFigure.hpp"
#include "RenderInterface.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GORoot.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOStringVectorProperty.hpp"
#include "GOScalarLogicalProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOPositionHelpers.hpp"
#include "GOHelpers.hpp"
#include "StringHelpers.hpp"
#include "GOUIContainer.h"
#include "GOUIColorPicker.h"
#include "GOUIHyperlink.h"
#include "GOUIImage.h"
#include "UITicksHelpers.h"
#include "GOValueFormat.hpp"
#include "GOUIComponentUnits.hpp"
#include "GOUIWebChildren.hpp"
#include "GOUIComponentWebGeometry.hpp"
#include "RenderWeb.hpp"
#include "TexLayoutJson.hpp"
#include "UIItemsHelpers.h"
#include "GOUIHTML.h"
#include "SizeChangedDispatcher.hpp"
#include "GOUIRadioButton.h"
#include "MainThreadTaskQueue.hpp"
#include "GOUITable.h"
#include "GOUITab.h"
#include "GOUITabGroup.h"
#include "GOThemeColors.hpp"
#include "GOUITree.h"
#include "GOUITreeNode.h"
#include "characters_encoding.hpp"
#include "GOTexLayout.hpp"
#include "LatexMathLayout.hpp"
#include "GOUIHtmlLayout.hpp"
#include "FontMetrics.hpp"
#include <nlohmann/json.hpp>
//=============================================================================
namespace Nelson {
//=============================================================================
static UIComponentBindingFactory uiComponentBindingFactory = nullptr;
//=============================================================================
static bool
emitWebValueChanging(GOUIComponent* component, const std::string& text);
static nlohmann::json
uiMathLayout(const std::wstring& text, bool latex, const WebUIControl& control);
static nlohmann::json
uiHtmlLayout(const std::wstring& text, const std::wstring& fontName, const WebUIControl& control);
static void
syncDecoratedOuterPosition(GOUIComponent* component);
//=============================================================================
void
setUIComponentBindingFactory(UIComponentBindingFactory factory)
{
    uiComponentBindingFactory = factory;
}
//=============================================================================
UIComponentBindingFactory
getUIComponentBindingFactory()
{
    return uiComponentBindingFactory;
}
//=============================================================================
GOUIComponent::GOUIComponent() = default;
//=============================================================================
GOUIComponent::~GOUIComponent()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    forgetSizeChangedState(this);
    deleteWidget();
}
//=============================================================================
void
GOUIComponent::updateState()
{
    // Headless host (desktop): no widget backend is registered. The web path only
    // reads and writes properties.
    if (!binding && parentGoWindow && !parentGoWindow->isHeadlessHost()
        && uiComponentBindingFactory) {
        binding = uiComponentBindingFactory(this);
    }
    // Before the children are refreshed: a shown container releases what it holds in one ordered
    // pass.
    notifyContainerShown(this);
    bool isNewWidget = false;
    if (binding && !binding->exists()) {
        isNewWidget = binding->create();
    }
    if (!binding || !binding->exists()) {
        onUnitsChanged(isNewWidget);
        syncSimplePositionTriplet(this);
        syncDecoratedOuterPosition(this);
        warnSizeChangedFcnDisabled(this);
        clearAllChanged();
        // No widget reports the geometry of a web container: compare its pixel size here.
        if (parentGoWindow && parentGoWindow->isHeadlessHost()) {
            uiNotifyWebContainerGeometry(this);
        }
        return;
    }
    {
        ProgrammaticGuard guard(this);
        onUnitsChanged(isNewWidget);
        binding->applyCommonProperties(isNewWidget);
        binding->applyState(isNewWidget);
        syncDecoratedOuterPosition(this);
        warnSizeChangedFcnDisabled(this);
        clearAllChanged();
    }
    const bool resized = binding->consumeGeometryChange();
    // A uifigure container also reports a pure move.
    const bool moved = consumeContainerMove(this);
    if (resized) {
        onGeometryChanged();
    } else if (moved) {
        notifySizeChanged(this);
    }
}
//=============================================================================
void
GOUIComponent::emitCallbackEvent(const std::wstring& callbackPropertyName,
    const std::wstring& eventDataClassName, const std::wstring& eventName,
    const wstringVector& fieldNames, const ArrayOfVector& fieldValues, bool evenIfProgrammatic)
{
    if (programmaticChange && !evenIfProgrammatic) {
        return;
    }
    GOCallbackProperty* goCallback = (GOCallbackProperty*)findProperty(callbackPropertyName, false);
    if (!goCallback) {
        return;
    }
    ArrayOf callbackAsArrayOf = goCallback->get();
    if (callbackAsArrayOf.isEmpty()) {
        return;
    }
    goCallback->pushEvent(this, eventDataClassName, eventName, fieldNames, fieldValues);
}
//=============================================================================
void
GOUIComponent::paintMe(RenderInterface& gc)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    if (gc.getRenderName() == L"Web") {
        // Emit a real HTML control: a Qt snapshot cannot be interacted with and leaks
        // alpha noise.
        auto* web = dynamic_cast<RenderWeb*>(&gc);
        if (web != nullptr) {
            std::vector<double> sizevec(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
            if (sizevec.size() == 4) {
                double width = gc.width();
                double height = gc.height();
                uiComponentParentSizeInPixels(this, width, height);
                uiComponentPositionInPixels(this, sizevec, width, height);
                const bool scrolled = uiBeginFigureScroll(this, *web, sizevec);
                describeForWeb(*web, sizevec);
                if (scrolled) {
                    uiEndFigureScroll(*web);
                }
            }
        }
        return;
    }
    if (binding && binding->exists()) {
        std::wstring renderName = gc.getRenderName();
        if (renderName != L"GL" && renderName != L"Image" && renderName != L"SVG") {
            binding->renderSnapshot(gc);
        }
    }
}
//=============================================================================
static std::string
uiComponentCssColor(const std::vector<double>& rgb)
{
    if (rgb.size() < 3) {
        return std::string();
    }
    auto to255 = [](double v) {
        int n = (int)(v * 255.0 + 0.5);
        return n < 0 ? 0 : (n > 255 ? 255 : n);
    };
    return "rgb(" + std::to_string(to255(rgb[0])) + "," + std::to_string(to255(rgb[1])) + ","
        + std::to_string(to255(rgb[2])) + ")";
}
//=============================================================================
static std::string
uiComponentColorProp(GraphicsObject* object, const std::wstring& name)
{
    auto* colorProperty = dynamic_cast<GOColorProperty*>(object->findProperty(name, false));
    if (colorProperty == nullptr || colorProperty->isNone()) {
        return std::string();
    }
    return uiComponentCssColor(colorProperty->data());
}
//=============================================================================
static std::wstring
uiComponentJoinLines(const wstringVector& lines)
{
    std::wstring text;
    for (size_t k = 0; k < lines.size(); ++k) {
        if (k > 0) {
            text += L"\n";
        }
        text += lines[k];
    }
    return text;
}
//=============================================================================
static wstringVector
uiComponentSplitLines(const std::wstring& text)
{
    wstringVector lines;
    std::wstring current;
    for (wchar_t c : text) {
        if (c == L'\n') {
            lines.push_back(current);
            current.clear();
        } else if (c != L'\r') {
            current += c;
        }
    }
    lines.push_back(current);
    return lines;
}
//=============================================================================
static double
uiComponentScalarOf(GOGenericProperty* property, double fallback)
{
    if (property == nullptr) {
        return fallback;
    }
    ArrayOf value = property->get();
    if (value.isEmpty()) {
        return fallback;
    }
    try {
        value.promoteType(NLS_DOUBLE);
        return static_cast<const double*>(value.dataPointer())[0];
    } catch (...) {
        return fallback;
    }
}
//=============================================================================
// Attach the ticks a dial/scale control labels to its web payload. Auto ticks
// use a denser "nice" scale sized to the widget; MajorTicks stays coarser.
// pixelExtent and divisor set the density per kind.
static void
uiComponentAddTickData(GraphicsObject* object, nlohmann::json& extra, double pixelExtent,
    double divisor, bool readable = false)
{
    std::vector<double> limits(object->findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR));
    const double minimum = (limits.size() == 2) ? limits[0] : 0.0;
    const double maximum = (limits.size() == 2) ? limits[1] : 1.0;
    const bool majorAuto
        = object->stringCheck(GO_MAJOR_TICKS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    std::vector<double> ticks;
    wstringVector labelsWide;
    if (readable) {
        double fontSize = 12.0;
        if (object->haveProperty(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
            fontSize = object->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
        }
        uiReadableMajorTicks(minimum, maximum, majorAuto,
            object->findVectorDoubleProperty(GO_MAJOR_TICKS_PROPERTY_NAME_STR),
            object->findStringVectorProperty(GO_MAJOR_TICK_LABELS_PROPERTY_NAME_STR), pixelExtent,
            fontSize, ticks, labelsWide);
    } else {
        uiDisplayMajorTicks(minimum, maximum, majorAuto,
            object->findVectorDoubleProperty(GO_MAJOR_TICKS_PROPERTY_NAME_STR),
            object->findStringVectorProperty(GO_MAJOR_TICK_LABELS_PROPERTY_NAME_STR), pixelExtent,
            divisor, ticks, labelsWide);
    }
    extra["major"] = ticks;
    extra["minor"] = object->findVectorDoubleProperty(GO_MINOR_TICKS_PROPERTY_NAME_STR);
    std::vector<std::string> labels;
    for (const std::wstring& label : labelsWide) {
        labels.push_back(wstring_to_utf8(label));
    }
    extra["labels"] = labels;
}
//=============================================================================
static std::wstring
uiComponentValueAsText(const ArrayOf& value)
{
    if (value.isEmpty()) {
        return std::wstring();
    }
    if (value.isRowVectorCharacterArray() || value.isScalarStringArray()) {
        return value.asWideString();
    }
    try {
        ArrayOf tmp(value);
        tmp.promoteType(NLS_DOUBLE);
        double d = static_cast<const double*>(tmp.dataPointer())[0];
        return fmt::format(L"{:g}", d);
    } catch (...) {
        return std::wstring();
    }
}
//=============================================================================
// uispinner and numeric uieditfield: Value as ValueDisplayFormat prints it. editText
// receives the shortest text that reads back as the same Value.
static std::wstring
uiNumericFieldText(GraphicsObject* object, std::wstring& editText)
{
    editText.clear();
    ArrayOf value(object->findArrayOfProperty(GO_VALUE_PROPERTY_NAME_STR));
    if (value.isEmpty() || !(value.isNumeric() || value.isLogical())) {
        return uiComponentValueAsText(value);
    }
    double d = 0.0;
    try {
        ArrayOf tmp(value);
        tmp.promoteType(NLS_DOUBLE);
        d = static_cast<const double*>(tmp.dataPointer())[0];
    } catch (...) {
        return std::wstring();
    }
    editText = fmt::format(L"{}", d);
    std::wstring format;
    if (object->haveProperty(GO_VALUE_DISPLAY_FORMAT_PROPERTY_NAME_STR)) {
        format = object->findStringProperty(GO_VALUE_DISPLAY_FORMAT_PROPERTY_NAME_STR);
    }
    return formatValueDisplay(format, d);
}
//=============================================================================
// A uidatepicker SerialValue is a datenum; adding JULIAN_DAY_OFFSET gives a
// Julian Day Number. Convert JDN <-> ISO date (yyyy-mm-dd) without Qt.
static const long long UI_JULIAN_DAY_OFFSET = 1721059;
//=============================================================================
static void
uiComponentSerialToYMD(double serial, long long& year, long long& month, long long& day)
{
    long long jdn = static_cast<long long>(std::llround(serial)) + UI_JULIAN_DAY_OFFSET;
    long long l = jdn + 68569;
    long long n = (4 * l) / 146097;
    l = l - (146097 * n + 3) / 4;
    long long i = (4000 * (l + 1)) / 1461001;
    l = l - (1461 * i) / 4 + 31;
    long long j = (80 * l) / 2447;
    day = l - (2447 * j) / 80;
    l = j / 11;
    month = j + 2 - 12 * l;
    year = 100 * (n - 49) + i + l;
}
//=============================================================================
// Format a datepicker serial value using its DisplayFormat tokens (dd, d, MMMM,
// MMM, MM, M, yyyy/uuuu, yy). Other characters are copied verbatim. An empty
// format gives the ISO date (yyyy-MM-dd).
static std::wstring
uiComponentSerialToText(double serial, const std::wstring& format)
{
    if (!std::isfinite(serial)) {
        return std::wstring();
    }
    long long year = 0, month = 0, day = 0;
    uiComponentSerialToYMD(serial, year, month, day);
    std::wstring fmt = format.empty() ? std::wstring(L"yyyy-MM-dd") : format;
    static const wchar_t* shortMonths[] = { L"Jan", L"Feb", L"Mar", L"Apr", L"May", L"Jun", L"Jul",
        L"Aug", L"Sep", L"Oct", L"Nov", L"Dec" };
    static const wchar_t* longMonths[] = { L"January", L"February", L"March", L"April", L"May",
        L"June", L"July", L"August", L"September", L"October", L"November", L"December" };
    long long monthIndex = (month >= 1 && month <= 12) ? month - 1 : 0;
    std::wstring out;
    size_t i = 0;
    while (i < fmt.size()) {
        wchar_t c = fmt[i];
        if (c == L'd' || c == L'M' || c == L'y' || c == L'u') {
            size_t j = i;
            while (j < fmt.size() && fmt[j] == c) {
                j++;
            }
            size_t count = j - i;
            if (c == L'd') {
                out += count >= 2 ? ::fmt::format(L"{:02}", day) : ::fmt::format(L"{}", day);
            } else if (c == L'M') {
                if (count >= 4) {
                    out += longMonths[monthIndex];
                } else if (count == 3) {
                    out += shortMonths[monthIndex];
                } else {
                    out += count == 2 ? ::fmt::format(L"{:02}", month)
                                      : ::fmt::format(L"{}", month);
                }
            } else {
                if (count == 2) {
                    out += ::fmt::format(L"{:02}", ((year % 100) + 100) % 100);
                } else {
                    out += ::fmt::format(L"{:04}", year);
                }
            }
            i = j;
        } else {
            out += c;
            i++;
        }
    }
    return out;
}
//=============================================================================
static double
uiComponentIsoToSerial(const std::string& iso)
{
    int y = 0, m = 0, d = 0;
    if (std::sscanf(iso.c_str(), "%d-%d-%d", &y, &m, &d) != 3) {
        return std::nan("");
    }
    long long a = (14 - m) / 12;
    long long yy = (long long)y + 4800 - a;
    long long mm = (long long)m + 12 * a - 3;
    long long jdn = d + (153 * mm + 2) / 5 + 365 * yy + yy / 4 - yy / 100 + yy / 400 - 32045;
    return static_cast<double>(jdn - UI_JULIAN_DAY_OFFSET);
}
//=============================================================================
static ArrayOf
uiComponentMakeDatetime(double serialValue)
{
    wstringVector fieldnames = { L"SerialValue", L"FormatValue", L"TimeZoneValue" };
    ArrayOfVector fieldvalues;
    fieldvalues.push_back(ArrayOf::doubleScalar(serialValue));
    fieldvalues.push_back(ArrayOf::characterArray(std::wstring(L"dd-MMM-uuuu")));
    fieldvalues.push_back(ArrayOf::characterArray(std::wstring(L"")));
    return ArrayOf::classArray(L"datetime", fieldnames, fieldvalues);
}
//=============================================================================
static double
uiComponentDatetimeSerial(const ArrayOf& value)
{
    if (!value.isClassType()) {
        return std::nan("");
    }
    ArrayOf copied(value);
    ArrayOf serial = copied.field("SerialValue");
    if (serial.isEmpty() || !serial.isNumeric()) {
        return std::nan("");
    }
    return ArrayOf(serial).asDoubleScalar();
}
//=============================================================================
// The table is drawn from its layout: every renderer gets resolved pixel sizes,
// labels and colors, so the browser, the raster and the export agree.
static std::string
uiTableJson(GOUITable* table, const UITableLayout& layout, double width)
{
    ArrayOf data = GOUITable::cellView(table->findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR));
    const indexType rows = data.isEmpty() ? 0 : data.rows();
    const indexType columns = data.isEmpty() ? 0 : data.columns();
    // Everything below is listed in display order: dataColumn maps a display position
    // to its Data column (named columns past the data keep their place).
    const std::vector<indexType> order = table->displayColumnOrder(columns);
    auto dataColumn = [&](indexType c) { return c < columns ? order[static_cast<size_t>(c)] : c; };
    nlohmann::json columnsJson = nlohmann::json::array();
    for (indexType c = 0; c < static_cast<indexType>(layout.columnLabels.size()); ++c) {
        columnsJson.push_back(wstring_to_utf8(layout.columnLabels[dataColumn(c)]));
    }
    nlohmann::json widthsJson = nlohmann::json::array();
    for (indexType c = 0; c < static_cast<indexType>(layout.columnWidths.size()); ++c) {
        widthsJson.push_back(layout.columnWidths[dataColumn(c)]);
    }
    nlohmann::json orderJson = nlohmann::json::array();
    for (indexType c : order) {
        orderJson.push_back(c);
    }
    // rows are listed in the order of the last sort by the user
    const std::vector<indexType> rowOrder = table->viewRowOrder(rows);
    nlohmann::json rowsJson = nlohmann::json::array();
    for (indexType d = 0; d < rows; ++d) {
        const indexType r = rowOrder[static_cast<size_t>(d)];
        nlohmann::json rowJson = nlohmann::json::array();
        for (indexType c = 0; c < columns; ++c) {
            rowJson.push_back(wstring_to_utf8(GOUITable::cellText(data, r, dataColumn(c))));
        }
        rowsJson.push_back(rowJson);
    }
    // logical values are drawn as check boxes: 1 or 0, -1 for any other cell
    nlohmann::json checksJson = nlohmann::json::array();
    bool hasChecks = false;
    for (indexType d = 0; d < rows; ++d) {
        const indexType r = rowOrder[static_cast<size_t>(d)];
        nlohmann::json rowJson = nlohmann::json::array();
        for (indexType c = 0; c < columns; ++c) {
            const int state = GOUITable::cellCheckState(data, r, dataColumn(c));
            hasChecks = hasChecks || state >= 0;
            rowJson.push_back(state);
        }
        checksJson.push_back(rowJson);
    }
    nlohmann::json rowLabelsJson = nlohmann::json::array();
    for (size_t k = 0; k < layout.rowLabels.size(); ++k) {
        const size_t label = k < rowOrder.size() ? static_cast<size_t>(rowOrder[k]) : k;
        rowLabelsJson.push_back(wstring_to_utf8(layout.rowLabels[label]));
    }
    nlohmann::json rowColorsJson = nlohmann::json::array();
    for (const std::vector<double>& color : layout.rowColors) {
        rowColorsJson.push_back(uiComponentCssColor(color));
    }
    // Each cell names an entry of a palette of resolved looks: stripes and addStyle
    // rules are merged here once for every renderer.
    nlohmann::json stylesJson = nlohmann::json::array();
    nlohmann::json cellStylesJson = nlohmann::json::array();
    std::map<std::wstring, size_t> paletteKeys;
    auto paletteEntry = [&](const UITableCellStyle& style) {
        std::wstring key;
        for (const std::vector<double>* rgb : { &style.background, &style.foreground }) {
            for (double value : *rgb) {
                key += std::to_wstring(std::lround(value * 255.0)) + L",";
            }
            key += L";";
        }
        key += std::to_wstring(style.bold) + L";" + std::to_wstring(style.italic) + L";"
            + style.alignment + L";" + style.fontName;
        auto found = paletteKeys.find(key);
        if (found == paletteKeys.end()) {
            found = paletteKeys.emplace(key, stylesJson.size()).first;
            stylesJson.push_back({ { "background", uiComponentCssColor(style.background) },
                { "color", uiComponentCssColor(style.foreground) }, { "bold", style.bold == 1 },
                { "italic", style.italic == 1 }, { "fontFamily", webFontFamily(style.fontName) },
                { "align", wstring_to_utf8(style.alignment) } });
        }
        return found->second;
    };
    // Without rules a cell look only depends on its stripe and on holding a number.
    std::map<std::pair<size_t, bool>, size_t> plainIndex;
    const indexType styledColumns = static_cast<indexType>(layout.columnWidths.size());
    for (indexType d = 0; d < rows; ++d) {
        const indexType r = rowOrder[static_cast<size_t>(d)];
        nlohmann::json rowJson = nlohmann::json::array();
        for (indexType c = 0; c < styledColumns; ++c) {
            if (!layout.styleRules.empty()) {
                rowJson.push_back(paletteEntry(layout.cellStyle(r, dataColumn(c), d)));
                continue;
            }
            const size_t cell = static_cast<size_t>(r + dataColumn(c) * rows);
            const auto plainKey = std::make_pair(
                static_cast<size_t>(d) % std::max<size_t>(layout.rowColors.size(), 1),
                cell < layout.numericCells.size() && layout.numericCells[cell]);
            auto found = plainIndex.find(plainKey);
            if (found == plainIndex.end()) {
                found = plainIndex
                            .emplace(plainKey, paletteEntry(layout.cellStyle(r, dataColumn(c), d)))
                            .first;
            }
            rowJson.push_back(found->second);
        }
        cellStylesJson.push_back(rowJson);
    }
    // Per-column editability (ColumnEditable is logical: scalar = all columns).
    ArrayOf columnEditable = table->findArrayOfProperty(GO_COLUMN_EDITABLE_PROPERTY_NAME_STR);
    nlohmann::json editableJson = nlohmann::json::array();
    const bool haveEditable = !columnEditable.isEmpty() && columnEditable.isLogical();
    const logical* editableValues
        = haveEditable ? static_cast<const logical*>(columnEditable.dataPointer()) : nullptr;
    for (indexType c = 0; c < columns; ++c) {
        bool editable = false;
        if (editableValues != nullptr) {
            const indexType source = dataColumn(c);
            editable = columnEditable.isScalar()
                ? editableValues[0] != 0
                : (source < columnEditable.elementCount() && editableValues[source] != 0);
        }
        editableJson.push_back(editable);
    }
    nlohmann::json sortableJson = nlohmann::json::array();
    for (indexType c = 0; c < columns; ++c) {
        sortableJson.push_back(table->isColumnSortable(dataColumn(c)));
    }
    // display position of the column the rows are sorted by, -1 when none
    bool ascending = true;
    const int sortedColumn = table->sortedDataColumn(ascending);
    int sortedDisplayColumn = -1;
    for (indexType c = 0; c < columns; ++c) {
        if (static_cast<int>(dataColumn(c)) == sortedColumn) {
            sortedDisplayColumn = static_cast<int>(c);
        }
    }
    // Headers follow the figure theme; the area below the last row and right of the last
    // column takes the first row color.
    const ThemeChromeColors chrome = themeChromeColorsOf(table);
    const std::string emptyColor = layout.rowColors.empty()
        ? uiComponentCssColor(chrome.input)
        : uiComponentCssColor(layout.rowColors[0]);
    // width lets a renderer that scales the control (export DPI) scale these sizes too
    nlohmann::json tableJson = nlohmann::json { { "width", width }, { "columns", columnsJson },
        { "columnWidths", widthsJson }, { "columnOrder", orderJson },
        { "rearrangeable",
            table->stringCheck(
                GO_COLUMN_REARRANGEABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR) },
        { "rows", rowsJson }, { "editable", editableJson }, { "sortable", sortableJson },
        { "sortColumn", sortedDisplayColumn }, { "sortAscending", ascending },
        { "headerHeight", layout.showColumnHeader ? UITableLayout::headerHeight : 0.0 },
        { "rowHeight", layout.rowHeight }, { "rowHeaderWidth", layout.rowHeaderWidth },
        { "rowLabels", rowLabelsJson }, { "numberedRows", layout.numberedRows },
        { "rowColors", rowColorsJson }, { "styles", stylesJson }, { "cellStyles", cellStylesJson },
        { "headerColor", uiComponentCssColor(chrome.surface) },
        { "headerTextColor", uiComponentCssColor(chrome.foreground) },
        { "rowNumberColor", uiComponentCssColor(chrome.rowNumber) }, { "emptyColor", emptyColor },
        { "dark", chrome.dark } };
    if (hasChecks) {
        tableJson["checks"] = checksJson;
    }
    return tableJson.dump();
}
//=============================================================================
static nlohmann::json
uiTreeChildrenJson(GraphicsObject* object, const std::unordered_set<int64>* checked = nullptr)
{
    nlohmann::json nodes = nlohmann::json::array();
    auto* childProperty = dynamic_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (childProperty == nullptr) {
        return nodes;
    }
    for (int64 handle : childProperty->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        auto* treeNode = dynamic_cast<GOUITreeNode*>(child);
        if (treeNode == nullptr) {
            continue;
        }
        nlohmann::json node;
        node["text"] = wstring_to_utf8(child->findStringProperty(GO_TEXT_PROPERTY_NAME_STR));
        node["handle"] = static_cast<long long>(handle);
        node["expanded"] = treeNode->isExpanded();
        nlohmann::json grandChildren = uiTreeChildrenJson(child, checked);
        if (!grandChildren.empty()) {
            node["children"] = grandChildren;
        }
        if (checked != nullptr) {
            // a node with some checked descendants shows a mixed box
            bool mixed = false;
            for (const auto& grandChild : grandChildren) {
                if (grandChild.contains("checked")) {
                    mixed = true;
                    break;
                }
            }
            if (checked->count(handle) != 0) {
                node["checked"] = true;
            } else if (mixed) {
                node["checked"] = "mixed";
            }
        }
        nodes.push_back(node);
    }
    return nodes;
}
//=============================================================================
// A standard named icon maps to an emoji (Qt-free). File-path and RGB-matrix
// icons need an image encoder and are skipped.
static std::string
uiNamedIconEmoji(GraphicsObject* object)
{
    GOGenericProperty* iconProperty = object->findProperty(GO_ICON_PROPERTY_NAME_STR, false);
    if (iconProperty == nullptr) {
        return std::string();
    }
    ArrayOf icon = iconProperty->get();
    if (icon.isEmpty() || !(icon.isRowVectorCharacterArray() || icon.isScalarStringArray())) {
        return std::string();
    }
    const std::wstring name = ArrayOf(icon).asWideString();
    if (name == L"question") {
        return "\xE2\x9D\x93"; // question mark
    }
    if (name == L"info") {
        return "\xE2\x84\xB9\xEF\xB8\x8F"; // information
    }
    if (name == L"warning") {
        return "\xE2\x9A\xA0\xEF\xB8\x8F"; // warning
    }
    if (name == L"error") {
        return "\xE2\x9D\x8C"; // cross mark
    }
    if (name == L"success") {
        return "\xE2\x9C\x85"; // check mark
    }
    return std::string();
}
//=============================================================================
// A true-color image given as an H x W x 3 (or x 4) matrix becomes packed RGBA8, row-major.
// A floating matrix is read in [0, 1], an integer or logical one in [0, 255]. Returns false
// for a named icon, a file-path icon or an empty one.
bool
uiComponentImagePixels(GraphicsObject* object, const std::wstring& propertyName,
    std::vector<unsigned char>& rgba, int& width, int& height)
{
    GOGenericProperty* iconProperty = object->findProperty(propertyName, false);
    if (iconProperty == nullptr) {
        return false;
    }
    ArrayOf icon = iconProperty->get();
    if (icon.isEmpty() || !(icon.isNumeric() || icon.isLogical())
        || icon.dimensions().length() != 3) {
        return false;
    }
    const indexType channels = icon.dimensionLength(2);
    if (channels != 3 && channels != 4) {
        return false;
    }
    const indexType rows = icon.rows();
    const indexType cols = icon.columns();
    if (rows == 0 || cols == 0) {
        return false;
    }
    const bool integerValues = icon.isIntegerType() || icon.isLogical();
    icon.promoteType(NLS_DOUBLE);
    const double* data = static_cast<const double*>(icon.dataPointer());
    const size_t plane = static_cast<size_t>(rows) * cols;
    rgba.assign(plane * 4, 255);
    for (indexType r = 0; r < rows; ++r) {
        for (indexType c = 0; c < cols; ++c) {
            const size_t dst = (static_cast<size_t>(r) * cols + c) * 4;
            for (indexType ch = 0; ch < channels; ++ch) {
                // Column-major source: element (r, c, ch) at r + c*rows + ch*rows*cols.
                double v
                    = data[r + static_cast<size_t>(c) * rows + static_cast<size_t>(ch) * plane];
                if (!integerValues) {
                    v *= 255.0;
                }
                long iv = std::lround(v);
                rgba[dst + ch] = static_cast<unsigned char>(iv < 0 ? 0 : (iv > 255 ? 255 : iv));
            }
        }
    }
    width = static_cast<int>(cols);
    height = static_cast<int>(rows);
    return true;
}
//=============================================================================
void
GOUIComponent::describeForWeb(RenderWeb& renderer, const std::vector<double>& position)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    const std::wstring type = getType();
    GOFigure* figure = parentGoWindow ? parentGoWindow->hostFigure() : getParentFigure();
    double layoutHeight = renderer.height();
    if (figure != nullptr) {
        std::vector<double> figurePosition
            = figure->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (figurePosition.size() >= 4) {
            layoutHeight = figurePosition[3];
        }
    }
    double scale = uiComponentWebPositionScale(this, figure, renderer.width(), renderer.height());
    std::vector<double> logicalPosition(position);
    if (scale != 1.0) {
        for (double& value : logicalPosition) {
            value *= scale;
        }
    }
    WebUIControl control;
    control.handle = static_cast<long long>(findGraphicsObjectHandle(this));
    control.x = logicalPosition[0];
    control.w = logicalPosition[2];
    control.h = logicalPosition[3];
    control.units = "pixels";
    control.y = layoutHeight - logicalPosition[1] - logicalPosition[3];
    // out of the viewport of a scrollable container: nothing to show, children included
    if (!uiClipWebControl(renderer, control, position, scale)) {
        return;
    }
    control.enabled = !haveProperty(GO_ENABLE_PROPERTY_NAME_STR)
        || stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    if (haveProperty(GO_TOOLTIP_PROPERTY_NAME_STR)) {
        control.tooltip = wstring_to_utf8(findStringProperty(GO_TOOLTIP_PROPERTY_NAME_STR));
    }
    if (haveProperty(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        double fontSize = findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
        if (fontSize > 0) {
            control.fontSize = fontSize;
        }
    }
    if (haveProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR)) {
        control.background = uiComponentColorProp(this, GO_BACKGROUND_COLOR_PROPERTY_NAME_STR);
    }
    if (haveProperty(GO_FONT_COLOR_PROPERTY_NAME_STR)) {
        control.foreground = uiComponentColorProp(this, GO_FONT_COLOR_PROPERTY_NAME_STR);
    }
    control.minimum = 0.0;
    control.maximum = 1.0;

    if (type == GO_PROPERTY_VALUE_UIBUTTON_STR || type == GO_PROPERTY_VALUE_UISTATEBUTTON_STR
        || type == GO_PROPERTY_VALUE_UITOGGLEBUTTON_STR) {
        const bool stateButton = type != GO_PROPERTY_VALUE_UIBUTTON_STR;
        control.style = stateButton ? "togglebutton" : "pushbutton";
        control.text = wstring_to_utf8(
            uiComponentJoinLines(findStringVectorProperty(GO_TEXT_PROPERTY_NAME_STR)));
        std::string icon = uiNamedIconEmoji(this);
        if (!icon.empty()) {
            control.text = control.text.empty() ? icon : icon + " " + control.text;
        }
        uiComponentImagePixels(this, GO_ICON_PROPERTY_NAME_STR, control.iconRgba, control.iconWidth,
            control.iconHeight);
        control.horizontalAlignment
            = wstring_to_utf8(findStringProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
        control.verticalAlignment
            = wstring_to_utf8(findStringProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR));
        if (stateButton) {
            control.value
                = uiComponentScalarOf(findProperty(GO_VALUE_PROPERTY_NAME_STR, false), 0.0);
        }
    } else if (type == GO_PROPERTY_VALUE_UICHECKBOX_STR
        || type == GO_PROPERTY_VALUE_UIRADIOBUTTON_STR) {
        control.style = (type == GO_PROPERTY_VALUE_UICHECKBOX_STR) ? "checkbox" : "radiobutton";
        control.text = wstring_to_utf8(
            uiComponentJoinLines(findStringVectorProperty(GO_TEXT_PROPERTY_NAME_STR)));
        control.value = uiComponentScalarOf(findProperty(GO_VALUE_PROPERTY_NAME_STR, false), 0.0);
    } else if (type == GO_PROPERTY_VALUE_UILABEL_STR) {
        control.style = "text";
        control.text = wstring_to_utf8(
            uiComponentJoinLines(findStringVectorProperty(GO_TEXT_PROPERTY_NAME_STR)));
        // a label is placed in its box by its alignments, in its font
        control.horizontalAlignment
            = wstring_to_utf8(findStringProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
        control.verticalAlignment
            = wstring_to_utf8(findStringProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR));
        control.fontFamily = webFontFamily(this);
        control.bold = stringCheck(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOLD_STR);
        control.italic
            = !stringCheck(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    } else if (type == GO_PROPERTY_VALUE_UIDROPDOWN_STR) {
        control.style = "popupmenu";
        for (const std::wstring& item : findStringVectorProperty(GO_ITEMS_PROPERTY_NAME_STR)) {
            control.items.push_back(wstring_to_utf8(item));
        }
        control.value
            = uiComponentScalarOf(findProperty(GO_VALUE_INDEX_PROPERTY_NAME_STR, false), 1.0);
    } else if (type == GO_PROPERTY_VALUE_UILISTBOX_STR) {
        control.style = "listbox";
        for (const std::wstring& item : findStringVectorProperty(GO_ITEMS_PROPERTY_NAME_STR)) {
            control.items.push_back(wstring_to_utf8(item));
        }
        // ValueIndex may hold several 1-based indices when Multiselect is on.
        std::vector<int> selected;
        ArrayOf valueIndex = findArrayOfProperty(GO_VALUE_INDEX_PROPERTY_NAME_STR);
        if (!valueIndex.isEmpty() && valueIndex.isNumeric()) {
            ArrayOf asDouble(valueIndex);
            asDouble.promoteType(NLS_DOUBLE);
            const double* values = static_cast<const double*>(asDouble.dataPointer());
            for (indexType k = 0; k < valueIndex.elementCount(); ++k) {
                selected.push_back(static_cast<int>(values[k]));
            }
        }
        control.value = selected.empty() ? 1.0 : static_cast<double>(selected[0]);
        nlohmann::json data;
        data["multiselect"]
            = stringCheck(GO_MULTISELECT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        data["selected"] = selected;
        control.extraJson = data.dump();
    } else if (type == GO_PROPERTY_VALUE_UIEDITFIELD_STR) {
        control.style = "edit";
        control.text = wstring_to_utf8(
            uiComponentValueAsText(findArrayOfProperty(GO_VALUE_PROPERTY_NAME_STR)));
    } else if (type == GO_PROPERTY_VALUE_UISPINNER_STR
        || type == GO_PROPERTY_VALUE_UINUMERICEDITFIELD_STR) {
        // A numeric field: a spinner has steppers, a numeric edit field has none. Limits bound
        // it (often +/-Inf, which serialize to null and mean "no bound").
        control.style = (type == GO_PROPERTY_VALUE_UISPINNER_STR) ? "spinner" : "numeric";
        // the box shows Value as ValueDisplayFormat prints it, and is edited from the full Value
        std::wstring editText;
        control.text = wstring_to_utf8(uiNumericFieldText(this, editText));
        control.extraJson = nlohmann::json { { "editText", wstring_to_utf8(editText) } }.dump();
        control.horizontalAlignment
            = wstring_to_utf8(findStringProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
        std::vector<double> limits(findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR));
        if (limits.size() == 2) {
            control.minimum = limits[0];
            control.maximum = limits[1];
        }
    } else if (type == GO_PROPERTY_VALUE_UITEXTAREA_STR) {
        control.style = "edit";
        control.text = wstring_to_utf8(
            uiComponentJoinLines(findStringVectorProperty(GO_VALUE_PROPERTY_NAME_STR)));
    } else if (type == GO_PROPERTY_VALUE_UIDISCRETEKNOB_STR) {
        // A discrete knob has no Limits: its dial spans the Items (1..n) and the
        // pointer sits on ValueIndex. Labels are shipped like a switch does.
        control.style = "knob";
        wstringVector items = findStringVectorProperty(GO_ITEMS_PROPERTY_NAME_STR);
        for (const std::wstring& item : items) {
            control.items.push_back(wstring_to_utf8(item));
        }
        control.minimum = 1.0;
        control.maximum = items.empty() ? 1.0 : static_cast<double>(items.size());
        control.value
            = uiComponentScalarOf(findProperty(GO_VALUE_INDEX_PROPERTY_NAME_STR, false), 1.0);
        control.extraJson = nlohmann::json { { "discrete", true } }.dump();
    } else if (type == GO_PROPERTY_VALUE_UISLIDER_STR || type == GO_PROPERTY_VALUE_UIKNOB_STR
        || type == GO_PROPERTY_VALUE_UIRANGESLIDER_STR) {
        control.style = (type == GO_PROPERTY_VALUE_UIKNOB_STR) ? "knob" : "slider";
        std::vector<double> limits(findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR));
        if (limits.size() == 2) {
            control.minimum = limits[0];
            control.maximum = limits[1];
        }
        control.value
            = uiComponentScalarOf(findProperty(GO_VALUE_PROPERTY_NAME_STR, false), control.minimum);
        nlohmann::json extra;
        const bool sliderVertical = haveProperty(GO_ORIENTATION_PROPERTY_NAME_STR)
            && stringCheck(GO_ORIENTATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_VERTICAL_STR);
        if (type == GO_PROPERTY_VALUE_UIKNOB_STR) {
            extra["discrete"] = false;
            // the labels of a knob spread like those of a slider 2.4 times its size, plus 56
            // pixels, long (the reference densities from 30 to 200 pixels)
            uiComponentAddTickData(
                this, extra, std::min(control.w, control.h) * 2.4 + 56.0, 0.0, true);
        } else {
            uiComponentAddTickData(this, extra, sliderVertical ? control.h : control.w, 0.0, true);
        }
        if (haveProperty(GO_ORIENTATION_PROPERTY_NAME_STR)) {
            extra["vertical"] = sliderVertical;
        }
        if (type == GO_PROPERTY_VALUE_UIRANGESLIDER_STR) {
            // A range slider ships both values (low, high) so the renderer can draw two
            // thumbs. control.value keeps the low value for the flat descriptor.
            std::vector<double> values(findVectorDoubleProperty(GO_VALUE_PROPERTY_NAME_STR));
            if (values.size() >= 2) {
                control.value = values[0];
                extra["range"] = { values[0], values[1] };
            }
        }
        control.extraJson = extra.dump();
    } else if (type == GO_PROPERTY_VALUE_UISWITCH_STR
        || type == GO_PROPERTY_VALUE_UIROCKERSWITCH_STR
        || type == GO_PROPERTY_VALUE_UITOGGLESWITCH_STR) {
        control.style = "switch";
        wstringVector items = findStringVectorProperty(GO_ITEMS_PROPERTY_NAME_STR);
        for (const std::wstring& item : items) {
            control.items.push_back(wstring_to_utf8(item));
        }
        int index = uiItemsIndexOfValue(findArrayOfProperty(GO_VALUE_PROPERTY_NAME_STR), items,
            findArrayOfProperty(GO_ITEMS_DATA_PROPERTY_NAME_STR));
        control.value = (index >= 2) ? 1.0 : 0.0;
        // the face: a slider track, a toggle lever or a rocker body
        nlohmann::json extra;
        extra["kind"] = type == GO_PROPERTY_VALUE_UITOGGLESWITCH_STR ? "toggle"
            : type == GO_PROPERTY_VALUE_UIROCKERSWITCH_STR           ? "rocker"
                                                                     : "slider";
        if (haveProperty(GO_ORIENTATION_PROPERTY_NAME_STR)) {
            extra["vertical"]
                = stringCheck(GO_ORIENTATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_VERTICAL_STR);
        }
        control.extraJson = extra.dump();
    } else if (type == GO_PROPERTY_VALUE_UIDATEPICKER_STR) {
        control.style = "date";
        control.text = wstring_to_utf8(uiComponentSerialToText(
            uiComponentDatetimeSerial(findArrayOfProperty(GO_VALUE_PROPERTY_NAME_STR)),
            findStringProperty(GO_DISPLAY_FORMAT_PROPERTY_NAME_STR)));
    } else if (type == GO_PROPERTY_VALUE_UIHTML_STR) {
        // The page is served separately. Only the stamps travel here, because
        // extraJson is hashed into the display signature and re-serialized on every
        // repaint.
        control.style = "html";
        control.enabled = true;
        // Export paths raster a captioned box: a live page cannot be reproduced on
        // paper, and a blank rectangle would look like a rendering bug.
        control.text = "uihtml";
        auto* html = static_cast<GOUIHTML*>(this);
        nlohmann::json extra;
        extra["source"] = wstring_to_utf8(findStringProperty(GO_HTML_SOURCE_PROPERTY_NAME_STR));
        extra["revision"] = html->dataRevision();
        extra["eventSeq"] = html->eventsQueuedCount();
        control.extraJson = extra.dump();
    } else if (type == GO_PROPERTY_VALUE_UITABLE_STR) {
        control.style = "table";
        auto* table = static_cast<GOUITable*>(this);
        UITableLayout layout = table->computeLayout(control.w, control.h);
        control.fontSize = layout.fontPixels;
        control.fontFamily = webFontFamily(this);
        control.bold = layout.bold;
        control.italic = layout.italic;
        control.foreground = uiComponentCssColor(layout.textColor);
        control.background = "rgb(255,255,255)";
        control.extraJson = uiTableJson(table, layout, control.w);
    } else if (type == GO_PROPERTY_VALUE_UITREE_STR
        || type == GO_PROPERTY_VALUE_UICHECKBOXTREE_STR) {
        control.style = "tree";
        const bool editableNodes
            = stringCheck(GO_EDITABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        if (type == GO_PROPERTY_VALUE_UICHECKBOXTREE_STR) {
            auto* checkedProperty = dynamic_cast<GOGObjectsProperty*>(
                findProperty(GO_CHECKED_NODES_PROPERTY_NAME_STR, false));
            std::unordered_set<int64> checked;
            if (checkedProperty != nullptr) {
                const std::vector<int64> handles = checkedProperty->data();
                checked.insert(handles.begin(), handles.end());
            }
            control.extraJson = nlohmann::json {
                { "nodes", uiTreeChildrenJson(this, &checked) }, { "checkbox", true },
                { "editableNodes", editableNodes }
            }.dump();
        } else {
            control.extraJson = nlohmann::json {
                { "nodes", uiTreeChildrenJson(this) }, { "editableNodes", editableNodes }
            }.dump();
        }
    } else if (type == GO_PROPERTY_VALUE_UIGAUGE_STR || type == GO_PROPERTY_VALUE_UILINEARGAUGE_STR
        || type == GO_PROPERTY_VALUE_UININETYDEGREEGAUGE_STR
        || type == GO_PROPERTY_VALUE_UISEMICIRCULARGAUGE_STR) {
        control.style = "gauge";
        std::vector<double> limits(findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR));
        if (limits.size() == 2) {
            control.minimum = limits[0];
            control.maximum = limits[1];
        }
        control.value
            = uiComponentScalarOf(findProperty(GO_VALUE_PROPERTY_NAME_STR, false), control.minimum);
        control.enabled = false;
        const char* shape = "circular";
        if (type == GO_PROPERTY_VALUE_UILINEARGAUGE_STR) {
            shape = "linear";
        } else if (type == GO_PROPERTY_VALUE_UININETYDEGREEGAUGE_STR) {
            shape = "ninetydegree";
        } else if (type == GO_PROPERTY_VALUE_UISEMICIRCULARGAUGE_STR) {
            shape = "semicircular";
        }
        nlohmann::json extra;
        extra["shape"] = shape;
        const bool gaugeVertical = haveProperty(GO_ORIENTATION_PROPERTY_NAME_STR)
            && stringCheck(GO_ORIENTATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_VERTICAL_STR);
        if (haveProperty(GO_ORIENTATION_PROPERTY_NAME_STR)) {
            extra["vertical"] = gaugeVertical;
        }
        if (type == GO_PROPERTY_VALUE_UILINEARGAUGE_STR) {
            uiComponentAddTickData(this, extra, gaugeVertical ? control.h : control.w, 30.0);
        } else {
            uiComponentAddTickData(this, extra, std::min(control.w, control.h), 18.0);
        }
        control.extraJson = extra.dump();
    } else if (type == GO_PROPERTY_VALUE_UIIMAGE_STR) {
        // A file travels as a data URL, a pixel matrix as the icon pixels.
        control.style = "image";
        control.text = wstring_to_utf8(findStringProperty(GO_ALT_TEXT_PROPERTY_NAME_STR));
        control.horizontalAlignment
            = wstring_to_utf8(findStringProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
        control.verticalAlignment
            = wstring_to_utf8(findStringProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR));
        uiComponentImagePixels(this, GO_IMAGE_SOURCE_PROPERTY_NAME_STR, control.iconRgba,
            control.iconWidth, control.iconHeight);
        nlohmann::json extra;
        extra["src"] = static_cast<GOUIImage*>(this)->imageSourceUrl();
        extra["scaleMethod"]
            = wstring_to_utf8(findStringProperty(GO_SCALE_METHOD_PROPERTY_NAME_STR));
        extra["url"] = wstring_to_utf8(findStringProperty(GO_URL_PROPERTY_NAME_STR));
        control.extraJson = extra.dump();
    } else if (type == GO_PROPERTY_VALUE_UIHYPERLINK_STR) {
        control.style = "hyperlink";
        control.text = wstring_to_utf8(
            uiComponentJoinLines(findStringVectorProperty(GO_TEXT_PROPERTY_NAME_STR)));
        control.horizontalAlignment
            = wstring_to_utf8(findStringProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
        control.verticalAlignment
            = wstring_to_utf8(findStringProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR));
        control.fontFamily = webFontFamily(this);
        control.bold = stringCheck(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOLD_STR);
        control.italic
            = !stringCheck(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
        if (static_cast<GOUIHyperlink*>(this)->isVisited()) {
            control.foreground = uiComponentColorProp(this, GO_VISITED_COLOR_PROPERTY_NAME_STR);
        }
        nlohmann::json extra;
        extra["url"] = wstring_to_utf8(findStringProperty(GO_URL_PROPERTY_NAME_STR));
        extra["wordWrap"] = stringCheck(GO_WORD_WRAP_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        control.extraJson = extra.dump();
    } else if (type == GO_PROPERTY_VALUE_UICOLORPICKER_STR) {
        control.style = "colorpicker";
        control.text = uiComponentColorProp(this, GO_VALUE_PROPERTY_NAME_STR);
        uiComponentImagePixels(this, GO_ICON_PROPERTY_NAME_STR, control.iconRgba, control.iconWidth,
            control.iconHeight);
    } else if (type == GO_PROPERTY_VALUE_UILAMP_STR) {
        control.style = "lamp";
        control.text = std::string();
        control.background = uiComponentColorProp(this, GO_COLOR_PROPERTY_NAME_STR);
        control.enabled = false;
    } else if (type == GO_PROPERTY_VALUE_UIPANEL_STR
        || type == GO_PROPERTY_VALUE_UIBUTTONGROUP_STR) {
        control.style = "panel";
        control.text = wstring_to_utf8(findStringProperty(GO_TITLE_PROPERTY_NAME_STR));
        control.foreground = uiComponentColorProp(this, GO_BORDER_COLOR_PROPERTY_NAME_STR);
        control.enabled = false;
        // A panel hosting axes needs a transparent web overlay. The axes and the panel
        // background are drawn on the canvas below, an opaque div would hide them.
        if (uiContainerHasAxesChild(this)) {
            control.background.clear();
        }
    } else if (type == GO_PROPERTY_VALUE_UITABGROUP_STR) {
        control.style = "tabgroup";
        control.enabled = false;
        nlohmann::json extra;
        extra["tabLocation"]
            = wstring_to_utf8(findStringProperty(GO_TAB_LOCATION_PROPERTY_NAME_STR));
        auto* childProperty
            = dynamic_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        auto* selectedProperty = dynamic_cast<GOGObjectsProperty*>(
            findProperty(GO_SELECTED_TAB_PROPERTY_NAME_STR, false));
        int64 selectedHandle = (selectedProperty != nullptr && !selectedProperty->data().empty())
            ? selectedProperty->data()[0]
            : -1;
        int selectedIndex = 1;
        int index = 0;
        GraphicsObject* selectedTab = nullptr;
        // Bar and borders follow the figure theme; a tab title takes the ForegroundColor
        // of its tab and the selected tab button the color of its page.
        const ThemeChromeColors chrome = themeChromeColorsOf(this);
        extra["barColor"] = uiComponentCssColor(chrome.tabBar);
        extra["borderColor"] = uiComponentCssColor(chrome.tabBorder);
        nlohmann::json tabColors = nlohmann::json::array();
        nlohmann::json tabBackgrounds = nlohmann::json::array();
        if (childProperty != nullptr) {
            for (int64 tabHandle : childProperty->data()) {
                GraphicsObject* tab = findGraphicsObject(tabHandle, false);
                if (tab == nullptr || tab->getType() != GO_PROPERTY_VALUE_UITAB_STR) {
                    continue;
                }
                ++index;
                control.items.push_back(
                    wstring_to_utf8(tab->findStringProperty(GO_TITLE_PROPERTY_NAME_STR)));
                tabColors.push_back(
                    uiComponentColorProp(tab, GO_FOREGROUND_COLOR_PROPERTY_NAME_STR));
                tabBackgrounds.push_back(
                    uiComponentColorProp(tab, GO_BACKGROUND_COLOR_PROPERTY_NAME_STR));
                if (index == 1) {
                    selectedTab = tab;
                }
                if (tabHandle == selectedHandle) {
                    selectedIndex = index;
                    selectedTab = tab;
                }
            }
        }
        extra["tabColors"] = tabColors;
        extra["tabBackgrounds"] = tabBackgrounds;
        auto* tabGroup = dynamic_cast<GOUITabGroup*>(this);
        if (tabGroup != nullptr && logicalPosition.size() == 4) {
            // the HTML tab bar takes the height the page layout reserves for it
            RenderWeb barFrame(0, 0, logicalPosition[2], logicalPosition[3]);
            extra["tabBarSize"] = tabGroup->tabBarThickness(barFrame);
            extra["pageColor"] = tabGroup->selectedPageCssColor();
        }
        control.value = selectedIndex;
        control.extraJson = extra.dump();
        renderer.addControl(control);
        if (selectedTab != nullptr) {
            // A tab page has no widget in the headless renderer. Size it to the tab
            // group's page area, as native bindings do, before laying out descendants
            // (notably uigridlayout), so Web and Wasm use the same positions.
            auto* tabPage = dynamic_cast<GOUITab*>(selectedTab);
            if (tabGroup != nullptr && tabPage != nullptr && logicalPosition.size() == 4) {
                RenderWeb pageFrame(0, 0, logicalPosition[2], logicalPosition[3]);
                std::vector<double> page = tabGroup->contentRect(pageFrame);
                if (page.size() == 4) {
                    tabPage->onPageResized(page[2], page[3]);
                }
            }
            // Children sit in the group frame: uiDescribeChildrenForWeb offsets each
            // one into the tab page (border and bar deducted) through the tab content
            // rect, so the whole group position is passed here, not a page-anchored one.
            uiDescribeChildrenForWeb(selectedTab, renderer, position);
        }
        return;
    } else if (type == GO_PROPERTY_VALUE_UIGRIDLAYOUT_STR) {
        // Run the grid layout so each child's cell rectangle lands in its Position.
        // updateState creates the Qt widget if needed and calls performLayout, which
        // writes the child geometry back into GO_POSITION.
        updateState();
        uiDescribeChildrenForWeb(this, renderer, position);
        return;
    } else {
        // Every App Designer component has a web mapping. Anything else emits nothing
        // instead of rasterizing a Qt snapshot.
        return;
    }
    // label, button, check box, radio button: WordWrap 'on' breaks the text at the width,
    // 'off' keeps each line whole
    if (control.extraJson.empty() && haveProperty(GO_WORD_WRAP_PROPERTY_NAME_STR)) {
        control.extraJson = nlohmann::json {
            { "wordWrap", stringCheck(GO_WORD_WRAP_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR) }
        }.dump();
    }
    // label, button, radio and toggle button: a 'tex' or 'latex' text is set as math, an
    // 'html' text read as markup
    if (haveProperty(GO_INTERPRETER_PROPERTY_NAME_STR)) {
        const std::wstring interpreter = findStringProperty(GO_INTERPRETER_PROPERTY_NAME_STR);
        if (interpreter != GO_PROPERTY_VALUE_NONE_STR) {
            nlohmann::json extra = control.extraJson.empty()
                ? nlohmann::json::object()
                : nlohmann::json::parse(control.extraJson, nullptr, false);
            if (extra.is_object()) {
                extra["interpreter"] = wstring_to_utf8(interpreter);
                // the picture of the figure draws the math, or the styled runs of an 'html'
                // text, from this layout; the page reads the markup itself
                const nlohmann::json math = interpreter == L"html"
                    ? uiHtmlLayout(utf8_to_wstring(control.text),
                          haveProperty(GO_FONT_NAME_PROPERTY_NAME_STR)
                              ? findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR)
                              : L"Helvetica",
                          control)
                    : uiMathLayout(utf8_to_wstring(control.text), interpreter == L"latex", control);
                if (!math.is_null()) {
                    extra["math"] = math;
                }
                control.extraJson = extra.dump();
            }
        }
    }
    // edit field, spinner, drop-down, date picker, text area: the hint shown while empty
    if (haveProperty(GO_PLACEHOLDER_PROPERTY_NAME_STR)) {
        const std::wstring placeholder = findStringProperty(GO_PLACEHOLDER_PROPERTY_NAME_STR);
        if (!placeholder.empty()) {
            nlohmann::json extra = control.extraJson.empty()
                ? nlohmann::json::object()
                : nlohmann::json::parse(control.extraJson);
            extra["placeholder"] = wstring_to_utf8(placeholder);
            control.extraJson = extra.dump();
        }
    }
    renderer.addControl(control);

    // Children are at container-relative coordinates that RenderWeb never sees (Qt
    // composites nested widgets itself). Recurse here, offsetting each child into
    // the parent's space, so the subtree flattens into the display list.
    if (type == GO_PROPERTY_VALUE_UIPANEL_STR || type == GO_PROPERTY_VALUE_UIBUTTONGROUP_STR) {
        uiDescribeChildrenForWeb(this, renderer, position);
    }
}
//=============================================================================
// Value of a numeric field from its text: RoundFractionalValues rounds it, Limits with
// LowerLimitInclusive / UpperLimitInclusive bound it, and an empty text gives [] only
// with AllowEmpty 'on'. False when the field refuses the text.
bool
GOUIComponent::acceptedNumericEntry(const std::wstring& text, ArrayOf& value)
{
    std::wstring entry = text;
    StringHelpers::trim(entry);
    if (entry.empty()) {
        if (haveProperty(GO_ALLOW_EMPTY_PROPERTY_NAME_STR)
            && stringCheck(GO_ALLOW_EMPTY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
            value = ArrayOf::empty(0, 0);
            return true;
        }
        return false;
    }
    double parsed = 0.0;
    try {
        size_t used = 0;
        parsed = std::stod(entry, &used);
        if (used != entry.size()) {
            return false;
        }
    } catch (...) {
        return false;
    }
    if (std::isnan(parsed)) {
        return false;
    }
    if (haveProperty(GO_ROUND_FRACTIONAL_VALUES_PROPERTY_NAME_STR)
        && stringCheck(GO_ROUND_FRACTIONAL_VALUES_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        parsed = std::round(parsed);
    }
    std::vector<double> limits(findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR));
    if (limits.size() == 2) {
        const bool lowerExcluded = haveProperty(GO_LOWER_LIMIT_INCLUSIVE_PROPERTY_NAME_STR)
            && stringCheck(GO_LOWER_LIMIT_INCLUSIVE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
        const bool upperExcluded = haveProperty(GO_UPPER_LIMIT_INCLUSIVE_PROPERTY_NAME_STR)
            && stringCheck(GO_UPPER_LIMIT_INCLUSIVE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
        if (parsed < limits[0] || (lowerExcluded && parsed == limits[0])) {
            return false;
        }
        if (parsed > limits[1] || (upperExcluded && parsed == limits[1])) {
            return false;
        }
    }
    value = ArrayOf::doubleScalar(parsed);
    return true;
}
//=============================================================================
bool
GOUIComponent::applyWebAction(double value, const std::string& text)
{
    const std::wstring type = getType();
    int64 thisHandle = findGraphicsObjectHandle(this);
    if (thisHandle != -1) {
        setCurrentObject(thisHandle);
    }
    // a field the user may not edit takes no typed value
    const bool typedValue = type == GO_PROPERTY_VALUE_UIEDITFIELD_STR
        || type == GO_PROPERTY_VALUE_UINUMERICEDITFIELD_STR
        || type == GO_PROPERTY_VALUE_UISPINNER_STR || type == GO_PROPERTY_VALUE_UITEXTAREA_STR;
    if (typedValue && haveProperty(GO_EDITABLE_PROPERTY_NAME_STR)
        && !stringCheck(GO_EDITABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        return false;
    }
    // the value the user is dragging or typing: text is {"changing":<value>}, Value stays
    if (text.rfind("{\"changing\"", 0) == 0) {
        return emitWebValueChanging(this, text);
    }
    auto setProp = [&](const std::wstring& name, const ArrayOf& newValue) {
        GOGenericProperty* property = findProperty(name, false);
        if (property == nullptr) {
            return;
        }
        if (auto* arrayProperty = dynamic_cast<GOArrayOfProperty*>(property)) {
            arrayProperty->data(newValue);
        } else {
            property->set(newValue);
        }
        property->setModified(true);
    };
    auto getProp = [&](const std::wstring& name) -> ArrayOf {
        GOGenericProperty* property = findProperty(name, false);
        return property != nullptr ? property->get() : ArrayOf();
    };
    auto emitValueChanged = [&](const ArrayOf& now, const ArrayOf& previous) {
        ArrayOfVector fieldValues;
        fieldValues.push_back(now);
        fieldValues.push_back(previous);
        emitCallbackEvent(GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR, L"ValueChangedData",
            L"ValueChanged", { L"Value", L"PreviousValue" }, fieldValues);
    };

    if (type == GO_PROPERTY_VALUE_UIBUTTON_STR) {
        emitCallbackEvent(
            GO_BUTTON_PUSHED_FCN_PROPERTY_NAME_STR, L"ButtonPushedData", L"ButtonPushed");
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UIIMAGE_STR) {
        emitCallbackEvent(
            GO_IMAGE_CLICKED_FCN_PROPERTY_NAME_STR, L"ImageClickedData", L"ImageClicked");
        return true;
    }
    if (auto* link = dynamic_cast<GOUIHyperlink*>(this)) {
        // the page opens URL itself; the link turns to VisitedColor
        link->markVisited();
        emitCallbackEvent(GO_HYPERLINK_CLICKED_FCN_PROPERTY_NAME_STR, L"HyperlinkClickedData",
            L"HyperlinkClicked");
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UICOLORPICKER_STR) {
        // text is the picked color as #rrggbb
        if (text.size() != 7 || text[0] != '#') {
            return false;
        }
        const unsigned long packed = std::strtoul(text.c_str() + 1, nullptr, 16);
        std::vector<double> rgb = { ((packed >> 16) & 0xFF) / 255.0, ((packed >> 8) & 0xFF) / 255.0,
            (packed & 0xFF) / 255.0 };
        ArrayOf previous = getProp(GO_VALUE_PROPERTY_NAME_STR);
        ArrayOf now = ArrayOf::doubleRowVector(rgb);
        setProp(GO_VALUE_PROPERTY_NAME_STR, now);
        emitValueChanged(now, previous);
        return true;
    }
    if (auto* radio = dynamic_cast<GOUIRadioButton*>(this)) {
        radio->onUserClick();
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UISTATEBUTTON_STR || type == GO_PROPERTY_VALUE_UICHECKBOX_STR) {
        ArrayOf previous = getProp(GO_VALUE_PROPERTY_NAME_STR);
        bool now = (value != 0.0);
        setProp(GO_VALUE_PROPERTY_NAME_STR, ArrayOf::logicalScalar(now));
        emitValueChanged(ArrayOf::logicalScalar(now), previous);
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UIHTML_STR) {
        // One envelope carries both directions of the page contract:
        //   {"kind":"data","value":<json>} and {"kind":"event","name":..,"data":..}
        //
        // The web layer calls this from its own server thread. Decoding builds ArrayOf
        // values and queues a callback holding them, and ArrayOf reference counts are
        // not atomic. A page drag delivers events continuously, so the work is handed
        // over instead of relying on the race being rare. The envelope travels as text
        // and is decoded once, on the thread that consumes it.
        MainThreadTaskQueue::getInstance()->postToInterpreterThread([thisHandle, envelope = text](
                                                                        Evaluator*) {
            auto* component = dynamic_cast<GOUIHTML*>(findGraphicsObject(thisHandle, false));
            if (component == nullptr) {
                return;
            }
            nlohmann::json message = nlohmann::json::parse(envelope, nullptr, false);
            if (message.is_discarded() || !message.is_object()) {
                return;
            }
            const std::string kind = message.value("kind", "");
            if (kind == "data") {
                component->onPageDataChanged(
                    message.contains("value") ? message.at("value").dump() : std::string("null"));
            } else if (kind == "event") {
                component->onPageEvent(message.value("name", ""),
                    message.contains("data") ? message.at("data").dump() : std::string("null"));
            }
        });
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UILISTBOX_STR) {
        // text is a JSON array of 1-based indices (one entry for single-select).
        // Rebuild Value/ValueIndex as the Qt path does.
        wstringVector items = findStringVectorProperty(GO_ITEMS_PROPERTY_NAME_STR);
        ArrayOf itemsData = findArrayOfProperty(GO_ITEMS_DATA_PROPERTY_NAME_STR);
        ArrayOf previousValue = getProp(GO_VALUE_PROPERTY_NAME_STR);
        ArrayOf previousValueIndex = getProp(GO_VALUE_INDEX_PROPERTY_NAME_STR);
        std::vector<int> indices;
        nlohmann::json selection = nlohmann::json::parse(text, nullptr, false);
        if (selection.is_array()) {
            for (const auto& entry : selection) {
                if (entry.is_number()) {
                    indices.push_back(entry.get<int>());
                }
            }
        } else if (value >= 1.0) {
            indices.push_back(static_cast<int>(value + 0.5));
        }
        ArrayOf newValue;
        ArrayOf newValueIndex;
        if (indices.empty()) {
            newValue = ArrayOf::emptyCell(Dimensions(1, 0));
            newValueIndex = ArrayOf::empty(0, 0);
        } else if (indices.size() == 1) {
            newValue = uiItemsValueAtIndex(indices[0], items, itemsData);
            newValueIndex = ArrayOf::doubleScalar(indices[0]);
        } else {
            ArrayOf* elements
                = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, indices.size()));
            for (size_t k = 0; k < indices.size(); ++k) {
                elements[k] = uiItemsValueAtIndex(indices[k], items, itemsData);
            }
            newValue = ArrayOf(NLS_CELL_ARRAY, Dimensions(1, indices.size()), elements);
            std::vector<double> asDouble(indices.begin(), indices.end());
            newValueIndex = ArrayOf::doubleRowVector(asDouble);
        }
        setProp(GO_VALUE_PROPERTY_NAME_STR, newValue);
        setProp(GO_VALUE_INDEX_PROPERTY_NAME_STR, newValueIndex);
        ArrayOfVector fieldValues;
        fieldValues.push_back(newValue);
        fieldValues.push_back(previousValue);
        fieldValues.push_back(newValueIndex);
        fieldValues.push_back(previousValueIndex);
        emitCallbackEvent(GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR, L"ValueChangedData",
            L"ValueChanged", { L"Value", L"PreviousValue", L"ValueIndex", L"PreviousValueIndex" },
            fieldValues);
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UIDROPDOWN_STR || type == GO_PROPERTY_VALUE_UISWITCH_STR) {
        int index = (type == GO_PROPERTY_VALUE_UISWITCH_STR) ? ((value != 0.0) ? 2 : 1)
                                                             : (int)(value + 0.5);
        wstringVector items = findStringVectorProperty(GO_ITEMS_PROPERTY_NAME_STR);
        ArrayOf itemsData = findArrayOfProperty(GO_ITEMS_DATA_PROPERTY_NAME_STR);
        ArrayOf previous = getProp(GO_VALUE_PROPERTY_NAME_STR);
        ArrayOf now = uiItemsValueAtIndex(index, items, itemsData);
        setProp(GO_VALUE_PROPERTY_NAME_STR, now);
        setProp(GO_VALUE_INDEX_PROPERTY_NAME_STR, ArrayOf::doubleScalar((double)index));
        emitValueChanged(now, previous);
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UIEDITFIELD_STR || type == GO_PROPERTY_VALUE_UISPINNER_STR
        || type == GO_PROPERTY_VALUE_UINUMERICEDITFIELD_STR) {
        ArrayOf previous = getProp(GO_VALUE_PROPERTY_NAME_STR);
        const bool numeric = type != GO_PROPERTY_VALUE_UIEDITFIELD_STR || previous.isNumeric();
        // An entry the field does not accept leaves Value unchanged, without a callback.
        ArrayOf now;
        if (numeric) {
            if (!acceptedNumericEntry(utf8_to_wstring(text), now)) {
                return false;
            }
        } else {
            const std::wstring entry = utf8_to_wstring(text);
            std::vector<double> characterLimits
                = findVectorDoubleProperty(GO_CHARACTER_LIMITS_PROPERTY_NAME_STR);
            if (characterLimits.size() == 2
                && (static_cast<double>(entry.size()) < characterLimits[0]
                    || static_cast<double>(entry.size()) > characterLimits[1])) {
                return false;
            }
            now = ArrayOf::characterArray(entry);
        }
        setProp(GO_VALUE_PROPERTY_NAME_STR, now);
        emitValueChanged(now, previous);
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UITEXTAREA_STR) {
        ArrayOf previous = getProp(GO_VALUE_PROPERTY_NAME_STR);
        auto* stringProperty
            = static_cast<GOStringVectorProperty*>(findProperty(GO_VALUE_PROPERTY_NAME_STR));
        if (stringProperty != nullptr) {
            stringProperty->data(uiComponentSplitLines(utf8_to_wstring(text)));
            stringProperty->setModified(true);
        }
        emitValueChanged(getProp(GO_VALUE_PROPERTY_NAME_STR), previous);
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UISLIDER_STR || type == GO_PROPERTY_VALUE_UIKNOB_STR) {
        ArrayOf previous = getProp(GO_VALUE_PROPERTY_NAME_STR);
        setProp(GO_VALUE_PROPERTY_NAME_STR, ArrayOf::doubleScalar(value));
        emitValueChanged(ArrayOf::doubleScalar(value), previous);
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UIDATEPICKER_STR) {
        ArrayOf previous = getProp(GO_VALUE_PROPERTY_NAME_STR);
        ArrayOf now = uiComponentMakeDatetime(uiComponentIsoToSerial(text));
        setProp(GO_VALUE_PROPERTY_NAME_STR, now);
        emitValueChanged(now, previous);
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UICHECKBOXTREE_STR && (value == 2 || value == -2)) {
        // value 2/-2: the user checked/unchecked the uitreenode whose handle is text
        int64 nodeHandle = -1;
        try {
            nodeHandle = static_cast<int64>(std::stoll(text));
        } catch (...) {
            return false;
        }
        if (isDeletedGraphicsObject(nodeHandle)) {
            return false;
        }
        static_cast<GOUITree*>(this)->setNodeChecked(
            findGraphicsObject(nodeHandle, false), value > 0);
        return true;
    }
    if ((type == GO_PROPERTY_VALUE_UITREE_STR || type == GO_PROPERTY_VALUE_UICHECKBOXTREE_STR)
        && value == 3) {
        // value 3: text is a JSON {node, text}, the new text the user typed for a node
        nlohmann::json edit = nlohmann::json::parse(text, nullptr, false);
        if (!edit.is_discarded() && edit.contains("node") && edit["node"].is_number()
            && edit.contains("text") && edit["text"].is_string()) {
            const int64 nodeHandle = edit["node"].get<int64>();
            if (!isDeletedGraphicsObject(nodeHandle)) {
                static_cast<GOUITree*>(this)->renameNode(findGraphicsObject(nodeHandle, false),
                    utf8_to_wstring(edit["text"].get<std::string>()));
            }
        }
        return true;
    }
    if ((type == GO_PROPERTY_VALUE_UITREE_STR || type == GO_PROPERTY_VALUE_UICHECKBOXTREE_STR)
        && (value == 1 || value == -1)) {
        // value 1/-1: the user expanded/collapsed the uitreenode whose handle is text
        int64 nodeHandle = -1;
        try {
            nodeHandle = static_cast<int64>(std::stoll(text));
        } catch (...) {
            nodeHandle = -1;
        }
        auto* node = dynamic_cast<GOUITreeNode*>(findGraphicsObject(nodeHandle, false));
        const bool expand = value > 0;
        if (node != nullptr && node->getOwningTree() == this && node->isExpanded() != expand) {
            node->setExpanded(expand);
            static_cast<GOUITree*>(this)->syncExpandedState();
            ArrayOfVector fieldValues;
            fieldValues.push_back(graphicsObjectHandle(nodeHandle));
            emitCallbackEvent(expand ? GO_NODE_EXPANDED_FCN_PROPERTY_NAME_STR
                                     : GO_NODE_COLLAPSED_FCN_PROPERTY_NAME_STR,
                expand ? L"NodeExpandedData" : L"NodeCollapsedData",
                expand ? L"NodeExpanded" : L"NodeCollapsed", { L"Node" }, fieldValues);
        }
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UITREE_STR) {
        // text is the clicked uitreenode handle. The native handler reads the Qt
        // widget, which the web path lacks, so set SelectedNodes and fire
        // SelectionChangedFcn here.
        int64 nodeHandle = -1;
        try {
            nodeHandle = static_cast<int64>(std::stoll(text));
        } catch (...) {
            nodeHandle = -1;
        }
        if (nodeHandle != -1) {
            auto* selectedNodes = dynamic_cast<GOGObjectsProperty*>(
                findProperty(GO_SELECTED_NODES_PROPERTY_NAME_STR, false));
            if (selectedNodes != nullptr) {
                std::vector<int64> previousSelection = selectedNodes->data();
                std::vector<int64> newSelection { nodeHandle };
                selectedNodes->data(newSelection);
                selectedNodes->setModified(true);
                ArrayOfVector fieldValues;
                fieldValues.push_back(graphicsObjectVector(newSelection));
                fieldValues.push_back(graphicsObjectVector(previousSelection));
                emitCallbackEvent(GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR,
                    L"SelectedNodesChangedData", L"SelectionChanged",
                    { L"SelectedNodes", L"PreviousSelectedNodes" }, fieldValues);
            }
        }
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UITABLE_STR) {
        // text is a JSON {row, col, value} (0-based cell). Reuse the table's edit path
        // so Data and CellEditCallback behave as in Qt.
        // A {rearrange: [from, to]} text moves a column (display positions).
        auto* table = dynamic_cast<GOUITable*>(this);
        if (table != nullptr) {
            nlohmann::json edit = nlohmann::json::parse(text, nullptr, false);
            if (!edit.is_discarded() && edit.contains("rearrange") && edit["rearrange"].is_array()
                && edit["rearrange"].size() == 2) {
                table->onUserColumnRearranged(
                    edit["rearrange"][0].get<int>(), edit["rearrange"][1].get<int>());
            } else if (!edit.is_discarded() && edit.contains("sort")
                && edit["sort"].is_number_integer()) {
                table->onUserColumnSorted(edit["sort"].get<int>());
            } else if (!edit.is_discarded() && edit.contains("row") && edit.contains("col")) {
                const int row = edit.value("row", -1);
                const int col = edit.value("col", -1);
                const std::string cellValue = edit.value("value", std::string());
                ArrayOf data = table->findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
                // a table object counts its variables and rows
                const indexType columns = data.isTable() ? data.tableWidth()
                    : data.isEmpty()                     ? 0
                                                         : data.columns();
                const indexType rows = data.isTable() ? data.tableHeight()
                    : data.isEmpty()                  ? 0
                                                      : data.rows();
                const std::vector<indexType> order = table->displayColumnOrder(columns);
                // row and col are positions in the drawn table
                const std::vector<indexType> rowOrder = table->viewRowOrder(rows);
                if (row >= 0 && col >= 0 && col < columns && row < rows) {
                    table->onUserCellEdited(static_cast<int>(rowOrder[static_cast<size_t>(row)]),
                        static_cast<int>(order[static_cast<size_t>(col)]),
                        utf8_to_wstring(cellValue), col, row);
                }
            }
        }
        return true;
    }
    if (type == GO_PROPERTY_VALUE_UITABGROUP_STR) {
        const int index = static_cast<int>(value + 0.5);
        auto* childProperty
            = dynamic_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (childProperty != nullptr) {
            std::vector<int64> tabs;
            for (int64 tabHandle : childProperty->data()) {
                GraphicsObject* tab = findGraphicsObject(tabHandle, false);
                if (tab != nullptr && tab->getType() == GO_PROPERTY_VALUE_UITAB_STR) {
                    tabs.push_back(tabHandle);
                }
            }
            if (index >= 1 && index <= static_cast<int>(tabs.size())) {
                auto* selectedProperty = dynamic_cast<GOGObjectsProperty*>(
                    findProperty(GO_SELECTED_TAB_PROPERTY_NAME_STR, false));
                if (selectedProperty != nullptr) {
                    selectedProperty->data(std::vector<int64> { tabs[index - 1] });
                    selectedProperty->setModified(true);
                }
                emitCallbackEvent(GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR,
                    L"SelectionChangedData", L"SelectionChanged");
            }
        }
        return true;
    }
    return false;
}
//=============================================================================
void
GOUIComponent::registerUIComponentCommonProperties(
    bool withFonts, bool withBackgroundColor, bool withVisibleChildren)
{
    registerBaseProperties(this);
    registerProperty(new GOGObjectsProperty, GO_PARENT_PROPERTY_NAME_STR);
    registerProperty(
        new GOGObjectsProperty, GO_CHILDREN_PROPERTY_NAME_STR, true, withVisibleChildren);
    registerProperty(new GOGObjectsProperty, GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);
    registerProperty(new GOPixelOriginPositionProperty(this), GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOPixelOriginPositionProperty(this), GO_INNER_POSITION_PROPERTY_NAME_STR);
    registerProperty(
        new GOPixelOriginPositionProperty(this), GO_OUTER_POSITION_PROPERTY_NAME_STR, false);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_ENABLE_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TOOLTIP_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TAG_PROPERTY_NAME_STR);
    if (withFonts) {
        registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
        registerProperty(new GOScalarProperty(1.0, (double)std::numeric_limits<int>::max()),
            GO_FONT_SIZE_PROPERTY_NAME_STR);
        registerProperty(new GOFontWeightProperty, GO_FONT_WEIGHT_PROPERTY_NAME_STR);
        registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
        registerProperty(new GOColorProperty, GO_FONT_COLOR_PROPERTY_NAME_STR);
    }
    if (withBackgroundColor) {
        registerProperty(new GOColorProperty, GO_BACKGROUND_COLOR_PROPERTY_NAME_STR);
    }
}
//=============================================================================
void
GOUIComponent::setupUIComponentCommonDefaults(
    double x, double y, double w, double h, bool withFonts, bool withBackgroundColor)
{
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    // defaults are given with the one-based pixel origin, stored zero-based
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, x - 1, y - 1, w, h);
    setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, x - 1, y - 1, w, h);
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, x - 1, y - 1, w, h);
    setStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TOOLTIP_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, L"");
    if (withFonts) {
        setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, L"Helvetica");
        setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 12);
        setStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
        setStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
        setThreeVectorDefault(GO_FONT_COLOR_PROPERTY_NAME_STR, 0.129411764705882, 0.129411764705882,
            0.129411764705882);
    }
    if (withBackgroundColor) {
        setThreeVectorDefault(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR, 0.96078431372549,
            0.96078431372549, 0.96078431372549);
    }
}
//=============================================================================
// ValueChangingFcn with the live value: a number, a [low high] pair, or the text typed (the
// lines of a text area as a cell column)
bool
emitWebValueChanging(GOUIComponent* component, const std::string& text)
{
    nlohmann::json action = nlohmann::json::parse(text, nullptr, false);
    if (!action.is_object() || !action.contains("changing")) {
        return false;
    }
    const nlohmann::json& live = action["changing"];
    ArrayOf value;
    if (live.is_number()) {
        value = ArrayOf::doubleScalar(live.get<double>());
    } else if (live.is_array() && live.size() == 2 && live[0].is_number() && live[1].is_number()) {
        value = ArrayOf::doubleRowVector({ live[0].get<double>(), live[1].get<double>() });
    } else if (live.is_string()) {
        const std::wstring entry = utf8_to_wstring(live.get<std::string>());
        if (component->getType() == GO_PROPERTY_VALUE_UITEXTAREA_STR) {
            wstringVector lines = uiComponentSplitLines(entry);
            Dimensions dims(lines.size(), 1);
            ArrayOf* elements = (ArrayOf*)ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, lines.size());
            value = ArrayOf(NLS_CELL_ARRAY, dims, elements);
            for (size_t k = 0; k < lines.size(); k++) {
                elements[k] = ArrayOf::characterArray(lines[k]);
            }
        } else {
            value = ArrayOf::characterArray(entry);
        }
    } else {
        return false;
    }
    ArrayOfVector fieldValues;
    fieldValues << value;
    component->emitCallbackEvent(GO_VALUE_CHANGING_FCN_PROPERTY_NAME_STR, L"ValueChangingData",
        L"ValueChanging", { L"Value" }, fieldValues);
    return true;
}
//=============================================================================
// Layout of the text of a label or a button set as math, for the picture of the figure: its
// glyphs and filled shapes from the left of the block and from its baseline (y up), in the
// serif font, its math a little larger than the text as on the page. Null when the text has
// no single-line layout.
static nlohmann::json
uiMathLayout(const std::wstring& text, bool latex, const WebUIControl& control)
{
    if (text.empty() || text.find(L'\n') != std::wstring::npos) {
        return nullptr;
    }
    FontSpec font;
    font.family = L"Times New Roman";
    font.pixelSize = control.fontSize * 1.09;
    font.setWeight(control.bold ? FontSpec::WeightBold : FontSpec::WeightNormal);
    font.italic = control.italic;
    TexBlockLayout layout;
    if (latex) {
        if (!latexIsReadable(text)) {
            return nullptr;
        }
        buildLatexBlockLayout(text, font, layout);
    } else {
        if (!texUsesRunLayout(text)) {
            return nullptr;
        }
        layout = buildTexBlockLayout(texToRuns(text), font);
    }
    return texBlockLayoutJson(layout);
}
//=============================================================================
nlohmann::json
uiHtmlLayout(const std::wstring& text, const std::wstring& fontName, const WebUIControl& control)
{
    FontSpec font;
    font.family = fontName;
    font.pixelSize = control.fontSize;
    font.setWeight(control.bold ? FontSpec::WeightBold : FontSpec::WeightNormal);
    font.italic = control.italic;
    TexBlockLayout layout;
    if (!buildUiHtmlLayout(text, font, layout)) {
        return nullptr;
    }
    return texBlockLayoutJson(layout);
}
//=============================================================================
// The OuterPosition of a slider, knob or switch also holds its ticks, tick labels and state
// labels: the Position grown by fixed margins of the reference, in pixels.
static void
syncDecoratedOuterPosition(GOUIComponent* component)
{
    const std::wstring type = component->getType();
    const bool vertical = component->haveProperty(GO_ORIENTATION_PROPERTY_NAME_STR)
        && component->stringCheck(GO_ORIENTATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_VERTICAL_STR);
    // x, y, width and height added to the Position
    double grow[4] = { 0, 0, 0, 0 };
    auto margins = [&grow](double x, double y, double w, double h) {
        grow[0] = x;
        grow[1] = y;
        grow[2] = w;
        grow[3] = h;
    };
    if (type == GO_PROPERTY_VALUE_UISLIDER_STR || type == GO_PROPERTY_VALUE_UIRANGESLIDER_STR) {
        if (vertical) {
            margins(-7, -30, 36, 16);
        } else {
            margins(-7, -30, 16, 36);
        }
    } else if (type == GO_PROPERTY_VALUE_UIKNOB_STR) {
        margins(-26, -19, 54, 43);
    } else if (type == GO_PROPERTY_VALUE_UIDISCRETEKNOB_STR) {
        margins(-27, 0, 67, 18);
    } else if (type == GO_PROPERTY_VALUE_UISWITCH_STR) {
        if (vertical) {
            margins(-1, -20, 2, 40);
        } else {
            margins(-21, 0, 43, 0);
        }
    } else if (type == GO_PROPERTY_VALUE_UITOGGLESWITCH_STR
        || type == GO_PROPERTY_VALUE_UIROCKERSWITCH_STR) {
        if (vertical) {
            margins(0, -21, 0, 42);
        } else {
            margins(-20, -1, 40, 1);
        }
    } else {
        return;
    }
    if (!component->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR)) {
        return;
    }
    auto* position = dynamic_cast<GOFourVectorProperty*>(
        component->findProperty(GO_POSITION_PROPERTY_NAME_STR, false));
    auto* outer = dynamic_cast<GOFourVectorProperty*>(
        component->findProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR, false));
    if (position == nullptr || outer == nullptr) {
        return;
    }
    // both are stored with the zero-based pixel origin
    for (int k = 0; k < 4; ++k) {
        outer->at(k) = position->at(k) + grow[k];
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
