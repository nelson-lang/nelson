//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define FMT_HEADER_ONLY
#include <fmt/format.h>
#include <fmt/xchar.h>
#include <algorithm>
#include <cmath>
#include <cstdlib>
#include <cstring>
#include <cwchar>
#include "GOUITable.h"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOChartDecorators.hpp"
#include "GOColorHelpers.hpp"
#include "GOColorProperty.hpp"
#include "GOFontUnitsProperty.hpp"
#include "GOEnableProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GORoot.hpp"
#include "FontMetrics.hpp"
#include "ErrorID.hpp"
#include "characters_encoding.hpp"
#include "GOGObjectsProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    std::wstring
    numberText(double value)
    {
        return fmt::format(L"{:g}", value);
    }
    //=============================================================================
    // ColumnWidth: 'auto', 'fit' or '<n>x' for all the columns, or a cell row of these
    // and of widths in pixels; a string array is stored as a cell row.
    class GOUITableColumnWidthProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf value) override
        {
            if (value.isStringArray() && !value.isScalar()) {
                value
                    = ArrayOf::cellArrayFromArrayOfCharacterRowVectors(value.asWideStringVector());
            }
            if (value.isScalarStringArray()) {
                value = ArrayOf::characterArray(value.asWideString());
            }
            if (!isValid(value)) {
                Error(L"Nelson:graphics:invalidColumnWidth",
                    L"ColumnWidth must be 'auto', 'fit', a weight such as '2x', or a cell row "
                    L"of these and of widths in pixels.");
            }
            GOArrayOfProperty::set(value);
        }

    private:
        static bool
        isValidText(const ArrayOf& value)
        {
            if (!value.isRowVectorCharacterArray()) {
                return false;
            }
            std::wstring text = value.asWideString();
            std::wstring lower(text);
            std::transform(lower.begin(), lower.end(), lower.begin(), ::towlower);
            if (lower == L"auto" || lower == L"fit") {
                return true;
            }
            // a weight is a whole number followed by x
            if (lower.size() < 2 || lower.back() != L'x') {
                return false;
            }
            for (size_t k = 0; k + 1 < lower.size(); ++k) {
                if (!iswdigit(lower[k])) {
                    return false;
                }
            }
            return true;
        }

        static bool
        isValidEntry(const ArrayOf& value)
        {
            if (isValidText(value)) {
                return true;
            }
            if (!value.isNumeric() || !value.isScalar() || value.isComplex()) {
                return false;
            }
            const double pixels = ArrayOf(value).asDoubleScalar();
            return std::isfinite(pixels) && pixels >= 0;
        }

        static bool
        isValid(const ArrayOf& value)
        {
            if (isValidText(value)) {
                return true;
            }
            if (!value.isCell() || value.isEmpty() || !value.isRowVector()) {
                return false;
            }
            const auto* elements = static_cast<const ArrayOf*>(value.dataPointer());
            for (indexType k = 0; k < value.elementCount(); ++k) {
                if (!isValidEntry(elements[k])) {
                    return false;
                }
            }
            return true;
        }
    };
    //=============================================================================
    // RowName and ColumnName: 'numbered', text, or names stored as a cell column.
    // An empty value of any type becomes '' (header hidden).
    class GOUITableNamesProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf value) override
        {
            GOArrayOfProperty::set(normalize(value));
        }

    private:
        static ArrayOf
        normalize(const ArrayOf& value)
        {
            if (value.isCharacterArray()) {
                return value;
            }
            if (value.isStringArray()) {
                if (value.isScalar()) {
                    return ArrayOf::characterArray(ArrayOf(value).asWideString());
                }
                return ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(
                    ArrayOf(value).asWideStringVector(false));
            }
            if (value.isCell()) {
                if (value.isEmpty()) {
                    return value;
                }
                const auto* elements = static_cast<const ArrayOf*>(value.dataPointer());
                wstringVector names;
                for (indexType k = 0; k < value.elementCount(); ++k) {
                    const ArrayOf& element = elements[k];
                    if (element.isCharacterArray() || element.isScalarStringArray()) {
                        names.push_back(
                            element.isEmpty() ? std::wstring() : ArrayOf(element).asWideString());
                    } else if ((element.isNumeric() || element.isLogical()) && element.isScalar()) {
                        names.push_back(numberText(ArrayOf(element).asDoubleScalar()));
                    } else {
                        invalid();
                    }
                }
                return ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(names);
            }
            if (value.isEmpty()) {
                return ArrayOf::characterArray(std::wstring());
            }
            if ((value.isNumeric() || value.isLogical()) && value.isScalar()) {
                return ArrayOf::characterArray(numberText(ArrayOf(value).asDoubleScalar()));
            }
            invalid();
            return value;
        }
        //=============================================================================
        static void
        invalid()
        {
            Error(L"Nelson:graphics:invalidTableNames",
                L"Expecting 'numbered', a text, a cell array of texts or a string array.");
        }
    };
    //=============================================================================
    // BackgroundColor: one RGB triplet per row, from numbers or color names.
    class GOUITableColorsProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf value) override
        {
            GOArrayOfProperty::set(normalize(value));
        }

    private:
        static ArrayOf
        normalize(const ArrayOf& value)
        {
            if (value.isNumeric() && !value.isComplex() && !value.isEmpty() && value.is2D()
                && value.columns() == 3) {
                ArrayOf colors(value);
                colors.promoteType(NLS_DOUBLE);
                const auto* values = static_cast<const double*>(colors.dataPointer());
                for (indexType k = 0; k < colors.elementCount(); ++k) {
                    if (!(values[k] >= 0.0 && values[k] <= 1.0)) {
                        invalid();
                    }
                }
                return colors;
            }
            wstringVector names;
            if (value.isRowVectorCharacterArray()) {
                names.push_back(ArrayOf(value).asWideString());
            } else if (value.isStringArray() || value.isCellArrayOfCharacterVectors()) {
                names = ArrayOf(value).asWideStringVector(false);
            }
            if (names.empty()) {
                invalid();
            }
            auto* values = static_cast<double*>(
                ArrayOf::allocateArrayOf(NLS_DOUBLE, static_cast<indexType>(names.size() * 3)));
            ArrayOf colors(NLS_DOUBLE, Dimensions(names.size(), 3), values);
            for (size_t k = 0; k < names.size(); ++k) {
                std::vector<double> rgb;
                if (!ParseColorToRGB(names[k], false, rgb) || rgb.size() < 3) {
                    invalid();
                }
                for (size_t c = 0; c < 3; ++c) {
                    values[k + c * names.size()] = rgb[c];
                }
            }
            return colors;
        }
        //=============================================================================
        static void
        invalid()
        {
            Error(L"Nelson:graphics:invalidTableColors",
                L"Expecting an n-by-3 array of RGB triplets or color names.");
        }
    };
    //=============================================================================
    enum class HeaderKind
    {
        Numbered,
        Names,
        Hidden
    };
    //=============================================================================
    HeaderKind
    headerNames(const ArrayOf& value, wstringVector& names)
    {
        names.clear();
        if (value.isCharacterArray()) {
            if (value.isEmpty()) {
                return HeaderKind::Hidden;
            }
            if (value.isRowVectorCharacterArray() && ArrayOf(value).asWideString() == L"numbered") {
                return HeaderKind::Numbered;
            }
            // a char matrix holds one name per row
            const indexType rows = value.rows();
            const indexType columns = value.columns();
            const auto* text = static_cast<const charType*>(value.dataPointer());
            for (indexType r = 0; r < rows; ++r) {
                std::wstring name;
                for (indexType c = 0; c < columns; ++c) {
                    name.push_back(text[r + c * rows]);
                }
                names.push_back(name);
            }
            return HeaderKind::Names;
        }
        if (value.isCell() && !value.isEmpty()) {
            const auto* elements = static_cast<const ArrayOf*>(value.dataPointer());
            for (indexType k = 0; k < value.elementCount(); ++k) {
                const ArrayOf& element = elements[k];
                names.push_back(
                    (element.isRowVectorCharacterArray() || element.isScalarStringArray())
                        ? ArrayOf(element).asWideString()
                        : std::wstring());
            }
            return HeaderKind::Names;
        }
        return HeaderKind::Hidden;
    }
    //=============================================================================
    std::vector<std::wstring>
    headerLabels(HeaderKind kind, const wstringVector& names, size_t count)
    {
        std::vector<std::wstring> labels(count);
        for (size_t k = 0; k < count; ++k) {
            if (kind == HeaderKind::Numbered) {
                labels[k] = std::to_wstring(k + 1);
            } else if (k < names.size()) {
                labels[k] = names[k];
            }
        }
        return labels;
    }
    //=============================================================================
    // A ColumnWidth entry: a width in pixels, 'fit' (content width), or a share
    // of the free width ('auto' weighs as '1x').
    struct ColumnWidthSpec
    {
        double pixels = 0.0;
        double weight = 1.0;
        bool fit = false;
    };
    //=============================================================================
    ColumnWidthSpec
    columnWidthSpecOf(const std::wstring& text)
    {
        ColumnWidthSpec spec;
        if (text == L"fit") {
            spec.fit = true;
            spec.weight = 0.0;
        } else if (text.size() > 1 && (text.back() == L'x' || text.back() == L'X')) {
            const std::wstring number = text.substr(0, text.size() - 1);
            wchar_t* end = nullptr;
            const double weight = std::wcstod(number.c_str(), &end);
            if (end != nullptr && *end == L'\0' && std::isfinite(weight) && weight > 0) {
                spec.weight = weight;
            }
        }
        return spec;
    }
    //=============================================================================
    ColumnWidthSpec
    columnWidthSpecOf(const ArrayOf& value)
    {
        if (value.isRowVectorCharacterArray() || value.isScalarStringArray()) {
            return columnWidthSpecOf(ArrayOf(value).asWideString());
        }
        ColumnWidthSpec spec;
        if (value.isNumeric() && value.isScalar()) {
            const double pixels = ArrayOf(value).asDoubleScalar();
            if (std::isfinite(pixels) && pixels > 0) {
                spec.pixels = pixels;
                spec.weight = 0.0;
            }
        }
        return spec;
    }
    //=============================================================================
    std::vector<ColumnWidthSpec>
    columnWidthSpecs(const ArrayOf& columnWidth, size_t count)
    {
        std::vector<ColumnWidthSpec> specs(count);
        if (columnWidth.isRowVectorCharacterArray() || columnWidth.isScalarStringArray()) {
            std::fill(specs.begin(), specs.end(), columnWidthSpecOf(columnWidth));
            return specs;
        }
        if (columnWidth.isNumeric() && !columnWidth.isEmpty()) {
            ArrayOf widths(columnWidth);
            widths.promoteType(NLS_DOUBLE);
            const auto* values = static_cast<const double*>(widths.dataPointer());
            for (size_t k = 0; k < count; ++k) {
                const double pixels
                    = widths.isScalar() ? values[0] : (k < widths.elementCount() ? values[k] : 0);
                if (std::isfinite(pixels) && pixels > 0) {
                    specs[k].pixels = pixels;
                    specs[k].weight = 0.0;
                }
            }
            return specs;
        }
        if (columnWidth.isCell()) {
            const auto* elements = static_cast<const ArrayOf*>(columnWidth.dataPointer());
            for (size_t k = 0; k < count && k < columnWidth.elementCount(); ++k) {
                specs[k] = columnWidthSpecOf(elements[k]);
            }
        }
        return specs;
    }
    //=============================================================================
    std::vector<double>
    colorRows(const ArrayOf& colors)
    {
        std::vector<double> flat;
        if (!colors.isNumeric() || colors.isEmpty() || colors.columns() != 3) {
            return flat;
        }
        ArrayOf asDouble(colors);
        asDouble.promoteType(NLS_DOUBLE);
        const auto* values = static_cast<const double*>(asDouble.dataPointer());
        const indexType rows = asDouble.rows();
        for (indexType r = 0; r < rows; ++r) {
            for (indexType c = 0; c < 3; ++c) {
                flat.push_back(values[r + c * rows]);
            }
        }
        return flat;
    }
    //=============================================================================
    // uistyle values: [] or an RGB triplet, '' or a text.
    std::vector<double>
    styleColor(const ArrayOf& value)
    {
        if (!value.isNumeric() || value.elementCount() != 3) {
            return {};
        }
        ArrayOf asDouble(value);
        asDouble.promoteType(NLS_DOUBLE);
        const auto* rgb = static_cast<const double*>(asDouble.dataPointer());
        return { rgb[0], rgb[1], rgb[2] };
    }
    //=============================================================================
    std::wstring
    styleText(const ArrayOf& value)
    {
        if ((value.isRowVectorCharacterArray() || value.isScalarStringArray())
            && !value.isEmpty()) {
            return ArrayOf(value).asWideString();
        }
        return std::wstring();
    }
    //=============================================================================
    // -1 when unset, 1 for onValue, 0 for 'normal'.
    int
    styleSwitch(const ArrayOf& value, const std::wstring& onValue)
    {
        const std::wstring text = styleText(value);
        if (text.empty()) {
            return -1;
        }
        return text == onValue ? 1 : 0;
    }
    //=============================================================================
    std::vector<ArrayOf>
    styleFieldValues(const ArrayOf& styles, const std::string& name)
    {
        if (!styles.isField(name)) {
            return std::vector<ArrayOf>(static_cast<size_t>(styles.elementCount()));
        }
        ArrayOfVector values = styles.fieldAsList(name);
        return std::vector<ArrayOf>(values.begin(), values.end());
    }
    //=============================================================================
    std::vector<UITableCellStyle>
    stylesOf(const ArrayOf& styles)
    {
        const size_t count = static_cast<size_t>(styles.elementCount());
        std::vector<UITableCellStyle> result(count);
        if (count == 0 || !(styles.isStruct() || styles.isClassdefType() || styles.isClassType())) {
            return result;
        }
        const std::vector<ArrayOf> backgrounds = styleFieldValues(styles, "BackgroundColor");
        const std::vector<ArrayOf> foregrounds = styleFieldValues(styles, "FontColor");
        const std::vector<ArrayOf> weights = styleFieldValues(styles, "FontWeight");
        const std::vector<ArrayOf> angles = styleFieldValues(styles, "FontAngle");
        const std::vector<ArrayOf> fontNames = styleFieldValues(styles, "FontName");
        const std::vector<ArrayOf> alignments = styleFieldValues(styles, "HorizontalAlignment");
        for (size_t k = 0; k < count; ++k) {
            result[k].background = styleColor(backgrounds[k]);
            result[k].foreground = styleColor(foregrounds[k]);
            result[k].bold = styleSwitch(weights[k], GO_PROPERTY_VALUE_BOLD_STR);
            result[k].italic = styleSwitch(angles[k], L"italic");
            result[k].fontName = styleText(fontNames[k]);
            result[k].alignment = styleText(alignments[k]);
        }
        return result;
    }
    //=============================================================================
    std::vector<std::wstring>
    styleTargetsOf(const ArrayOf& targets)
    {
        std::vector<std::wstring> result;
        if (!targets.isField("codes") || !targets.isField("categoryNames")) {
            return result;
        }
        ArrayOf codes = targets.field("codes");
        codes.promoteType(NLS_DOUBLE);
        const wstringVector names = targets.field("categoryNames").asWideStringVector(false);
        const auto* values = static_cast<const double*>(codes.dataPointer());
        for (indexType k = 0; k < codes.elementCount(); ++k) {
            const auto code = static_cast<size_t>(values[k]);
            result.push_back(code >= 1 && code <= names.size() ? names[code - 1] : std::wstring());
        }
        return result;
    }
    //=============================================================================
    std::vector<indexType>
    positionsOf(const ArrayOf& value)
    {
        std::vector<indexType> positions;
        if (!value.isNumeric() || value.isEmpty()) {
            return positions;
        }
        ArrayOf asDouble(value);
        asDouble.promoteType(NLS_DOUBLE);
        const auto* values = static_cast<const double*>(asDouble.dataPointer());
        for (indexType k = 0; k < asDouble.elementCount(); ++k) {
            if (values[k] >= 1) {
                positions.push_back(static_cast<indexType>(values[k]) - 1);
            }
        }
        return positions;
    }
    //=============================================================================
    // A column given by name designates a variable of a table Data.
    std::vector<indexType>
    columnPositionsOf(const ArrayOf& value, const ArrayOf& data)
    {
        if (value.isNumeric()) {
            return positionsOf(value);
        }
        std::vector<indexType> positions;
        if (!data.isTable()) {
            return positions;
        }
        wstringVector names;
        if (value.isRowVectorCharacterArray()) {
            names.push_back(ArrayOf(value).asWideString());
        } else if (value.isStringArray() || value.isCellArrayOfCharacterVectors()) {
            names = ArrayOf(value).asWideStringVector(false);
        }
        const stringVector variables = data.tableVariableNames();
        for (const std::wstring& name : names) {
            for (size_t v = 0; v < variables.size(); ++v) {
                if (utf8_to_wstring(variables[v]) == name) {
                    positions.push_back(static_cast<indexType>(v));
                }
            }
        }
        return positions;
    }
    //=============================================================================
    std::vector<UITableStyleRule>
    styleRulesOf(const ArrayOf& configurations, const ArrayOf& data)
    {
        std::vector<UITableStyleRule> rules;
        if (!configurations.isTable()) {
            return rules;
        }
        const ArrayOf columns = configurations.tableData();
        if (!columns.isStruct() || !columns.isField("Target") || !columns.isField("TargetIndex")
            || !columns.isField("Style")) {
            return rules;
        }
        const std::vector<std::wstring> targets = styleTargetsOf(columns.field("Target"));
        const ArrayOf indices = columns.field("TargetIndex");
        const std::vector<UITableCellStyle> styles = stylesOf(columns.field("Style"));
        if (!indices.isCell()) {
            return rules;
        }
        const auto* indexValues = static_cast<const ArrayOf*>(indices.dataPointer());
        const size_t count = std::min(
            { targets.size(), styles.size(), static_cast<size_t>(indices.elementCount()) });
        for (size_t k = 0; k < count; ++k) {
            UITableStyleRule rule;
            rule.style = styles[k];
            const ArrayOf& index = indexValues[k];
            if (targets[k] == L"cell") {
                rule.target = UITableStyleRule::Target::Cell;
                std::vector<indexType> flat = positionsOf(index);
                const indexType pairs = index.isNumeric() ? index.rows() : 0;
                if (flat.size() == static_cast<size_t>(pairs) * 2) {
                    for (indexType p = 0; p < pairs; ++p) {
                        rule.cells.emplace_back(flat[p], flat[p + pairs]);
                    }
                }
            } else if (targets[k] == L"row") {
                rule.target = UITableStyleRule::Target::Row;
                rule.indices = positionsOf(index);
            } else if (targets[k] == L"column") {
                rule.target = UITableStyleRule::Target::Column;
                rule.indices = columnPositionsOf(index, data);
            } else if (targets[k] == L"table") {
                rule.target = UITableStyleRule::Target::Table;
            } else {
                continue;
            }
            std::sort(rule.indices.begin(), rule.indices.end());
            std::sort(rule.cells.begin(), rule.cells.end());
            rules.push_back(rule);
        }
        return rules;
    }
    //=============================================================================
    std::vector<bool>
    numericCellsOf(const ArrayOf& data)
    {
        std::vector<bool> numeric;
        if (data.isEmpty() || data.isTable()) {
            return numeric;
        }
        if (data.isNumeric() || data.isLogical()) {
            return std::vector<bool>(static_cast<size_t>(data.elementCount()), true);
        }
        if (data.isCell()) {
            const auto* elements = static_cast<const ArrayOf*>(data.dataPointer());
            numeric.resize(static_cast<size_t>(data.elementCount()));
            for (indexType k = 0; k < data.elementCount(); ++k) {
                numeric[k] = elements[k].isNumeric() && elements[k].isScalar();
            }
        }
        return numeric;
    }
    //=============================================================================
} // namespace
//=============================================================================
GOUITable::GOUITable()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUITable::getType()
{
    return GO_PROPERTY_VALUE_UITABLE_STR;
}
//=============================================================================
std::string
GOUITable::getClassName()
{
    return GO_CLASS_NAME_UI_TABLE_STR;
}
//=============================================================================
// A 'numbered' ColumnName or RowName, or one taken from an earlier table, becomes the
// names of the table as a column cell.
void
GOUITable::nameTableHeaders(
    const std::wstring& propertyName, const stringVector& names, bool& fromTable)
{
    GOArrayOfProperty* header = static_cast<GOArrayOfProperty*>(findProperty(propertyName));
    ArrayOf current = header->data();
    const bool numbered
        = current.isRowVectorCharacterArray() && current.asWideString() == L"numbered";
    if (!numbered && !fromTable) {
        return;
    }
    fromTable = true;
    if (names.empty()) {
        header->data(ArrayOf::emptyCell(Dimensions(0, 0)));
        return;
    }
    ArrayOf* cells = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, names.size()));
    for (size_t k = 0; k < names.size(); ++k) {
        cells[k] = ArrayOf::characterArray(names[k]);
    }
    header->data(ArrayOf(NLS_CELL_ARRAY, Dimensions(names.size(), 1), cells));
}
//=============================================================================
// Columns of Data as the table shows them: the variables of a table object.
static indexType
dataColumnCount(const ArrayOf& data)
{
    if (data.isTable()) {
        return data.tableWidth();
    }
    return data.isEmpty() ? 0 : data.columns();
}
//=============================================================================
void
GOUITable::updateState()
{
    convertPendingFontUnits(this);
    const bool orderChanged = hasChanged(GO_DISPLAY_COLUMN_ORDER_PROPERTY_NAME_STR);
    const bool rowOrderChanged = hasChanged(GO_DISPLAY_ROW_ORDER_PROPERTY_NAME_STR);
    // names set by the user are kept from then on
    m_columnNameFromTable = m_columnNameFromTable && !hasChanged(GO_COLUMN_NAME_PROPERTY_NAME_STR);
    m_rowNameFromTable = m_rowNameFromTable && !hasChanged(GO_ROW_NAME_PROPERTY_NAME_STR);
    if (hasChanged(GO_DATA_PROPERTY_NAME_STR)) {
        // new Data shows its rows in their own order again, and its columns too unless
        // it has as many as before
        const indexType dataColumns
            = dataColumnCount(findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR));
        if (!orderChanged && dataColumns != m_dataColumns) {
            static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_COLUMN_ORDER_PROPERTY_NAME_STR))
                ->data(ArrayOf::empty(0, 0));
        }
        m_dataColumns = dataColumns;
        if (!rowOrderChanged) {
            static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_ROW_ORDER_PROPERTY_NAME_STR))
                ->data(ArrayOf::empty(0, 0));
        }
        m_viewRowOrder.clear();
        m_sortColumn = -1;
        ArrayOf data = findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
        if (data.isTable()) {
            // numbered headers of a table show its variable and row names
            nameTableHeaders(
                GO_COLUMN_NAME_PROPERTY_NAME_STR, data.tableVariableNames(), m_columnNameFromTable);
            nameTableHeaders(
                GO_ROW_NAME_PROPERTY_NAME_STR, data.tableRowNames(), m_rowNameFromTable);
        }
        refreshDisplayData();
    } else if (orderChanged || rowOrderChanged) {
        refreshDisplayData();
    }
    GOUIComponent::updateState();
}
//=============================================================================
void
GOUITable::constructProperties()
{
    registerUIComponentCommonProperties(true, false, true);
    // a table holds no object: its empty Children read as an empty handle array
    registerProperty(new GOLeafChildrenProperty, GO_CHILDREN_PROPERTY_NAME_STR);
    // OuterPosition equals Position and moves the table when set.
    setPropertyWritable(GO_OUTER_POSITION_PROPERTY_NAME_STR, true);
    // Enable reports as a plain 'on'/'off'/'inactive' char here, not an OnOffSwitchState
    // enum (legacy component).
    registerProperty(new GOEnableProperty, GO_ENABLE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_COLUMN_REARRANGEABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_DISPLAY_SELECTION_PROPERTY_NAME_STR, false);
    registerProperty(new GOArrayOfProperty, GO_DISPLAY_COLUMN_ORDER_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOArrayOfProperty, GO_DISPLAY_ROW_ORDER_PROPERTY_NAME_STR, true, false);
    registerProperty(
        new GOStyleConfigurationsProperty, GO_STYLE_CONFIGURATIONS_PROPERTY_NAME_STR, false);
    registerProperty(new GOArrayOfProperty, GO_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_DISPLAY_DATA_PROPERTY_NAME_STR, false);
    registerProperty(new GOUITableNamesProperty, GO_COLUMN_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOUITableNamesProperty, GO_ROW_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOUITableColumnWidthProperty, GO_COLUMN_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COLUMN_EDITABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COLUMN_SORTABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COLUMN_FORMAT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_ROW_STRIPING_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_SELECTION_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(
                         { L"cell", GO_PROPERTY_VALUE_ROW_STR, GO_PROPERTY_VALUE_COLUMN_STR }),
        GO_SELECTION_TYPE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_MULTISELECT_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_FOREGROUND_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOUITableColorsProperty, GO_BACKGROUND_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOFontUnitsProperty, GO_FONT_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_CALLBACK_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOCallbackProperty, L"CellEditCallback");
    registerProperty(new GOCallbackProperty, L"CellSelectionCallback");
    registerProperty(new GOCallbackProperty, GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_CLICKED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_DOUBLE_CLICKED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, L"DisplayDataChangedFcn");
    registerProperty(new GOCallbackProperty, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_KEY_PRESS_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_KEY_RELEASE_FCN_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOUITable::setupDefaults()
{
    setupUIComponentCommonDefaults(20, 20, 300, 300, true, false);
    GOArrayOfProperty* data
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DATA_PROPERTY_NAME_STR));
    data->data(ArrayOf::empty(0, 0));
    static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_DATA_PROPERTY_NAME_STR))
        ->data(ArrayOf::empty(0, 0));
    static_cast<GOArrayOfProperty*>(findProperty(GO_COLUMN_NAME_PROPERTY_NAME_STR))
        ->data(ArrayOf::characterArray(L"numbered"));
    static_cast<GOArrayOfProperty*>(findProperty(GO_ROW_NAME_PROPERTY_NAME_STR))
        ->data(ArrayOf::characterArray(L"numbered"));
    static_cast<GOArrayOfProperty*>(findProperty(GO_COLUMN_WIDTH_PROPERTY_NAME_STR))
        ->data(ArrayOf::characterArray(GO_PROPERTY_VALUE_AUTO_STR));
    static_cast<GOArrayOfProperty*>(findProperty(GO_COLUMN_EDITABLE_PROPERTY_NAME_STR))
        ->data(ArrayOf(NLS_LOGICAL, Dimensions(0, 0), nullptr));
    static_cast<GOArrayOfProperty*>(findProperty(GO_COLUMN_SORTABLE_PROPERTY_NAME_STR))
        ->data(ArrayOf(NLS_LOGICAL, Dimensions(0, 0), nullptr));
    static_cast<GOArrayOfProperty*>(findProperty(GO_COLUMN_FORMAT_PROPERTY_NAME_STR))
        ->data(ArrayOf::emptyCell(Dimensions(0, 0)));
    setRestrictedStringDefault(GO_ROW_STRIPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(
        GO_COLUMN_REARRANGEABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_SELECTION_PROPERTY_NAME_STR))
        ->data(ArrayOf::empty(0, 0));
    static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_COLUMN_ORDER_PROPERTY_NAME_STR))
        ->data(ArrayOf::empty(0, 0));
    static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_ROW_ORDER_PROPERTY_NAME_STR))
        ->data(ArrayOf::empty(0, 0));
    static_cast<GOArrayOfProperty*>(findProperty(GO_SELECTION_PROPERTY_NAME_STR))
        ->data(ArrayOf::empty(0, 0));
    setRestrictedStringDefault(GO_SELECTION_TYPE_PROPERTY_NAME_STR, L"cell");
    setRestrictedStringDefault(GO_MULTISELECT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setThreeVectorDefault(GO_FOREGROUND_COLOR_PROPERTY_NAME_STR, 0.129411764705882,
        0.129411764705882, 0.129411764705882);
    GOArrayOfProperty* backgroundColor
        = static_cast<GOArrayOfProperty*>(findProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR));
    double backgroundValues[6] = { 1, 0.96078431372549, 1, 0.96078431372549, 1, 0.96078431372549 };
    ArrayOf backgroundMatrix = ArrayOf::doubleMatrix2d(2, 3);
    double* backgroundPointer = (double*)backgroundMatrix.dataPointer();
    for (int k = 0; k < 6; ++k) {
        backgroundPointer[k] = backgroundValues[k];
    }
    backgroundColor->data(backgroundMatrix);
    setStringDefault(GO_FONT_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POINTS_STR);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 8);
}
//=============================================================================
// Table object with its variables and rows in the given orders.
static ArrayOf
permutedTable(
    const ArrayOf& data, const std::vector<indexType>& order, const std::vector<indexType>& rows)
{
    const stringVector names = data.tableVariableNames();
    const stringVector rowNames = data.tableRowNames();
    std::vector<double> rowIndex(rows.size());
    for (size_t r = 0; r < rows.size(); ++r) {
        rowIndex[r] = static_cast<double>(rows[r] + 1);
    }
    ArrayOfVector columns;
    stringVector orderedNames;
    for (indexType k : order) {
        ArrayOf column = data.tableColumn(k);
        std::vector<double> columnIndex(static_cast<size_t>(column.columns()));
        for (size_t c = 0; c < columnIndex.size(); ++c) {
            columnIndex[c] = static_cast<double>(c + 1);
        }
        ArrayOfVector index;
        index << ArrayOf::doubleRowVector(rowIndex);
        index << ArrayOf::doubleRowVector(columnIndex);
        columns << column.nDimSubset(index);
        orderedNames.push_back(names[static_cast<size_t>(k)]);
    }
    stringVector orderedRowNames;
    if (!rowNames.empty()) {
        for (indexType r : rows) {
            orderedRowNames.push_back(rowNames[static_cast<size_t>(r)]);
        }
    }
    return ArrayOf::table(columns, orderedNames, orderedRowNames);
}
//=============================================================================
static indexType
dataRowCount(const ArrayOf& data)
{
    if (data.isTable()) {
        return data.tableHeight();
    }
    return data.isEmpty() ? 0 : data.rows();
}
//=============================================================================
static bool
isIdentityOrder(const std::vector<indexType>& order, indexType count)
{
    if (order.size() != static_cast<size_t>(count)) {
        return false;
    }
    for (size_t k = 0; k < order.size(); ++k) {
        if (order[k] != static_cast<indexType>(k)) {
            return false;
        }
    }
    return true;
}
//=============================================================================
std::vector<indexType>
GOUITable::displayColumnOrder(indexType columns)
{
    std::vector<indexType> order(static_cast<size_t>(columns));
    for (indexType k = 0; k < columns; ++k) {
        order[static_cast<size_t>(k)] = k;
    }
    ArrayOf value = findArrayOfProperty(GO_DISPLAY_COLUMN_ORDER_PROPERTY_NAME_STR);
    if (!value.isNumeric() || value.isSparse() || value.elementCount() != columns || columns == 0) {
        return order;
    }
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    const auto* values = static_cast<const double*>(asDouble.dataPointer());
    std::vector<bool> seen(static_cast<size_t>(columns), false);
    std::vector<indexType> permutation(static_cast<size_t>(columns));
    for (indexType k = 0; k < columns; ++k) {
        const double v = values[k];
        if (!(v >= 1.0) || v > static_cast<double>(columns) || std::floor(v) != v) {
            return order;
        }
        const auto index = static_cast<size_t>(v) - 1;
        if (seen[index]) {
            return order;
        }
        seen[index] = true;
        permutation[static_cast<size_t>(k)] = static_cast<indexType>(index);
    }
    return permutation;
}
//=============================================================================
// DisplayRowOrder as Data rows (0-based) when each of its values is a row of Data,
// the Data order otherwise.
std::vector<indexType>
GOUITable::displayRowIndices(indexType rows)
{
    std::vector<indexType> order(static_cast<size_t>(rows));
    for (indexType k = 0; k < rows; ++k) {
        order[static_cast<size_t>(k)] = k;
    }
    ArrayOf value = findArrayOfProperty(GO_DISPLAY_ROW_ORDER_PROPERTY_NAME_STR);
    if (!value.isNumeric() || value.isSparse() || value.isEmpty() || rows == 0) {
        return order;
    }
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    const auto* values = static_cast<const double*>(asDouble.dataPointer());
    std::vector<indexType> indices;
    for (indexType k = 0; k < value.elementCount(); ++k) {
        const double v = values[k];
        if (!(v >= 1.0) || v > static_cast<double>(rows) || std::floor(v) != v) {
            return order;
        }
        indices.push_back(static_cast<indexType>(v) - 1);
    }
    return indices;
}
//=============================================================================
std::vector<indexType>
GOUITable::viewRowOrder(indexType rows)
{
    if (m_viewRowOrder.size() == static_cast<size_t>(rows)) {
        return m_viewRowOrder;
    }
    std::vector<indexType> order(static_cast<size_t>(rows));
    for (indexType k = 0; k < rows; ++k) {
        order[static_cast<size_t>(k)] = k;
    }
    return order;
}
//=============================================================================
void
GOUITable::refreshDisplayData()
{
    ArrayOf data = findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
    auto* displayData
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_DATA_PROPERTY_NAME_STR));
    const indexType columns = dataColumnCount(data);
    const indexType rows = dataRowCount(data);
    const std::vector<indexType> order = displayColumnOrder(columns);
    const std::vector<indexType> rowOrder = displayRowIndices(rows);
    if ((isIdentityOrder(order, columns) && isIdentityOrder(rowOrder, rows))
        || (!data.isTable() && (data.isClassType() || !data.is2D()))) {
        displayData->data(data);
        return;
    }
    try {
        if (data.isTable()) {
            displayData->data(permutedTable(data, order, rowOrder));
            return;
        }
        std::vector<double> rowIndex(rowOrder.size());
        for (size_t r = 0; r < rowIndex.size(); ++r) {
            rowIndex[r] = static_cast<double>(rowOrder[r] + 1);
        }
        std::vector<double> columnIndex(order.size());
        for (size_t k = 0; k < order.size(); ++k) {
            columnIndex[k] = static_cast<double>(order[k] + 1);
        }
        ArrayOfVector index;
        index << ArrayOf::doubleRowVector(rowIndex);
        index << ArrayOf::doubleRowVector(columnIndex);
        displayData->data(data.nDimSubset(index));
    } catch (...) {
        displayData->data(data);
    }
}
//=============================================================================
void
GOUITable::emitDisplayDataChanged(
    const std::wstring& interaction, indexType dataColumn, indexType displayColumn)
{
    ArrayOf data = findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
    const indexType rows = dataRowCount(data);
    const indexType columns = dataColumnCount(data);
    std::vector<indexType> order = displayColumnOrder(columns);
    wstringVector names;
    HeaderKind columnKind
        = headerNames(findArrayOfProperty(GO_COLUMN_NAME_PROPERTY_NAME_STR), names);
    std::vector<std::wstring> columnLabels = columnKind == HeaderKind::Hidden
        ? std::vector<std::wstring>()
        : headerLabels(columnKind, names, columns);
    wstringVector displayColumnNames;
    for (indexType k = 0; k < static_cast<indexType>(columnLabels.size()); ++k) {
        displayColumnNames.push_back(columnLabels[order[static_cast<size_t>(k)]]);
    }
    HeaderKind rowKind = headerNames(findArrayOfProperty(GO_ROW_NAME_PROPERTY_NAME_STR), names);
    std::vector<std::wstring> rowLabels = rowKind == HeaderKind::Hidden
        ? std::vector<std::wstring>()
        : headerLabels(rowKind, names, static_cast<size_t>(rows));
    // the row names in the order the rows are drawn
    wstringVector displayRowNames;
    if (rowLabels.size() == static_cast<size_t>(rows)) {
        for (indexType r : viewRowOrder(rows)) {
            displayRowNames.push_back(rowLabels[static_cast<size_t>(r)]);
        }
    } else {
        displayRowNames.assign(rowLabels.begin(), rowLabels.end());
    }
    wstringVector fieldNames = { L"Interaction", L"InteractionColumn", L"InteractionDisplayColumn",
        L"InteractionVariable", L"DisplayRowName", L"DisplayColumnName" };
    ArrayOfVector fieldValues;
    fieldValues << ArrayOf::characterArray(interaction);
    fieldValues << ArrayOf::doubleScalar(static_cast<double>(dataColumn + 1));
    fieldValues << ArrayOf::doubleScalar(static_cast<double>(displayColumn + 1));
    // the variable of a table object behind the column
    std::string variable;
    if (data.isTable()) {
        const stringVector variables = data.tableVariableNames();
        if (dataColumn >= 0 && static_cast<size_t>(dataColumn) < variables.size()) {
            variable = variables[static_cast<size_t>(dataColumn)];
        }
    }
    fieldValues << ArrayOf::characterArray(variable);
    fieldValues << ArrayOf::cellArrayFromArrayOfCharacterRowVectors(displayRowNames);
    fieldValues << ArrayOf::cellArrayFromArrayOfCharacterRowVectors(displayColumnNames);
    emitCallbackEvent(L"DisplayDataChangedFcn", L"DisplayDataChangedData", L"DisplayDataChanged",
        fieldNames, fieldValues);
}
//=============================================================================
void
GOUITable::onUserColumnRearranged(int from, int to)
{
    ArrayOf data = findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
    const indexType columns = dataColumnCount(data);
    if (from < 0 || to < 0 || from >= columns || to >= columns || from == to
        || !stringCheck(GO_COLUMN_REARRANGEABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        return;
    }
    std::vector<indexType> order = displayColumnOrder(columns);
    const indexType moved = order[static_cast<size_t>(from)];
    order.erase(order.begin() + from);
    order.insert(order.begin() + to, moved);
    std::vector<double> values(order.size());
    for (size_t k = 0; k < order.size(); ++k) {
        values[k] = static_cast<double>(order[k] + 1);
    }
    auto* orderProperty
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_COLUMN_ORDER_PROPERTY_NAME_STR));
    orderProperty->data(ArrayOf::doubleRowVector(values));
    orderProperty->setModified(true);
    refreshDisplayData();
    emitDisplayDataChanged(L"rearrange", moved, to);
}
//=============================================================================
bool
GOUITable::isColumnSortable(indexType dataColumn)
{
    ArrayOf value = findArrayOfProperty(GO_COLUMN_SORTABLE_PROPERTY_NAME_STR);
    if (value.isEmpty() || !(value.isLogical() || value.isNumeric())) {
        return false;
    }
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    const auto* values = static_cast<const double*>(asDouble.dataPointer());
    if (value.isScalar()) {
        return values[0] != 0;
    }
    return dataColumn >= 0 && dataColumn < value.elementCount() && values[dataColumn] != 0;
}
//=============================================================================
namespace {
    // Sort key of a cell: numbers before texts, missing values (NaN, empty) last.
    struct SortKey
    {
        int kind = 2;
        double number = 0;
        std::wstring text;
    };
    //=============================================================================
    SortKey
    cellSortKey(const ArrayOf& data, indexType row, indexType column)
    {
        SortKey key;
        const indexType rows = data.rows();
        if (data.isCell()) {
            const ArrayOf& element
                = static_cast<const ArrayOf*>(data.dataPointer())[row + column * rows];
            if ((element.isNumeric() || element.isLogical()) && element.isScalar()
                && !element.isComplex()) {
                key.number = ArrayOf(element).asDoubleScalar();
                key.kind = std::isnan(key.number) ? 2 : 0;
            } else if (element.isRowVectorCharacterArray() || element.isScalarStringArray()) {
                key.text = ArrayOf(element).asWideString();
                key.kind = 1;
            }
            return key;
        }
        if ((data.isNumeric() || data.isLogical()) && !data.isComplex() && !data.isSparse()) {
            ArrayOf asDouble(data);
            asDouble.promoteType(NLS_DOUBLE);
            key.number = static_cast<const double*>(asDouble.dataPointer())[row + column * rows];
            key.kind = std::isnan(key.number) ? 2 : 0;
        }
        return key;
    }
    //=============================================================================
    // a before b in ascending order (missing values excepted, handled by the caller)
    bool
    sortKeyLess(const SortKey& a, const SortKey& b)
    {
        if (a.kind != b.kind) {
            return a.kind < b.kind;
        }
        return a.kind == 0 ? a.number < b.number : a.text < b.text;
    }
} // namespace
//=============================================================================
void
GOUITable::onUserColumnSorted(int displayColumn)
{
    ArrayOf data = cellView(findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR));
    const indexType columns = data.isEmpty() ? 0 : data.columns();
    const indexType rows = data.isEmpty() ? 0 : data.rows();
    if (displayColumn < 0 || displayColumn >= columns || rows == 0) {
        return;
    }
    const indexType column = displayColumnOrder(columns)[static_cast<size_t>(displayColumn)];
    if (!isColumnSortable(column)) {
        return;
    }
    const bool ascending = !(m_sortColumn == static_cast<int>(column) && m_sortAscending);
    std::vector<SortKey> keys(static_cast<size_t>(rows));
    for (indexType r = 0; r < rows; ++r) {
        keys[static_cast<size_t>(r)] = cellSortKey(data, r, column);
    }
    std::vector<indexType> order(static_cast<size_t>(rows));
    for (indexType r = 0; r < rows; ++r) {
        order[static_cast<size_t>(r)] = r;
    }
    // stable, missing values last in both directions
    std::stable_sort(order.begin(), order.end(), [&](indexType a, indexType b) {
        const SortKey& ka = keys[static_cast<size_t>(a)];
        const SortKey& kb = keys[static_cast<size_t>(b)];
        if ((ka.kind == 2) != (kb.kind == 2)) {
            return kb.kind == 2;
        }
        if (ka.kind == 2) {
            return false;
        }
        return ascending ? sortKeyLess(ka, kb) : sortKeyLess(kb, ka);
    });
    m_viewRowOrder = order;
    m_sortColumn = static_cast<int>(column);
    m_sortAscending = ascending;
    std::vector<double> values(order.size());
    for (size_t k = 0; k < order.size(); ++k) {
        values[k] = static_cast<double>(order[k] + 1);
    }
    auto* orderProperty
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_ROW_ORDER_PROPERTY_NAME_STR));
    orderProperty->data(ArrayOf::doubleRowVector(values));
    orderProperty->setModified(true);
    refreshDisplayData();
    emitDisplayDataChanged(L"sort", column, displayColumn);
}
//=============================================================================
// An edit of a value of a table object, in a one-column variable: a logical takes a check
// box value, a number a number, a text a text. Returns false when the edit is refused.
static bool
editTableCell(ArrayOf& data, indexType row, indexType column, const std::wstring& newText,
    bool numericParsed, double parsed, ArrayOf& newDataValue)
{
    const stringVector names = data.tableVariableNames();
    if (column >= static_cast<indexType>(names.size())) {
        return false;
    }
    ArrayOf variable = data.tableColumn(column);
    if (variable.isEmpty() || variable.columns() != 1 || row >= variable.rows()) {
        return false;
    }
    variable.ensureSingleOwner();
    const bool checkText = newText == L"true" || newText == L"false";
    if (variable.isLogical() && !variable.isSparse() && checkText) {
        ((logical*)variable.dataPointer())[row] = newText == L"true" ? 1 : 0;
        newDataValue = ArrayOf::logicalScalar(newText == L"true");
    } else if (variable.isNumeric() && !variable.isSparse() && !variable.isComplex()
        && numericParsed) {
        // the variable keeps its class
        ArrayOf value = ArrayOf::doubleScalar(parsed);
        value.promoteType(variable.dataClass());
        const size_t bytes = static_cast<size_t>(variable.elementSize());
        std::memcpy(static_cast<char*>(const_cast<void*>(variable.dataPointer())) + row * bytes,
            value.dataPointer(), bytes);
        newDataValue = value;
    } else if (variable.isCell() || variable.isStringArray()) {
        ((ArrayOf*)variable.dataPointer())[row] = ArrayOf::characterArray(newText);
        newDataValue = variable.isStringArray() ? ArrayOf::stringArray(newText)
                                                : ArrayOf::characterArray(newText);
    } else {
        return false;
    }
    data.setTableColumn(names[column], variable);
    return true;
}
//=============================================================================
bool
GOUITable::onUserCellEdited(
    int row, int column, const std::wstring& newText, int displayColumn, int displayRow)
{
    if (isProgrammaticChange()) {
        return true;
    }
    GOArrayOfProperty* dataProperty
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DATA_PROPERTY_NAME_STR));
    ArrayOf data = dataProperty->data();
    indexType rows = dataRowCount(data);
    if (rows == 0 || row < 0 || column < 0 || (indexType)row >= rows
        || (indexType)column >= dataColumnCount(data)) {
        return true;
    }
    ArrayOf previousData = data;
    ArrayOf newDataValue;
    bool numericParsed = false;
    double parsed = 0;
    try {
        size_t consumed = 0;
        parsed = std::stod(newText, &consumed);
        numericParsed = consumed == newText.size();
    } catch (...) {
        numericParsed = false;
    }
    // a check box sends "true" or "false"
    const bool checkText = newText == L"true" || newText == L"false";
    if (data.isTable()) {
        if (!editTableCell(data, static_cast<indexType>(row), static_cast<indexType>(column),
                newText, numericParsed, parsed, newDataValue)) {
            return false;
        }
        dataProperty->data(data);
    } else if (data.isCell()) {
        ArrayOf* elements = (ArrayOf*)data.dataPointer();
        ArrayOf previousCellValue = elements[row + column * rows];
        if (previousCellValue.isLogical() && previousCellValue.isScalar() && checkText) {
            elements[row + column * rows] = ArrayOf::logicalScalar(newText == L"true");
            newDataValue = ArrayOf::logicalScalar(newText == L"true");
        } else if (previousCellValue.isNumeric() && numericParsed) {
            elements[row + column * rows] = ArrayOf::doubleScalar(parsed);
            newDataValue = ArrayOf::doubleScalar(parsed);
        } else {
            elements[row + column * rows] = ArrayOf::characterArray(newText);
            newDataValue = ArrayOf::characterArray(newText);
        }
        dataProperty->data(data);
    } else if (data.isLogical() && checkText) {
        ArrayOf values(data);
        values.ensureSingleOwner();
        ((logical*)values.dataPointer())[row + column * rows] = newText == L"true" ? 1 : 0;
        dataProperty->data(values);
        newDataValue = ArrayOf::logicalScalar(newText == L"true");
    } else if (data.isNumeric() && numericParsed) {
        ArrayOf asDouble(data);
        asDouble.promoteType(NLS_DOUBLE);
        double* values = (double*)asDouble.dataPointer();
        values[row + column * rows] = parsed;
        dataProperty->data(asDouble);
        newDataValue = ArrayOf::doubleScalar(parsed);
    } else {
        // rejected edit: the caller reverts its display from Data
        return false;
    }
    refreshDisplayData();

    if (displayColumn < 0) {
        displayColumn = column;
    }
    if (displayRow < 0) {
        displayRow = row;
    }
    ArrayOf indices = ArrayOf::doubleRowVector({ (double)(row + 1), (double)(column + 1) });
    ArrayOf displayIndices
        = ArrayOf::doubleRowVector({ (double)(displayRow + 1), (double)(displayColumn + 1) });
    wstringVector fieldNames = { L"Indices", L"DisplayIndices", L"EditData", L"NewData" };
    ArrayOfVector fieldValues;
    fieldValues << indices;
    fieldValues << displayIndices;
    fieldValues << ArrayOf::characterArray(newText);
    fieldValues << newDataValue;
    emitCallbackEvent(L"CellEditCallback", L"CellEditData", L"CellEdit", fieldNames, fieldValues);
    // the shown data changed too
    emitDisplayDataChanged(L"edit", column, displayColumn);
    return true;
}
//=============================================================================
std::wstring
GOUITable::cellText(const ArrayOf& data, indexType row, indexType column)
{
    indexType rows = data.rows();
    if (data.isCell()) {
        const auto* elements = static_cast<const ArrayOf*>(data.dataPointer());
        const ArrayOf& element = elements[row + column * rows];
        if (element.isRowVectorCharacterArray() || element.isScalarStringArray()) {
            return ArrayOf(element).asWideString();
        }
        if (element.isNumeric() && element.isScalar()) {
            return numberText(ArrayOf(element).asDoubleScalar());
        }
        if (element.isLogical() && element.isScalar()) {
            return ArrayOf(element).asDoubleScalar() != 0 ? L"true" : L"false";
        }
        return std::wstring();
    }
    if (data.isNumeric() || data.isLogical()) {
        ArrayOf asDouble(data);
        asDouble.promoteType(NLS_DOUBLE);
        const auto* values = static_cast<const double*>(asDouble.dataPointer());
        return numberText(values[row + column * rows]);
    }
    return std::wstring();
}
//=============================================================================
int
GOUITable::cellCheckState(const ArrayOf& data, indexType row, indexType column)
{
    const indexType rows = data.rows();
    if (data.isCell()) {
        const auto* elements = static_cast<const ArrayOf*>(data.dataPointer());
        const ArrayOf& element = elements[row + column * rows];
        if (element.isLogical() && element.isScalar()) {
            return ArrayOf(element).asDoubleScalar() != 0 ? 1 : 0;
        }
        return -1;
    }
    if (data.isLogical()) {
        const auto* values = static_cast<const logical*>(data.dataPointer());
        return values[row + column * rows] != 0 ? 1 : 0;
    }
    return -1;
}
//=============================================================================
ArrayOf
GOUITable::cellView(const ArrayOf& data)
{
    if (!data.isTable()) {
        return data;
    }
    const indexType rows = data.tableHeight();
    const indexType width = data.tableWidth();
    ArrayOf* cells = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, rows * width));
    for (indexType c = 0; c < width; ++c) {
        ArrayOf column = data.tableColumn(c);
        const indexType columnRows = column.isEmpty() ? 0 : column.rows();
        for (indexType r = 0; r < rows && r < columnRows; ++r) {
            ArrayOf& cell = cells[r + c * rows];
            if (column.isCell() || column.isStringArray()) {
                cell = static_cast<const ArrayOf*>(column.dataPointer())[r];
            } else if (column.isCharacterArray()) {
                const auto* chars = static_cast<const charType*>(column.dataPointer());
                std::wstring text;
                for (indexType k = 0; k < column.columns(); ++k) {
                    text.push_back(chars[r + k * columnRows]);
                }
                cell = ArrayOf::characterArray(text);
            } else if (column.isLogical()) {
                cell = ArrayOf::logicalScalar(
                    static_cast<const logical*>(column.dataPointer())[r] != 0);
            } else if (column.isNumeric() && !column.isSparse() && !column.isComplex()) {
                ArrayOf asDouble(column);
                asDouble.promoteType(NLS_DOUBLE);
                cell = ArrayOf::doubleScalar(static_cast<const double*>(asDouble.dataPointer())[r]);
            } else {
                cell = ArrayOf::empty(0, 0);
            }
        }
        for (indexType r = columnRows; r < rows; ++r) {
            cells[r + c * rows] = ArrayOf::empty(0, 0);
        }
    }
    return ArrayOf(NLS_CELL_ARRAY, Dimensions(rows, width), cells);
}
//=============================================================================
UITableLayout
GOUITable::computeLayout(double tableWidth, double tableHeight)
{
    // Measured on the reference: a row is 1.25 line of the cell font plus 25/3
    // pixels, a 'fit' column is its widest text plus 10 pixels, and a named row
    // header is its widest name (bold header font) plus 4 pixels.
    constexpr double fitPadding = 10.0;
    constexpr double rowNamePadding = 4.0;
    UITableLayout layout;
    ArrayOf data = cellView(findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR));
    const indexType rows = data.isEmpty() ? 0 : data.rows();
    const indexType dataColumns = data.isEmpty() ? 0 : data.columns();

    layout.fontPixels
        = convertFontSizeUnits(findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR),
            findStringProperty(GO_FONT_UNITS_PROPERTY_NAME_STR), GO_PROPERTY_VALUE_PIXELS_STR,
            tableHeight);
    if (!(layout.fontPixels > 0)) {
        layout.fontPixels = 32.0 / 3.0;
    }
    layout.fontName = resolveUIFontName(findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
    layout.bold = stringCheck(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOLD_STR);
    layout.italic = !stringCheck(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    layout.textColor = findVectorDoubleProperty(GO_FOREGROUND_COLOR_PROPERTY_NAME_STR);
    layout.rowHeight = layout.fontPixels * 1.25 + 25.0 / 3.0;

    std::vector<double> colors
        = colorRows(findArrayOfProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR));
    if (colors.empty()) {
        colors = { 1.0, 1.0, 1.0 };
    }
    const size_t colorCount
        = stringCheck(GO_ROW_STRIPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
        ? colors.size() / 3
        : 1;
    for (size_t k = 0; k < colorCount; ++k) {
        layout.rowColors.push_back({ colors[3 * k], colors[3 * k + 1], colors[3 * k + 2] });
    }
    layout.dataRows = rows;
    layout.numericCells = numericCellsOf(data);
    layout.styleRules
        = styleRulesOf(findArrayOfProperty(GO_STYLE_CONFIGURATIONS_PROPERTY_NAME_STR), data);

    wstringVector names;
    HeaderKind columnKind
        = headerNames(findArrayOfProperty(GO_COLUMN_NAME_PROPERTY_NAME_STR), names);
    // Names past the data columns are not drawn, unless there is no data; a data column
    // past the names has an empty header and shows its numbers on the left.
    size_t columns = static_cast<size_t>(dataColumns);
    if (columnKind == HeaderKind::Names) {
        if (columns == 0) {
            columns = names.size();
        }
        for (size_t c = names.size(); c < columns; ++c) {
            for (indexType r = 0; r < rows; ++r) {
                const size_t cell = static_cast<size_t>(r) + c * static_cast<size_t>(rows);
                if (cell < layout.numericCells.size()) {
                    layout.numericCells[cell] = false;
                }
            }
        }
    }
    layout.showColumnHeader = columnKind != HeaderKind::Hidden && columns > 0;
    if (layout.showColumnHeader) {
        layout.columnLabels = headerLabels(columnKind, names, columns);
    }

    HeaderKind rowKind = headerNames(findArrayOfProperty(GO_ROW_NAME_PROPERTY_NAME_STR), names);
    if (rowKind != HeaderKind::Hidden) {
        layout.numberedRows = rowKind == HeaderKind::Numbered;
        layout.rowLabels = headerLabels(rowKind, names, static_cast<size_t>(rows));
        layout.rowHeaderWidth = UITableLayout::numberedRowHeaderWidth;
        for (const std::wstring& label : layout.rowLabels) {
            const double width = std::ceil(FontMetrics::textWidthPixels(label, L"sans-serif",
                                     UITableLayout::headerFontPixels, !layout.numberedRows, false))
                + rowNamePadding;
            layout.rowHeaderWidth = std::max(layout.rowHeaderWidth, width);
        }
    }

    std::vector<ColumnWidthSpec> specs
        = columnWidthSpecs(findArrayOfProperty(GO_COLUMN_WIDTH_PROPERTY_NAME_STR), columns);
    auto fitWidth = [&](size_t c) {
        double width = 0.0;
        if (layout.showColumnHeader) {
            width = FontMetrics::textWidthPixels(layout.columnLabels[c], L"sans-serif",
                UITableLayout::headerFontPixels, true, false);
        }
        if (c < static_cast<size_t>(dataColumns)) {
            for (indexType r = 0; r < rows; ++r) {
                width = std::max(width,
                    FontMetrics::textWidthPixels(cellText(data, r, static_cast<indexType>(c)),
                        layout.fontName, layout.fontPixels, layout.bold, layout.italic));
            }
        }
        return std::ceil(width) + fitPadding;
    };
    layout.columnWidths.assign(columns, 0.0);
    double fixedWidth = 0.0;
    double weights = 0.0;
    for (size_t c = 0; c < columns; ++c) {
        if (specs[c].fit) {
            layout.columnWidths[c] = fitWidth(c);
        } else if (specs[c].weight <= 0) {
            layout.columnWidths[c] = specs[c].pixels;
        }
        fixedWidth += layout.columnWidths[c];
        weights += specs[c].weight;
    }
    // Shared columns split the free width in whole pixels, the first ones taking
    // the remainder. Without free width they fit their content.
    const double freeWidth = std::floor(tableWidth - 1.0 - layout.rowHeaderWidth - fixedWidth);
    if (weights > 0 && freeWidth >= weights) {
        double given = 0.0;
        for (size_t c = 0; c < columns; ++c) {
            if (specs[c].weight > 0) {
                layout.columnWidths[c] = std::floor(freeWidth * specs[c].weight / weights);
                given += layout.columnWidths[c];
            }
        }
        for (size_t c = 0; c < columns && given < freeWidth; ++c) {
            if (specs[c].weight > 0) {
                layout.columnWidths[c] += 1.0;
                given += 1.0;
            }
        }
    } else if (weights > 0) {
        for (size_t c = 0; c < columns; ++c) {
            if (specs[c].weight > 0) {
                layout.columnWidths[c] = fitWidth(c);
            }
        }
    }
    return layout;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
