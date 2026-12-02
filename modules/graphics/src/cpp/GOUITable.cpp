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
#include <cmath>
#include <cstdlib>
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
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    std::wstring
    numberText(double value)
    {
        wchar_t buffer[64];
        swprintf(buffer, 64, L"%g", value);
        return buffer;
    }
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
void
GOUITable::updateState()
{
    if (hasChanged(GO_DATA_PROPERTY_NAME_STR)) {
        GOArrayOfProperty* data
            = static_cast<GOArrayOfProperty*>(findProperty(GO_DATA_PROPERTY_NAME_STR));
        static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_DATA_PROPERTY_NAME_STR))
            ->data(data->data());
    }
    GOUIComponent::updateState();
}
//=============================================================================
void
GOUITable::constructProperties()
{
    registerUIComponentCommonProperties(true, false, true);
    // Enable reports as a plain 'on'/'off'/'inactive' char here, not an OnOffSwitchState
    // enum (legacy component).
    registerProperty(new GOEnableProperty, GO_ENABLE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_COLUMN_REARRANGEABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_DISPLAY_SELECTION_PROPERTY_NAME_STR, false);
    registerProperty(
        new GOStyleConfigurationsProperty, GO_STYLE_CONFIGURATIONS_PROPERTY_NAME_STR, false);
    registerProperty(new GOArrayOfProperty, GO_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_DISPLAY_DATA_PROPERTY_NAME_STR, false);
    registerProperty(new GOUITableNamesProperty, GO_COLUMN_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOUITableNamesProperty, GO_ROW_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COLUMN_WIDTH_PROPERTY_NAME_STR);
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
        ->data(ArrayOf::emptyCell(Dimensions(1, 0)));
    setRestrictedStringDefault(GO_ROW_STRIPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(
        GO_COLUMN_REARRANGEABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_SELECTION_PROPERTY_NAME_STR))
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
bool
GOUITable::onUserCellEdited(int row, int column, const std::wstring& newText)
{
    if (isProgrammaticChange()) {
        return true;
    }
    GOArrayOfProperty* dataProperty
        = static_cast<GOArrayOfProperty*>(findProperty(GO_DATA_PROPERTY_NAME_STR));
    ArrayOf data = dataProperty->data();
    indexType rows = data.rows();
    if (data.isEmpty() || row < 0 || column < 0 || (indexType)row >= rows
        || (indexType)column >= data.columns()) {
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
    if (data.isCell()) {
        ArrayOf* elements = (ArrayOf*)data.dataPointer();
        ArrayOf previousCellValue = elements[row + column * rows];
        if (previousCellValue.isNumeric() && numericParsed) {
            elements[row + column * rows] = ArrayOf::doubleScalar(parsed);
            newDataValue = ArrayOf::doubleScalar(parsed);
        } else {
            elements[row + column * rows] = ArrayOf::characterArray(newText);
            newDataValue = ArrayOf::characterArray(newText);
        }
        dataProperty->data(data);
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
    static_cast<GOArrayOfProperty*>(findProperty(GO_DISPLAY_DATA_PROPERTY_NAME_STR))
        ->data(dataProperty->data());

    ArrayOf indices = ArrayOf::doubleRowVector({ (double)(row + 1), (double)(column + 1) });
    wstringVector fieldNames = { L"Indices", L"DisplayIndices", L"EditData", L"NewData" };
    ArrayOfVector fieldValues;
    fieldValues << indices;
    fieldValues << indices;
    fieldValues << ArrayOf::characterArray(newText);
    fieldValues << newDataValue;
    emitCallbackEvent(L"CellEditCallback", L"CellEditData", L"CellEdit", fieldNames, fieldValues);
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
UITableLayout
GOUITable::computeLayout(double tableWidth, double tableHeight)
{
    // Measured on the reference: a row is 1.25 line of the cell font plus 25/3
    // pixels, a 'fit' column is its widest text plus 10 pixels, and a named row
    // header is its widest name (bold header font) plus 4 pixels.
    constexpr double fitPadding = 10.0;
    constexpr double rowNamePadding = 4.0;
    UITableLayout layout;
    ArrayOf data = findArrayOfProperty(GO_DATA_PROPERTY_NAME_STR);
    const indexType rows = data.isEmpty() ? 0 : data.rows();
    const indexType dataColumns = data.isEmpty() ? 0 : data.columns();

    layout.fontPixels
        = convertFontSizeUnits(findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR),
            findStringProperty(GO_FONT_UNITS_PROPERTY_NAME_STR), GO_PROPERTY_VALUE_PIXELS_STR,
            tableHeight);
    if (!(layout.fontPixels > 0)) {
        layout.fontPixels = 32.0 / 3.0;
    }
    layout.fontName = resolveRootFontName(findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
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
    size_t columns = static_cast<size_t>(dataColumns);
    if (columnKind == HeaderKind::Names) {
        columns = std::max(columns, names.size());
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
