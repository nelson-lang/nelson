//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOHeatmapChart.hpp"
#include "GOChartDecorators.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOAutoFlatColorProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOVariableProperty.hpp"
#include "GOTextInterpreterProperty.hpp"
#include <algorithm>
#include <limits>
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "Warning.hpp"
#include <sstream>
#include "GOUnitsProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GOPositionHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Text of a number with the shortest form, like %g.
static std::wstring
numberToText(double value)
{
    std::wostringstream stream;
    stream << value;
    return stream.str();
}
//=============================================================================
// ColorLimits must be a finite increasing two-element numeric vector.
class GOHeatmapColorLimitsProperty : public GOTwoVectorProperty
{
public:
    void
    set(ArrayOf arg) override
    {
        if (!arg.isNumeric() || arg.elementCount() != 2) {
            Error(L"Nelson:graphics:invalidColorLimits",
                L"ColorLimits must be a two-element increasing numeric vector.");
        }
        ArrayOf values(arg);
        values.promoteType(NLS_DOUBLE);
        const double* data = static_cast<const double*>(values.dataPointer());
        if (!(data[0] < data[1])) {
            Error(L"Nelson:graphics:invalidColorLimits",
                L"ColorLimits must be a two-element increasing numeric vector.");
        }
        GOTwoVectorProperty::set(arg);
    }
};
//=============================================================================
// A text property that refuses the empty string (CellLabelFormat).
class GOHeatmapNonEmptyStringProperty : public GOStringProperty
{
public:
    void
    set(ArrayOf arg) override
    {
        if (arg.isEmpty()) {
            Error(L"Nelson:graphics:emptyString", L"Value must not be empty.");
        }
        GOStringProperty::set(arg);
    }
};
//=============================================================================
// A text property that also accepts a numeric scalar, stored as its text (MissingDataLabel).
class GOHeatmapLabelProperty : public GOStringProperty
{
public:
    void
    set(ArrayOf arg) override
    {
        if (arg.isNumeric() && arg.isScalar()) {
            ArrayOf value(arg);
            value.promoteType(NLS_DOUBLE);
            std::wstring text = numberToText(static_cast<const double*>(value.dataPointer())[0]);
            GOStringProperty::set(ArrayOf::characterArray(text));
            return;
        }
        GOStringProperty::set(arg);
    }
};
//=============================================================================
// A strictly positive numeric scalar; text is refused instead of read as character codes.
class GOHeatmapFontSizeProperty : public GOScalarProperty
{
public:
    GOHeatmapFontSizeProperty()
        : GOScalarProperty(
              std::numeric_limits<double>::min(), std::numeric_limits<double>::infinity())
    {
    }
    void
    set(ArrayOf arg) override
    {
        if (!arg.isNumeric()) {
            Error(L"Nelson:validators:mustBeNumeric", L"%s must be numeric.", L"FontSize");
        }
        GOScalarProperty::set(arg);
    }
};
//=============================================================================
// Colormap is empty (default) or an Mx3 matrix: double/single in [0 1] or uint8.
class GOHeatmapColormapProperty : public GOArrayOfProperty
{
public:
    void
    set(ArrayOf arg) override
    {
        if (arg.isEmpty()) {
            GOArrayOfProperty::set(arg);
            return;
        }
        bool validType = arg.isNumeric() && !arg.isComplex();
        Dimensions dims = arg.dimensions();
        bool validSize = dims.length() == 2 && dims.columns() == 3;
        bool validRange = validType;
        if (validType && arg.dataClass() != NLS_UINT8) {
            ArrayOf values(arg);
            values.promoteType(NLS_DOUBLE);
            const double* data = static_cast<const double*>(values.dataPointer());
            for (indexType k = 0; k < values.elementCount() && validRange; ++k) {
                validRange = data[k] >= 0 && data[k] <= 1;
            }
        }
        if (!(validType && validSize && validRange)) {
            Error(L"Nelson:graphics:invalidColormap",
                L"Colormap must be an Mx3 array of type single or double in the range [0 1], or "
                L"an Mx3 array of type uint8.");
        }
        GOArrayOfProperty::set(arg);
    }
};
//=============================================================================
// Display labels must have as many elements as the displayed data (when it is known).
class GOHeatmapDisplayLabelsProperty : public GOArrayOfProperty
{
    GraphicsObject* _owner;
    std::wstring _referenceName;
    std::wstring _fallbackName;

public:
    GOHeatmapDisplayLabelsProperty(
        GraphicsObject* owner, const std::wstring& referenceName, const std::wstring& fallbackName)
        : _owner(owner), _referenceName(referenceName), _fallbackName(fallbackName)
    {
    }
    void
    set(ArrayOf arg) override
    {
        if (!arg.isEmpty()) {
            indexType expected = 0;
            GOGenericProperty* reference = _owner->findProperty(_referenceName, false);
            if (reference != nullptr) {
                expected = reference->get().elementCount();
            }
            if (expected == 0) {
                reference = _owner->findProperty(_fallbackName, false);
                if (reference != nullptr) {
                    expected = reference->get().elementCount();
                }
            }
            if (expected != 0 && arg.elementCount() != expected) {
                Error(L"Nelson:graphics:heatmapLabelsMismatch",
                    L"Display labels must contain the same number of elements as the displayed "
                    L"data.");
            }
        }
        GOArrayOfProperty::set(arg);
    }
};
//=============================================================================
// Texts of a category list (cell of text, string array or numeric vector).
static std::vector<std::wstring>
categoryTexts(const ArrayOf& value)
{
    std::vector<std::wstring> texts;
    if (value.isEmpty()) {
        return texts;
    }
    if (value.isCell()) {
        const ArrayOf* elements = static_cast<const ArrayOf*>(value.dataPointer());
        for (indexType k = 0; k < value.elementCount(); ++k) {
            const ArrayOf& element = elements[k];
            if (element.isNumeric() && element.isScalar()) {
                ArrayOf number(element);
                number.promoteType(NLS_DOUBLE);
                texts.push_back(numberToText(static_cast<const double*>(number.dataPointer())[0]));
            } else if (element.isRowVectorCharacterArray() || element.isScalarStringArray()
                || element.isEmpty()) {
                texts.push_back(element.isEmpty() ? std::wstring() : element.asWideString());
            } else {
                return {};
            }
        }
        return texts;
    }
    if (value.isStringArray()) {
        return value.asWideStringVector(false);
    }
    if (value.isNumeric()) {
        ArrayOf numbers(value);
        numbers.promoteType(NLS_DOUBLE);
        const double* data = static_cast<const double*>(numbers.dataPointer());
        for (indexType k = 0; k < numbers.elementCount(); ++k) {
            texts.push_back(numberToText(data[k]));
        }
    }
    return texts;
}
//=============================================================================
// XData, YData, XDisplayData, YDisplayData: a vector is kept as a column.
class GOHeatmapColumnProperty : public GOArrayOfProperty
{
public:
    void
    set(ArrayOf arg) override
    {
        if (!arg.isEmpty() && arg.isRowVector()) {
            Dimensions column(arg.elementCount(), 1);
            arg.reshape(column);
        }
        GOArrayOfProperty::set(arg);
    }
};
//=============================================================================
// XLimits / YLimits: two categories of the displayed data, in display order. They are
// stored as a 1x2 cell of text.
class GOHeatmapLimitsProperty : public GOArrayOfProperty
{
    GraphicsObject* _owner;
    std::wstring _displayName;
    std::wstring _dataName;
    std::wstring _limitsName;

public:
    GOHeatmapLimitsProperty(GraphicsObject* owner, const std::wstring& displayName,
        const std::wstring& dataName, const std::wstring& limitsName)
        : _owner(owner), _displayName(displayName), _dataName(dataName), _limitsName(limitsName)
    {
    }
    std::vector<std::wstring>
    displayTexts()
    {
        std::vector<std::wstring> texts = categoryTexts(_owner->findArrayOfProperty(_displayName));
        if (texts.empty()) {
            texts = categoryTexts(_owner->findArrayOfProperty(_dataName));
        }
        return texts;
    }
    void
    set(ArrayOf arg) override
    {
        if (arg.isCell() && arg.isEmpty()) {
            GOArrayOfProperty::set(arg);
            return;
        }
        std::vector<std::wstring> wanted = categoryTexts(arg);
        if (wanted.size() != 2) {
            Error(L"Nelson:graphics:heatmapLimits",
                _limitsName + L" must be a 2-element vector of values of the displayed data.");
        }
        std::vector<std::wstring> display = displayTexts();
        auto first = std::find(display.begin(), display.end(), wanted[0]);
        auto last = std::find(display.begin(), display.end(), wanted[1]);
        if (!display.empty() && (first == display.end() || last == display.end())) {
            Error(L"Nelson:graphics:heatmapLimitsNotDisplayed",
                L"Both elements of " + _limitsName + L" must be values of " + _displayName + L".");
        }
        if (!display.empty() && first > last) {
            Error(L"Nelson:graphics:heatmapLimitsOrder",
                _limitsName + L" must list two values in the order they appear in " + _displayName
                    + L".");
        }
        ArrayOf* cells = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, 2));
        cells[0] = ArrayOf::characterArray(wanted[0]);
        cells[1] = ArrayOf::characterArray(wanted[1]);
        GOArrayOfProperty::set(ArrayOf(NLS_CELL_ARRAY, Dimensions(1, 2), cells));
    }
};
//=============================================================================
GOHeatmapChart::GOHeatmapChart() : GOGroup()
{
    registerProperty(new GOArrayOfProperty, GO_COLOR_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapColormapProperty, GO_COLOR_MAP_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapColumnProperty, GO_X_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapColumnProperty, GO_Y_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapDisplayLabelsProperty(
                         this, GO_X_DISPLAY_DATA_PROPERTY_NAME_STR, GO_X_DATA_PROPERTY_NAME_STR),
        GO_X_DISPLAY_LABELS_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapDisplayLabelsProperty(
                         this, GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR),
        GO_Y_DISPLAY_LABELS_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapColumnProperty, GO_X_DISPLAY_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapColumnProperty, GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COLOR_DISPLAY_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOSourceTableProperty, GO_SOURCE_TABLE_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapLabelProperty, GO_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapLabelProperty, GO_X_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapLabelProperty, GO_Y_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_X_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_Y_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_COLOR_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(
                         { L"none", L"count", L"mean", L"median", L"sum", L"min", L"max" }),
        GO_COLOR_METHOD_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapColorLimitsProperty, GO_COLOR_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_COLORBAR_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_GRID_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapNonEmptyStringProperty, GO_CELL_LABEL_FORMAT_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_CELL_LABEL_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapLabelProperty, GO_MISSING_DATA_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_FONT_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapFontSizeProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_INNER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_OUTER_POSITION_PROPERTY_NAME_STR);
    registerProperty(
        new GORestrictedStringProperty({ GO_PROPERTY_VALUE_SCALED_STR, L"scaledcolumns",
            L"scaledrows", GO_PROPERTY_VALUE_LOG_STR, GO_PROPERTY_VALUE_DIRECT_STR }),
        GO_COLOR_SCALING_PROPERTY_NAME_STR);
    // Hidden: ColorLimits follow the data and the scaling until the user sets them.
    registerProperty(new GOAutoManualProperty, GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOTextInterpreterProperty, GO_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_MISSING_DATA_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty({ GO_PROPERTY_VALUE_OUTERPOSITION_STR,
                         GO_PROPERTY_VALUE_INNERPOSITION_STR }),
        GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapLimitsProperty(this, GO_X_DISPLAY_DATA_PROPERTY_NAME_STR,
                         GO_X_DATA_PROPERTY_NAME_STR, GO_X_LIMITS_PROPERTY_NAME_STR),
        GO_X_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new GOHeatmapLimitsProperty(this, GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR,
                         GO_Y_DATA_PROPERTY_NAME_STR, GO_Y_LIMITS_PROPERTY_NAME_STR),
        GO_Y_LIMITS_PROPERTY_NAME_STR);
    sortProperties();

    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    findProperty(GO_COLOR_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_COLOR_MAP_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_X_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_Y_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_X_DISPLAY_LABELS_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_Y_DISPLAY_LABELS_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_X_DISPLAY_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_COLOR_DISPLAY_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_SOURCE_TABLE_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    setStringDefault(GO_TITLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_X_LABEL_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_LABEL_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_X_VARIABLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_VARIABLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_COLOR_VARIABLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_COLOR_METHOD_PROPERTY_NAME_STR, L"none");
    setTwoVectorDefault(GO_COLOR_LIMITS_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(GO_COLORBAR_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_GRID_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_CELL_LABEL_FORMAT_PROPERTY_NAME_STR, L"%0.4g");
    setRestrictedStringColorDefault(
        GO_CELL_LABEL_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR, 0, 0, 0);
    setStringDefault(GO_MISSING_DATA_LABEL_PROPERTY_NAME_STR, L"NaN");
    setThreeVectorDefault(
        GO_FONT_COLOR_PROPERTY_NAME_STR, 0.129411764705882, 0.129411764705882, 0.129411764705882);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, 0, 0, 1, 1);
    setRestrictedStringDefault(GO_COLOR_SCALING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_SCALED_STR);
    setRestrictedStringDefault(GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setThreeVectorDefault(GO_MISSING_DATA_COLOR_PROPERTY_NAME_STR, 0.129411764705882,
        0.129411764705882, 0.129411764705882);
    setRestrictedStringDefault(
        GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR);
    findProperty(GO_X_LIMITS_PROPERTY_NAME_STR)->set(ArrayOf::emptyCell(Dimensions(1, 0)));
    findProperty(GO_Y_LIMITS_PROPERTY_NAME_STR)->set(ArrayOf::emptyCell(Dimensions(1, 0)));
    clearAllChanged();
}
//=============================================================================
std::wstring
GOHeatmapChart::getType()
{
    return GO_PROPERTY_VALUE_HEATMAP_STR;
}
//=============================================================================
static ArrayOf
firstLastCell(const ArrayOf& data)
{
    // XLimits/YLimits report the first and last category as a 1x2 cell.
    // An empty axis reports an empty cell.
    if (!data.isCell() || data.isEmpty()) {
        return ArrayOf::emptyCell(Dimensions(1, 0));
    }
    const ArrayOf* elements = static_cast<const ArrayOf*>(data.dataPointer());
    indexType n = data.elementCount();
    ArrayOf* limits = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, 2));
    limits[0] = elements[0];
    limits[1] = elements[n - 1];
    return ArrayOf(NLS_CELL_ARRAY, Dimensions(1, 2), limits);
}
//=============================================================================
// Positions in data of the displayed categories (0-based); empty when they do not match.
static std::vector<indexType>
displayedIndices(const ArrayOf& data, const ArrayOf& display)
{
    std::vector<std::wstring> dataTexts = categoryTexts(data);
    std::vector<std::wstring> displayTexts = categoryTexts(display);
    std::vector<indexType> indices;
    for (const std::wstring& text : displayTexts) {
        auto found = std::find(dataTexts.begin(), dataTexts.end(), text);
        if (found == dataTexts.end()) {
            return {};
        }
        indices.push_back(static_cast<indexType>(found - dataTexts.begin()));
    }
    return indices;
}
//=============================================================================
// ColorDisplayData: ColorData in the order of YDisplayData (rows) and XDisplayData (columns).
static ArrayOf
colorDisplayData(GraphicsObject* chart)
{
    ArrayOf colorData(chart->findArrayOfProperty(GO_COLOR_DATA_PROPERTY_NAME_STR));
    if (colorData.isEmpty() || !colorData.isNumeric() || !colorData.is2D()) {
        return colorData;
    }
    std::vector<indexType> rows
        = displayedIndices(chart->findArrayOfProperty(GO_Y_DATA_PROPERTY_NAME_STR),
            chart->findArrayOfProperty(GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR));
    std::vector<indexType> cols
        = displayedIndices(chart->findArrayOfProperty(GO_X_DATA_PROPERTY_NAME_STR),
            chart->findArrayOfProperty(GO_X_DISPLAY_DATA_PROPERTY_NAME_STR));
    colorData.promoteType(NLS_DOUBLE);
    const indexType nRows = colorData.rows();
    const indexType nCols = colorData.columns();
    if (rows.empty()) {
        for (indexType k = 0; k < nRows; ++k) {
            rows.push_back(k);
        }
    }
    if (cols.empty()) {
        for (indexType k = 0; k < nCols; ++k) {
            cols.push_back(k);
        }
    }
    for (indexType r : rows) {
        if (r >= nRows) {
            return colorData;
        }
    }
    for (indexType c : cols) {
        if (c >= nCols) {
            return colorData;
        }
    }
    const double* source = static_cast<const double*>(colorData.dataPointer());
    double* target = static_cast<double*>(
        ArrayOf::allocateArrayOf(NLS_DOUBLE, static_cast<indexType>(rows.size() * cols.size())));
    for (size_t j = 0; j < cols.size(); ++j) {
        for (size_t i = 0; i < rows.size(); ++i) {
            target[j * rows.size() + i] = source[cols[j] * nRows + rows[i]];
        }
    }
    return ArrayOf(NLS_DOUBLE,
        Dimensions(static_cast<indexType>(rows.size()), static_cast<indexType>(cols.size())),
        target);
}
//=============================================================================
void
GOHeatmapChart::updateState()
{
    syncChartPositionUnits(this);
    const bool xDisplayChanged = hasChanged(GO_X_DATA_PROPERTY_NAME_STR)
        || hasChanged(GO_X_DISPLAY_DATA_PROPERTY_NAME_STR);
    const bool yDisplayChanged = hasChanged(GO_Y_DATA_PROPERTY_NAME_STR)
        || hasChanged(GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR);
    syncLimits(GO_X_DATA_PROPERTY_NAME_STR, GO_X_DISPLAY_DATA_PROPERTY_NAME_STR,
        GO_X_LIMITS_PROPERTY_NAME_STR, m_xShown);
    syncLimits(GO_Y_DATA_PROPERTY_NAME_STR, GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR,
        GO_Y_LIMITS_PROPERTY_NAME_STR, m_yShown);
    if (xDisplayChanged || yDisplayChanged || hasChanged(GO_COLOR_DATA_PROPERTY_NAME_STR)) {
        findProperty(GO_COLOR_DISPLAY_DATA_PROPERTY_NAME_STR)->set(colorDisplayData(this));
    }
    if (hasChanged(GO_COLOR_LIMITS_PROPERTY_NAME_STR)
        && !hasChanged(GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR);
    }
    for (const wchar_t* name : { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR,
             GO_X_DISPLAY_DATA_PROPERTY_NAME_STR, GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR,
             GO_X_LIMITS_PROPERTY_NAME_STR, GO_Y_LIMITS_PROPERTY_NAME_STR,
             GO_COLOR_DATA_PROPERTY_NAME_STR, GO_COLOR_LIMITS_PROPERTY_NAME_STR,
             GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR }) {
        clearChanged(name);
    }
    GOGroup::updateState();
}
//=============================================================================
// New data show all their categories in their order. Limits that covered all the shown
// categories cover all the new ones; limits that still name two shown categories in order
// stay; others go back to the whole range, with a warning.
void
GOHeatmapChart::syncLimits(const wchar_t* dataName, const wchar_t* displayName,
    const wchar_t* limitsName, std::vector<std::wstring>& shown)
{
    if (hasChanged(dataName) && !hasChanged(displayName)) {
        const std::vector<std::wstring> texts = categoryTexts(findArrayOfProperty(dataName));
        ArrayOf* cells
            = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, texts.size()));
        for (size_t k = 0; k < texts.size(); ++k) {
            cells[k] = ArrayOf::characterArray(texts[k]);
        }
        findProperty(displayName)->set(ArrayOf(NLS_CELL_ARRAY, Dimensions(texts.size(), 1), cells));
    }
    ArrayOf display(findArrayOfProperty(displayName));
    std::vector<std::wstring> now
        = categoryTexts(display.isEmpty() ? findArrayOfProperty(dataName) : display);
    const std::vector<std::wstring> limits = categoryTexts(findArrayOfProperty(limitsName));
    const bool wasWhole = limits.empty()
        || (!shown.empty() && limits.size() == 2 && limits[0] == shown.front()
            && limits[1] == shown.back());
    if (now != shown && !now.empty()) {
        auto first = limits.size() == 2 ? std::find(now.begin(), now.end(), limits[0]) : now.end();
        auto last = limits.size() == 2 ? std::find(now.begin(), now.end(), limits[1]) : now.end();
        const bool fits = first != now.end() && last != now.end() && first <= last;
        if (wasWhole || !fits) {
            if (!wasWhole) {
                RaiseWarning(L"Nelson:heatmap:limitsReset",
                    std::wstring(limitsName) == GO_X_LIMITS_PROPERTY_NAME_STR
                        ? _W("XLimits do not fit the new XDisplayData: they now cover all of it.")
                        : _W("YLimits do not fit the new YDisplayData: they now cover all of it."));
            }
            findProperty(limitsName)
                ->set(firstLastCell(display.isEmpty() ? findArrayOfProperty(dataName) : display));
        }
    } else if (limits.empty() && !now.empty()) {
        findProperty(limitsName)
            ->set(firstLastCell(display.isEmpty() ? findArrayOfProperty(dataName) : display));
    }
    shown = now;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
