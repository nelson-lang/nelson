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
#include <map>
#include <sstream>
#include <tuple>
#include "GOGraphPlot.hpp"
#include "GOAxis.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOColorHelpers.hpp"
#include "GOColorVectorProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOScalarAlphaProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOVectorProperty.hpp"
#include "MinMaxHelpers.hpp"
#include "RenderHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    const std::vector<double> defaultGraphColor = { 0.066, 0.443, 0.745 };
    const std::vector<double> defaultLabelColor = { 33. / 255., 33. / 255., 33. / 255. };
    //=============================================================================
    std::wstring
    numberText(double value)
    {
        std::wostringstream stream;
        stream.precision(5);
        stream << value;
        return stream.str();
    }
    //=============================================================================
    bool
    isTextValue(const ArrayOf& arg)
    {
        return arg.isRowVectorCharacterArray() || (arg.isStringArray() && arg.isScalar());
    }
    //=============================================================================
    // NodeColor / EdgeColor / NodeLabelColor / EdgeLabelColor: a color, 'none', 'flat'
    // (when allowed) or one RGB row per element.
    class GOGraphColorProperty : public GOArrayOfProperty
    {
        bool _allowFlat;

    public:
        explicit GOGraphColorProperty(bool allowFlat) : _allowFlat(allowFlat) { }
        void
        set(ArrayOf arg) override
        {
            if (isTextValue(arg)) {
                std::wstring text = arg.asWideString();
                if (text == GO_PROPERTY_VALUE_FLAT_STR && _allowFlat) {
                    GOArrayOfProperty::set(ArrayOf::characterArray(text));
                    return;
                }
                if (text == GO_PROPERTY_VALUE_NONE_STR) {
                    GOArrayOfProperty::set(ArrayOf::characterArray(text));
                    return;
                }
            }
            if (arg.isNumeric() && arg.isReal() && !arg.isEmpty() && arg.is2D()
                && arg.columns() == 3 && arg.rows() > 1) {
                ArrayOf values(arg);
                values.promoteType(NLS_DOUBLE);
                const double* data = static_cast<const double*>(values.dataPointer());
                for (indexType k = 0; k < values.elementCount(); ++k) {
                    if (!(data[k] >= 0 && data[k] <= 1)) {
                        Error(L"Nelson:graphics:invalidGraphColor",
                            L"Color must be a color name, an RGB triplet, 'none', 'flat' or "
                            L"an RGB row per element.");
                    }
                }
                GOArrayOfProperty::set(values);
                return;
            }
            std::vector<double> rgb;
            if (!ParseColorToRGB(arg, rgb) || rgb.size() != 3) {
                Error(L"Nelson:graphics:invalidGraphColor",
                    L"Color must be a color name, an RGB triplet, 'none', 'flat' or an RGB row "
                    L"per element.");
            }
            if (rgb[0] < 0) {
                GOArrayOfProperty::set(ArrayOf::characterArray(GO_PROPERTY_VALUE_NONE_STR));
                return;
            }
            GOArrayOfProperty::set(ArrayOf::doubleRowVector(rgb));
        }
    };
    //=============================================================================
    // MarkerSize, LineWidth, ArrowSize, ArrowPosition, font sizes: scalar or one value per
    // element.
    class GOGraphNumericProperty : public GOArrayOfProperty
    {
        double _min;
        double _max;
        bool _minInclusive;

    public:
        GOGraphNumericProperty(double minValue, double maxValue, bool minInclusive)
            : _min(minValue), _max(maxValue), _minInclusive(minInclusive)
        {
        }
        void
        set(ArrayOf arg) override
        {
            if (!arg.isNumeric() || !arg.isReal() || arg.isEmpty() || arg.isSparse()
                || !(arg.isVector() || arg.isScalar())) {
                Error(L"Nelson:graphics:invalidGraphNumericValue",
                    L"Value must be a real numeric scalar or vector.");
            }
            ArrayOf values(arg);
            values.promoteType(NLS_DOUBLE);
            const double* data = static_cast<const double*>(values.dataPointer());
            for (indexType k = 0; k < values.elementCount(); ++k) {
                const double v = data[k];
                const bool lowOk = _minInclusive ? v >= _min : v > _min;
                if (!(lowOk && v <= _max)) {
                    Error(L"Nelson:graphics:invalidGraphNumericRange",
                        L"Value must be a real numeric scalar or vector in the valid range.");
                }
            }
            GOArrayOfProperty::set(values);
        }
    };
    //=============================================================================
    // Marker, LineStyle, font weight/angle: one value or one value per element.
    // Choice among a fixed list; a short alias is stored under its long name.
    class GOGraphChoiceProperty : public GOArrayOfProperty
    {
        wstringVector _choices;
        std::map<std::wstring, std::wstring> _aliases;

        bool
        isValid(const std::wstring& value) const
        {
            return std::find(_choices.begin(), _choices.end(), value) != _choices.end();
        }

        std::wstring
        canonical(const std::wstring& value) const
        {
            auto it = _aliases.find(value);
            return it == _aliases.end() ? value : it->second;
        }

    public:
        explicit GOGraphChoiceProperty(
            const wstringVector& choices, const std::map<std::wstring, std::wstring>& aliases = {})
            : _choices(choices), _aliases(aliases)
        {
        }
        void
        set(ArrayOf arg) override
        {
            if (isTextValue(arg)) {
                std::wstring value = arg.asWideString();
                if (!isValid(value)) {
                    Error(L"Nelson:graphics:invalidGraphChoice", L"Invalid property value: %s.",
                        value.c_str());
                }
                GOArrayOfProperty::set(ArrayOf::characterArray(canonical(value)));
                return;
            }
            if (arg.isCell() || arg.isStringArray()) {
                wstringVector values = arg.asWideStringVector(false);
                for (const std::wstring& value : values) {
                    if (!isValid(value)) {
                        Error(L"Nelson:graphics:invalidGraphChoice", L"Invalid property value: %s.",
                            value.c_str());
                    }
                }
                ArrayOf* cells = static_cast<ArrayOf*>(
                    ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, values.size()));
                for (size_t k = 0; k < values.size(); ++k) {
                    cells[k] = ArrayOf::characterArray(canonical(values[k]));
                }
                GOArrayOfProperty::set(
                    ArrayOf(NLS_CELL_ARRAY, Dimensions(1, values.size()), cells));
                return;
            }
            Error(L"Nelson:graphics:invalidGraphChoiceType",
                L"Value must be a character vector, a string or a cell array of character "
                L"vectors.");
        }
    };
    //=============================================================================
    // NodeLabel / EdgeLabel: stored as a 1-by-K cell of character vectors.
    class GOGraphLabelProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf arg) override
        {
            wstringVector values;
            if (arg.isEmpty()) {
                // empty: no labels
            } else if (arg.isCell()) {
                const ArrayOf* elements = static_cast<const ArrayOf*>(arg.dataPointer());
                for (indexType k = 0; k < arg.elementCount(); ++k) {
                    const ArrayOf& e = elements[k];
                    if (e.isNumeric() && e.isScalar()) {
                        values.push_back(numberText(e.asDoubleScalar()));
                    } else if (e.isEmpty()) {
                        values.push_back(L"");
                    } else if (isTextValue(e)) {
                        values.push_back(e.asWideString());
                    } else {
                        Error(L"Nelson:graphics:invalidGraphLabel",
                            L"Labels must be a numeric vector, a cell array of character vectors "
                            L"or a string array.");
                    }
                }
            } else if (arg.isStringArray()) {
                values = arg.asWideStringVector(false);
            } else if (arg.isRowVectorCharacterArray()) {
                values.push_back(arg.asWideString());
            } else if (arg.isNumeric() && arg.isReal()) {
                std::vector<double> numbers = arg.asDoubleVector();
                for (double v : numbers) {
                    values.push_back(numberText(v));
                }
            } else {
                Error(L"Nelson:graphics:invalidGraphLabel",
                    L"Labels must be a numeric vector, a cell array of character vectors or a "
                    L"string array.");
            }
            ArrayOf* cells
                = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, values.size()));
            for (size_t k = 0; k < values.size(); ++k) {
                cells[k] = ArrayOf::characterArray(values[k]);
            }
            GOArrayOfProperty::set(
                ArrayOf(NLS_CELL_ARRAY, Dimensions(values.empty() ? 0 : 1, values.size()), cells));
        }
    };
    //=============================================================================
    double
    valueAt(const ArrayOf& values, size_t k, double fallback)
    {
        if (values.isEmpty() || !values.isNumeric()) {
            return fallback;
        }
        const double* data = static_cast<const double*>(values.dataPointer());
        const size_t n = values.elementCount();
        if (n == 1) {
            return data[0];
        }
        return (k < n) ? data[k] : fallback;
    }
    //=============================================================================
    std::wstring
    choiceAt(const ArrayOf& values, size_t k, const std::wstring& fallback)
    {
        if (values.isRowVectorCharacterArray()) {
            return values.asWideString();
        }
        if (values.isCell() && !values.isEmpty()) {
            const ArrayOf* elements = static_cast<const ArrayOf*>(values.dataPointer());
            const size_t n = values.elementCount();
            const ArrayOf& e = elements[(n == 1) ? 0 : std::min(k, n - 1)];
            return e.isRowVectorCharacterArray() ? e.asWideString() : fallback;
        }
        return fallback;
    }
    //=============================================================================
    std::wstring
    labelAt(const ArrayOf& labels, size_t k)
    {
        if (!labels.isCell() || k >= labels.elementCount()) {
            return L"";
        }
        const ArrayOf* elements = static_cast<const ArrayOf*>(labels.dataPointer());
        return elements[k].isRowVectorCharacterArray() ? elements[k].asWideString() : L"";
    }
    //=============================================================================
    bool
    colorIsNone(const ArrayOf& color)
    {
        return color.isRowVectorCharacterArray()
            && color.asWideString() == GO_PROPERTY_VALUE_NONE_STR;
    }
    //=============================================================================
    // Color of element k: RGB row, per-element RGB, or CData mapped through the colormap.
    std::vector<double>
    colorAt(const ArrayOf& color, const std::vector<double>& cdata, size_t k,
        const std::vector<double>& colorMap, const std::vector<double>& clim)
    {
        if (color.isRowVectorCharacterArray()) {
            if (color.asWideString() != GO_PROPERTY_VALUE_FLAT_STR || cdata.empty()) {
                return defaultGraphColor;
            }
            const size_t length = colorMap.size() / 3;
            if (length == 0) {
                return defaultGraphColor;
            }
            const double value = cdata[std::min(k, cdata.size() - 1)];
            size_t index = 0;
            if (clim.size() >= 2) {
                const double low = std::min(clim[0], clim[1]);
                const double high = std::max(clim[0], clim[1]);
                if (high > low && std::isfinite(value)) {
                    const double scaled
                        = std::floor((value - low) / (high - low) * static_cast<double>(length));
                    index = static_cast<size_t>(
                        std::clamp(scaled, 0., static_cast<double>(length - 1)));
                }
            }
            return { colorMap[3 * index], colorMap[3 * index + 1], colorMap[3 * index + 2] };
        }
        if (!color.isNumeric() || color.isEmpty()) {
            return defaultGraphColor;
        }
        const double* data = static_cast<const double*>(color.dataPointer());
        const size_t rows = color.rows();
        const size_t row = (rows == 1) ? 0 : std::min(k, rows - 1);
        return { data[row], data[row + rows], data[row + 2 * rows] };
    }
    //=============================================================================
    bool
    cdataRange(const ArrayOf& color, const std::vector<double>& cdata, double& cmin, double& cmax)
    {
        if (!color.isRowVectorCharacterArray() || color.asWideString() != GO_PROPERTY_VALUE_FLAT_STR
            || cdata.empty()) {
            return false;
        }
        bool found = false;
        for (double v : cdata) {
            if (std::isfinite(v)) {
                cmin = found ? std::min(cmin, v) : v;
                cmax = found ? std::max(cmax, v) : v;
                found = true;
            }
        }
        return found;
    }
    //=============================================================================
    FontSpec
    graphFont(GraphicsObject* go, const std::wstring& name, double size, const std::wstring& weight,
        const std::wstring& angle)
    {
        FontSpec font;
        font.family = name;
        font.pointSizeF = size;
        font.setWeight(weight == L"bold" ? FontSpec::WeightBold : FontSpec::WeightNormal);
        font.italic = (angle == L"italic");
        return font;
    }
    //=============================================================================
} // namespace
//=============================================================================
GOGraphPlot::GOGraphPlot()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOGraphPlot::~GOGraphPlot() = default;
//=============================================================================
std::wstring
GOGraphPlot::getType()
{
    return GO_PROPERTY_VALUE_GRAPHPLOT_STR;
}
//=============================================================================
void
GOGraphPlot::constructProperties()
{
    static const wstringVector markers
        = { L"o", L"+", L"*", L".", L"x", L"_", L"|", L"s", L"square", L"d", L"diamond", L"^", L"v",
              L">", L"<", L"p", L"pentagram", L"h", L"hexagram", L"none" };
    static const wstringVector lineStyles = { L"-", L"--", L":", L"-.", L"none" };
    static const wstringVector weights = { L"normal", L"bold" };
    static const wstringVector angles = { L"normal", L"italic" };
    registerBaseProperties(this);
    registerStandardContainerProperties(this);
    registerProperty(new GOStringProperty, GO_DISPLAY_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_X_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_Y_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_Z_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOGraphColorProperty(true), GO_NODE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_NODE_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty(false, true), GO_NODE_C_DATA_PROPERTY_NAME_STR);
    static const std::map<std::wstring, std::wstring> markerAliases = { { L"s", L"square" },
        { L"d", L"diamond" }, { L"p", L"pentagram" }, { L"h", L"hexagram" } };
    registerProperty(
        new GOGraphChoiceProperty(markers, markerAliases), GO_MARKER_PROPERTY_NAME_STR);
    registerProperty(new GOGraphNumericProperty(0, 1e6, false), GO_MARKER_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOGraphColorProperty(true), GO_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_EDGE_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty(false, true), GO_EDGE_C_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOScalarAlphaProperty, GO_EDGE_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOGraphChoiceProperty(lineStyles), GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOGraphNumericProperty(0, 1e6, false), GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOGraphNumericProperty(0, 1e6, true), GO_ARROW_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOGraphNumericProperty(0, 1, true), GO_ARROW_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SHOW_ARROWS_PROPERTY_NAME_STR);
    registerProperty(new GOGraphLabelProperty, GO_NODE_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_NODE_LABEL_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOGraphColorProperty(false), GO_NODE_LABEL_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOGraphLabelProperty, GO_EDGE_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_EDGE_LABEL_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOGraphColorProperty(false), GO_EDGE_LABEL_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_NODE_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(
        new GOGraphNumericProperty(0, 1e6, false), GO_NODE_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOGraphChoiceProperty(weights), GO_NODE_FONT_WEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOGraphChoiceProperty(angles), GO_NODE_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_EDGE_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(
        new GOGraphNumericProperty(0, 1e6, false), GO_EDGE_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOGraphChoiceProperty(weights), GO_EDGE_FONT_WEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOGraphChoiceProperty(angles), GO_EDGE_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(
                         { GO_PROPERTY_VALUE_TEX_STR, L"latex", GO_PROPERTY_VALUE_NONE_STR }),
        GO_INTERPRETER_PROPERTY_NAME_STR);
    // Hidden state written by plot/layout: edges, routed edges and the automatic labels.
    registerProperty(new GOArrayOfProperty, GO_EDGE_END_NODES_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOArrayOfProperty, GO_EDGE_COORDINATES_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOGraphLabelProperty, GO_NODE_LABEL_AUTO_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOGraphLabelProperty, GO_EDGE_LABEL_AUTO_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOOnOffProperty, GO_GRAPH_DIRECTED_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOVectorProperty, GO_EDGE_WEIGHTS_PROPERTY_NAME_STR, true, false);
    registerCommonProperties(this);
    sortProperties();
}
//=============================================================================
void
GOGraphPlot::setupDefaults()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_DISPLAY_NAME_PROPERTY_NAME_STR, L"");
    findProperty(GO_X_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty(1, 0));
    findProperty(GO_Y_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty(1, 0));
    findProperty(GO_Z_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty(1, 0));
    findProperty(GO_NODE_COLOR_PROPERTY_NAME_STR)->set(ArrayOf::doubleRowVector(defaultGraphColor));
    setRestrictedStringDefault(GO_NODE_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    findProperty(GO_NODE_C_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty(0, 0));
    findProperty(GO_MARKER_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"o"));
    findProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR)->set(ArrayOf::doubleScalar(4));
    findProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR)->set(ArrayOf::doubleRowVector(defaultGraphColor));
    setRestrictedStringDefault(GO_EDGE_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    findProperty(GO_EDGE_C_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty(0, 0));
    static_cast<GOScalarAlphaProperty*>(findProperty(GO_EDGE_ALPHA_PROPERTY_NAME_STR))->data(0.5);
    findProperty(GO_LINE_STYLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"-"));
    findProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR)->set(ArrayOf::doubleScalar(0.5));
    findProperty(GO_ARROW_SIZE_PROPERTY_NAME_STR)->set(ArrayOf::doubleScalar(7));
    findProperty(GO_ARROW_POSITION_PROPERTY_NAME_STR)->set(ArrayOf::doubleScalar(0.5));
    setRestrictedStringDefault(GO_SHOW_ARROWS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    findProperty(GO_NODE_LABEL_PROPERTY_NAME_STR)->set(ArrayOf::emptyCell(Dimensions(0, 0)));
    setRestrictedStringDefault(GO_NODE_LABEL_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    findProperty(GO_NODE_LABEL_COLOR_PROPERTY_NAME_STR)
        ->set(ArrayOf::doubleRowVector(defaultLabelColor));
    findProperty(GO_EDGE_LABEL_PROPERTY_NAME_STR)->set(ArrayOf::emptyCell(Dimensions(0, 0)));
    setRestrictedStringDefault(GO_EDGE_LABEL_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    findProperty(GO_EDGE_LABEL_COLOR_PROPERTY_NAME_STR)
        ->set(ArrayOf::doubleRowVector(defaultLabelColor));
    setStringDefault(GO_NODE_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    findProperty(GO_NODE_FONT_SIZE_PROPERTY_NAME_STR)->set(ArrayOf::doubleScalar(10));
    findProperty(GO_NODE_FONT_WEIGHT_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"normal"));
    findProperty(GO_NODE_FONT_ANGLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"normal"));
    setStringDefault(GO_EDGE_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    findProperty(GO_EDGE_FONT_SIZE_PROPERTY_NAME_STR)->set(ArrayOf::doubleScalar(10));
    findProperty(GO_EDGE_FONT_WEIGHT_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"normal"));
    findProperty(GO_EDGE_FONT_ANGLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"italic"));
    setStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    findProperty(GO_EDGE_END_NODES_PROPERTY_NAME_STR)->set(ArrayOf::empty(0, 2));
    findProperty(GO_EDGE_COORDINATES_PROPERTY_NAME_STR)->set(ArrayOf::emptyCell(Dimensions(0, 0)));
    findProperty(GO_NODE_LABEL_AUTO_PROPERTY_NAME_STR)->set(ArrayOf::emptyCell(Dimensions(0, 0)));
    findProperty(GO_EDGE_LABEL_AUTO_PROPERTY_NAME_STR)->set(ArrayOf::emptyCell(Dimensions(0, 0)));
    setRestrictedStringDefault(GO_GRAPH_DIRECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    findProperty(GO_EDGE_WEIGHTS_PROPERTY_NAME_STR)->set(ArrayOf::empty(1, 0));
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    initializeCommonProperties(this);
    clearAllChanged();
}
//=============================================================================
void
GOGraphPlot::updateState()
{
    if (hasChanged(
            { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR, GO_Z_DATA_PROPERTY_NAME_STR,
                GO_EDGE_END_NODES_PROPERTY_NAME_STR, GO_EDGE_COORDINATES_PROPERTY_NAME_STR,
                GO_NODE_C_DATA_PROPERTY_NAME_STR, GO_EDGE_C_DATA_PROPERTY_NAME_STR,
                GO_NODE_COLOR_PROPERTY_NAME_STR, GO_EDGE_COLOR_PROPERTY_NAME_STR })) {
        limitsDirty = true;
    }
    // Color: a value given sets the mode to manual, the mode set to auto restores the default.
    // CData given switches the color to 'flat'.
    struct ColorTriple
    {
        const wchar_t* color;
        const wchar_t* mode;
        const wchar_t* cdata;
    };
    const ColorTriple colors[] = {
        { GO_NODE_COLOR_PROPERTY_NAME_STR, GO_NODE_COLOR_MODE_PROPERTY_NAME_STR,
            GO_NODE_C_DATA_PROPERTY_NAME_STR },
        { GO_EDGE_COLOR_PROPERTY_NAME_STR, GO_EDGE_COLOR_MODE_PROPERTY_NAME_STR,
            GO_EDGE_C_DATA_PROPERTY_NAME_STR },
    };
    for (const ColorTriple& c : colors) {
        if (hasChanged(c.mode) && isAuto(c.mode)) {
            findProperty(c.color)->set(ArrayOf::doubleRowVector(defaultGraphColor));
        } else if (hasChanged(c.cdata) && !findVectorDoubleProperty(c.cdata).empty()) {
            findProperty(c.color)->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_FLAT_STR));
            toManual(c.mode);
        } else if (hasChanged(c.color)) {
            toManual(c.mode);
        }
    }
    // Labels: a value given sets the mode to manual; the mode set to auto restores the labels
    // computed by plot (node names or indices, edge weights or indices).
    struct LabelTriple
    {
        const wchar_t* label;
        const wchar_t* mode;
        const wchar_t* automatic;
    };
    const LabelTriple labels[] = {
        { GO_NODE_LABEL_PROPERTY_NAME_STR, GO_NODE_LABEL_MODE_PROPERTY_NAME_STR,
            GO_NODE_LABEL_AUTO_PROPERTY_NAME_STR },
        { GO_EDGE_LABEL_PROPERTY_NAME_STR, GO_EDGE_LABEL_MODE_PROPERTY_NAME_STR,
            GO_EDGE_LABEL_AUTO_PROPERTY_NAME_STR },
    };
    for (const LabelTriple& l : labels) {
        if ((hasChanged(l.mode) || hasChanged(l.automatic)) && isAuto(l.mode)) {
            findProperty(l.label)->set(findArrayOfProperty(l.automatic));
        } else if (hasChanged(l.label)) {
            toManual(l.mode);
        }
    }
    clearAllChanged();
}
//=============================================================================
std::vector<double>
GOGraphPlot::getLimits()
{
    if (!limitsDirty) {
        return limits;
    }
    std::vector<double> xs(findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR));
    std::vector<double> ys(findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR));
    std::vector<double> zs(findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR));
    if (zs.size() != xs.size()) {
        zs.assign(xs.size(), 0.);
    }
    limits.clear();
    if (xs.empty() || ys.size() != xs.size()) {
        limitsDirty = false;
        return limits;
    }
    limits.reserve(10);
    const ArrayOf coordinates = findArrayOfProperty(GO_EDGE_COORDINATES_PROPERTY_NAME_STR);
    if (coordinates.isCell()) {
        const ArrayOf* cells = static_cast<const ArrayOf*>(coordinates.dataPointer());
        for (indexType k = 0; k < coordinates.elementCount(); ++k) {
            if (!cells[k].isNumeric() || cells[k].rows() < 2
                || (cells[k].columns() != 2 && cells[k].columns() != 3)) {
                continue;
            }
            ArrayOf c(cells[k]);
            c.promoteType(NLS_DOUBLE);
            const double* p = static_cast<const double*>(c.dataPointer());
            const indexType rows = c.rows();
            for (indexType r = 0; r < rows; ++r) {
                xs.push_back(p[r]);
                ys.push_back(p[r + rows]);
                zs.push_back(c.columns() == 3 ? p[r + 2 * rows] : 0.);
            }
        }
    }
    appendPointsExtent(limits, xs, ys, zs);
    // the axes keep these limits: a margin of 16 % of the extent, or 1 for a flat one
    for (int d = 0; d < 3 && limits.size() >= 6; ++d) {
        const double low = limits[2 * d];
        const double high = limits[2 * d + 1];
        const double range = high - low;
        const double margin = (range > 0) ? 0.16 * range : 1.0;
        limits[2 * d] = low - margin;
        limits[2 * d + 1] = high + margin;
    }
    double cmin = 0, cmax = 0;
    bool found = cdataRange(findArrayOfProperty(GO_NODE_COLOR_PROPERTY_NAME_STR),
        findVectorDoubleProperty(GO_NODE_C_DATA_PROPERTY_NAME_STR), cmin, cmax);
    double emin = 0, emax = 0;
    if (cdataRange(findArrayOfProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR),
            findVectorDoubleProperty(GO_EDGE_C_DATA_PROPERTY_NAME_STR), emin, emax)) {
        cmin = found ? std::min(cmin, emin) : emin;
        cmax = found ? std::max(cmax, emax) : emax;
    }
    limits.push_back(cmin);
    limits.push_back(cmax);
    limits.push_back(0);
    limits.push_back(0);
    limitsDirty = false;
    return limits;
}
//=============================================================================
bool
GOGraphPlot::preservesAutoDataLimits()
{
    return true;
}
//=============================================================================
void
GOGraphPlot::paintMe(RenderInterface& gc)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::vector<double> xs(findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR));
    std::vector<double> ys(findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR));
    std::vector<double> zs(findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR));
    const size_t n = xs.size();
    if (ys.size() != n || n == 0) {
        return;
    }
    if (zs.size() != n) {
        zs.assign(n, 0.);
    }
    GOAxis* axis = static_cast<GOAxis*>(getParentAxis());
    if (!axis) {
        return;
    }
    std::vector<double> mxs, mys, mzs;
    axis->reMap(xs, ys, zs, mxs, mys, mzs);
    std::vector<double> colorMap;
    GOColorVectorProperty* cmap
        = static_cast<GOColorVectorProperty*>(axis->findProperty(GO_COLOR_MAP_PROPERTY_NAME_STR));
    if (cmap) {
        colorMap = cmap->data();
    }
    std::vector<double> clim(axis->findVectorDoubleProperty(GO_C_LIM_PROPERTY_NAME_STR));
    // pixel positions of the nodes
    std::vector<double> u(n), v(n), depth(n);
    std::vector<char> visible(n, 1);
    for (size_t k = 0; k < n; ++k) {
        bool clipped = false;
        gc.toPixels(mxs[k], mys[k], mzs[k], u[k], v[k], depth[k], clipped);
        visible[k] = clipped ? 0 : 1;
    }
    const ArrayOf markerSizes = findArrayOfProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR);
    // ---- edges
    ArrayOf ends = findArrayOfProperty(GO_EDGE_END_NODES_PROPERTY_NAME_STR);
    size_t m = 0;
    std::vector<size_t> src, dst;
    if (ends.isNumeric() && !ends.isEmpty() && ends.columns() == 2) {
        ArrayOf e(ends);
        e.promoteType(NLS_DOUBLE);
        const double* p = static_cast<const double*>(e.dataPointer());
        m = e.rows();
        src.resize(m);
        dst.resize(m);
        for (size_t k = 0; k < m; ++k) {
            src[k] = static_cast<size_t>(p[k]) - 1;
            dst[k] = static_cast<size_t>(p[k + m]) - 1;
            if (p[k] < 1 || p[k + m] < 1 || src[k] >= n || dst[k] >= n) {
                m = 0; // inconsistent edges: draw the nodes only
                break;
            }
        }
    }
    const ArrayOf edgeColor = findArrayOfProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR);
    const std::vector<double> edgeCData
        = findVectorDoubleProperty(GO_EDGE_C_DATA_PROPERTY_NAME_STR);
    const double edgeAlpha
        = static_cast<GOScalarAlphaProperty*>(findProperty(GO_EDGE_ALPHA_PROPERTY_NAME_STR))
              ->data();
    const ArrayOf lineWidths = findArrayOfProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR);
    const ArrayOf lineStyles = findArrayOfProperty(GO_LINE_STYLE_PROPERTY_NAME_STR);
    const ArrayOf coordinates = findArrayOfProperty(GO_EDGE_COORDINATES_PROPERTY_NAME_STR);
    const bool routed = coordinates.isCell() && coordinates.elementCount() == m && m > 0;
    // polyline of each edge, in data space
    std::vector<std::vector<std::array<double, 3>>> paths(m);
    for (size_t e = 0; e < m; ++e) {
        const size_t s = src[e];
        const size_t t = dst[e];
        bool done = false;
        if (routed) {
            const ArrayOf& c = static_cast<const ArrayOf*>(coordinates.dataPointer())[e];
            if (c.isNumeric() && c.rows() >= 2 && (c.columns() == 2 || c.columns() == 3)) {
                ArrayOf cd(c);
                cd.promoteType(NLS_DOUBLE);
                const double* p = static_cast<const double*>(cd.dataPointer());
                const size_t rows = cd.rows();
                const bool three = cd.columns() == 3;
                const double tol = 1e-9;
                auto same = [&](size_t r, size_t node) {
                    return std::abs(p[r] - xs[node]) <= tol * (1 + std::abs(xs[node]))
                        && std::abs(p[r + rows] - ys[node]) <= tol * (1 + std::abs(ys[node]));
                };
                // the routed polyline is used while its ends are still on the nodes
                if (same(0, s) && same(rows - 1, t)) {
                    for (size_t r = 0; r < rows; ++r) {
                        paths[e].push_back({ p[r], p[r + rows], three ? p[r + 2 * rows] : zs[s] });
                    }
                    done = true;
                }
            }
        }
        if (!done) {
            paths[e].push_back({ xs[s], ys[s], zs[s] });
            paths[e].push_back({ xs[t], ys[t], zs[t] });
        }
    }
    // map the polylines to the axes space and to pixels
    std::vector<std::vector<std::array<double, 3>>> mapped(m);
    std::vector<std::vector<std::array<double, 2>>> pixels(m);
    {
        std::vector<double> px, py, pz;
        for (size_t e = 0; e < m; ++e) {
            for (const auto& q : paths[e]) {
                px.push_back(q[0]);
                py.push_back(q[1]);
                pz.push_back(q[2]);
            }
        }
        std::vector<double> qx, qy, qz;
        axis->reMap(px, py, pz, qx, qy, qz);
        size_t idx = 0;
        for (size_t e = 0; e < m; ++e) {
            for (size_t r = 0; r < paths[e].size(); ++r, ++idx) {
                mapped[e].push_back({ qx[idx], qy[idx], qz[idx] });
                double a = 0, b = 0;
                gc.toPixels(qx[idx], qy[idx], qz[idx], a, b);
                pixels[e].push_back({ a, b });
            }
        }
    }
    const bool drawEdges = !colorIsNone(edgeColor) && m > 0;
    std::vector<std::vector<double>> edgeColors(m);
    if (drawEdges) {
        // batch the segments by (color, width, style)
        std::map<std::tuple<double, double, double, double, std::wstring>, std::vector<double>>
            batches;
        for (size_t e = 0; e < m; ++e) {
            edgeColors[e] = colorAt(edgeColor, edgeCData, e, colorMap, clim);
            if (src[e] == dst[e]) {
                continue;
            }
            const std::wstring style = choiceAt(lineStyles, e, L"-");
            if (style == GO_PROPERTY_VALUE_NONE_STR) {
                continue;
            }
            auto key = std::make_tuple(edgeColors[e][0], edgeColors[e][1], edgeColors[e][2],
                valueAt(lineWidths, e, 0.5), style);
            std::vector<double>& seg = batches[key];
            for (size_t r = 0; r + 1 < mapped[e].size(); ++r) {
                seg.insert(seg.end(),
                    { mapped[e][r][0], mapped[e][r][1], mapped[e][r][2], mapped[e][r + 1][0],
                        mapped[e][r + 1][1], mapped[e][r + 1][2] });
            }
        }
        for (auto& batch : batches) {
            gc.color({ std::get<0>(batch.first), std::get<1>(batch.first), std::get<2>(batch.first),
                edgeAlpha });
            gc.lineWidth(std::get<3>(batch.first));
            gc.setLineStyle(std::get<4>(batch.first));
            gc.lineSegments3D(batch.second);
        }
    }
    gc.setupDirectDraw();
    // self-loops and arrows are drawn in pixels
    const bool arrows
        = stringCheck(GO_SHOW_ARROWS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR) && drawEdges;
    const ArrayOf arrowSizes = findArrayOfProperty(GO_ARROW_SIZE_PROPERTY_NAME_STR);
    const ArrayOf arrowPositions = findArrayOfProperty(GO_ARROW_POSITION_PROPERTY_NAME_STR);
    if (drawEdges) {
        std::map<std::pair<size_t, size_t>, int> loopCount;
        for (size_t e = 0; e < m; ++e) {
            const std::wstring style = choiceAt(lineStyles, e, L"-");
            if (style == GO_PROPERTY_VALUE_NONE_STR) {
                continue;
            }
            std::vector<double> rgba = edgeColors[e];
            rgba.push_back(edgeAlpha);
            const size_t s = src[e];
            const double radius = gc.pointsToPixels(valueAt(markerSizes, s, 4)) / 2.0;
            if (src[e] == dst[e]) {
                if (!visible[s]) {
                    continue;
                }
                const int count = loopCount[{ s, s }]++;
                const double r = radius + 6 + 3 * count;
                gc.color(rgba);
                gc.lineWidth(valueAt(lineWidths, e, 0.5));
                gc.setLineStyle(style);
                gc.circle(u[s] + r * 0.7, v[s] + r * 0.7, r);
                continue;
            }
            if (!arrows) {
                continue;
            }
            const auto& poly = pixels[e];
            double total = 0;
            std::vector<double> lengths;
            for (size_t r = 0; r + 1 < poly.size(); ++r) {
                double l = std::hypot(poly[r + 1][0] - poly[r][0], poly[r + 1][1] - poly[r][1]);
                lengths.push_back(l);
                total += l;
            }
            if (total <= 1e-9) {
                continue;
            }
            const double targetRadius = gc.pointsToPixels(valueAt(markerSizes, dst[e], 4)) / 2.0;
            double along = valueAt(arrowPositions, e, 0.5) * total;
            along = std::min(along, total - targetRadius);
            const double arrowLength = gc.pointsToPixels(valueAt(arrowSizes, e, 7));
            along = std::max(along, std::min(arrowLength, total));
            if (arrowLength <= 0) {
                continue;
            }
            // tip point and direction on the polyline
            size_t r = 0;
            double rest = along;
            while (r + 1 < lengths.size() && rest > lengths[r]) {
                rest -= lengths[r];
                r++;
            }
            const double l = std::max(lengths[r], 1e-9);
            const double dx = (poly[r + 1][0] - poly[r][0]) / l;
            const double dy = (poly[r + 1][1] - poly[r][1]) / l;
            const double tx = poly[r][0] + dx * std::min(rest, l);
            const double ty = poly[r][1] + dy * std::min(rest, l);
            const double bx = tx - dx * arrowLength;
            const double by = ty - dy * arrowLength;
            const double half = arrowLength * 0.4;
            gc.color(rgba);
            gc.tri(tx, ty, 0, bx - dy * half, by + dx * half, 0, bx + dy * half, by - dx * half, 0);
        }
    }
    // ---- nodes
    const ArrayOf nodeColor = findArrayOfProperty(GO_NODE_COLOR_PROPERTY_NAME_STR);
    const std::vector<double> nodeCData
        = findVectorDoubleProperty(GO_NODE_C_DATA_PROPERTY_NAME_STR);
    const ArrayOf markerValue = findArrayOfProperty(GO_MARKER_PROPERTY_NAME_STR);
    if (!colorIsNone(nodeColor)) {
        // group by marker shape, one batched draw per shape
        std::map<std::wstring, std::vector<size_t>> groups;
        for (size_t k = 0; k < n; ++k) {
            if (visible[k]) {
                groups[choiceAt(markerValue, k, L"o")].push_back(k);
            }
        }
        for (auto& group : groups) {
            RenderInterface::SymbolType symbol = StringToSymbol(group.first);
            if (symbol == RenderInterface::None) {
                continue;
            }
            const bool filled = symbol != RenderInterface::Plus && symbol != RenderInterface::Times
                && symbol != RenderInterface::Star;
            std::vector<double> gu, gv, sizes, edgeFlat, faceFlat, gd;
            for (size_t k : group.second) {
                std::vector<double> c = colorAt(nodeColor, nodeCData, k, colorMap, clim);
                gu.push_back(u[k]);
                gv.push_back(v[k]);
                gd.push_back(depth[k]);
                sizes.push_back(valueAt(markerSizes, k, 4));
                edgeFlat.insert(edgeFlat.end(), { c[0], c[1], c[2], 1. });
                if (filled) {
                    faceFlat.insert(faceFlat.end(), { c[0], c[1], c[2], 1. });
                }
            }
            if (!DrawSymbolBatch(gc, symbol, gu, gv, sizes, edgeFlat, faceFlat, 0.5, {})) {
                for (size_t q = 0; q < gu.size(); ++q) {
                    std::vector<double> ec(edgeFlat.begin() + 4 * q, edgeFlat.begin() + 4 * q + 3);
                    std::vector<double> fc = filled ? std::vector<double>(faceFlat.begin() + 4 * q,
                                                          faceFlat.begin() + 4 * q + 3)
                                                    : std::vector<double>({ -1, -1, -1 });
                    DrawSymbol(gc, symbol, gu[q], gv[q], 0, sizes[q], ec, fc, 0.5);
                }
            }
        }
    }
    // ---- labels
    const ArrayOf nodeLabels = findArrayOfProperty(GO_NODE_LABEL_PROPERTY_NAME_STR);
    if (nodeLabels.isCell() && !nodeLabels.isEmpty()) {
        const ArrayOf labelColor = findArrayOfProperty(GO_NODE_LABEL_COLOR_PROPERTY_NAME_STR);
        const ArrayOf fontSizes = findArrayOfProperty(GO_NODE_FONT_SIZE_PROPERTY_NAME_STR);
        const ArrayOf weights = findArrayOfProperty(GO_NODE_FONT_WEIGHT_PROPERTY_NAME_STR);
        const ArrayOf angles = findArrayOfProperty(GO_NODE_FONT_ANGLE_PROPERTY_NAME_STR);
        const std::wstring fontName = findStringProperty(GO_NODE_FONT_NAME_PROPERTY_NAME_STR);
        if (!colorIsNone(labelColor)) {
            for (size_t k = 0; k < n; ++k) {
                std::wstring text = labelAt(nodeLabels, k);
                if (text.empty() || !visible[k]) {
                    continue;
                }
                const double offset = gc.pointsToPixels(valueAt(markerSizes, k, 4)) / 2.0 + 2;
                FontSpec font = graphFont(this, fontName, valueAt(fontSizes, k, 10),
                    choiceAt(weights, k, L"normal"), choiceAt(angles, k, L"normal"));
                gc.putText(u[k] + offset, v[k] + offset, text,
                    colorAt(labelColor, {}, k, colorMap, clim), RenderInterface::Min,
                    RenderInterface::Min, font, 0);
            }
        }
    }
    const ArrayOf edgeLabels = findArrayOfProperty(GO_EDGE_LABEL_PROPERTY_NAME_STR);
    if (edgeLabels.isCell() && !edgeLabels.isEmpty() && m > 0) {
        const ArrayOf labelColor = findArrayOfProperty(GO_EDGE_LABEL_COLOR_PROPERTY_NAME_STR);
        const ArrayOf fontSizes = findArrayOfProperty(GO_EDGE_FONT_SIZE_PROPERTY_NAME_STR);
        const ArrayOf weights = findArrayOfProperty(GO_EDGE_FONT_WEIGHT_PROPERTY_NAME_STR);
        const ArrayOf angles = findArrayOfProperty(GO_EDGE_FONT_ANGLE_PROPERTY_NAME_STR);
        const std::wstring fontName = findStringProperty(GO_EDGE_FONT_NAME_PROPERTY_NAME_STR);
        if (!colorIsNone(labelColor)) {
            for (size_t e = 0; e < m; ++e) {
                std::wstring text = labelAt(edgeLabels, e);
                if (text.empty() || !visible[src[e]] || !visible[dst[e]]) {
                    continue;
                }
                const auto& poly = pixels[e];
                double lx = 0, ly = 0;
                if (src[e] == dst[e]) {
                    const double r = gc.pointsToPixels(valueAt(markerSizes, src[e], 4)) / 2.0 + 6;
                    lx = u[src[e]] + r * 1.9;
                    ly = v[src[e]] + r * 1.9;
                } else {
                    // middle of the polyline
                    double total = 0;
                    for (size_t r = 0; r + 1 < poly.size(); ++r) {
                        total
                            += std::hypot(poly[r + 1][0] - poly[r][0], poly[r + 1][1] - poly[r][1]);
                    }
                    double rest = total / 2;
                    lx = poly[0][0];
                    ly = poly[0][1];
                    for (size_t r = 0; r + 1 < poly.size(); ++r) {
                        double l
                            = std::hypot(poly[r + 1][0] - poly[r][0], poly[r + 1][1] - poly[r][1]);
                        if (rest <= l || r + 2 == poly.size()) {
                            double f = (l > 0) ? std::min(rest / l, 1.0) : 0;
                            lx = poly[r][0] + f * (poly[r + 1][0] - poly[r][0]);
                            ly = poly[r][1] + f * (poly[r + 1][1] - poly[r][1]);
                            break;
                        }
                        rest -= l;
                    }
                }
                FontSpec font = graphFont(this, fontName, valueAt(fontSizes, e, 10),
                    choiceAt(weights, e, L"normal"), choiceAt(angles, e, L"normal"));
                gc.putText(lx, ly, text, colorAt(labelColor, {}, e, colorMap, clim),
                    RenderInterface::Mean, RenderInterface::Mean, font, 0);
            }
        }
    }
    gc.releaseDirectDraw();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
