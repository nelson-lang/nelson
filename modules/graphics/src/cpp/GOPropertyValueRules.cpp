//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cwchar>
#include <cwctype>
#include <unordered_map>
#include <vector>
#include "GOPropertyValueRules.hpp"
#include "GraphicsObject.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOHelpers.hpp"
#include "FileSystemWrapper.hpp"
#include "StringHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    // Checks made on numeric and logical values (sign, range, shape...).
    enum : uint32_t
    {
        NUMERIC = 1u << 0, // numeric or logical and real: any other class is refused
        EMPTY_TEXT_OK = 1u << 1, // with NUMERIC: '' is accepted too
        NO_LOGICAL = 1u << 2,
        NO_INTEGER_CLASS = 1u << 3,
        NONNEGATIVE = 1u << 4,
        POSITIVE = 1u << 5, // NaN passes
        UNIT_INTERVAL = 1u << 6,
        NO_NAN = 1u << 7,
        WHOLE = 1u << 8,
        VECTOR = 1u << 9, // empty or vector, any class
        MATRIX = 1u << 10, // at most two dimensions, any class
        NON_EMPTY = 1u << 11,
        NO_EMPTY_TEXT = 1u << 12, // '' refused
        NO_FUNCTION = 1u << 13,
        NO_STRUCT = 1u << 14,
        NO_CELL = 1u << 15,
        NO_COMPLEX = 1u << 16,
        NO_NUMERIC_EMPTY = 1u << 17, // [] refused
        TEXT_OK = 1u << 18, // a text value skips the numeric checks (an enumeration checks it)
        NO_NUMERIC = 1u << 19, // numeric and logical values refused
        NO_EMPTY_MATRIX = 1u << 20, // [] (0x0) refused, 1x0 and 0x1 accepted
    };
    //=============================================================================
    enum class Check
    {
        NONE,
        ENUMERATION,
        VARIABLE,
        VARIABLE_STRICT,
        SAME_COUNT_TEXT,
        TEXT_ARRAY,
        CELL_OR_STRINGS,
        GROUP_DATA,
        LINE_STYLES,
        FUNCTION_HANDLE,
        FORMAT_OPERATOR,
        DATE_FORMAT,
        GRID_SIZES,
        MATRIX_4X4,
        POINTER_SHAPE,
        POINTER_HOT_SPOT,
        COLOR_COLUMNS,
        ALPHA_COLUMN,
        LIMIT_PAIRS,
        SCALE_COLORS,
        NORMALS,
        TABLE_SELECTION,
        DAYS_OF_WEEK,
        DATETIME,
        LOGICAL_ONLY,
        COLUMN_FORMAT,
        GRAPHICS_OBJECT,
        OBJECT_ARRAY,
        OBJECT_OR_STRUCT,
        INTERACTIONS,
        ICON,
        TOOLBAR_ICON,
        ONE_CHARACTER,
        AT_MOST_ONE_CHARACTER,
        COORDINATE_INDICES,
        CATEGORICAL_TICKS,
        ANGLE,
        SERIES_INDEX,
        CHILDREN,
    };
    //=============================================================================
    struct ValueRule
    {
        const wchar_t* name;
        const wchar_t* types; // '|' separated object types, nullptr for any type
        uint32_t flags;
        Check check;
        const wchar_t* choices; // '|' separated words of an enumeration
    };
    //=============================================================================
    const ValueRule valueRules[] = {
        // enumerations stored as free text
        { L"AlphaScale", nullptr, 0, Check::ENUMERATION, L"linear|log" },
        { L"ColorScale", nullptr, 0, Check::ENUMERATION, L"linear|log" },
        { L"FontAngle", L"bar", 0, Check::ENUMERATION, L"normal|italic" },
        { L"FontWeight", L"bar", 0, Check::ENUMERATION, L"normal|bold" },
        { L"Interpreter", L"bar", 0, Check::ENUMERATION, L"none|tex|latex" },
        { L"HistogramDisplayStyle", nullptr, 0, Check::ENUMERATION, L"stairs|bar|smooth" },
        { L"Interpolation", L"image", 0, Check::ENUMERATION, L"nearest|bilinear" },
        { L"LegendOrientation", nullptr, 0, Check::ENUMERATION, L"horizontal|vertical" },
        { L"LegendVisible", L"scatterhistogram", 0, Check::ENUMERATION, L"on|off" },
        { L"MarkerFilled", L"scatterhistogram", 0, Check::ENUMERATION, L"on|off" },
        { L"LineJoin", nullptr, 0, Check::ENUMERATION, L"chamfer|miter|round" },
        { L"MaxRenderedResolution", L"image", TEXT_OK, Check::ENUMERATION, L"none" },
        { L"PaperOrientation", L"figure", 0, Check::ENUMERATION, L"portrait|landscape|rotated" },
        { L"PaperType", L"figure", 0, Check::ENUMERATION,
            L"usletter|uslegal|A0|A1|A2|A3|A4|A5|B0|B1|B2|B3|B4|B5|A|B|C|D|E|arch-A|arch-B|"
            L"arch-C|arch-D|arch-E|tabloid|<custom>" },
        { L"Pointer", L"figure", 0, Check::ENUMERATION,
            L"arrow|ibeam|crosshair|watch|topl|topr|botl|botr|circle|cross|fleur|custom|left|"
            L"top|right|bottom|hand" },
        { L"PositionConstraint", nullptr, 0, Check::ENUMERATION, L"innerposition|outerposition" },
        { L"Renderer", L"figure", 0, Check::ENUMERATION, L"painters|opengl" },
        { L"ScatterPlotLocation", nullptr, 0, Check::ENUMERATION,
            L"SouthWest|SouthEast|NorthEast|NorthWest" },
        { L"SelectionType", L"figure", 0, Check::ENUMERATION, L"normal|open|extend|alt" },
        { L"SubtitleFontWeight", nullptr, 0, Check::ENUMERATION, L"normal|bold" },
        { L"TitleFontWeight", nullptr, 0, Check::ENUMERATION, L"normal|bold" },
        { L"TitleHorizontalAlignment", nullptr, 0, Check::ENUMERATION, L"left|center|right" },
        { L"XHistogramDirection", nullptr, 0, Check::ENUMERATION, L"up|down" },
        { L"YHistogramDirection", nullptr, 0, Check::ENUMERATION, L"left|right" },
        { L"DataNormalization", nullptr, 0, Check::ENUMERATION,
            L"range|zscore|scale|center|norm|none" },
        { L"XJitter", nullptr, 0, Check::ENUMERATION, L"none|rand|randn|density" },
        { L"YJitter", nullptr, 0, Check::ENUMERATION, L"none|rand|randn|density" },
        { L"ZJitter", nullptr, 0, Check::ENUMERATION, L"none|rand|randn|density" },
        { L"RJitter", nullptr, 0, Check::ENUMERATION, L"none|rand|randn|density" },
        { L"ThetaJitter", nullptr, 0, Check::ENUMERATION, L"none|rand|randn|density" },
        { L"XJitterDirection", nullptr, 0, Check::ENUMERATION, L"both|positive|negative" },
        { L"YJitterDirection", nullptr, 0, Check::ENUMERATION, L"both|positive|negative" },
        { L"ZJitterDirection", nullptr, 0, Check::ENUMERATION, L"both|positive|negative" },
        { L"RJitterDirection", nullptr, 0, Check::ENUMERATION, L"both|positive|negative" },
        { L"ThetaJitterDirection", nullptr, 0, Check::ENUMERATION, L"both|positive|negative" },
        { L"Marker", nullptr, NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"MarkerStyle", nullptr, NO_EMPTY_TEXT, Check::NONE, nullptr },
        // numeric scalars
        { L"AmbientStrength", nullptr, NO_LOGICAL | UNIT_INTERVAL, Check::NONE, nullptr },
        { L"DiffuseStrength", nullptr, NO_LOGICAL | UNIT_INTERVAL, Check::NONE, nullptr },
        { L"SpecularStrength", nullptr, NO_LOGICAL | UNIT_INTERVAL, Check::NONE, nullptr },
        { L"SpecularColorReflectance", nullptr, NO_LOGICAL | UNIT_INTERVAL, Check::NONE, nullptr },
        { L"Jitter", L"parallelplot", NO_LOGICAL | UNIT_INTERVAL, Check::NONE, nullptr },
        { L"MinorGridAlpha", nullptr, UNIT_INTERVAL, Check::NONE, nullptr },
        { L"EdgeAlpha", nullptr, TEXT_OK | NO_LOGICAL | UNIT_INTERVAL | NO_NAN, Check::NONE,
            nullptr },
        { L"FaceAlpha", nullptr, TEXT_OK | NO_LOGICAL | UNIT_INTERVAL | NO_NAN, Check::NONE,
            nullptr },
        { L"MarkerEdgeAlpha", nullptr, TEXT_OK | NO_LOGICAL, Check::NONE, nullptr },
        { L"MarkerFaceAlpha", nullptr, TEXT_OK | NO_LOGICAL, Check::NONE, nullptr },
        { L"BinWidth", L"histogram", NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"NumBins", L"histogram", NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"NumBubbles", nullptr, NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"RAxisLocation", nullptr, NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"RTickLabelRotation", nullptr, NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"XTickLabelRotation", nullptr, NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"YTickLabelRotation", nullptr, NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"ZTickLabelRotation", nullptr, NO_LOGICAL | NO_INTEGER_CLASS, Check::NONE, nullptr },
        { L"BoxWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"CapSize", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"CapWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"ColumnSpacing", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"RowSpacing", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"DensityWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"GridLineWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"MinorGridLineWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"LineWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"TextLineWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"MarkerSize", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"FontSize", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"LabelFontSizeMultiplier", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"TitleFontSizeMultiplier", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"SpecularExponent", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"SizePower", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"XJitterWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"YJitterWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"ZJitterWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"RJitterWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"ThetaJitterWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"ColorOrderIndex", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"LineStyleOrderIndex", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"IconColumnWidth", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"NumColumns", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"MeshDensity", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"StartAngle", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"LineAlpha", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"MarkerAlpha", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"CenterLabelFontSize", nullptr, NO_LOGICAL | POSITIVE, Check::NONE, nullptr },
        { L"NumDisplayWedges", nullptr, NO_LOGICAL | POSITIVE, Check::NONE, nullptr },
        { L"Margin", L"text", NO_LOGICAL | NONNEGATIVE, Check::NONE, nullptr },
        { L"LevelStep", nullptr, NONNEGATIVE, Check::NONE, nullptr },
        { L"TextStep", nullptr, NONNEGATIVE, Check::NONE, nullptr },
        { L"Step", nullptr, POSITIVE | NO_NAN, Check::NONE, nullptr },
        { L"Rotation", L"text", NO_LOGICAL, Check::ANGLE, nullptr },
        { L"TextRotation", nullptr, 0, Check::ANGLE, nullptr },
        { L"SeriesIndex", nullptr, TEXT_OK, Check::SERIES_INDEX, nullptr },
        { L"Value", L"constantline", NO_LOGICAL, Check::NONE, nullptr },
        { L"XNegativeDelta", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"XPositiveDelta", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"YNegativeDelta", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"YPositiveDelta", nullptr, NO_LOGICAL, Check::NONE, nullptr },
        { L"ZLocation", nullptr, TEXT_OK | NO_LOGICAL | NO_NAN, Check::NONE, nullptr },
        // numeric arrays
        { L"AlphaData", nullptr, MATRIX, Check::NONE, nullptr },
        { L"Alphamap", nullptr, NO_EMPTY_MATRIX | VECTOR, Check::NONE, nullptr },
        { L"BinCounts", nullptr, NON_EMPTY, Check::NONE, nullptr },
        // scatterhistogram: 2-by-1, or 2-by-n with groups (checked by the property)
        { L"BinWidths", nullptr, NO_LOGICAL | POSITIVE | NO_NAN, Check::NONE, nullptr },
        { L"CData", L"surface", NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL, Check::NONE, nullptr },
        { L"ColorData", L"heatmap", NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL | MATRIX, Check::NONE,
            nullptr },
        { L"ColorOrder", nullptr, NON_EMPTY, Check::NONE, nullptr },
        { L"Data", L"histogram", NUMERIC, Check::NONE, nullptr },
        { L"DensityValues", nullptr, NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"EvaluationPoints", nullptr, NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"ExplodedWedges", nullptr, MATRIX, Check::NONE, nullptr },
        { L"FaceNormals", L"surface", NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL, Check::NORMALS,
            nullptr },
        { L"VertexNormals", L"surface", NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL, Check::NORMALS,
            nullptr },
        { L"FaceVertexAlphaData", nullptr, NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL,
            Check::ALPHA_COLUMN, nullptr },
        { L"FaceVertexCData", nullptr, NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL, Check::COLOR_COLUMNS,
            nullptr },
        { L"Faces", nullptr, NO_LOGICAL | MATRIX, Check::NONE, nullptr },
        { L"Vertices", nullptr, MATRIX, Check::NONE, nullptr },
        { L"LevelList", nullptr, NO_LOGICAL | NO_NAN | VECTOR, Check::NONE, nullptr },
        { L"TextList", nullptr, NO_LOGICAL | NO_NAN | VECTOR, Check::NONE, nullptr },
        { L"MajorTicks", nullptr, NO_LOGICAL | NO_NAN | VECTOR, Check::NONE, nullptr },
        { L"MinorTicks", nullptr, NO_LOGICAL | NO_NAN | VECTOR, Check::NONE, nullptr },
        { L"XTick", nullptr, NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"YTick", nullptr, NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"ZTick", nullptr, NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"RTick", nullptr, NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"ThetaTick", nullptr, NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"Ticks", L"colorbar", NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"TickValues", L"categoricalruler", 0, Check::CATEGORICAL_TICKS, nullptr },
        { L"SizeData", L"scatter|polarscatter", NO_LOGICAL | POSITIVE | VECTOR, Check::NONE,
            nullptr },
        { L"RData", nullptr, MATRIX, Check::NONE, nullptr },
        { L"ThetaData", nullptr, MATRIX, Check::NONE, nullptr },
        { L"XData", L"line", NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"YData", L"line", NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"ZData", L"line", NO_LOGICAL | VECTOR, Check::NONE, nullptr },
        { L"MarkerIndices", nullptr,
            NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL | POSITIVE | WHOLE | VECTOR, Check::NONE,
            nullptr },
        { L"Matrix", L"hgtransform", 0, Check::MATRIX_4X4, nullptr },
        { L"PointerShapeCData", nullptr, 0, Check::POINTER_SHAPE, nullptr },
        { L"PointerShapeHotSpot", L"figure", 0, Check::POINTER_HOT_SPOT, nullptr },
        { L"ScaleColorLimits", nullptr, NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL, Check::LIMIT_PAIRS,
            nullptr },
        { L"ScaleColors", nullptr, 0, Check::SCALE_COLORS, nullptr },
        { L"Selection", L"uitable", NUMERIC | EMPTY_TEXT_OK | NO_LOGICAL, Check::TABLE_SELECTION,
            nullptr },
        { L"CoordinateData", nullptr, 0, Check::COORDINATE_INDICES, nullptr },
        { L"GroupData", L"bubblecloud", VECTOR, Check::GROUP_DATA, nullptr },
        { L"GroupWidth", nullptr, UNIT_INTERVAL, Check::NONE, nullptr },
        { L"LineStyle", L"parallelplot", 0, Check::LINE_STYLES, nullptr },
        // mixed data
        { L"Labels", L"bar", NO_FUNCTION | NO_STRUCT | MATRIX, Check::NONE, nullptr },
        { L"LabelData", nullptr, NO_FUNCTION | NO_STRUCT | MATRIX, Check::NONE, nullptr },
        { L"ItemsData", nullptr, NO_FUNCTION | MATRIX, Check::NONE, nullptr },
        { L"CoordinateTickLabels", nullptr, NO_FUNCTION | NO_STRUCT | NO_LOGICAL, Check::NONE,
            nullptr },
        { L"XDisplayData", L"heatmap", NO_EMPTY_TEXT | NO_FUNCTION | NO_STRUCT | MATRIX | NO_NAN,
            Check::NONE, nullptr },
        { L"YDisplayData", L"heatmap", NO_EMPTY_TEXT | NO_FUNCTION | NO_STRUCT | MATRIX | NO_NAN,
            Check::NONE, nullptr },
        { L"XDisplayLabels", L"heatmap", NO_NUMERIC_EMPTY, Check::NONE, nullptr },
        { L"YDisplayLabels", L"heatmap", NO_NUMERIC_EMPTY, Check::NONE, nullptr },
        { L"XFunction", L"parameterizedfunctionline",
            NO_LOGICAL | NO_COMPLEX | NO_STRUCT | NO_CELL | MATRIX, Check::NONE, nullptr },
        { L"XFunction", L"parameterizedfunctionsurface", 0, Check::FUNCTION_HANDLE, nullptr },
        { L"YFunction", L"parameterizedfunctionline|parameterizedfunctionsurface", 0,
            Check::FUNCTION_HANDLE, nullptr },
        { L"ZFunction", L"parameterizedfunctionline|parameterizedfunctionsurface", 0,
            Check::FUNCTION_HANDLE, nullptr },
        { L"Function", L"functioncontour", 0, Check::FUNCTION_HANDLE, nullptr },
        { L"LabelFormat", L"contour", 0, Check::FORMAT_OPERATOR, nullptr },
        { L"CellLabelFormat", nullptr, 0, Check::FORMAT_OPERATOR, nullptr },
        { L"ValueDisplayFormat", nullptr, 0, Check::FORMAT_OPERATOR, nullptr },
        { L"DisplayFormat", L"uidatepicker", 0, Check::DATE_FORMAT, nullptr },
        { L"ColumnEditable", L"uitable", 0, Check::LOGICAL_ONLY, nullptr },
        { L"ColumnSortable", L"uitable", 0, Check::LOGICAL_ONLY, nullptr },
        { L"CombineMatchingNames", nullptr, 0, Check::LOGICAL_ONLY, nullptr },
        { L"ColumnFormat", L"uitable", 0, Check::COLUMN_FORMAT, nullptr },
        { L"ColumnName", L"uitable", NO_LOGICAL, Check::NONE, nullptr },
        { L"RowName", L"uitable", NO_LOGICAL, Check::NONE, nullptr },
        { L"ColumnWidth", L"uigridlayout", 0, Check::GRID_SIZES, nullptr },
        { L"RowHeight", L"uigridlayout", 0, Check::GRID_SIZES, nullptr },
        // table variables and labels
        { L"AlphaVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"ColorVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"SizeVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"XVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"YVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"ZVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"RVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"ThetaVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"DataVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"CoordinateVariables", nullptr, 0, Check::VARIABLE_STRICT, nullptr },
        { L"DisplayVariables", nullptr, 0, Check::VARIABLE_STRICT, nullptr },
        { L"GroupVariable", L"bubblecloud|scatterhistogram", 0, Check::VARIABLE_STRICT, nullptr },
        // an empty group variable ungroups the rows of a parallel plot
        { L"GroupVariable", L"parallelplot", 0, Check::VARIABLE, nullptr },
        { L"LabelVariable", nullptr, 0, Check::VARIABLE_STRICT, nullptr },
        { L"NamesVariable", nullptr, 0, Check::VARIABLE, nullptr },
        { L"WordVariable", nullptr, 0, Check::VARIABLE_STRICT, nullptr },
        { L"DisplayLabels", nullptr, 0, Check::SAME_COUNT_TEXT, nullptr },
        { L"LegendLabels", nullptr, 0, Check::SAME_COUNT_TEXT, nullptr },
        { L"Names", L"donutchart|piechart", 0, Check::CELL_OR_STRINGS, nullptr },
        { L"WordData", nullptr, 0, Check::TEXT_ARRAY, nullptr },
        { L"Items", L"uidropdown|uilistbox", 0, Check::TEXT_ARRAY, nullptr },
        { L"MajorTickLabels", nullptr, 0, Check::TEXT_ARRAY, nullptr },
        { L"LimitLabels", nullptr, 0, Check::CELL_OR_STRINGS, nullptr },
        { L"AxesProperties", nullptr, 0, Check::OBJECT_ARRAY, nullptr },
        { L"LineProperties", nullptr, 0, Check::OBJECT_OR_STRUCT, nullptr },
        // dates
        { L"DisabledDates", nullptr, 0, Check::DATETIME, nullptr },
        { L"DisabledDaysOfWeek", nullptr, 0, Check::DAYS_OF_WEEK, nullptr },
        // text
        { L"FontName", nullptr, NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"TitleFontName", nullptr, NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"TickLabelFormat", L"datetimeruler", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"Accelerator", nullptr, 0, Check::AT_MOST_ONE_CHARACTER, nullptr },
        { L"CurrentCharacter", nullptr, 0, Check::ONE_CHARACTER, nullptr },
        { L"Text", L"uibutton", NO_NUMERIC, Check::NONE, nullptr },
        { L"Icon", L"uibutton", 0, Check::ICON, nullptr },
        { L"Icon", L"toolbarpushbutton|toolbarstatebutton", 0, Check::TOOLBAR_ICON, nullptr },
        // objects
        { L"Interactions", nullptr, 0, Check::INTERACTIONS, nullptr },
        { L"Title", L"axes|polaraxes", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"Subtitle", L"axes|polaraxes", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"XLabel", L"axes", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"YLabel", L"axes", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"ZLabel", L"axes", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"Toolbar", L"axes|polaraxes", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"Label", L"categoricalruler|numericruler|datetimeruler|durationruler", NO_EMPTY_TEXT,
            Check::NONE, nullptr },
        { L"XAxis", nullptr, 0, Check::GRAPHICS_OBJECT, nullptr },
        { L"YAxis", nullptr, 0, Check::GRAPHICS_OBJECT, nullptr },
        { L"ZAxis", nullptr, 0, Check::GRAPHICS_OBJECT, nullptr },
        { L"RAxis", nullptr, 0, Check::GRAPHICS_OBJECT, nullptr },
        { L"ThetaAxis", nullptr, 0, Check::GRAPHICS_OBJECT, nullptr },
        { L"Parent", L"root", NO_EMPTY_TEXT, Check::NONE, nullptr },
        { L"Children", nullptr, 0, Check::CHILDREN, nullptr },
    };
    //=============================================================================
    using RuleIndex = std::unordered_map<std::wstring, std::vector<const ValueRule*>>;
    //=============================================================================
    const RuleIndex&
    ruleIndex()
    {
        static const RuleIndex index = [] {
            RuleIndex built;
            for (const ValueRule& rule : valueRules) {
                built[rule.name].push_back(&rule);
            }
            return built;
        }();
        return index;
    }
    //=============================================================================
    bool
    listContains(const wchar_t* list, const std::wstring& word, bool ignoreCase)
    {
        std::wstring all(list);
        size_t start = 0;
        while (start <= all.size()) {
            size_t end = all.find(L'|', start);
            if (end == std::wstring::npos) {
                end = all.size();
            }
            std::wstring item = all.substr(start, end - start);
            if (ignoreCase ? StringHelpers::iequals(item, word) : item == word) {
                return true;
            }
            start = end + 1;
        }
        return false;
    }
    //=============================================================================
    bool
    isText(const ArrayOf& value)
    {
        return value.isRowVectorCharacterArray() || (value.isCharacterArray() && value.isEmpty())
            || value.isScalarStringArray();
    }
    //=============================================================================
    bool
    isEmptyCharacterArray(const ArrayOf& value)
    {
        return value.isCharacterArray() && value.isEmpty();
    }
    //=============================================================================
    bool
    isNumericOrLogical(const ArrayOf& value)
    {
        return value.isNumeric() || value.isLogical();
    }
    //=============================================================================
    bool
    isTextArray(const ArrayOf& value)
    {
        return value.isCell() || value.isStringArray();
    }
    //=============================================================================
    // Real values of a numeric or logical array, empty for a complex or sparse one.
    std::vector<double>
    realValues(const ArrayOf& value)
    {
        if (!isNumericOrLogical(value) || value.isComplex() || value.isSparse()) {
            return {};
        }
        ArrayOf asDouble(value);
        asDouble.promoteType(NLS_DOUBLE);
        const double* data = static_cast<const double*>(asDouble.dataPointer());
        return std::vector<double>(data, data + asDouble.elementCount());
    }
    //=============================================================================
    //=============================================================================
    std::wstring
    joinChoices(const wchar_t* choices)
    {
        std::wstring all(choices);
        std::wstring joined;
        size_t start = 0;
        while (start <= all.size()) {
            size_t end = all.find(L'|', start);
            if (end == std::wstring::npos) {
                end = all.size();
            }
            if (!joined.empty()) {
                joined += L", ";
            }
            joined += L"'" + all.substr(start, end - start) + L"'";
            start = end + 1;
        }
        return joined;
    }
    //=============================================================================
    ArrayOf
    currentValue(GraphicsObject* go, const std::wstring& name)
    {
        GOGenericProperty* hp = go->findProperty(name, false);
        return hp != nullptr ? hp->get() : ArrayOf::empty();
    }
    //=============================================================================
    // Variable names of a table or timetable, read from its Properties.
    stringVector
    tableNames(const ArrayOf& table)
    {
        ArrayOf names = table.tableProperties().field("VariableNames");
        if (names.isCellArrayOfCharacterVectors() || names.isStringArray()) {
            return names.asUtf8StringVector();
        }
        return {};
    }
    //=============================================================================
    stringVector
    sourceTableVariables(GraphicsObject* go, bool& hasTable)
    {
        hasTable = false;
        ArrayOf source = currentValue(go, GO_SOURCE_TABLE_PROPERTY_NAME_STR);
        if (source.isTable() || source.isTimetable()) {
            // a table without variables (the empty source of a chart made from a matrix) is
            // no table
            stringVector names = tableNames(source);
            hasTable = !names.empty();
            return names;
        }
        stringVector names;
        if (source.isCell()) {
            // several tables: the variables of all of them
            const ArrayOf* tables = static_cast<const ArrayOf*>(source.dataPointer());
            for (indexType k = 0; k < source.elementCount(); ++k) {
                if (tables[k].isTable() || tables[k].isTimetable()) {
                    hasTable = true;
                    stringVector found = tableNames(tables[k]);
                    names.insert(names.end(), found.begin(), found.end());
                }
            }
        }
        return names;
    }
    //=============================================================================
    // The names in a text value, a string array or a cell (nested cells group variables).
    bool
    collectNames(const ArrayOf& value, wstringVector& names)
    {
        if (isText(value) || value.isStringArray()) {
            wstringVector found = value.asWideStringVector(false);
            names.insert(names.end(), found.begin(), found.end());
            return true;
        }
        if (!value.isCell()) {
            return false;
        }
        const ArrayOf* items = static_cast<const ArrayOf*>(value.dataPointer());
        for (indexType k = 0; k < value.elementCount(); ++k) {
            if (!collectNames(items[k], names)) {
                return false;
            }
        }
        return true;
    }
    //=============================================================================
    void
    checkVariableNames(
        GraphicsObject* go, const std::wstring& name, const ArrayOf& value, bool strict)
    {
        bool emptyValue = value.isEmpty() && (isNumericOrLogical(value) || isText(value));
        bool hasTable = false;
        stringVector variables = sourceTableVariables(go, hasTable);
        // an empty cell names no variable, as for a chart made from a matrix
        if ((emptyValue && !strict) || (value.isCell() && value.isEmpty())) {
            return;
        }
        // a chart made from arrays keeps a variable as given, unless the data of that axis
        // were given; the variables that choose what is shown need a table
        if (!hasTable && strict) {
            Error(L"Nelson:graphics:noSourceTable",
                L"A table variable can be named only for a chart made from a table.");
        }
        if (!hasTable) {
            const std::wstring modeName = name.substr(0, 1) + L"DataMode";
            if ((name == L"XVariable" || name == L"YVariable" || name == L"ZVariable")
                && go->findProperty(modeName, false) != nullptr && !go->isAuto(modeName)) {
                Error(L"Nelson:graphics:variableWithManualData",
                    L"%s cannot be set while %s is 'manual'.", name, modeName);
            }
            return;
        }
        if (emptyValue) {
            Error(L"Nelson:graphics:unknownTableVariable",
                L"Value must name variables of the source table.");
        }
        wstringVector names;
        if (isText(value) || value.isCell() || value.isStringArray()) {
            if (!collectNames(value, names)) {
                Error(L"Nelson:graphics:unknownTableVariable",
                    L"Value must name variables of the source table.");
            }
        } else if (isNumericOrLogical(value) && !value.isComplex()) {
            // variables given by their index
            for (double index : realValues(value)) {
                if (!(index >= 1 && index <= variables.size() && std::floor(index) == index)) {
                    Error(L"Nelson:graphics:unknownTableVariable",
                        L"Value must name variables of the source table.");
                }
            }
            return;
        } else {
            Error(L"Nelson:graphics:unknownTableVariable",
                L"Value must name variables of the source table.");
        }
        for (const std::wstring& name : names) {
            bool found = false;
            for (const std::string& variable : variables) {
                if (utf8_to_wstring(variable) == name) {
                    found = true;
                    break;
                }
            }
            if (!found) {
                Error(L"Nelson:graphics:unknownTableVariable",
                    L"Value must name variables of the source table.");
            }
        }
    }
    //=============================================================================
    bool
    hasFormatOperator(const std::wstring& text)
    {
        for (size_t k = 0; k + 1 < text.size(); ++k) {
            if (text[k] == L'%') {
                if (text[k + 1] == L'%') {
                    ++k;
                    continue;
                }
                return true;
            }
        }
        return false;
    }
    //=============================================================================
    // A date display format: date letters only (no time field), at least one.
    bool
    isDateFormat(const std::wstring& text)
    {
        bool dateField = false;
        bool quoted = false;
        for (wchar_t c : text) {
            if (c == L'\'') {
                quoted = !quoted;
                continue;
            }
            if (quoted || !std::iswalpha(c)) {
                continue;
            }
            if (std::wstring(L"yMdDeEQuGLWwg").find(c) == std::wstring::npos) {
                return false;
            }
            dateField = true;
        }
        return dateField;
    }
    //=============================================================================
    // 'fit', a nonnegative number, or a weight such as '2x'.
    bool
    isGridSize(const ArrayOf& item)
    {
        if (isNumericOrLogical(item) && !item.isLogical()) {
            std::vector<double> values = realValues(item);
            return values.size() == 1 && values[0] >= 0 && std::isfinite(values[0]);
        }
        if (!isText(item) || item.isEmpty()) {
            return false;
        }
        std::wstring text = item.asWideString();
        if (StringHelpers::iequals(text, L"fit")) {
            return true;
        }
        if (text.size() < 2 || (text.back() != L'x' && text.back() != L'X')) {
            return false;
        }
        std::wstring number = text.substr(0, text.size() - 1);
        wchar_t* end = nullptr;
        double weight = std::wcstod(number.c_str(), &end);
        return end != nullptr && *end == L'\0' && weight > 0 && std::isfinite(weight);
    }
    //=============================================================================
    void
    checkGridSizes(const ArrayOf& value)
    {
        bool valid = !value.isEmpty() && !value.isLogical();
        if (valid && value.isCell()) {
            const ArrayOf* items = static_cast<const ArrayOf*>(value.dataPointer());
            for (indexType k = 0; k < value.elementCount() && valid; ++k) {
                valid = isGridSize(items[k]);
            }
        } else if (valid && value.isNumeric() && !value.isComplex() && value.isVector()) {
            for (double size : realValues(value)) {
                valid = valid && size >= 0 && std::isfinite(size);
            }
        } else {
            valid = false;
        }
        if (!valid) {
            Error(L"Nelson:graphics:invalidGridSizes",
                L"Value must be a cell vector of 'fit', nonnegative numbers or weights such as "
                L"'1x'.");
        }
    }
    //=============================================================================
    void
    checkTableSelection(GraphicsObject* go, const ArrayOf& value)
    {
        if (value.isEmpty()) {
            return;
        }
        std::vector<double> indices = realValues(value);
        for (double index : indices) {
            if (!(index >= 1 && std::floor(index) == index)) {
                Error(L"Nelson:validators:mustBePositiveInteger", L"%s must be a positive integer.",
                    L"Value");
            }
        }
        ArrayOf data = currentValue(go, GO_DATA_PROPERTY_NAME_STR);
        indexType rows = data.isTable() ? data.tableHeight() : data.rows();
        indexType columns = data.isTable() ? data.tableWidth() : data.columns();
        std::wstring selectionType = currentValue(go, GO_SELECTION_TYPE_PROPERTY_NAME_STR).isEmpty()
            ? L"cell"
            : currentValue(go, GO_SELECTION_TYPE_PROPERTY_NAME_STR).asWideString();
        bool inside = true;
        if (selectionType == L"cell") {
            if (value.nDims() != 2 || value.columns() != 2) {
                Error(L"Nelson:graphics:invalidCellSelection",
                    L"Selection of cells must be an n-by-2 array of row and column indices.");
            }
            indexType n = value.rows();
            for (indexType k = 0; k < n; ++k) {
                inside = inside && indices[k] <= rows && indices[k + n] <= columns;
            }
        } else {
            indexType bound = selectionType == L"row" ? rows : columns;
            for (double index : indices) {
                inside = inside && index <= bound;
            }
        }
        if (!inside) {
            Error(L"Nelson:graphics:selectionOutOfData",
                L"Selection indices must lie within the table data.");
        }
    }
    //=============================================================================
    void
    checkCoordinateIndices(GraphicsObject* go, const ArrayOf& value)
    {
        ArrayOf data = currentValue(go, GO_DATA_PROPERTY_NAME_STR);
        indexType columns = data.isTable() ? data.tableWidth() : data.columns();
        bool valid = isNumericOrLogical(value) && !value.isLogical() && !value.isComplex()
            && !value.isEmpty() && value.isVector();
        if (valid) {
            for (double index : realValues(value)) {
                valid = valid && index >= 1 && index <= columns && std::floor(index) == index;
            }
        }
        if (!valid) {
            Error(L"Nelson:graphics:invalidCoordinateData",
                L"Value must be a vector of column indices of the data.");
        }
    }
    //=============================================================================
    void
    checkIcon(const ArrayOf& value)
    {
        if (value.isEmpty() && (isNumericOrLogical(value) || isText(value))) {
            return;
        }
        if (isText(value)) {
            std::wstring name = value.asWideString();
            if (listContains(L"info|success|warning|error", name, true)
                || FileSystemWrapper::Path::is_regular_file(name)) {
                return;
            }
        } else if (value.isNumeric() && !value.isComplex() && value.nDims() == 3
            && value.dimensionLength(2) == 3) {
            return;
        }
        Error(L"Nelson:graphics:invalidIcon",
            L"Icon must be an image file, a predefined icon name or an m-by-n-by-3 image.");
    }
    //=============================================================================
    // The icon of an axes toolbar button: 'none', a predefined icon, an image file, a
    // truecolor image, or an indexed image in the 64 colors of the default colormap.
    void
    checkToolbarIcon(const ArrayOf& value)
    {
        if (isText(value)) {
            std::wstring name = value.asWideString();
            if (listContains(
                    L"none|export|brush|datacursor|rotate|pan|zoomin|zoomout|restoreview|saveas|"
                    L"copyimage|copyvector",
                    name, true)
                || FileSystemWrapper::Path::is_regular_file(name)) {
                return;
            }
            Error(L"Nelson:graphics:iconFileNotFound", L"Icon file not found: %s.", name);
        }
        if (value.isNumeric() && !value.isComplex() && !value.isEmpty()) {
            if (value.nDims() == 3 && value.dimensionLength(2) == 3) {
                return;
            }
            if (value.is2D()) {
                const bool integer = value.isIntegerType();
                bool valid = true;
                for (double index : realValues(value)) {
                    valid = valid
                        && (integer ? index >= 0 && index <= 63 : index >= 1 && index <= 64);
                }
                if (valid) {
                    return;
                }
                Error(L"Nelson:graphics:invalidIndexedIcon",
                    L"An indexed icon takes values 1 to 64, or 0 to 63 for an integer type.");
            }
        }
        Error(L"Nelson:graphics:invalidIcon",
            L"Icon must be an image file, a predefined icon name or an m-by-n-by-3 image.");
    }
    //=============================================================================
    void
    checkDaysOfWeek(const ArrayOf& value)
    {
        if (value.isEmpty() && (isNumericOrLogical(value) || isText(value))) {
            return;
        }
        bool valid = true;
        if (value.isCell() || value.isStringArray() || isText(value)) {
            for (const std::wstring& day : value.asWideStringVector(false)) {
                valid = valid
                    && listContains(
                        L"Sunday|Monday|Tuesday|Wednesday|Thursday|Friday|Saturday", day, true);
            }
        } else if (value.isNumeric() && !value.isComplex() && value.isVector()) {
            for (double day : realValues(value)) {
                valid = valid && day >= 1 && day <= 7 && std::floor(day) == day;
            }
        } else {
            valid = false;
        }
        if (!valid) {
            Error(L"Nelson:graphics:invalidDaysOfWeek",
                L"Value must contain whole numbers from 1 to 7 or day names.");
        }
    }
    //=============================================================================
    bool
    isFloatMatrixOfSize(const ArrayOf& value, indexType rows, indexType columns)
    {
        return value.isNumeric() && !value.isComplex() && value.nDims() == 2 && value.rows() == rows
            && value.columns() == columns;
    }
    //=============================================================================
    void
    checkNumericFlags(const ArrayOf& value, uint32_t flags)
    {
        if ((flags & NO_LOGICAL) && value.isLogical()) {
            Error(L"Nelson:validators:mustBeNumeric", L"%s must be numeric.", L"Value");
        }
        if ((flags & NO_INTEGER_CLASS) && value.isIntegerType()) {
            Error(L"Nelson:validators:mustBeFloat", L"%s must be a float.", L"Value");
        }
        if ((flags & NO_COMPLEX) && value.isComplex()) {
            Error(L"Nelson:validators:mustBeReal", L"%s must be real.", L"Value");
        }
        if (!(flags & (NONNEGATIVE | POSITIVE | UNIT_INTERVAL | NO_NAN | WHOLE))) {
            return;
        }
        for (double v : realValues(value)) {
            if ((flags & NO_NAN) && std::isnan(v)) {
                Error(L"Nelson:validators:mustBeNonNan", L"%s must not be NaN.", L"Value");
            }
            if ((flags & WHOLE) && !(std::isfinite(v) && std::floor(v) == v)) {
                Error(L"Nelson:validators:mustBeInteger", L"%s must be an integer.", L"Value");
            }
            if ((flags & NONNEGATIVE) && v < 0) {
                Error(L"Nelson:validators:mustBeNonnegative", L"%s must be nonnegative.", L"Value");
            }
            if ((flags & POSITIVE) && v <= 0) {
                Error(L"Nelson:validators:mustBePositive", L"%s must be positive.", L"Value");
            }
            if ((flags & UNIT_INTERVAL) && (v < 0 || v > 1)) {
                Error(
                    L"Nelson:graphics:expectedUnitInterval", L"Value must be in the range [0 1].");
            }
        }
    }
    //=============================================================================
    void
    checkFlags(const ArrayOf& value, uint32_t flags)
    {
        const bool text = isText(value);
        if ((flags & NO_EMPTY_TEXT) && isEmptyCharacterArray(value)) {
            Error(L"Nelson:validators:mustBeNonempty", L"%s must be nonempty.", L"Value");
        }
        if ((flags & NO_NUMERIC_EMPTY) && value.isEmpty() && isNumericOrLogical(value)) {
            Error(L"Nelson:validators:mustBeNonempty", L"%s must be nonempty.", L"Value");
        }
        if ((flags & NON_EMPTY) && value.isEmpty()) {
            Error(L"Nelson:validators:mustBeNonempty", L"%s must be nonempty.", L"Value");
        }
        if ((flags & NO_FUNCTION) && value.isFunctionHandle()) {
            Error(L"Nelson:graphics:functionHandleNotExpected",
                L"Value must not be a function handle.");
        }
        if ((flags & NO_STRUCT) && value.isStruct()) {
            Error(L"Nelson:graphics:structNotExpected", L"Value must not be a structure.");
        }
        if ((flags & NO_CELL) && value.isCell()) {
            Error(L"Nelson:graphics:cellNotExpected", L"Value must not be a cell array.");
        }
        if ((flags & NO_NUMERIC) && isNumericOrLogical(value)) {
            Error(L"Nelson:validators:mustBeTextScalar",
                L"%s must be a character vector or string scalar.", L"Value");
        }
        if ((flags & MATRIX) && value.nDims() > 2) {
            Error(L"Nelson:validators:mustBeMatrix", L"%s must be a 2-D matrix.", L"Value");
        }
        if ((flags & NO_EMPTY_MATRIX) && value.isEmpty() && value.nDims() == 2 && value.rows() == 0
            && value.columns() == 0) {
            Error(L"Nelson:validators:mustBeVector", L"%s must be a vector.", L"Value");
        }
        if ((flags & VECTOR) && !value.isEmpty() && !value.isVector()) {
            Error(L"Nelson:validators:mustBeVector", L"%s must be a vector.", L"Value");
        }
        if (text && (flags & TEXT_OK)) {
            return;
        }
        if (flags & NUMERIC) {
            bool emptyTextAccepted = (flags & EMPTY_TEXT_OK) && isEmptyCharacterArray(value);
            if (!isNumericOrLogical(value) && !emptyTextAccepted) {
                Error(L"Nelson:validators:mustBeNumericOrLogical",
                    L"%s must be numeric or logical.", L"Value");
            }
            if (value.isComplex()) {
                Error(L"Nelson:validators:mustBeReal", L"%s must be real.", L"Value");
            }
        }
        if (isNumericOrLogical(value)) {
            checkNumericFlags(value, flags);
        }
    }
    //=============================================================================
    void
    checkRule(GraphicsObject* go, const ValueRule& rule, const ArrayOf& value)
    {
        checkFlags(value, rule.flags);
        switch (rule.check) {
        case Check::NONE:
            break;
        case Check::ENUMERATION: {
            if (!isText(value)) {
                if (rule.flags & TEXT_OK) {
                    return;
                }
                Error(L"Nelson:graphics:invalidEnumeration", L"Value must be one of: %s.",
                    joinChoices(rule.choices));
            }
            if (!listContains(rule.choices, value.asWideString(), true)) {
                Error(L"Nelson:graphics:invalidEnumeration", L"Value must be one of: %s.",
                    joinChoices(rule.choices));
            }
        } break;
        case Check::VARIABLE:
            checkVariableNames(go, rule.name, value, false);
            break;
        case Check::VARIABLE_STRICT:
            checkVariableNames(go, rule.name, value, true);
            break;
        case Check::SAME_COUNT_TEXT: {
            // the count is set by the first labels given
            indexType expected = currentValue(go, rule.name).elementCount();
            if (!isTextArray(value) || (expected != 0 && value.elementCount() != expected)) {
                Error(L"Nelson:graphics:expectedLabelCount",
                    L"Value must be a text array with as many elements as there are labels.");
            }
        } break;
        case Check::TEXT_ARRAY:
            if (!(value.isStringArray() || value.isCellArrayOfCharacterVectors())) {
                Error(L"Nelson:validators:mustBeTextArray",
                    L"%s must be a string array or cell array of character vectors.", L"Value");
            }
            break;
        case Check::CELL_OR_STRINGS:
            if (!isTextArray(value)) {
                Error(L"Nelson:validators:mustBeTextArray",
                    L"%s must be a string array or cell array of character vectors.", L"Value");
            }
            break;
        case Check::FUNCTION_HANDLE:
            if (!value.isFunctionHandle()) {
                Error(L"Nelson:graphics:functionHandleExpected", L"%s must be a function handle.",
                    L"Value");
            }
            break;
        case Check::FORMAT_OPERATOR:
            if (value.isFunctionHandle() && std::wstring(rule.name) == L"LabelFormat") {
                return;
            }
            if (!isText(value) || !hasFormatOperator(value.asWideString())) {
                Error(L"Nelson:graphics:expectedFormatOperator",
                    L"Value must be text with a formatting operator, such as '%d'.");
            }
            break;
        case Check::DATE_FORMAT:
            if (!isText(value) || !isDateFormat(value.asWideString())) {
                Error(L"Nelson:graphics:invalidDateFormat",
                    L"Value must be a date format, such as 'dd-MMM-uuuu'.");
            }
            break;
        case Check::GRID_SIZES:
            checkGridSizes(value);
            break;
        case Check::MATRIX_4X4:
            if (!isFloatMatrixOfSize(value, 4, 4)) {
                Error(L"Nelson:graphics:expectedMatrix4x4",
                    L"Value must be a 4-by-4 numeric matrix.");
            }
            break;
        case Check::POINTER_SHAPE: {
            bool valid = isFloatMatrixOfSize(value, 16, 16) || isFloatMatrixOfSize(value, 32, 32);
            if (valid) {
                for (double v : realValues(value)) {
                    valid = valid && (v == 1 || v == 2 || std::isnan(v));
                }
            }
            if (!valid) {
                Error(L"Nelson:graphics:invalidPointerShape",
                    L"Value must be a 16-by-16 or 32-by-32 array of 1, 2 and NaN values.");
            }
        } break;
        case Check::POINTER_HOT_SPOT: {
            // [row column] of the pixel at the pointer, in a 32-by-32 shape at most
            bool valid = isFloatMatrixOfSize(value, 1, 2);
            if (valid) {
                for (double v : realValues(value)) {
                    valid = valid && v >= 1 && v <= 32;
                }
            }
            if (!valid) {
                Error(L"Nelson:graphics:invalidPointerHotSpot",
                    L"Value must be a 1-by-2 vector with both values in the range [1 32].");
            }
        } break;
        case Check::COLOR_COLUMNS:
            if (!value.isEmpty()
                && (value.nDims() != 2 || (value.columns() != 1 && value.columns() != 3))) {
                Error(L"Nelson:graphics:invalidColorColumns",
                    L"Value must have one column of indices or three columns of colors.");
            }
            break;
        case Check::ALPHA_COLUMN:
            if (!value.isEmpty() && (value.nDims() != 2 || value.columns() != 1)) {
                Error(L"Nelson:validators:mustBeColumn", L"%s must be a column vector.", L"Value");
            }
            break;
        case Check::LIMIT_PAIRS: {
            if (value.isEmpty()) {
                return;
            }
            bool valid = value.nDims() == 2 && value.columns() == 2;
            if (valid) {
                std::vector<double> limits = realValues(value);
                indexType n = value.rows();
                for (indexType k = 0; k < n; ++k) {
                    valid = valid && limits[k] < limits[k + n];
                }
            }
            if (!valid) {
                Error(L"Nelson:graphics:invalidLimitPairs",
                    L"Value must be an n-by-2 array whose first column is below the second.");
            }
        } break;
        case Check::SCALE_COLORS: {
            if (value.isEmpty() && (isNumericOrLogical(value) || isText(value))) {
                return;
            }
            bool valid = false;
            if (value.isNumeric() && !value.isComplex()) {
                valid = value.nDims() == 2 && value.columns() == 3;
            } else if (value.isCell() || value.isStringArray()) {
                valid = value.isCell() ? value.isCellArrayOfCharacterVectors() : true;
            }
            if (!valid) {
                Error(L"Nelson:graphics:invalidScaleColors",
                    L"Value must be an n-by-3 array of colors or an array of color names.");
            }
        } break;
        case Check::NORMALS:
            if (!value.isEmpty() && (value.nDims() != 3 || value.dimensionLength(2) != 3)) {
                Error(L"Nelson:graphics:invalidNormals", L"Value must be an m-by-n-by-3 array.");
            }
            break;
        case Check::TABLE_SELECTION:
            checkTableSelection(go, value);
            break;
        case Check::DAYS_OF_WEEK:
            checkDaysOfWeek(value);
            break;
        case Check::DATETIME: {
            bool valid = (value.isEmpty() && value.isNumeric())
                || (value.isClassType() && value.classType() == "datetime");
            if (!valid) {
                Error(L"Nelson:graphics:expectedDatetime", L"Value must be a datetime array.");
            }
        } break;
        case Check::LOGICAL_ONLY:
            if (!value.isLogical()
                && !(value.isEmpty() && (isNumericOrLogical(value) || isText(value)))) {
                Error(L"Nelson:validators:mustBeLogical", L"%s must be logical.", L"Value");
            }
            break;
        case Check::COLUMN_FORMAT: {
            if (value.isEmpty() && (isNumericOrLogical(value) || isText(value))) {
                return;
            }
            bool valid = value.isCell();
            if (valid) {
                const ArrayOf* items = static_cast<const ArrayOf*>(value.dataPointer());
                for (indexType k = 0; k < value.elementCount() && valid; ++k) {
                    const ArrayOf& item = items[k];
                    valid = isText(item) || item.isCell()
                        || (item.isEmpty() && isNumericOrLogical(item));
                }
            }
            if (!valid) {
                Error(L"Nelson:graphics:invalidColumnFormat",
                    L"Value must be a cell array of formats.");
            }
        } break;
        case Check::GRAPHICS_OBJECT:
            if (!value.isGraphicsObject() || value.isEmpty()) {
                Error(L"Nelson:graphics:expectedGraphicsObject", L"Expected graphics object.");
            }
            break;
        case Check::OBJECT_ARRAY:
            if (value.isEmpty() || !(value.isClassType() || value.isHandle())) {
                Error(L"Nelson:graphics:invalidPropertyObject",
                    L"Value must be an array of property objects.");
            }
            break;
        case Check::OBJECT_OR_STRUCT:
            if (!(value.isStruct() || value.isClassType() || value.isHandle())) {
                Error(L"Nelson:graphics:invalidPropertyObject",
                    L"Value must be an array of property objects.");
            }
            break;
        case Check::INTERACTIONS: {
            const bool objects = value.isClassType() && value.classType() == "AxesInteraction"
                && (value.isVector() || value.isEmpty());
            if (!((value.isEmpty() && value.isNumeric()) || objects)) {
                Error(L"Nelson:graphics:invalidInteractions",
                    L"Value must be an array of interaction objects.");
            }
            std::vector<std::wstring> kinds = interactionKinds(value);
            if (kinds.size() > 1
                && std::find(kinds.begin(), kinds.end(), L"default") != kinds.end()) {
                Error(L"Nelson:graphics:invalidInteractions",
                    L"Value must be an array of interaction objects.");
            }
            std::sort(kinds.begin(), kinds.end());
            if (std::adjacent_find(kinds.begin(), kinds.end()) != kinds.end()) {
                Error(L"Nelson:graphics:duplicateInteractions", L"Interactions must not repeat.");
            }
        } break;
        case Check::ICON:
            checkIcon(value);
            break;
        case Check::TOOLBAR_ICON:
            checkToolbarIcon(value);
            break;
        case Check::ONE_CHARACTER:
            if (!isText(value) || value.asWideString().size() != 1) {
                Error(L"Nelson:graphics:expectedCharacter", L"Value must be one character.");
            }
            break;
        case Check::AT_MOST_ONE_CHARACTER:
            if (!isText(value) || value.asWideString().size() > 1) {
                Error(L"Nelson:graphics:expectedCharacter", L"Value must be one character.");
            }
            break;
        case Check::GROUP_DATA:
            if (value.isCharacterArray() || value.isFunctionHandle() || value.isStruct()
                || (value.isCell() && !value.isCellArrayOfCharacterVectors())) {
                Error(L"Nelson:graphics:invalidGroupValues",
                    L"Value must be a vector of numbers, categories or text.");
            }
            break;
        case Check::LINE_STYLES: {
            bool valid
                = (isText(value) || value.isStringArray() || value.isCellArrayOfCharacterVectors())
                && !value.isEmpty();
            if (valid) {
                for (const std::wstring& style : value.asWideStringVector(false)) {
                    valid = valid && listContains(L"-|--|:|-.|none", style, false);
                }
            }
            if (!valid) {
                Error(L"Nelson:graphics:invalidLineStyle",
                    L"Value must be '-', '--', ':', '-.' or 'none', or an array of them.");
            }
        } break;
        case Check::COORDINATE_INDICES:
            checkCoordinateIndices(go, value);
            break;
        case Check::CATEGORICAL_TICKS:
            if (isNumericOrLogical(value) && !value.isEmpty()) {
                Error(L"Nelson:graphics:expectedCategories", L"Value must be categories or text.");
            }
            break;
        case Check::ANGLE:
            for (double angle : realValues(value)) {
                if (!std::isfinite(angle * 3.141592653589793)) {
                    Error(L"Nelson:validators:mustBeFinite", L"%s must be finite.", L"Value");
                }
            }
            break;
        case Check::SERIES_INDEX:
            if (isText(value)) {
                if (!StringHelpers::iequals(value.asWideString(), L"none")) {
                    Error(L"Nelson:graphics:invalidSeriesIndex",
                        L"Value must be a whole number from 0 below 2147483647, or 'none'.");
                }
                return;
            }
            for (double index : realValues(value)) {
                if (!(index >= 0 && index < 2147483647. && std::floor(index) == index)) {
                    Error(L"Nelson:graphics:invalidSeriesIndex",
                        L"Value must be a whole number from 0 below 2147483647, or 'none'.");
                }
            }
            break;
        case Check::CHILDREN: {
            // Children only reorders: '', [] or {} cannot take the children away, and an object
            // that never has children takes none.
            if (value.isGraphicsObject()) {
                const bool childless = go->isType(GO_PROPERTY_VALUE_BAR_STR)
                    || go->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)
                    || go->isType(GO_PROPERTY_VALUE_STEM_STR)
                    || go->isType(GO_PROPERTY_VALUE_LIGHT_STR);
                if (childless && !value.isEmpty()) {
                    Error(L"Nelson:graphics:invalidChildren",
                        L"Children can only be set to a reordering of the current children.");
                }
                break;
            }
            const bool emptyList
                = value.isEmpty() && (isNumericOrLogical(value) || isText(value) || value.isCell());
            if (!emptyList) {
                Error(
                    L"Nelson:graphics:invalidChildrenType", L"Children must be graphics objects.");
            }
            if (!currentValue(go, GO_CHILDREN_PROPERTY_NAME_STR).isEmpty()) {
                Error(L"Nelson:graphics:invalidChildren",
                    L"Children can only be set to a reordering of the current children.");
            }
        } break;
        }
    }
    //=============================================================================
} // namespace
//=============================================================================
void
checkPropertyValueRules(GraphicsObject* go, const std::wstring& name, const ArrayOf& value)
{
    const RuleIndex& index = ruleIndex();
    auto found = index.find(name);
    if (found == index.end()) {
        return;
    }
    std::wstring type;
    bool typeRead = false;
    for (const ValueRule* rule : found->second) {
        if (rule->types != nullptr) {
            if (!typeRead) {
                type = go->findStringProperty(GO_TYPE_PROPERTY_NAME_STR);
                typeRead = true;
            }
            if (!listContains(rule->types, type, false)) {
                continue;
            }
        }
        checkRule(go, *rule, value);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
