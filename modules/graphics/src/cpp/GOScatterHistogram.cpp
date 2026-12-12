//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOScatterHistogram.hpp"
#include "GOChartDecorators.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "GOUnitsProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPositionHelpers.hpp"
#include "GOFigure.hpp"
#include "GOAxis.hpp"
#include "SizeChangedDispatcher.hpp"
#include <algorithm>
#include <cmath>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=========================================================================
    // MarkerStyle and LineStyle: one style per group, reported as a string array.
    // The first style is the one of a chart without groups.
    class StyleListProperty : public GOStringProperty
    {
        wstringVector _values;
        bool _lineStyle;

    public:
        explicit StyleListProperty(bool lineStyle) : _lineStyle(lineStyle) { }
        ArrayOf
        get() override
        {
            return ArrayOf::stringArray(_values, Dimensions(1, _values.size()));
        }
        void
        set(ArrayOf value) override
        {
            if (!value.isCharacterArray() && !value.isStringArray()
                && !value.isCellArrayOfCharacterVectors()) {
                Error(L"Nelson:graphics:textValueExpected", L"Text value expected.");
            }
            wstringVector values = value.isCharacterArray() ? wstringVector { value.asWideString() }
                                                            : value.asWideStringVector(false);
            if (values.empty()) {
                Error(L"Nelson:graphics:textValueExpected", L"Text value expected.");
            }
            if (_lineStyle) {
                // each style is checked as a line style
                GOLineStyleProperty check;
                for (auto& style : values) {
                    check.set(ArrayOf::characterArray(style));
                    style = check.data();
                }
            }
            GOGenericProperty::set(value);
            _values = values;
            _data = _values[0];
        }
        std::wstring
        toWideString() override
        {
            return _data;
        }
    };
    //=========================================================================
    // BinWidths: a 2-by-1 vector, or 2-by-n with one column per group; a scalar
    // gives the same width to both histograms.
    class BinWidthsProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf value) override
        {
            if (!value.isNumeric() || value.isComplex() || value.isEmpty() || value.isSparse()) {
                binWidthsError();
            }
            ArrayOf widths(value);
            widths.promoteType(NLS_DOUBLE);
            std::vector<double> data = widths.asDoubleVector();
            for (double width : data) {
                if (!std::isfinite(width) || width <= 0) {
                    binWidthsError();
                }
            }
            Dimensions dims = widths.dimensions();
            if (data.size() == 1) {
                double* both = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, 2));
                both[0] = both[1] = data[0];
                widths = ArrayOf(NLS_DOUBLE, Dimensions(2, 1), both);
            } else if (!dims.is2D() || dims.rows() != 2) {
                binWidthsError();
            }
            GOArrayOfProperty::set(widths);
        }

    private:
        static void
        binWidthsError()
        {
            Error(L"Nelson:scatterhistogram:invalidBinWidthsShape",
                L"BinWidths expected as a positive scalar, a 2-by-1 vector or a 2-by-n matrix.");
        }
    };
    //=========================================================================
} // namespace
//=============================================================================
static GraphicsObject*
graphicsChild(int64 handle)
{
    if (handle < HANDLE_OFFSET_OBJECT) {
        return nullptr;
    }
    return findGraphicsObject(handle, false);
}
//=============================================================================
static std::vector<int64>
childrenOf(GraphicsObject* object)
{
    if (!object) {
        return {};
    }
    GOGObjectsProperty* children = dynamic_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return {};
    }
    return children->data();
}
//=============================================================================
static void
setPropertyIfPresent(GraphicsObject* object, const std::wstring& name, const ArrayOf& value)
{
    if (!object) {
        return;
    }
    GOGenericProperty* property = object->findProperty(name, false);
    if (property) {
        property->set(value);
    }
}
//=============================================================================
static ArrayOf
scalarDouble(double value)
{
    return ArrayOf::doubleScalar(value);
}
//=============================================================================
static double
histogramNumBinsValue(const ArrayOf& value, bool yHistogram)
{
    if (!value.isNumeric() || value.elementCount() == 0) {
        return 10.;
    }
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    std::vector<double> values = asDouble.asDoubleVector();
    if (values.empty()) {
        return 10.;
    }
    size_t index = yHistogram && values.size() > 1 ? 1 : 0;
    return values[index];
}
//=============================================================================
static void
syncAxisLimits(GraphicsObject* axis, const std::wstring& axisProperty, const ArrayOf& value)
{
    setPropertyIfPresent(axis, axisProperty, value);
    // the new limits recompute the automatic ticks
    if (axis) {
        axis->updateState();
    }
}
//=============================================================================
static void
syncScatterChild(GraphicsObject* scatter, GOScatterHistogram* chart)
{
    if (!scatter || !scatter->isType(GO_PROPERTY_VALUE_SCATTER_STR)) {
        return;
    }
    ArrayOf color = chart->findProperty(GO_COLOR_PROPERTY_NAME_STR)->get();
    setPropertyIfPresent(scatter, GO_C_DATA_PROPERTY_NAME_STR, color);
    setPropertyIfPresent(scatter, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, color);
    if (chart->stringCheck(GO_MARKER_FILLED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        setPropertyIfPresent(scatter, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR,
            ArrayOf::characterArray(GO_PROPERTY_VALUE_FLAT_STR));
    } else {
        setPropertyIfPresent(scatter, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR,
            ArrayOf::characterArray(GO_PROPERTY_VALUE_NONE_STR));
    }
    setPropertyIfPresent(scatter, GO_MARKER_PROPERTY_NAME_STR,
        ArrayOf::characterArray(chart->findStringProperty(GO_MARKER_STYLE_PROPERTY_NAME_STR)));
    setPropertyIfPresent(scatter, GO_SIZE_DATA_PROPERTY_NAME_STR,
        chart->findProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR)->get());
    ArrayOf alpha = chart->findProperty(GO_MARKER_ALPHA_PROPERTY_NAME_STR)->get();
    setPropertyIfPresent(scatter, GO_MARKER_EDGE_ALPHA_PROPERTY_NAME_STR, alpha);
    setPropertyIfPresent(scatter, GO_MARKER_FACE_ALPHA_PROPERTY_NAME_STR, alpha);
    scatter->updateState();
}
//=============================================================================
static ArrayOf
histogramBarEdgeColor()
{
    double* data = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, 3));
    data[0] = data[1] = data[2] = 0.129;
    return ArrayOf(NLS_DOUBLE, Dimensions(1, 3), data);
}
//=============================================================================
static void
syncHistogramChild(GraphicsObject* histogram, GOScatterHistogram* chart, bool yHistogram)
{
    if (!histogram || !histogram->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)) {
        return;
    }
    ArrayOf numBins = chart->findProperty(GO_NUM_BINS_PROPERTY_NAME_STR)->get();
    double wantedBins = histogramNumBinsValue(numBins, yHistogram);
    // the same bin count keeps the edges chosen by the automatic binning
    GOGenericProperty* currentBins = histogram->findProperty(GO_NUM_BINS_PROPERTY_NAME_STR, false);
    bool sameBins = false;
    if (currentBins) {
        ArrayOf current = currentBins->get();
        if (current.isNumeric() && current.isScalar()) {
            current.promoteType(NLS_DOUBLE);
            std::vector<double> values = current.asDoubleVector();
            sameBins = values.size() == 1 && values[0] == wantedBins;
        }
    }
    if (!sameBins) {
        setPropertyIfPresent(histogram, GO_NUM_BINS_PROPERTY_NAME_STR, scalarDouble(wantedBins));
    }
    std::wstring style = chart->findStringProperty(GO_HISTOGRAM_DISPLAY_STYLE_PROPERTY_NAME_STR);
    if (style == L"bar" || style == L"stairs") {
        setPropertyIfPresent(
            histogram, GO_DISPLAY_STYLE_PROPERTY_NAME_STR, ArrayOf::characterArray(style));
    }
    ArrayOf color = chart->findProperty(GO_COLOR_PROPERTY_NAME_STR)->get();
    if (style == L"bar") {
        // bars are filled with the series colour and outlined in dark grey
        setPropertyIfPresent(histogram, GO_FACE_COLOR_PROPERTY_NAME_STR, color);
        setPropertyIfPresent(histogram, GO_EDGE_COLOR_PROPERTY_NAME_STR, histogramBarEdgeColor());
    } else {
        setPropertyIfPresent(histogram, GO_EDGE_COLOR_PROPERTY_NAME_STR, color);
    }
    setPropertyIfPresent(histogram, GO_LINE_STYLE_PROPERTY_NAME_STR,
        ArrayOf::characterArray(chart->findStringProperty(GO_LINE_STYLE_PROPERTY_NAME_STR)));
    setPropertyIfPresent(histogram, GO_LINE_WIDTH_PROPERTY_NAME_STR,
        chart->findProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR)->get());
    histogram->updateState();
}
//=============================================================================
static ArrayOf
twoElementColumnVector(double first, double second)
{
    double* data = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, 2));
    data[0] = first;
    data[1] = second;
    return ArrayOf(NLS_DOUBLE, Dimensions(2, 1), data);
}
//=============================================================================
GOScatterHistogram::GOScatterHistogram() : GOGroup()
{
    registerProperty(new GOSourceTableProperty, GO_SOURCE_TABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_X_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_Y_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_GROUP_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_X_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_Y_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_GROUP_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_X_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_Y_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_NUM_BINS_PROPERTY_NAME_STR);
    registerProperty(new BinWidthsProperty, GO_BIN_WIDTHS_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_SCATTER_PLOT_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_X_HISTOGRAM_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_Y_HISTOGRAM_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_HISTOGRAM_DISPLAY_STYLE_PROPERTY_NAME_STR);
    // LegendVisible and MarkerFilled report a plain 'on'/'off' char
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_OFF_STR, GO_PROPERTY_VALUE_ON_STR }),
        GO_LEGEND_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new StyleListProperty(true), GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new StyleListProperty(false), GO_MARKER_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_MARKER_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(std::vector<std::wstring> {
                         GO_PROPERTY_VALUE_OFF_STR, GO_PROPERTY_VALUE_ON_STR }),
        GO_MARKER_FILLED_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_MARKER_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_SCATTER_PLOT_PROPORTION_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_X_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_Y_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_LEGEND_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_OUTER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_INNER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);
    sortProperties();
    // get lists neither the interaction nor the identification properties of a chart
    for (const wchar_t* name :
        { GO_ANNOTATION_PROPERTY_NAME_STR, GO_BEING_DELETED_PROPERTY_NAME_STR,
            GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR,
            GO_CHILDREN_PROPERTY_NAME_STR, GO_CONTEXT_MENU_PROPERTY_NAME_STR,
            GO_CREATE_FCN_PROPERTY_NAME_STR, GO_DELETE_FCN_PROPERTY_NAME_STR,
            GO_DISPLAY_NAME_PROPERTY_NAME_STR, GO_HIT_TEST_PROPERTY_NAME_STR,
            GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PICKABLE_PARTS_PROPERTY_NAME_STR,
            GO_SELECTED_PROPERTY_NAME_STR, GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR,
            GO_TAG_PROPERTY_NAME_STR, GO_TYPE_PROPERTY_NAME_STR, GO_USER_DATA_PROPERTY_NAME_STR }) {
        setPropertyVisible(name, false);
    }

    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    findProperty(GO_SOURCE_TABLE_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_X_VARIABLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(std::wstring()));
    findProperty(GO_Y_VARIABLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(std::wstring()));
    findProperty(GO_GROUP_VARIABLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(std::wstring()));
    findProperty(GO_X_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_Y_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_GROUP_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 0.066, 0.443, 0.745);
    setTwoVectorDefault(GO_X_LIMITS_PROPERTY_NAME_STR, 0, 1);
    setTwoVectorDefault(GO_Y_LIMITS_PROPERTY_NAME_STR, 0, 1);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, L"Helvetica");
    findProperty(GO_NUM_BINS_PROPERTY_NAME_STR)->set(twoElementColumnVector(10, 10));
    findProperty(GO_BIN_WIDTHS_PROPERTY_NAME_STR)->set(twoElementColumnVector(1, 1));
    setStringDefault(GO_SCATTER_PLOT_LOCATION_PROPERTY_NAME_STR, L"SouthWest");
    setStringDefault(GO_X_HISTOGRAM_DIRECTION_PROPERTY_NAME_STR, L"up");
    setStringDefault(GO_Y_HISTOGRAM_DIRECTION_PROPERTY_NAME_STR, L"left");
    setStringDefault(GO_HISTOGRAM_DISPLAY_STYLE_PROPERTY_NAME_STR, L"stairs");
    setRestrictedStringDefault(GO_LEGEND_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    findProperty(GO_LINE_STYLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"-"));
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    findProperty(GO_MARKER_STYLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"o"));
    setScalarDoubleDefault(GO_MARKER_SIZE_PROPERTY_NAME_STR, 36);
    setRestrictedStringDefault(GO_MARKER_FILLED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setScalarDoubleDefault(GO_MARKER_ALPHA_PROPERTY_NAME_STR, 1);
    setScalarDoubleDefault(GO_SCATTER_PLOT_PROPORTION_PROPERTY_NAME_STR, 0.75);
    setStringDefault(GO_TITLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_X_LABEL_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_Y_LABEL_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_LEGEND_TITLE_PROPERTY_NAME_STR, L"");
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, 0, 0, 1, 1);
    setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setStringDefault(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR);
    clearAllChanged();
}
//=============================================================================
std::wstring
GOScatterHistogram::getType()
{
    return GO_PROPERTY_VALUE_SCATTER_HISTOGRAM_STR;
}
//=============================================================================
// FontSize of a chart not given one, before it follows the size of the figure
static constexpr double SCATTER_HISTOGRAM_FONT_SIZE = 10.0;
//=============================================================================
void
GOScatterHistogram::updateState()
{
    syncChartPositionUnits(this);
    GOGroup::updateState();
    // a FontSize given to the chart holds; else it follows the size of the figure as the
    // font of an axes does
    if (hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        m_fontSizeManual = true;
    }
    GOFigure* figure = getParentFigure();
    std::vector<double> outer = findVectorDoubleProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    if (!m_fontSizeManual && figure && outer.size() == 4
        && stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR)) {
        const double fontPoints = GOAxis::autoFontSizeForOuterBox(SCATTER_HISTOGRAM_FONT_SIZE,
            outer[2] * figure->getLayoutWidth(), outer[3] * figure->getLayoutHeight());
        if (fontPoints > 0.) {
            setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontPoints);
        }
    }
    // laid out for a new figure size, a drawn chart places its axes again
    if (figure) {
        const int width = figure->getLayoutWidth();
        const int height = figure->getLayoutHeight();
        const bool resized = m_layoutFigureWidth > 0 && m_layoutFigureHeight > 0
            && (width != m_layoutFigureWidth || height != m_layoutFigureHeight);
        m_layoutFigureWidth = width;
        m_layoutFigureHeight = height;
        if (resized && !findProperty(GO_USER_DATA_PROPERTY_NAME_STR)->get().isEmpty()) {
            queueChartRelayout(this);
        }
    }
    bool scatterPropertiesChanged = hasChanged(GO_COLOR_PROPERTY_NAME_STR)
        || hasChanged(GO_MARKER_STYLE_PROPERTY_NAME_STR)
        || hasChanged(GO_MARKER_SIZE_PROPERTY_NAME_STR)
        || hasChanged(GO_MARKER_FILLED_PROPERTY_NAME_STR)
        || hasChanged(GO_MARKER_ALPHA_PROPERTY_NAME_STR);
    bool histogramPropertiesChanged = hasChanged(GO_COLOR_PROPERTY_NAME_STR)
        || hasChanged(GO_NUM_BINS_PROPERTY_NAME_STR)
        || hasChanged(GO_HISTOGRAM_DISPLAY_STYLE_PROPERTY_NAME_STR)
        || hasChanged(GO_LINE_STYLE_PROPERTY_NAME_STR)
        || hasChanged(GO_LINE_WIDTH_PROPERTY_NAME_STR);
    std::vector<int64> chartChildren = childrenOf(this);
    if (chartChildren.size() < 3) {
        return;
    }
    GraphicsObject* scatterAxis = graphicsChild(chartChildren[0]);
    GraphicsObject* xHistogramAxis = graphicsChild(chartChildren[1]);
    GraphicsObject* yHistogramAxis = graphicsChild(chartChildren[2]);
    if (hasChanged(GO_X_LIMITS_PROPERTY_NAME_STR)) {
        ArrayOf xLimits = findProperty(GO_X_LIMITS_PROPERTY_NAME_STR)->get();
        syncAxisLimits(scatterAxis, GO_X_LIM_PROPERTY_NAME_STR, xLimits);
        syncAxisLimits(xHistogramAxis, GO_X_LIM_PROPERTY_NAME_STR, xLimits);
    }
    if (hasChanged(GO_Y_LIMITS_PROPERTY_NAME_STR)) {
        ArrayOf yLimits = findProperty(GO_Y_LIMITS_PROPERTY_NAME_STR)->get();
        syncAxisLimits(scatterAxis, GO_Y_LIM_PROPERTY_NAME_STR, yLimits);
        syncAxisLimits(yHistogramAxis, GO_Y_LIM_PROPERTY_NAME_STR, yLimits);
    }
    if (scatterPropertiesChanged) {
        for (int64 childHandle : childrenOf(scatterAxis)) {
            syncScatterChild(graphicsChild(childHandle), this);
        }
    }
    if (histogramPropertiesChanged) {
        for (int64 childHandle : childrenOf(xHistogramAxis)) {
            syncHistogramChild(graphicsChild(childHandle), this, false);
        }
        for (int64 childHandle : childrenOf(yHistogramAxis)) {
            syncHistogramChild(graphicsChild(childHandle), this, true);
        }
    }
    clearChanged({ GO_COLOR_PROPERTY_NAME_STR, GO_MARKER_STYLE_PROPERTY_NAME_STR,
        GO_MARKER_SIZE_PROPERTY_NAME_STR, GO_MARKER_FILLED_PROPERTY_NAME_STR,
        GO_MARKER_ALPHA_PROPERTY_NAME_STR, GO_NUM_BINS_PROPERTY_NAME_STR,
        GO_HISTOGRAM_DISPLAY_STYLE_PROPERTY_NAME_STR, GO_LINE_STYLE_PROPERTY_NAME_STR,
        GO_LINE_WIDTH_PROPERTY_NAME_STR, GO_X_LIMITS_PROPERTY_NAME_STR,
        GO_Y_LIMITS_PROPERTY_NAME_STR });
}
//=============================================================================
} // namespace Nelson
//=============================================================================
