//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "GOParallelPlot.hpp"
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
#include "GOVariableProperty.hpp"
#include "GOStringVectorProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GOPositionHelpers.hpp"
#include "GOAxis.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "SizeChangedDispatcher.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
GOParallelPlot::GOParallelPlot() : GOGroup()
{
    registerProperty(new GOSourceTableProperty, GO_SOURCE_TABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COORDINATE_VARIABLES_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_GROUP_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_GROUP_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COORDINATE_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_DATA_NORMALIZATION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    // LineStyle/MarkerStyle report as a string scalar, not a char array.
    registerProperty(new GOStringVectorProperty(false, true), GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_LINE_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOStringVectorProperty(false, true), GO_MARKER_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_MARKER_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_JITTER_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_LEGEND_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_COORDINATE_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_DATA_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_LEGEND_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_OUTER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_INNER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);
    // read by the drawing code: the ruler height and font the coordinate ticks are chosen for
    registerProperty(
        new GOTwoVectorProperty, GO_COORDINATE_RULER_LENGTH_PROPERTY_NAME_STR, false, false);
    // written by the drawing code: the width in pixels of the legend beside the chart
    registerProperty(new GOScalarProperty, GO_LEGEND_ROOM_PROPERTY_NAME_STR, true, false);
    sortProperties();

    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    findProperty(GO_SOURCE_TABLE_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_COORDINATE_VARIABLES_PROPERTY_NAME_STR)
        ->set(ArrayOf::emptyCell(Dimensions(0, 0)));
    setStringDefault(GO_GROUP_VARIABLE_PROPERTY_NAME_STR, L"");
    findProperty(GO_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_GROUP_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_COORDINATE_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 0.066, 0.443, 0.745);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10);
    setStringDefault(GO_DATA_NORMALIZATION_PROPERTY_NAME_STR, L"range");
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    findProperty(GO_LINE_STYLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"-"));
    setScalarDoubleDefault(GO_LINE_ALPHA_PROPERTY_NAME_STR, 0.7);
    findProperty(GO_MARKER_STYLE_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(L"none"));
    setScalarDoubleDefault(GO_MARKER_SIZE_PROPERTY_NAME_STR, 6);
    setScalarDoubleDefault(GO_JITTER_PROPERTY_NAME_STR, 0.1);
    setScalarDoubleDefault(GO_LEGEND_ROOM_PROPERTY_NAME_STR, 0);
    setStringDefault(GO_LEGEND_TITLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_COORDINATE_LABEL_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_DATA_LABEL_PROPERTY_NAME_STR, L"");
    setRestrictedStringDefault(GO_LEGEND_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setStringDefault(GO_TITLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, 0, 0, 1, 1);
    setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setStringDefault(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR);
    clearAllChanged();
}
//=============================================================================
// FontSize of a chart not given one, before it follows the size of the figure
static constexpr double PARALLEL_PLOT_FACTORY_FONT_SIZE = 10.0;
//=============================================================================
std::wstring
GOParallelPlot::getType()
{
    return GO_PROPERTY_VALUE_PARALLEL_PLOT_STR;
}
//=============================================================================
void
GOParallelPlot::updateState()
{
    syncChartPositionUnits(this, false);
    syncLegendVisibility();
    syncCoordinateTickLabels();
    // the chart is drawn in the axes holding it
    // a FontSize given to the chart holds; else its decorations follow the size of the
    // figure as the font of an axes does
    if (hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        m_fontSizeManual = true;
    }
    double fontPoints = findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    // the rulers choose their ticks with the font that follows the figure, whatever the
    // FontSize given to the chart
    double rulerFontPoints = fontPoints;
    GOFigure* figure = getParentFigure();
    std::vector<double> outer = findVectorDoubleProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    if (figure && outer.size() == 4
        && stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR)) {
        const double autoPoints = GOAxis::autoFontSizeForOuterBox(PARALLEL_PLOT_FACTORY_FONT_SIZE,
            outer[2] * figure->getLayoutWidth(), outer[3] * figure->getLayoutHeight());
        if (autoPoints > 0.) {
            rulerFontPoints = autoPoints;
            if (!m_fontSizeManual) {
                fontPoints = autoPoints;
                setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontPoints);
            }
        }
    }
    syncLegendFontSize(fontPoints);
    // a new font or text lays the chart again
    const bool decorationsChanged = hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)
        || hasChanged(GO_TITLE_PROPERTY_NAME_STR)
        || hasChanged(GO_COORDINATE_LABEL_PROPERTY_NAME_STR)
        || hasChanged(GO_LEGEND_ROOM_PROPERTY_NAME_STR);
    // the legend stands 16 points in from the right of the outer box, 8 points beside the box
    const double legendPixels = findScalarDoubleProperty(GO_LEGEND_ROOM_PROPERTY_NAME_STR);
    const double rightRoom = legendPixels > 0. ? legendPixels + 24. * 96. / 72. : 0.;
    const int laidWidth = m_layoutFigureWidth;
    const int laidHeight = m_layoutFigureHeight;
    layoutHostedChartPosition(this, getParentAxis(), m_layoutFigureWidth, m_layoutFigureHeight,
        fontPoints, decorationsChanged, rightRoom);
    // laid out for a new figure size, a drawn chart draws its rulers and texts again
    if (laidWidth > 0 && laidHeight > 0
        && (laidWidth != m_layoutFigureWidth || laidHeight != m_layoutFigureHeight)
        && !findProperty(GO_USER_DATA_PROPERTY_NAME_STR)->get().isEmpty()) {
        queueChartRelayout(this);
    }
    setTwoVectorDefault(GO_COORDINATE_RULER_LENGTH_PROPERTY_NAME_STR,
        hostedChartRulerLength(this, getParentAxis(), rulerFontPoints), rulerFontPoints);
    syncChartPositionUnits(this);
    GOGroup::updateState();
}
//=============================================================================
void
GOParallelPlot::syncCoordinateTickLabels()
{
    // new columns of a numeric matrix, without labels of their own, are labeled by their
    // indices
    if (hasChanged(GO_COORDINATE_DATA_PROPERTY_NAME_STR)
        && !hasChanged(GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR) && !hasSourceTableColumns()) {
        ArrayOf columns = findArrayOfProperty(GO_COORDINATE_DATA_PROPERTY_NAME_STR);
        wstringVector indices;
        if (columns.isNumeric() && !columns.isComplex() && !columns.isSparse()) {
            columns.promoteType(NLS_DOUBLE);
            const auto* values = static_cast<const double*>(columns.dataPointer());
            for (indexType k = 0; k < columns.elementCount(); ++k) {
                indices.push_back(std::to_wstring(static_cast<long long>(values[k])));
            }
        }
        if (!indices.empty()) {
            findProperty(GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR)
                ->set(ArrayOf::characterArrayFromRows(indices));
        }
        clearChanged(std::vector<std::wstring> {
            GO_COORDINATE_DATA_PROPERTY_NAME_STR, GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR });
        return;
    }
    // the columns and labels given are consumed here, so that new columns set later are told
    // apart from labels given with them
    const bool labelsChanged = hasChanged(GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR);
    clearChanged(std::vector<std::wstring> {
        GO_COORDINATE_DATA_PROPERTY_NAME_STR, GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR });
    // labels given as a cell or as strings are kept as a column of text
    if (!labelsChanged) {
        return;
    }
    GOGenericProperty* labels = findProperty(GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR);
    ArrayOf value = labels->get();
    if (value.isEmpty() || !(value.isCellArrayOfCharacterVectors() || value.isStringArray())) {
        return;
    }
    if (value.isCell() && value.isColumnVector()) {
        return;
    }
    labels->set(ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(value.asWideStringVector()));
    clearChanged(GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR);
}
//=============================================================================
bool
GOParallelPlot::hasSourceTableColumns()
{
    // a chart of a numeric matrix holds an empty table
    ArrayOf source = findProperty(GO_SOURCE_TABLE_PROPERTY_NAME_STR)->get();
    return (source.isTable() || source.isTimetable()) && source.tableWidth() > 0;
}
//=============================================================================
void
GOParallelPlot::syncLegendFontSize(double fontPoints)
{
    // the legend writes at 0.9 of the font of the chart, also when that font follows the
    // size of the figure
    if (fontPoints <= 0.) {
        return;
    }
    for (int64 handle : chartOwnedHandles(this)) {
        GraphicsObject* legend = findGraphicsObject(handle, false);
        if (!legend || !legend->isType(GO_PROPERTY_VALUE_LEGEND_STR)) {
            continue;
        }
        GOGenericProperty* size = legend->findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR, false);
        const double wanted = 0.9 * fontPoints;
        if (size
            && std::fabs(legend->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR) - wanted)
                > 1e-9) {
            size->set(ArrayOf::doubleScalar(wanted));
            legend->updateState();
        }
    }
}
//=============================================================================
void
GOParallelPlot::syncLegendVisibility()
{
    // the legend shows as soon as the rows are grouped, until LegendVisible is given
    GOGenericProperty* mode = findProperty(L"LegendVisibleMode", false);
    if (!mode) {
        return;
    }
    if (hasChanged(GO_LEGEND_VISIBLE_PROPERTY_NAME_STR)) {
        mode->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_MANUAL_STR));
        return;
    }
    if (!hasChanged(GO_GROUP_DATA_PROPERTY_NAME_STR) || !isAuto(L"LegendVisibleMode")) {
        return;
    }
    const bool grouped = !findProperty(GO_GROUP_DATA_PROPERTY_NAME_STR)->get().isEmpty();
    // set here, it is not given: a later update must not take it for a choice
    GOGenericProperty* visible = findProperty(GO_LEGEND_VISIBLE_PROPERTY_NAME_STR);
    visible->set(
        ArrayOf::characterArray(grouped ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR));
    visible->setModified(false);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
