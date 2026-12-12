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
#include "GOColorProperty.hpp"
#include "GOLegend.hpp"
#include "GOFontSpecHelpers.hpp"
#include "GOAutoFlatColorProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GORestrictedStringColorProperty.hpp"
#include "GOTexLayout.hpp"
#include "LatexMathLayout.hpp"
#include "RenderHelpers.hpp"
#include "TexToUnicode.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Draws a legend title or entry string using the legend Interpreter. In 'tex' mode
// a script such as x^2 is laid out as a raised run, like titles and axis labels; in 'latex'
// mode a string the math layout reads is set by it, another one is drawn as it is.
static void
drawLegendLabel(RenderInterface& gc, double x, double y, const std::wstring& raw,
    const std::vector<double>& color, RenderInterface::AlignmentFlag xalign,
    RenderInterface::AlignmentFlag yalign, const FontSpec& font, const std::wstring& interpreter)
{
    const bool tex = interpreter == GO_PROPERTY_VALUE_TEX_STR;
    if (interpreter == GO_PROPERTY_VALUE_LATEX_STR) {
        TexBlockLayout layout;
        if (buildLatexBlockLayout(raw, font, layout)) {
            drawTexBlockLayout(gc, x, y, layout, color, xalign, yalign, 0.0);
            return;
        }
    }
    if (tex && texUsesRunLayout(raw)) {
        TexBlockLayout layout = buildTexBlockLayout(texToRuns(raw), font);
        drawTexBlockLayout(gc, x, y, layout, color, xalign, yalign, 0.0);
        return;
    }
    const std::wstring txt = tex ? texToUnicode(raw) : raw;
    gc.putText(x, y, txt, color, xalign, yalign, font, 0.0);
}
//=============================================================================
static bool
hasText(const GraphicsObject* go, const std::wstring& name)
{
    if (!go) {
        return false;
    }
    auto* self = const_cast<GraphicsObject*>(go);
    return self->haveProperty(name) && !self->findStringProperty(name).empty();
}
//=============================================================================
static std::vector<double>
objectColor(GraphicsObject* object, const std::wstring& name, const std::vector<double>& fallback)
{
    if (object && object->haveProperty(name)) {
        GOGenericProperty* property = object->findProperty(name, false);
        GORestrictedStringColorProperty* restrictedColor
            = dynamic_cast<GORestrictedStringColorProperty*>(property);
        if (restrictedColor) {
            if (restrictedColor->isEqual(GO_PROPERTY_VALUE_AUTO_STR)
                || restrictedColor->isEqual(GO_PROPERTY_VALUE_FLAT_STR)) {
                return fallback;
            }
            if (restrictedColor->isEqual(GO_PROPERTY_VALUE_NONE_STR)) {
                return { -1, -1, -1 };
            }
            std::vector<double> value = restrictedColor->colorSpec();
            if (value.size() >= 3 && value[0] >= 0 && value[1] >= 0 && value[2] >= 0) {
                return value;
            }
        } else {
            GOColorProperty* color = dynamic_cast<GOColorProperty*>(property);
            if (color && color->isNone()) {
                return { -1, -1, -1 };
            }
            std::vector<double> value = object->findVectorDoubleProperty(name);
            if (value.size() >= 3 && value[0] >= 0 && value[1] >= 0 && value[2] >= 0) {
                return value;
            }
        }
    }
    return fallback;
}
//=============================================================================
static std::vector<double>
firstCDataColor(GraphicsObject* object)
{
    if (!object || !object->haveProperty(GO_C_DATA_PROPERTY_NAME_STR)) {
        return { 0., 0.4470, 0.7410 };
    }
    ArrayOf cdata = object->findArrayOfProperty(GO_C_DATA_PROPERTY_NAME_STR);
    if (cdata.isEmpty()) {
        return { 0., 0.4470, 0.7410 };
    }
    cdata.promoteType(NLS_DOUBLE);
    const double* ptr = static_cast<const double*>(cdata.dataPointer());
    if (!ptr || cdata.elementCount() < 3) {
        return { 0., 0.4470, 0.7410 };
    }
    if (cdata.is2D() && cdata.columns() == 3) {
        indexType rows = cdata.rows();
        return { ptr[0], ptr[rows], ptr[2 * rows] };
    }
    return { ptr[0], ptr[1], ptr[2] };
}
//=============================================================================
static std::vector<double>
bubbleMarkerColor(
    GraphicsObject* object, const std::wstring& propertyName, const std::vector<double>& fallback)
{
    auto* colorProperty = object
        ? dynamic_cast<GOAutoFlatColorProperty*>(object->findProperty(propertyName, false))
        : nullptr;
    if (!colorProperty || colorProperty->isEqual(GO_PROPERTY_VALUE_AUTO_STR)
        || colorProperty->isEqual(GO_PROPERTY_VALUE_FLAT_STR)) {
        return fallback;
    }
    if (colorProperty->isEqual(GO_PROPERTY_VALUE_NONE_STR)) {
        return { -1, -1, -1 };
    }
    std::vector<double> value = colorProperty->colorSpec();
    return value.size() >= 3 ? value : fallback;
}
//=============================================================================
static bool
isDrawableColor(const std::vector<double>& color)
{
    return color.size() >= 3 && color[0] >= 0 && color[1] >= 0 && color[2] >= 0;
}
//=============================================================================
static bool
usesFilledLegendIcon(GraphicsObject* object)
{
    if (!object) {
        return false;
    }
    const std::wstring type = object->getType();
    return type == GO_PROPERTY_VALUE_BAR_STR || type == GO_PROPERTY_VALUE_PATCH_STR
        || type == GO_PROPERTY_VALUE_HISTOGRAM_STR || type == GO_PROPERTY_VALUE_AREA_STR
        || type == GO_PROPERTY_VALUE_RAIN_CLOUD_PLOT_STR
        || type == GO_PROPERTY_VALUE_CONSTANTREGION_STR
        || type == GO_PROPERTY_VALUE_POLARREGION_STR;
}
//=============================================================================
// errorbar: a capped vertical bar at the middle; quiver: an arrow head at the end
static void
drawSeriesGlyph(
    RenderInterface& gc, GraphicsObject* object, double x, double y, double width, double rowHeight)
{
    if (!object) {
        return;
    }
    const std::wstring type = object->getType();
    gc.setLineStyle(L"-");
    if (type == GO_PROPERTY_VALUE_ERRORBAR_STR) {
        const double middle = x + width * 0.5;
        const double half = std::max(3.0, rowHeight * 0.35);
        const double cap = std::max(2.0, width * 0.08);
        gc.line(middle, y - half, middle, y + half);
        gc.line(middle - cap, y - half, middle + cap, y - half);
        gc.line(middle - cap, y + half, middle + cap, y + half);
    } else if (type == GO_PROPERTY_VALUE_QUIVER_STR
        && !object->stringCheck(GO_SHOW_ARROW_HEAD_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        const double tip = x + width;
        const double length = width * 0.3;
        const double half = std::max(2.0, rowHeight * 0.18);
        gc.line(tip - length, y - half, tip, y);
        gc.line(tip - length, y + half, tip, y);
    }
}
//=============================================================================
void
GOLegend::drawBackground(RenderInterface& gc, const std::vector<double>& pos)
{
    if (pos.size() < 4 || pos[2] <= 0 || pos[3] <= 0) {
        return;
    }
    std::vector<double> color = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    color.push_back(findScalarDoubleProperty(GO_BACKGROUND_ALPHA_PROPERTY_NAME_STR));
    gc.color(color);
    gc.rectFill(pos[0], pos[1], pos[0] + pos[2], pos[1] + pos[3]);
    if (stringCheck(GO_BOX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        gc.color(findVectorDoubleProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR));
        gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
        gc.rect(pos[0], pos[1], pos[0] + pos[2], pos[1] + pos[3]);
    }
}
//=============================================================================
void
GOLegend::drawTitle(RenderInterface& gc, const std::vector<double>& pos, const LegendLayout& m)
{
    if (m.titleBand <= 0.0 || m_titleHandle < HANDLE_OFFSET_OBJECT
        || isDeletedGraphicsObject(m_titleHandle)) {
        return;
    }
    GraphicsObject* title = findGraphicsObject(m_titleHandle, false);
    if (!hasText(title, GO_STRING_PROPERTY_NAME_STR)) {
        return;
    }
    std::wstring txt = title->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
    const std::wstring interpreter = title->findStringProperty(GO_INTERPRETER_PROPERTY_NAME_STR);
    std::vector<double> color = title->findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    // centred in the title band at the top of the box
    drawLegendLabel(gc, pos[0] + pos[2] / 2.0, pos[1] + pos[3] - m.titleBand / 2.0, txt, color,
        RenderInterface::Mean, RenderInterface::Mean, titleFont(title), interpreter);
    // a box separates the title band from the entries
    if (stringCheck(GO_BOX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        const double y = pos[1] + pos[3] - m.titleBand;
        gc.color(findVectorDoubleProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR));
        gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
        gc.setLineStyle(L"-");
        gc.line(pos[0], y, pos[0] + pos[2], y);
    }
}
//=============================================================================
void
GOLegend::drawEntries(RenderInterface& gc, const std::vector<double>& pos, const LegendLayout& m)
{
    std::vector<std::wstring> labels = visibleLabels();
    if (labels.empty() || m.rows < 1) {
        return;
    }
    struct LegendEntry
    {
        std::wstring label;
        int64 plotHandle;
    };
    std::vector<LegendEntry> entries;
    entries.reserve(labels.size());
    for (size_t i = 0; i < labels.size(); ++i) {
        int64 plotHandle = i < m_plotHandles.size() ? m_plotHandles[i] : 0;
        entries.push_back({ labels[i], plotHandle });
    }
    if (findStringProperty(GO_DIRECTION_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_REVERSE_STR) {
        std::reverse(entries.begin(), entries.end());
    }
    const int rows = m.rows;
    const double iconWidth = m.iconWidth;
    // rows start under the title band, column-major
    const double top = pos[1] + pos[3] - m.titleBand - m.padTop;
    std::vector<double> textColor = findVectorDoubleProperty(GO_TEXT_COLOR_PROPERTY_NAME_STR);
    for (size_t i = 0; i < entries.size(); ++i) {
        int col = (int)i / rows;
        int row = (int)i % rows;
        double baseX = pos[0] + m.padLeft + col * m.columnWidth;
        const double rowHeight = m.rowPitches[row];
        double baseY = top - m.rowTops[row] - rowHeight / 2.0;
        GraphicsObject* plotObject = nullptr;
        if (entries[i].plotHandle >= HANDLE_OFFSET_OBJECT
            && !isDeletedGraphicsObject(entries[i].plotHandle)) {
            plotObject = findGraphicsObject(entries[i].plotHandle, false);
        }
        std::vector<double> lineColor
            = objectColor(plotObject, GO_COLOR_PROPERTY_NAME_STR, textColor);
        gc.color(lineColor);
        double lw = plotObject && plotObject->haveProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR)
            ? plotObject->findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR)
            : findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR);
        gc.lineWidth(lw);
        if (plotObject && plotObject->getType() == GO_PROPERTY_VALUE_BUBBLE_CHART_STR) {
            std::vector<double> baseColor = firstCDataColor(plotObject);
            std::vector<double> edge
                = bubbleMarkerColor(plotObject, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, baseColor);
            std::vector<double> face
                = bubbleMarkerColor(plotObject, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, baseColor);
            DrawSymbol(gc, RenderInterface::Circle, baseX + iconWidth * 0.5, baseY, 0,
                std::max(5.0, rowHeight * 0.55), edge, face, lw);
        } else if (usesFilledLegendIcon(plotObject)) {
            std::vector<double> faceColor
                = objectColor(plotObject, GO_FACE_COLOR_PROPERTY_NAME_STR, lineColor);
            std::vector<double> edgeColor
                = objectColor(plotObject, GO_EDGE_COLOR_PROPERTY_NAME_STR, textColor);
            double halfHeight = std::max(3.0, rowHeight * 0.35);
            double x2 = baseX + iconWidth;
            // the icon of a band is as transparent as the band
            if ((plotObject->getType() == GO_PROPERTY_VALUE_CONSTANTREGION_STR
                    || plotObject->getType() == GO_PROPERTY_VALUE_POLARREGION_STR)
                && isDrawableColor(faceColor)) {
                faceColor.resize(3);
                faceColor.push_back(std::clamp(
                    plotObject->findScalarDoubleProperty(GO_FACE_ALPHA_PROPERTY_NAME_STR), 0., 1.));
            }
            if (isDrawableColor(faceColor)) {
                gc.color(faceColor);
                gc.rectFill(baseX, baseY - halfHeight, x2, baseY + halfHeight);
            }
            if (isDrawableColor(edgeColor)) {
                gc.color(edgeColor);
                gc.lineWidth(lw);
                gc.setLineStyle(L"-");
                gc.rect(baseX, baseY - halfHeight, x2, baseY + halfHeight);
            }
        } else {
            std::wstring lineStyle
                = plotObject && plotObject->haveProperty(GO_LINE_STYLE_PROPERTY_NAME_STR)
                ? plotObject->findStringProperty(GO_LINE_STYLE_PROPERTY_NAME_STR)
                : L"-";
            // the line spans the icon column, the marker sits at its middle; a stem stops
            // at its marker, placed at 70% of the column
            const bool stem = plotObject && plotObject->getType() == GO_PROPERTY_VALUE_STEM_STR;
            const double markerX = baseX + iconWidth * (stem ? 0.7 : 0.5);
            gc.setLineStyle(lineStyle);
            gc.line(baseX, baseY, stem ? markerX : baseX + iconWidth, baseY);
            drawSeriesGlyph(gc, plotObject, baseX, baseY, iconWidth, rowHeight);
            if (plotObject && plotObject->haveProperty(GO_MARKER_PROPERTY_NAME_STR)) {
                RenderInterface::SymbolType marker
                    = StringToSymbol(plotObject->findStringProperty(GO_MARKER_PROPERTY_NAME_STR));
                if (marker != RenderInterface::None) {
                    std::vector<double> edge = objectColor(
                        plotObject, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, lineColor);
                    std::vector<double> face = objectColor(
                        plotObject, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, { -1, -1, -1 });
                    double markerSize = plotObject->haveProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR)
                        ? plotObject->findScalarDoubleProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR)
                        : 3.0;
                    DrawSymbol(gc, marker, markerX, baseY, 0, markerSize, edge, face, lw);
                }
            }
        }
        drawLegendLabel(gc, baseX + iconWidth + m.iconTextGap, baseY, entries[i].label, textColor,
            RenderInterface::Min, RenderInterface::Mean, m_font,
            findStringProperty(GO_INTERPRETER_PROPERTY_NAME_STR));
    }
}
//=============================================================================
void
GOLegend::paintMe(RenderInterface& gc)
{
    updateState();
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::vector<double> pos = positionAsPixels(gc);
    gc.setupDirectDraw();
    drawBackground(gc, pos);
    const LegendLayout m = layoutMetrics();
    drawTitle(gc, pos, m);
    drawEntries(gc, pos, m);
    // a selected legend: a frame on its box with handles at the corners, drawn by the figure
    GOFigure* figure = getParentFigure();
    if (figure != nullptr && stringCheck(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
        && stringCheck(GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        GOSelectionMark mark;
        mark.frame = true;
        mark.x0 = pos[0];
        mark.y0 = pos[1];
        mark.x1 = pos[0] + pos[2];
        mark.y1 = pos[1] + pos[3];
        mark.width = 2.0;
        mark.sides = false;
        mark.handle = findGraphicsObjectHandle(this);
        figure->addSelectionMark(mark, gc);
    }
    gc.releaseDirectDraw();
}
//=============================================================================
bool
GOLegend::hitTest(double x, double y, double width, double height)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)
        || stringCheck(GO_HIT_TEST_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)
        || stringCheck(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR)) {
        return false;
    }
    std::vector<double> pos = positionAsPixels(width, height);
    return pos.size() >= 4 && x >= pos[0] && x <= pos[0] + pos[2] && y >= pos[1]
        && y <= pos[1] + pos[3];
}
//=============================================================================
bool
GOLegend::hitTestEntry(
    double x, double y, double width, double height, int64& peerHandleOut, int& regionOut)
{
    peerHandleOut = 0;
    regionOut = 0;
    if (!hitTest(x, y, width, height)) {
        return false;
    }
    std::vector<std::wstring> labels = visibleLabels();
    int n = (int)labels.size();
    if (n == 0) {
        return false;
    }
    std::vector<double> pos = positionAsPixels(width, height);
    // same layout as drawEntries(): entries fill column-major under the title band
    const LegendLayout m = layoutMetrics();
    const double rowHeight = m.rowPitch;
    const int columns = m.columns;
    const int rows = m.rows;
    if (rows < 1 || rowHeight <= 0 || m.columnWidth <= 0) {
        return false;
    }
    const double columnWidth = m.columnWidth;
    double y0 = pos[1] + pos[3] - m.titleBand - m.padTop;
    int col = (int)std::floor((x - (pos[0] + m.padLeft)) / columnWidth);
    int row = -1;
    for (int r = 0; r < rows && r < (int)m.rowTops.size(); ++r) {
        if (y0 - y >= m.rowTops[r] && y0 - y < m.rowTops[r] + m.rowPitches[r]) {
            row = r;
            break;
        }
    }
    if (col < 0) {
        col = 0;
    }
    if (col > columns - 1) {
        col = columns - 1;
    }
    if (row < 0 || row > rows - 1) {
        return false;
    }
    int displayedIndex = col * rows + row;
    if (displayedIndex < 0 || displayedIndex >= n) {
        return false;
    }
    int plotIndex = displayedIndex;
    if (findStringProperty(GO_DIRECTION_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_REVERSE_STR) {
        plotIndex = n - 1 - displayedIndex;
    }
    double baseX = pos[0] + m.padLeft + col * columnWidth;
    regionOut = (x <= baseX + m.iconWidth + m.iconTextGap / 2.0) ? 0 : 1;
    if (plotIndex >= 0 && plotIndex < (int)m_plotHandles.size()) {
        peerHandleOut = m_plotHandles[plotIndex];
    }
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
