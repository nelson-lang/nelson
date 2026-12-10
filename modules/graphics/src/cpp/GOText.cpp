//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _USE_MATH_DEFINES
#include <algorithm>
#include <cmath>
#include <sstream>
#include <tuple>
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOText.hpp"
#include "GOBubbleLegend.hpp"
#include "GOSubplotText.hpp"
#include "GOFontSpecHelpers.hpp"
#include "GOAxis.hpp"
#include "GOFigure.hpp"
#include "GOTiledChartLayout.hpp"
#include "GOHelpers.hpp"
#include "GORoot.hpp"
#include "GOList.hpp"
#include "GOAlignVertProperty.hpp"
#include "GOAlignHorizProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOFontUnitsProperty.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorThreeDoubleProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "TexToUnicode.hpp"
#include "GOCallbackProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GOTexLayout.hpp"
#include "LatexMathLayout.hpp"
#include "RenderHelpers.hpp"
#include "GOSurfaceScale.hpp"
#include "UnitsConversionHelpers.hpp"
#include "GOAxisPixelMapping.hpp"
#include "RenderWeb.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    class GOTextStringProperty : public GOStringProperty
    {
    private:
        std::vector<std::wstring> _lines;

        std::wstring
        joinedLines() const
        {
            std::wstringstream stream;
            for (size_t k = 0; k < _lines.size(); ++k) {
                if (k != 0) {
                    stream << L"\n";
                }
                stream << _lines[k];
            }
            return stream.str();
        }

    public:
        ArrayOf
        get() override
        {
            if (_lines.size() <= 1) {
                return ArrayOf::characterArray(_data);
            }
            Dimensions dims(_lines.size(), 1);
            ArrayOf* elements = (ArrayOf*)ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, _lines.size());
            ArrayOf result = ArrayOf(NLS_CELL_ARRAY, dims, elements);
            for (indexType k = 0; k < dims.elementCount(); k++) {
                elements[k] = ArrayOf::characterArray(_lines[k]);
            }
            return result;
        }

        void
        set(ArrayOf arg) override
        {
            _lines.clear();
            uniformizeStringVector(arg, _lines);
            _data = joinedLines();
            GOGenericProperty::set(arg);
        }

        void
        data(const std::wstring& m) override
        {
            _lines = { m };
            GOStringProperty::data(m);
        }
    };
    //=============================================================================
    static const std::vector<std::wstring>&
    fontStatePropertyNames()
    {
        static const std::vector<std::wstring> names
            = { GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_FONT_NAME_PROPERTY_NAME_STR,
                  GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_SMOOTHING_PROPERTY_NAME_STR,
                  GO_FONT_UNITS_PROPERTY_NAME_STR, GO_FONT_WEIGHT_PROPERTY_NAME_STR };
        return names;
    }
    //=============================================================================
    // Font properties and their hidden auto/manual modes.
    static const std::vector<std::pair<std::wstring, std::wstring>>&
    fontModePropertyPairs()
    {
        static const std::vector<std::pair<std::wstring, std::wstring>> pairs
            = { { GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_FONT_ANGLE_MODE_PROPERTY_NAME_STR },
                  { GO_FONT_NAME_PROPERTY_NAME_STR, GO_FONT_NAME_MODE_PROPERTY_NAME_STR },
                  { GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR },
                  { GO_FONT_UNITS_PROPERTY_NAME_STR, GO_FONT_UNITS_MODE_PROPERTY_NAME_STR },
                  { GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_FONT_WEIGHT_MODE_PROPERTY_NAME_STR } };
        return pairs;
    }
    //=============================================================================
    static const std::vector<std::wstring>&
    textContentPropertyNames()
    {
        static const std::vector<std::wstring> names
            = { GO_INTERPRETER_PROPERTY_NAME_STR, GO_STRING_PROPERTY_NAME_STR };
        return names;
    }
    //=============================================================================
    static double
    subplotTextCompactFigure(GOText* text)
    {
        GOFigure* fig = text->getParentFigure();
        if (!fig) {
            return false;
        }
        std::vector<double> position = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (position.size() >= 4 && position[2] > 0 && position[3] > 0) {
            return position[3] <= 500;
        }
        return fig->getHeight() <= 500;
    }
    //=============================================================================
    static bool
    defaultSubplotFigureSize(GOFigure* fig)
    {
        if (!fig) {
            return false;
        }
        std::vector<double> defaultPosition = defaultFigurePosition();
        double defaultWidth = defaultPosition.size() >= 4 ? defaultPosition[2] : 1074.0;
        double defaultHeight = defaultPosition.size() >= 4 ? defaultPosition[3] : 647.0;
        std::vector<double> position = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (position.size() >= 4 && position[2] > 0 && position[3] > 0) {
            if (std::abs(position[2] - defaultWidth) <= 1.0
                && std::abs(position[3] - defaultHeight) <= 1.0) {
                return true;
            }
        }
        return std::abs(fig->getWidth() - defaultWidth) <= 1.0
            && std::abs(fig->getHeight() - defaultHeight) <= 1.0;
    }
    //=============================================================================
    static bool
    subplotTextDefaultFigure(GOText* text)
    {
        return defaultSubplotFigureSize(text->getParentFigure());
    }
    //=============================================================================
    //=============================================================================
    static bool
    subplotTextParentIsTiledLayout(GOText* text)
    {
        GOGObjectsProperty* parent = static_cast<GOGObjectsProperty*>(
            text->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
        if (!parent || parent->data().empty()) {
            return false;
        }
        int64 parentHandle = parent->data()[0];
        if (parentHandle < HANDLE_OFFSET_OBJECT) {
            return false;
        }
        GraphicsObject* parentObject = findGraphicsObject(parentHandle, false);
        return parentObject && parentObject->getType() == GO_PROPERTY_VALUE_TILED_LAYOUT_STR;
    }
    //=============================================================================
    static double
    subplotTextQtFontScale(GOText* text)
    {
        if (!text->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
            return subplotTextCompactFigure(text) ? 1.216 : 1.234;
        }
        return 1.22;
    }
    //=============================================================================
    static int
    subplotTextQtFontStretch(GOText* text)
    {
        bool compact = subplotTextCompactFigure(text);
        if (text->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
            return compact ? 108 : 101;
        }
        return compact ? 102 : 102;
    }
    //=============================================================================
    static double
    subplotTextXOffsetPixels(GOText* text)
    {
        bool compact = subplotTextCompactFigure(text);
        if (text->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
            return compact ? 0.0 : -2.0;
        }
        if (subplotTextDefaultFigure(text)) {
            return -1.0;
        }
        return compact ? -1.0 : -2.0;
    }
    //=============================================================================
    static double
    subplotTextYOffsetPixels(GOText* text)
    {
        bool compact = subplotTextCompactFigure(text);
        if (text->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
            return compact ? 8.0 : -6.0;
        }
        if (subplotTextDefaultFigure(text)) {
            return 6.0;
        }
        return compact ? 1.0 : -1.0;
    }
    //=============================================================================
    static bool
    axisReferencesText(GOAxis* axis, const std::wstring& propertyName, GOText* text)
    {
        GOGObjectsProperty* property
            = static_cast<GOGObjectsProperty*>(axis->findProperty(propertyName, false));
        if (!property || property->data().empty()) {
            return false;
        }
        return property->data()[0] == findGraphicsObjectHandle(text);
    }
    //=============================================================================
    static bool
    axisTitleText(GOText* text)
    {
        GOAxis* axis = text->getParentAxis();
        return axis && axisReferencesText(axis, GO_TITLE_PROPERTY_NAME_STR, text);
    }
    //=============================================================================
    // An axis X/Y/Z label is positioned by drawTickLabels in normalized box
    // coordinates and painted by drawAxisLabels under a plain 0..1 ortho projection
    // over the outer position. Its position is not a data coordinate, so it must
    // map linearly whatever the axis scale (unlike title, subtitle and text(),
    // which are in data units).
    static bool
    axisLabelText(GOText* text)
    {
        GOAxis* axis = text->getParentAxis();
        return axis
            && (axisReferencesText(axis, GO_X_LABEL_PROPERTY_NAME_STR, text)
                || axisReferencesText(axis, GO_Y_LABEL_PROPERTY_NAME_STR, text)
                || axisReferencesText(axis, GO_Z_LABEL_PROPERTY_NAME_STR, text));
    }
    //=============================================================================
    static int
    axisTitleYOffsetPixels(GOText* text)
    {
        GOFigure* fig = text->getParentFigure();
        if (!defaultSubplotFigureSize(fig)) {
            return 0;
        }
        return 4;
    }
    //=============================================================================
    static double
    axisTitleQtFontScale()
    {
        return 1.0;
    }
    //=============================================================================
    // Layout of a marked-up string: the math layout of the 'latex' interpreter, or the runs
    // of the 'tex' one.
    static TexBlockLayout
    markupBlockLayout(const std::wstring& text, bool latex, const FontSpec& font)
    {
        if (latex) {
            TexBlockLayout layout;
            buildLatexBlockLayout(text, font, layout);
            return layout;
        }
        return buildTexBlockLayout(texToRuns(text), font);
    }
    //=============================================================================
    // A label, the title or the subtitle of the axes.
    static bool
    isAxisDecorationText(GOAxis* axis, GOText* text)
    {
        return axisReferencesText(axis, GO_X_LABEL_PROPERTY_NAME_STR, text)
            || axisReferencesText(axis, GO_Y_LABEL_PROPERTY_NAME_STR, text)
            || axisReferencesText(axis, GO_Z_LABEL_PROPERTY_NAME_STR, text)
            || axisReferencesText(axis, GO_TITLE_PROPERTY_NAME_STR, text)
            || axisReferencesText(axis, GO_SUBTITLE_PROPERTY_NAME_STR, text);
    }
    //=============================================================================
    static void
    markParentTitleLayoutChanged(GOText* text, bool updateTitlePosition)
    {
        GOAxis* axis = text->getParentAxis();
        if (!axis) {
            return;
        }
        if (!axisReferencesText(axis, GO_TITLE_PROPERTY_NAME_STR, text)
            && !axisReferencesText(axis, GO_SUBTITLE_PROPERTY_NAME_STR, text)) {
            return;
        }
        GOGenericProperty* property
            = axis->findProperty(GO_TITLE_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, false);
        if (property) {
            property->setModified(true);
        }
        if (updateTitlePosition) {
            axis->syncTitleTextLayout();
        }
        axis->rePackTitleArea();
    }
    //=============================================================================
} // namespace
//=============================================================================
static void
convertFontSizeOnUserUnitsChange(GOText* text);
//=============================================================================
static void
convertLabelFontSizeFromAxesUnits(GOText* text, bool stateInitialized);
//=============================================================================
static double
baselineAnchorDrop(GraphicsObject* text, const FontSpec& font, bool markup);
//=============================================================================
std::wstring
GOText::getType()
{
    return GO_PROPERTY_VALUE_TEXT_STR;
}
//=============================================================================
wstringVector
GOText::getVisibleFieldnames()
{
    return {
        GO_COLOR_PROPERTY_NAME_STR,
        GO_COLOR_MODE_PROPERTY_NAME_STR,
        GO_POSITION_PROPERTY_NAME_STR,
        GO_STRING_PROPERTY_NAME_STR,
        GO_INTERPRETER_PROPERTY_NAME_STR,
        GO_EXTENT_PROPERTY_NAME_STR,
        GO_ROTATION_PROPERTY_NAME_STR,
        GO_FONT_NAME_PROPERTY_NAME_STR,
        GO_FONT_UNITS_PROPERTY_NAME_STR,
        GO_FONT_SIZE_PROPERTY_NAME_STR,
        GO_FONT_ANGLE_PROPERTY_NAME_STR,
        GO_FONT_WEIGHT_PROPERTY_NAME_STR,
        GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR,
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR,
        GO_EDGE_COLOR_PROPERTY_NAME_STR,
        GO_LINE_STYLE_PROPERTY_NAME_STR,
        GO_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_BACKGROUND_COLOR_PROPERTY_NAME_STR,
        GO_MARGIN_PROPERTY_NAME_STR,
        GO_EDITING_PROPERTY_NAME_STR,
        GO_CLIPPING_PROPERTY_NAME_STR,
        GO_FONT_SMOOTHING_PROPERTY_NAME_STR,
        GO_INTERACTIONS_PROPERTY_NAME_STR,
        GO_UNITS_PROPERTY_NAME_STR,
        GO_CHILDREN_PROPERTY_NAME_STR,
        GO_PARENT_PROPERTY_NAME_STR,
        GO_VISIBLE_PROPERTY_NAME_STR,
        GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR,
        GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR,
        GO_CONTEXT_MENU_PROPERTY_NAME_STR,
        GO_BUSY_ACTION_PROPERTY_NAME_STR,
        GO_BEING_DELETED_PROPERTY_NAME_STR,
        GO_INTERRUPTIBLE_PROPERTY_NAME_STR,
        GO_CREATE_FCN_PROPERTY_NAME_STR,
        GO_DELETE_FCN_PROPERTY_NAME_STR,
        GO_TYPE_PROPERTY_NAME_STR,
        GO_TAG_PROPERTY_NAME_STR,
        GO_USER_DATA_PROPERTY_NAME_STR,
        GO_SELECTED_PROPERTY_NAME_STR,
        GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR,
        GO_HIT_TEST_PROPERTY_NAME_STR,
        GO_PICKABLE_PARTS_PROPERTY_NAME_STR,
        GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR,
        GO_SERIES_INDEX_PROPERTY_NAME_STR,
    };
}
//=============================================================================
// A marked-up text ('tex' with markup, 'latex') is placed by its box: 'cap' puts its top on
// the anchor, as 'top' does.
static void
textAlignmentFlags(GraphicsObject* go, RenderInterface::AlignmentFlag& xalign,
    RenderInterface::AlignmentFlag& yalign, bool markup)
{
    GOAlignVertProperty* hv = static_cast<GOAlignVertProperty*>(
        go->findProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR));
    if (hv->isEqual(GO_PROPERTY_VALUE_TOP_STR)
        || (markup && hv->isEqual(GO_PROPERTY_VALUE_CAP_STR))) {
        yalign = RenderInterface::Max;
    } else if (hv->isEqual(GO_PROPERTY_VALUE_MIDDLE_STR)) {
        yalign = RenderInterface::Mean;
    } else {
        yalign = RenderInterface::Min;
    }
    GOAlignHorizProperty* hh = static_cast<GOAlignHorizProperty*>(
        go->findProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
    if (hh->isEqual(GO_PROPERTY_VALUE_LEFT_STR)) {
        xalign = RenderInterface::Min;
    } else if (hh->isEqual(GO_PROPERTY_VALUE_CENTER_STR)) {
        xalign = RenderInterface::Mean;
    } else {
        xalign = RenderInterface::Max;
    }
}
//=============================================================================
static FontSpec
textPaintFont(const FontSpec& font, bool isAxisTitle)
{
    FontSpec paintFont(font);
    if (isAxisTitle) {
        if (paintFont.pixelSize > 0) {
            paintFont.pixelSize *= axisTitleQtFontScale();
        } else {
            paintFont.pointSizeF *= axisTitleQtFontScale();
        }
    }
    return paintFont;
}
//=============================================================================
// Position remembers the rank of its last set, to know whether it was given
// before or after a Units change.
class GOTextPositionProperty : public GOThreeVectorProperty
{
    uint64_t m_setOrder = 0;

public:
    void
    set(ArrayOf value) override
    {
        // [x y] is accepted, z defaults to 0.
        if ((value.isNumeric() || value.isLogical()) && value.elementCount() == 2) {
            ArrayOf asDouble(value);
            asDouble.promoteType(NLS_DOUBLE);
            const double* xy = static_cast<const double*>(asDouble.dataPointer());
            value = ArrayOf::doubleRowVector(std::vector<double> { xy[0], xy[1], 0. });
        }
        GOThreeVectorProperty::set(value);
        m_setOrder = nextUnitsPositionSetOrder();
    }
    uint64_t
    getSetOrder()
    {
        return m_setOrder;
    }
};
//=============================================================================
// Window extent [left right bottom top] of the limits of a 2D view. They fill the plot box,
// which positions in other units read against rather than the whole pixels of the rulers.
static bool
planeWindowExtent(
    const GOAxisPixelMapping* mapping, const std::vector<double>& box, double extent[4])
{
    GOAxis* axis = mapping ? mapping->axis() : nullptr;
    if (!axis || !axis->is2D() || axis->isPolarAxes() || box.size() < 4) {
        return false;
    }
    const std::vector<double> xLim = axis->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR);
    const std::vector<double> yLim = axis->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR);
    const std::vector<double> zLim = axis->findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR);
    if (xLim.size() < 2 || yLim.size() < 2 || zLim.size() < 2) {
        return false;
    }
    const GOAxisPixelMapping::Vec3 low = mapping->dataToWindow({ xLim[0], yLim[0], zLim[0] });
    const GOAxisPixelMapping::Vec3 high = mapping->dataToWindow({ xLim[1], yLim[1], zLim[0] });
    extent[0] = std::min(low[0], high[0]);
    extent[1] = std::max(low[0], high[0]);
    extent[2] = std::min(low[1], high[1]);
    extent[3] = std::max(low[1], high[1]);
    // the pixel snapping of the box ends only, not an aspect that leaves part of the box empty
    const double snap = 1.5;
    return extent[1] - extent[0] > 0. && extent[3] - extent[2] > 0.
        && std::fabs(extent[0] - box[0]) <= snap && std::fabs(extent[1] - (box[0] + box[2])) <= snap
        && std::fabs(extent[2] - box[1]) <= snap
        && std::fabs(extent[3] - (box[1] + box[3])) <= snap;
}
//=============================================================================
// Offset of a text position from the origin of its frame (axes box, or figure), in pixels.
static bool
textPositionToOffset(const std::wstring& units, const std::vector<double>& pos,
    const std::vector<double>& box, const GOAxisPixelMapping* mapping, double& ox, double& oy)
{
    if (units == GO_PROPERTY_VALUE_DATA_STR) {
        if (!mapping) {
            return false;
        }
        GOAxisPixelMapping::Vec3 window = mapping->dataToWindow(pos);
        double extent[4];
        if (planeWindowExtent(mapping, box, extent)) {
            ox = (window[0] - extent[0]) / (extent[1] - extent[0]) * box[2];
            oy = (window[1] - extent[2]) / (extent[3] - extent[2]) * box[3];
            return true;
        }
        ox = window[0] - box[0];
        oy = window[1] - box[1];
        return true;
    }
    if (units == GO_PROPERTY_VALUE_NORMALIZED_STR) {
        ox = pos[0] * box[2];
        oy = pos[1] * box[3];
        return true;
    }
    if (units == GO_PROPERTY_VALUE_PIXELS_STR) {
        ox = pos[0] - 1;
        oy = pos[1] - 1;
        return true;
    }
    auto pixels = convertToPixels(units, pos[0], pos[1], box[2], box[3]);
    ox = pixels.first;
    oy = pixels.second;
    return true;
}
//=============================================================================
static bool
textOffsetToPosition(const std::wstring& units, double ox, double oy, double depth,
    const std::vector<double>& box, const GOAxisPixelMapping* mapping, std::vector<double>& pos)
{
    if (units == GO_PROPERTY_VALUE_DATA_STR) {
        GOAxisPixelMapping::Vec3 data { 0, 0, 0 };
        double x = box[0] + ox;
        double y = box[1] + oy;
        double extent[4];
        if (box[2] > 0 && box[3] > 0 && planeWindowExtent(mapping, box, extent)) {
            x = extent[0] + ox / box[2] * (extent[1] - extent[0]);
            y = extent[2] + oy / box[3] * (extent[3] - extent[2]);
        }
        if (!mapping || !mapping->windowToData(x, y, depth, data)) {
            return false;
        }
        pos[0] = data[0];
        pos[1] = data[1];
        return true;
    }
    if (units == GO_PROPERTY_VALUE_NORMALIZED_STR) {
        if (box[2] <= 0 || box[3] <= 0) {
            return false;
        }
        pos[0] = ox / box[2];
        pos[1] = oy / box[3];
        return true;
    }
    if (units == GO_PROPERTY_VALUE_PIXELS_STR) {
        pos[0] = ox + 1;
        pos[1] = oy + 1;
        return true;
    }
    auto converted = convertFromPixels(units, ox, oy, box[2], box[3]);
    pos[0] = converted.first;
    pos[1] = converted.second;
    return true;
}
//=============================================================================
void
GOText::convertPositionOnUnitsChange()
{
    if (!hasChanged(GO_UNITS_PROPERTY_NAME_STR)) {
        return;
    }
    clearChanged(GO_UNITS_PROPERTY_NAME_STR);
    // Constructor arguments are taken as given; later, a Position set after the
    // Units is already expressed in the new units.
    if (!stateInitialized) {
        return;
    }
    auto* unitsProperty = static_cast<GOUnitsProperty*>(findProperty(GO_UNITS_PROPERTY_NAME_STR));
    auto* positionProperty
        = dynamic_cast<GOTextPositionProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR));
    if (positionProperty && positionProperty->getSetOrder() > unitsProperty->getSetOrder()) {
        return;
    }
    std::wstring from = unitsProperty->getPreviousUnits();
    std::wstring to = unitsProperty->data();
    // A ruler label placed by its axes reads its Position where it is drawn.
    const bool autoLabel = axisLabelText(this) && isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR);
    if (from.empty() || from == to || autoLabel || isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)) {
        return;
    }
    GOAxis* holder = getParentAxis();
    const bool isTitle = holder && axisReferencesText(holder, GO_TITLE_PROPERTY_NAME_STR, this);
    if (holder && (isTitle || axisReferencesText(holder, GO_SUBTITLE_PROPERTY_NAME_STR, this))) {
        // the title of a polar axes is kept in data units by its axes
        if (holder->isPolarAxes()) {
            return;
        }
        // a title placed by its axes is placed again in the new units
        if ((!holder->is2D() || to != GO_PROPERTY_VALUE_DATA_STR)
            && isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)) {
            setLayoutBoxPosition(holder->titleWidthShare(), holder->titleGapAbovePlotBox(isTitle));
            clearChanged(GO_POSITION_PROPERTY_NAME_STR);
            return;
        }
    }
    {
        GOGObjectsProperty* parent
            = static_cast<GOGObjectsProperty*>(findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
        if (!parent || parent->data().empty()) {
            return;
        }
        GraphicsObject* parentObject = findGraphicsObject(parent->data()[0], false);
        if (parent->data()[0] >= HANDLE_OFFSET_OBJECT
            && (!parentObject || !parentObject->isType(GO_PROPERTY_VALUE_AXES_STR))) {
            return;
        }
    }
    GOFigure* figure = getParentFigure();
    if (!figure || figure->getLayoutWidth() <= 0 || figure->getLayoutHeight() <= 0) {
        return;
    }
    RenderWeb gc(0, 0, figure->getLayoutWidth(), figure->getLayoutHeight());
    GOAxis* axis = getParentAxis();
    GOAxisPixelMapping mapping;
    bool haveMapping = false;
    std::vector<double> box = { 0., 0., static_cast<double>(figure->getLayoutWidth()),
        static_cast<double>(figure->getLayoutHeight()) };
    if (axis) {
        // the automatic limits the conversion maps through are those the axes shows
        axis->updateStateIfDirty();
        axis->setupProjectionOnly(gc, false);
        haveMapping = mapping.initialize(axis, gc);
        box = axis->textFramePixels(gc);
        if (box.size() < 4) {
            return;
        }
    } else {
        GOGObjectsProperty* parent
            = static_cast<GOGObjectsProperty*>(findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
        if (!parent || parent->data().empty() || parent->data()[0] >= HANDLE_OFFSET_OBJECT) {
            return;
        }
    }
    std::vector<double> pos(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
    pos.resize(3, 0.);
    double ox = 0;
    double oy = 0;
    if (!textPositionToOffset(from, pos, box, haveMapping ? &mapping : nullptr, ox, oy)) {
        return;
    }
    double depth = haveMapping ? mapping.dataToWindow({ 0., 0., 0. })[2] : 0.;
    if (haveMapping && from == GO_PROPERTY_VALUE_DATA_STR) {
        depth = mapping.dataToWindow(pos)[2];
    }
    std::vector<double> converted = pos;
    if (!textOffsetToPosition(
            to, ox, oy, depth, box, haveMapping ? &mapping : nullptr, converted)) {
        return;
    }
    if (from == GO_PROPERTY_VALUE_DATA_STR || to == GO_PROPERTY_VALUE_DATA_STR) {
        converted[2] = 0.;
    }
    static_cast<GOThreeVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR))
        ->value(converted[0], converted[1], converted[2]);
    clearChanged(GO_POSITION_PROPERTY_NAME_STR);
}
//=============================================================================
std::vector<double>
GOText::computeExtent()
{
    updateState();
    const std::vector<double> none = { 0., 0., 0., 0. };
    GOFigure* figure = getParentFigure();
    if (!figure) {
        return none;
    }
    double width = figure->getLayoutWidth();
    double height = figure->getLayoutHeight();
    if (width <= 0 || height <= 0) {
        return none;
    }
    RenderWeb gc(0, 0, width, height);
    GOAxis* axis = getParentAxis();
    GOAxisPixelMapping mapping;
    bool haveMapping = false;
    if (axis) {
        // the automatic limits the conversion maps through are those the axes shows
        axis->updateStateIfDirty();
        axis->setupProjectionOnly(gc, false);
        haveMapping = mapping.initialize(axis, gc);
    }
    int ix = 0;
    int iy = 0;
    double x = 0;
    double y = 0;
    const bool plainPosition = refreshAutoLabelPosition();
    if (!anchorPixels(gc, ix, iy, &x, &y, plainPosition)) {
        return none;
    }
    RenderInterface::AlignmentFlag xalign, yalign;
    textAlignmentFlags(this, xalign, yalign, texScript);
    {
        const double drop
            = baselineAnchorDrop(this, textPaintFont(fnt, axisTitleText(this)), texScript);
        const double angle = findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR) * M_PI / 180.0;
        x += drop * std::sin(angle);
        y -= drop * std::cos(angle);
    }
    const FontSpec paintFont = textPaintFont(fnt, axisTitleText(this));
    double boxWidth = 0.;
    double boxHeight = 0.;
    if (!texScript) {
        // the box of a plain text spans its laid out advance and whole line heights
        size_t lineCount = 0;
        size_t from = 0;
        while (from <= text.size()) {
            const size_t end = std::min(text.find(L'\n', from), text.size());
            boxWidth
                = std::max(boxWidth, goLayoutTextWidth(text.substr(from, end - from), paintFont));
            ++lineCount;
            from = end + 1;
        }
        boxHeight = static_cast<double>(lineCount) * goLayoutLineHeight(paintFont);
    } else {
        // a marked-up text keeps the fractional advance of its runs
        const TexBlockLayout blockLayout = markupBlockLayout(text, latexScript, paintFont);
        boxWidth = blockLayout.totalWidth;
        boxHeight = blockLayout.topAbove + blockLayout.botBelow;
    }
    const double xoffset = xalign == RenderInterface::Mean ? -boxWidth / 2.
        : xalign == RenderInterface::Max                   ? -boxWidth
                                                           : 0.;
    const double yoffset = yalign == RenderInterface::Mean ? -boxHeight / 2.
        : yalign == RenderInterface::Max                   ? -boxHeight
                                                           : 0.;
    // Corners of the (rotated) text box, then their bounding box.
    double rotation = findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR);
    double c = cos(-rotation * M_PI / 180.0);
    double s = sin(-rotation * M_PI / 180.0);
    double x0 = x + xoffset * c + yoffset * s;
    double y0 = y - xoffset * s + yoffset * c;
    const double cornersX[4]
        = { x0, x0 + boxWidth * c, x0 + boxWidth * c + boxHeight * s, x0 + boxHeight * s };
    const double cornersY[4]
        = { y0, y0 - boxWidth * s, y0 - boxWidth * s + boxHeight * c, y0 + boxHeight * c };
    double minX = *std::min_element(cornersX, cornersX + 4);
    double maxX = *std::max_element(cornersX, cornersX + 4);
    double minY = *std::min_element(cornersY, cornersY + 4);
    double maxY = *std::max_element(cornersY, cornersY + 4);
    std::wstring units = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    if (axis && units == GO_PROPERTY_VALUE_DATA_STR) {
        if (!haveMapping) {
            return none;
        }
        std::vector<double> pos(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
        pos.resize(3, 0.);
        double depth = mapping.dataToWindow(pos)[2];
        GOAxisPixelMapping::Vec3 low { 0, 0, 0 };
        GOAxisPixelMapping::Vec3 high { 0, 0, 0 };
        if (!mapping.windowToData(minX, minY, depth, low)
            || !mapping.windowToData(maxX, maxY, depth, high)) {
            return none;
        }
        double extentWidth = std::fabs(high[0] - low[0]);
        double extentHeight = std::fabs(high[1] - low[1]);
        // On a linear axis the size does not depend on the place: measure it from a
        // fixed point so equal boxes give bit-identical sizes.
        GOAxisPixelMapping::Vec3 origin { 0, 0, 0 };
        GOAxisPixelMapping::Vec3 corner { 0, 0, 0 };
        if (mapping.windowToData(0, 0, depth, origin)
            && mapping.windowToData(maxX - minX, maxY - minY, depth, corner)) {
            if (!axis->stringCheck(GO_X_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOG_STR)) {
                extentWidth = std::fabs(corner[0] - origin[0]);
            }
            if (!axis->stringCheck(GO_Y_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOG_STR)) {
                extentHeight = std::fabs(corner[1] - origin[1]);
            }
        }
        return { std::min(low[0], high[0]), std::min(low[1], high[1]), extentWidth, extentHeight };
    }
    // Other units: relative to the axes box (or to the figure without axes).
    double originX = 0;
    double originY = 0;
    double canvasWidth = width;
    double canvasHeight = height;
    if (axis) {
        std::vector<double> box = axis->textFramePixels(gc);
        if (box.size() < 4) {
            return none;
        }
        originX = box[0];
        originY = box[1];
        canvasWidth = box[2];
        canvasHeight = box[3];
    }
    double left = minX - originX;
    double bottom = minY - originY;
    if (units == GO_PROPERTY_VALUE_PIXELS_STR) {
        // Pixel positions start at 1, as for Position.
        return { left + 1, bottom + 1, maxX - minX, maxY - minY };
    }
    return convertFromPixels(
        units, left, bottom, maxX - minX, maxY - minY, canvasWidth, canvasHeight);
}
//=============================================================================
// Extent is read-only and computed on read, so it follows the current layout.
class GOTextExtentProperty : public GOFourVectorProperty
{
    GOText* m_text;

public:
    explicit GOTextExtentProperty(GOText* text) : m_text(text) { }
    ArrayOf
    get() override
    {
        std::vector<double> extent = m_text->computeExtent();
        _data = extent;
        return ArrayOf::doubleRowVector(extent);
    }
};
//=============================================================================
bool
GOText::anchorPixels(
    RenderInterface& gc, int& x, int& y, double* exactX, double* exactY, bool plain)
{
    std::vector<double> pos(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
    // While its axes paints, a ruler label holds box coordinates whatever its Units.
    const bool paintedLabel = !plain && axisLabelText(this);
    // Pixel positions start at 1.
    const double origin
        = stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR) ? 1.0 : 0.0;
    std::vector<double> mapped;
    bool mappedInPixels = false;
    GOAxis* axis = getParentAxis();
    if (axis) {
        GOUnitsProperty* unitsProperty
            = static_cast<GOUnitsProperty*>(findProperty(GO_UNITS_PROPERTY_NAME_STR));
        if (paintedLabel) {
            mapped = axis->reMap(pos, true);
        } else if (unitsProperty->isEqual(GO_PROPERTY_VALUE_NORMALIZED_STR)) {
            std::vector<double> axisPosition = axis->textFramePixels(gc);
            if (axisPosition.size() < 4 || pos.size() < 2) {
                return false;
            }
            double z = (pos.size() >= 3) ? pos[2] : 0.0;
            mapped = { axisPosition[0] + pos[0] * axisPosition[2],
                axisPosition[1] + pos[1] * axisPosition[3], z };
            mappedInPixels = true;
        } else if (!unitsProperty->isEqual(GO_PROPERTY_VALUE_DATA_STR)) {
            std::vector<double> axisPosition = axis->textFramePixels(gc);
            if (axisPosition.size() < 4 || pos.size() < 2) {
                return false;
            }
            std::wstring units = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
            auto pixel = offsetOnSurface(this, units, pos[0] - origin, pos[1] - origin,
                axisPosition[2], axisPosition[3], gc.width(), gc.height());
            double z = (pos.size() >= 3) ? pos[2] : 0.0;
            mapped = { axisPosition[0] + pixel.first, axisPosition[1] + pixel.second, z };
            mappedInPixels = true;
        } else {
            // Data-unit text must follow the axis scale: apply the log mapping on
            // log-scaled axes (forceLinearScale == false) like lines and other data
            // children. Forcing linear scale dropped titles and text() on semilogx,
            // semilogy and loglog axes off the projection.
            //
            // Axis X/Y/Z labels are the exception: they carry normalized box coordinates
            // and are painted under a plain 0..1 ortho projection, so they map linearly on
            // log axes too.
            mapped = axis->reMap(pos, false);
        }
    } else {
        GOGObjectsProperty* parent
            = static_cast<GOGObjectsProperty*>(findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
        if (!parent || parent->data().empty()) {
            return false;
        }
        int64 parentHandle = parent->data()[0];
        if (parentHandle < HANDLE_OFFSET_OBJECT) {
            GOFigure* fig = findGOFigure(parentHandle);
            if (!fig || pos.size() < 2) {
                return false;
            }
            std::wstring units = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
            auto pixel = offsetOnSurface(this, units, pos[0] - origin, pos[1] - origin, gc.width(),
                gc.height(), gc.width(), gc.height());
            double z = (pos.size() >= 3) ? pos[2] : 0.0;
            mapped = { pixel.first, pixel.second, z };
            mappedInPixels = true;
        } else {
            GraphicsObject* parentObject = findGraphicsObject(parentHandle, false);
            if (!parentObject || parentObject->getType() != GO_PROPERTY_VALUE_TILED_LAYOUT_STR) {
                return false;
            }
            std::vector<double> layoutPosition
                = parentObject->findVectorDoubleProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR);
            if (layoutPosition.size() < 4 || pos.size() < 2) {
                return false;
            }

            // Convert the layout outer position to pixels, so the result does not depend
            // on the current projection/viewport (which may be an axes viewport).
            std::wstring units = parentObject->findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
            double layoutX = layoutPosition[0];
            double layoutY = layoutPosition[1];
            double layoutW = layoutPosition[2];
            double layoutH = layoutPosition[3];
            std::tie(layoutX, layoutY) = offsetOnSurface(
                this, units, layoutX, layoutY, gc.width(), gc.height(), gc.width(), gc.height());
            std::tie(layoutW, layoutH) = offsetOnSurface(
                this, units, layoutW, layoutH, gc.width(), gc.height(), gc.width(), gc.height());

            double z = (pos.size() >= 3) ? pos[2] : 0.0;
            mapped = { layoutX + pos[0] * layoutW, layoutY + pos[1] * layoutH, z };
            mappedInPixels = true;
        }
    }
    bool isAxisTitle = axisTitleText(this);
    if (mappedInPixels) {
        if (isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)) {
            mapped[0] += subplotTextXOffsetPixels(this);
            mapped[1] += subplotTextYOffsetPixels(this);
        }
        x = (int)mapped[0];
        y = (int)mapped[1];
        if (exactX && exactY) {
            *exactX = mapped[0];
            *exactY = mapped[1];
        }
    } else {
        gc.toPixels(mapped[0], mapped[1], mapped[2], x, y);
        if (exactX && exactY) {
            gc.toPixels(mapped[0], mapped[1], mapped[2], *exactX, *exactY);
        }
    }
    if (isAxisTitle) {
        int offset = axisTitleYOffsetPixels(this);
        y += offset;
        if (exactY) {
            *exactY += offset;
        }
    }
    return true;
}
//=============================================================================
bool
GOText::userAnchorPixels(RenderInterface& gc, double& x, double& y)
{
    int pixelX = 0;
    int pixelY = 0;
    return anchorPixels(gc, pixelX, pixelY, &x, &y, true);
}
//=============================================================================
void
GOText::setLayoutDataPosition(double x, double y, double z)
{
    std::vector<double> position = { x, y, z };
    const std::wstring units = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    GOAxis* axis = getParentAxis();
    GOFigure* figure = getParentFigure();
    if (units != GO_PROPERTY_VALUE_DATA_STR) {
        bool converted = false;
        if (axis && figure && figure->getLayoutWidth() > 0 && figure->getLayoutHeight() > 0) {
            axis->updateStateIfDirty();
            RenderWeb gc(0, 0, figure->getLayoutWidth(), figure->getLayoutHeight(), false);
            axis->setupProjectionOnly(gc, false);
            GOAxisPixelMapping mapping;
            std::vector<double> box = axis->textFramePixels(gc);
            double ox = 0.;
            double oy = 0.;
            converted = mapping.initialize(axis, gc) && box.size() >= 4
                && textPositionToOffset(GO_PROPERTY_VALUE_DATA_STR, position, box, &mapping, ox, oy)
                && textOffsetToPosition(units, ox, oy, 0., box, &mapping, position);
            position[2] = 0.;
        }
        if (!converted) {
            // no frame to convert with: the text goes back to data units
            setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR);
            position = { x, y, z };
        }
    }
    setThreeVectorDefault(GO_POSITION_PROPERTY_NAME_STR, position[0], position[1], position[2]);
}
//=============================================================================
void
GOText::setLayoutBoxPosition(double widthShare, double gapAbove)
{
    GOAxis* axis = getParentAxis();
    GOFigure* figure = getParentFigure();
    if (!axis || !figure || figure->getLayoutWidth() <= 0 || figure->getLayoutHeight() <= 0) {
        return;
    }
    axis->updateStateIfDirty();
    RenderWeb gc(0, 0, figure->getLayoutWidth(), figure->getLayoutHeight(), false);
    axis->setupProjectionOnly(gc, false);
    GOAxisPixelMapping mapping;
    std::vector<double> box = axis->textFramePixels(gc, true);
    if (!mapping.initialize(axis, gc) || box.size() < 4) {
        return;
    }
    const double ox = widthShare * box[2];
    const double oy = box[3] + gapAbove;
    std::vector<double> position(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
    position.resize(3, 0.);
    const std::wstring units = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    if (units == GO_PROPERTY_VALUE_DATA_STR) {
        // the title is read back where it is drawn, above the box as drawn, at the depth
        // halfway between the near and far corners of the box once projected, which the
        // perspective divide moves towards the near corner
        const std::vector<double> drawn = axis->projectedBoxPixels(gc);
        const std::vector<double>& frame = drawn.empty() ? box : drawn;
        const double nearDepth = mapping.nearDepth();
        const double farDepth = mapping.farDepth();
        const double depth
            = axis->stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR)
            ? 2. * nearDepth * farDepth / (nearDepth + farDepth)
            : (nearDepth + farDepth) / 2.;
        GOAxisPixelMapping::Vec3 data { 0, 0, 0 };
        if (!mapping.windowToData(
                frame[0] + widthShare * frame[2], frame[1] + frame[3] + gapAbove, depth, data)) {
            return;
        }
        position = { data[0], data[1], data[2] };
    } else {
        if (!textOffsetToPosition(units, ox, oy, 0., box, &mapping, position)) {
            return;
        }
        position[2] = 0.;
    }
    setThreeVectorDefault(GO_POSITION_PROPERTY_NAME_STR, position[0], position[1], position[2]);
}
//=============================================================================
bool
GOText::refreshAutoLabelPosition()
{
    GOAxis* axis = getParentAxis();
    if (!axis || !axisLabelText(this)) {
        return false;
    }
    if (!isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR)) {
        return true;
    }
    axis->updateStateIfDirty();
    if (!axis->is2D()) {
        // a label of a 3D view is at the depth of the middle of its ruler
        std::vector<double> position;
        if (!axis->autoLabelPosition3D(this, position) || position.size() < 3) {
            return false;
        }
        if (!stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR)) {
            GOFigure* figure = getParentFigure();
            if (!figure || figure->getLayoutWidth() <= 0 || figure->getLayoutHeight() <= 0) {
                return false;
            }
            RenderWeb gc(0, 0, figure->getLayoutWidth(), figure->getLayoutHeight(), false);
            axis->setupProjectionOnly(gc, false);
            GOAxisPixelMapping mapping;
            const std::vector<double> box = axis->textFramePixels(gc);
            if (!mapping.initialize(axis, gc) || box.size() < 4) {
                return false;
            }
            const GOAxisPixelMapping::Vec3 window = mapping.dataToWindow(position);
            std::vector<double> converted = { 0., 0., 0. };
            if (!textOffsetToPosition(findStringProperty(GO_UNITS_PROPERTY_NAME_STR),
                    window[0] - box[0], window[1] - box[1], window[2], box, &mapping, converted)) {
                return false;
            }
            position = converted;
        }
        static_cast<GOThreeVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR))
            ->value(position[0], position[1], position[2]);
        clearChanged(GO_POSITION_PROPERTY_NAME_STR);
        return true;
    }
    GOFigure* figure = getParentFigure();
    if (!figure || figure->getLayoutWidth() <= 0 || figure->getLayoutHeight() <= 0) {
        return false;
    }
    RenderWeb gc(0, 0, figure->getLayoutWidth(), figure->getLayoutHeight(), false);
    axis->setupProjectionOnly(gc, false);
    GOAxisPixelMapping mapping;
    if (!mapping.initialize(axis, gc)) {
        return false;
    }
    std::vector<double> box = axis->textFramePixels(gc);
    double x = 0.;
    double y = 0.;
    if (box.size() < 4 || !axis->rulerLabelBoxAnchor(this, box, x, y)) {
        return false;
    }
    std::vector<double> position = { 0., 0., 0. };
    const double depth = mapping.dataToWindow({ 0., 0., 0. })[2];
    if (!textOffsetToPosition(findStringProperty(GO_UNITS_PROPERTY_NAME_STR), x - box[0],
            y - box[1], depth, box, &mapping, position)) {
        return false;
    }
    if (stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR)) {
        // along its ruler the label is at the middle of the limits, without pixel rounding
        const bool xRuler = axisReferencesText(axis, GO_X_LABEL_PROPERTY_NAME_STR, this);
        const std::vector<double> limits = axis->findVectorDoubleProperty(
            xRuler ? GO_X_LIM_PROPERTY_NAME_STR : GO_Y_LIM_PROPERTY_NAME_STR);
        const bool logScale = axis->stringCheck(
            xRuler ? GO_X_SCALE_PROPERTY_NAME_STR : GO_Y_SCALE_PROPERTY_NAME_STR,
            GO_PROPERTY_VALUE_LOG_STR);
        if (limits.size() >= 2 && std::isfinite(limits[0]) && std::isfinite(limits[1])) {
            const bool geometric = logScale && limits[0] > 0. && limits[1] > 0.;
            position[xRuler ? 0 : 1]
                = geometric ? std::sqrt(limits[0] * limits[1]) : (limits[0] + limits[1]) / 2.;
        }
    }
    static_cast<GOThreeVectorProperty*>(findProperty(GO_POSITION_PROPERTY_NAME_STR))
        ->value(position[0], position[1], 0.);
    clearChanged(GO_POSITION_PROPERTY_NAME_STR);
    return true;
}
//=============================================================================
void
GOText::measureBox(RenderInterface& gc, const FontSpec& paintFont,
    RenderInterface::AlignmentFlag xalign, RenderInterface::AlignmentFlag yalign, int& width,
    int& height, int& xoffset, int& yoffset, TexBlockLayout* layout)
{
    if (texScript) {
        // Multi-run layout of true super/subscript runs. The background/edge box uses
        // the total block extent, like measureText's alignment model, so it hugs the
        // runs for every alignment.
        TexBlockLayout blockLayout = markupBlockLayout(text, latexScript, paintFont);
        remeasureTexBlockLayout(gc, blockLayout);
        width = static_cast<int>(std::lround(blockLayout.totalWidth));
        height = static_cast<int>(std::lround(blockLayout.topAbove + blockLayout.botBelow));
        xoffset = 0;
        yoffset = -height;
        if (xalign == RenderInterface::Mean) {
            xoffset -= width / 2;
        } else if (xalign == RenderInterface::Max) {
            xoffset -= width;
        }
        if (yalign == RenderInterface::Mean) {
            yoffset += height / 2;
        } else if (yalign == RenderInterface::Min) {
            yoffset += height;
        }
        if (layout) {
            *layout = blockLayout;
        }
    } else {
        gc.measureText(text, paintFont, xalign, yalign, width, height, xoffset, yoffset);
    }
}
//=============================================================================
GOText::GOText()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOText::~GOText() { }
//=============================================================================
int
GOText::getTextHeightInPixels()
{
    updateState();
    // the line height the reference lays its axes decorations out with: rounded ascent and
    // rounded descent (20 pixels for a 13 point bold title, where their rounded sum is 19)
    return static_cast<int>(goLayoutLineHeight(fnt));
}
//=============================================================================
double
GOText::getLineBlockHeightInPixels()
{
    updateState();
    if (latexScript) {
        // the reference makes room for the whole box of a math layout
        const std::vector<double> box = findVectorDoubleProperty(GO_BOUNDING_BOX_PROPERTY_NAME_STR);
        if (box.size() >= 4 && box[3] > 0.) {
            return box[3];
        }
    }
    return static_cast<double>(getTextHeightInPixels());
}
//=============================================================================
void
GOText::constructProperties()
{
    registerBaseProperties(this);
    registerStandardContainerProperties(this);
    registerProperty(new GOFourVectorProperty, GO_BOUNDING_BOX_PROPERTY_NAME_STR);
    registerProperty(new GOTextStringProperty, GO_STRING_PROPERTY_NAME_STR);
    registerProperty(new GOTextExtentProperty(this), GO_EXTENT_PROPERTY_NAME_STR, false);
    registerProperty(new GOAlignHorizProperty, GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(
        new GOAutoManualProperty, GO_HORIZONTAL_ALIGNMENT_MODE_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOTextPositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_POSITION_MODE_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOScalarProperty, GO_ROTATION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_ROTATION_MODE_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOAlignVertProperty, GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(
        new GOAutoManualProperty, GO_VERTICAL_ALIGNMENT_MODE_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOColorProperty, GO_BACKGROUND_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOLineStyleProperty, GO_LINE_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_MARGIN_PROPERTY_NAME_STR);
    registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOFontSizeProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOFontUnitsProperty, GO_FONT_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOFontWeightProperty, GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    for (const auto& fontMode : fontModePropertyPairs()) {
        registerProperty(new GOAutoManualProperty, fontMode.second, true, false);
    }
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOTextInterpreterProperty, GO_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_FONT_SMOOTHING_PROPERTY_NAME_STR);

    registerCommonProperties(this);
    sortProperties();
}
//=============================================================================
void
GOText::setupDefaults()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(
        GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR);
    setRestrictedStringDefault(
        GO_HORIZONTAL_ALIGNMENT_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_POSITION_PROPERTY_NAME_STR, 0, 0, 0);
    setRestrictedStringDefault(GO_POSITION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_ROTATION_PROPERTY_NAME_STR, 0);
    setRestrictedStringDefault(GO_ROTATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR);
    setRestrictedStringDefault(
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MIDDLE_STR);
    setRestrictedStringDefault(
        GO_VERTICAL_ALIGNMENT_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR, -1, -1, -1);
    setThreeVectorDefault(GO_EDGE_COLOR_PROPERTY_NAME_STR, -1, -1, -1);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setRestrictedStringDefault(GO_LINE_STYLE_PROPERTY_NAME_STR, L"-");
    setScalarDoubleDefault(GO_MARGIN_PROPERTY_NAME_STR, 3);
    setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, L"Helvetica");
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10);
    setRestrictedStringDefault(GO_FONT_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POINTS_STR);
    setRestrictedStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    for (const auto& fontMode : fontModePropertyPairs()) {
        setRestrictedStringDefault(fontMode.second, GO_PROPERTY_VALUE_AUTO_STR);
    }
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 33.0 / 255.0, 33.0 / 255.0, 33.0 / 255.0);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setRestrictedStringDefault(GO_FONT_SMOOTHING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    fnt.antialias = true;
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    initializeCommonProperties(this);
    // Text defaults to unclipped, unlike most objects: text annotations may draw
    // beyond the axes box. Override the common 'on' default.
    setRestrictedStringDefault(GO_CLIPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
void
GOText::paintMe(RenderInterface& gc)
{
    if (isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR) && isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)
        && !subplotTextParentIsTiledLayout(this)) {
        GOScalarProperty* fontsize
            = static_cast<GOScalarProperty*>(findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
        fontsize->data(subplotTextAutoFontSize(getParentFigure()));
    }
    updateState();
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    GOAxis* axis = getParentAxis();
    bool isAxisTitle = axisTitleText(this);
    const bool isAxisSubtitle
        = axis && axisReferencesText(axis, GO_SUBTITLE_PROPERTY_NAME_STR, this);
    const bool placedAboveBox3D = (isAxisTitle || isAxisSubtitle) && axis && !axis->is2D()
        && isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR);
    // the box of a 3D view as drawn, measured while the axes projection is still set and
    // before the anchor, the last point projected, which a 3D text keeps
    const std::vector<double> projectedBox
        = placedAboveBox3D ? axis->projectedBoxPixels(gc) : std::vector<double>();
    int pixelX = 0;
    int pixelY = 0;
    double exactX = 0.;
    double exactY = 0.;
    if (!anchorPixels(gc, pixelX, pixelY, &exactX, &exactY)) {
        return;
    }
    // a ruler label of a 3D view is drawn at its exact anchor, as its axes measured it
    const bool exactAnchor = axis && !axis->is2D() && axisLabelText(this);
    double x = exactAnchor ? exactX : pixelX;
    double y = exactAnchor ? exactY : pixelY;
    gc.setupDirectDraw();
    FontSpec paintFont = textPaintFont(fnt, isAxisTitle);
    double margin = pointsToPixels(findScalarDoubleProperty(GO_MARGIN_PROPERTY_NAME_STR));
    RenderInterface::AlignmentFlag xalign, yalign;
    textAlignmentFlags(this, xalign, yalign, texScript);
    {
        const double drop = baselineAnchorDrop(this, paintFont, texScript);
        const double angle = findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR) * M_PI / 180.0;
        x += static_cast<int>(std::lround(drop * std::sin(angle)));
        y -= static_cast<int>(std::lround(drop * std::cos(angle)));
    }
    int textwidth;
    int textheight;
    int textxoffset;
    int textyoffset;
    TexBlockLayout blockLayout;
    measureBox(gc, paintFont, xalign, yalign, textwidth, textheight, textxoffset, textyoffset,
        &blockLayout);
    if (placedAboveBox3D) {
        // The projected 3-D title may leave the frame when the camera is
        // orbited to a side view.  This is independent of the CSS size of an
        // inline figure: the shared renderer still paints in the figure's
        // native pixel frame before the WebView/WebAssembly client scales it.
        // Clamp the measured anchor in that frame so every orientation keeps
        // the title visible, including the regular desktop renderer.
        const int margin = std::max(4, textheight / 3);
        const int minX = margin + textwidth / 2;
        const int maxX = std::max(minX, static_cast<int>(gc.width()) - margin - textwidth / 2);
        // the axes makes room for its title: only keep it inside the frame
        const int maxY = std::max(0, static_cast<int>(gc.height()) - textheight);
        if (xalign == RenderInterface::Mean) {
            if (x < minX || x > maxX) {
                x = (minX + maxX) / 2;
            }
        } else if (xalign == RenderInterface::Max) {
            if (x < margin + textwidth || x > static_cast<int>(gc.width()) - margin) {
                x = static_cast<int>(gc.width()) - margin;
            }
        } else if (x < margin || x > static_cast<int>(gc.width()) - margin - textwidth) {
            x = margin;
        }
        // A 3D title sits above the box as drawn, centered on it: it follows the box as the
        // view pans or zooms.
        std::vector<double> axesBox
            = projectedBox.empty() ? axis->textFramePixels(gc) : projectedBox;
        if (axesBox.size() >= 4 && std::isfinite(axesBox[0]) && std::isfinite(axesBox[1])
            && std::isfinite(axesBox[2]) && std::isfinite(axesBox[3])) {
            const int boxLeft = static_cast<int>(std::lround(axesBox[0]));
            const int boxWidth = static_cast<int>(std::lround(axesBox[2]));
            if (xalign == RenderInterface::Mean) {
                x = boxLeft + boxWidth / 2;
            } else if (xalign == RenderInterface::Max) {
                x = boxLeft + boxWidth;
            } else {
                x = boxLeft;
            }
            const double textBottom
                = axesBox[1] + axesBox[3] + axis->titleGapAbovePlotBox(isAxisTitle);
            // the title of a 3D view follows its box out of the frame, as a zoom pushes it
            y = projectedBox.empty() ? std::min(maxY, static_cast<int>(std::lround(textBottom)))
                                     : static_cast<int>(std::lround(textBottom));
        } else {
            y = maxY;
        }
    }
    double rotation = findScalarDoubleProperty(GO_ROTATION_PROPERTY_NAME_STR);
    double costheta = cos(-rotation * M_PI / 180.0);
    double sintheta = sin(-rotation * M_PI / 180.0);
    int x1 = (int)(x + (textxoffset - margin) * costheta + (textyoffset - margin) * sintheta);
    int y1 = (int)(y - (textxoffset - margin) * sintheta + (textyoffset - margin) * costheta);
    double hdelx = (textwidth + 2 * margin) * costheta;
    double hdely = -(textwidth + 2 * margin) * sintheta;
    double vdelx = (textheight + 2 * margin) * sintheta;
    double vdely = (textheight + 2 * margin) * costheta;
    GOColorProperty* bc
        = static_cast<GOColorProperty*>(findProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR));
    if (!bc->isNone()) {
        gc.color(bc->data());
        gc.quad(x1, y1, 0, x1 + hdelx, y1 + hdely, 0, x1 + hdelx + vdelx, y1 + hdely + vdely, 0,
            x1 + vdelx, y1 + vdely, 0);
    }
    GOColorProperty* ec
        = static_cast<GOColorProperty*>(findProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR));
    if (!ec->isNone()) {
        gc.color(ec->data());
        gc.setLineStyle(
            (static_cast<GOLineStyleProperty*>(findProperty(GO_LINE_STYLE_PROPERTY_NAME_STR)))
                ->data());
        gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
        gc.quadline(x1, y1, 0, x1 + hdelx, y1 + hdely, 0, x1 + hdelx + vdelx, y1 + hdely + vdely, 0,
            x1 + vdelx, y1 + vdely, 0);
    }
    GOColorProperty* tc = static_cast<GOColorProperty*>(findProperty(GO_COLOR_PROPERTY_NAME_STR));
    if (texScript) {
        drawTexBlockLayout(gc, x, y, blockLayout, tc->data(), xalign, yalign, rotation);
    } else {
        gc.putText(x, y, text, tc->data(), xalign, yalign, paintFont, rotation);
    }
    gc.releaseDirectDraw();
}
//=============================================================================
bool
GOText::plainPaint(FontSpec& font, std::wstring& string)
{
    updateState();
    if (texScript || text.find(L'\n') != std::wstring::npos
        || stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return false;
    }
    font = textPaintFont(fnt, axisTitleText(this));
    string = text;
    return true;
}
//=============================================================================
std::vector<double>
GOText::getLimits()
{
    if (!stringCheck(GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
        || !stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR)) {
        return {};
    }
    std::vector<double> position(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
    if (position.size() < 2) {
        return {};
    }
    double z = position.size() > 2 ? position[2] : 0.;
    return { position[0], position[0], position[1], position[1], z, z, 0., 0., 0., 0. };
}
//=============================================================================
void
GOText::updateState()
{
    // the title of a bubble legend sizes its box: the legend lays out again
    struct BubbleLegendTitleNotifier
    {
        GOText* text;
        const bool changed;
        ~BubbleLegendTitleNotifier()
        {
            if (!changed) {
                return;
            }
            auto* parent = static_cast<GOGObjectsProperty*>(
                text->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
            if (!parent || parent->data().size() != 1
                || isDeletedGraphicsObject(parent->data()[0])) {
                return;
            }
            if (auto* legend
                = dynamic_cast<GOBubbleLegend*>(findGraphicsObject(parent->data()[0], false))) {
                try {
                    legend->updateState();
                } catch (...) {
                }
            }
        }
    } bubbleLegendTitleNotifier { this,
        hasChanged(GO_STRING_PROPERTY_NAME_STR) || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)
            || hasChanged(GO_FONT_WEIGHT_PROPERTY_NAME_STR) };
    convertPositionOnUnitsChange();
    bool wasStateInitialized = stateInitialized;
    // A user change to Rotation / HorizontalAlignment / VerticalAlignment flips
    // the hidden <Name>Mode from auto to manual, which freezes that attribute
    // against the axes' automatic label-orientation layout. Setup-time defaults must
    // not count, so this runs only once the object is initialized. The flag is
    // cleared at once so an auto value written by the owning axes (which also marks
    // the property modified) is not mistaken for a user set.
    if (stateInitialized) {
        // A value given by the user turns its mode to manual, unless the same set gave the
        // mode; a user-set Position pins an axes title against its automatic layout.
        const std::pair<const wchar_t*, const wchar_t*> placements[] = {
            { GO_POSITION_PROPERTY_NAME_STR, GO_POSITION_MODE_PROPERTY_NAME_STR },
            { GO_ROTATION_PROPERTY_NAME_STR, GO_ROTATION_MODE_PROPERTY_NAME_STR },
            { GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR,
                GO_HORIZONTAL_ALIGNMENT_MODE_PROPERTY_NAME_STR },
            { GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR,
                GO_VERTICAL_ALIGNMENT_MODE_PROPERTY_NAME_STR },
        };
        bool placementChanged = false;
        bool positionBackToAuto = false;
        for (const auto& placement : placements) {
            const bool modeGiven = hasChanged(placement.second);
            if (hasChanged(placement.first)) {
                if (!modeGiven) {
                    toManual(placement.second);
                }
                clearChanged(placement.first);
                placementChanged = true;
            }
            if (modeGiven) {
                placementChanged = true;
                positionBackToAuto = positionBackToAuto
                    || (placement.first == std::wstring(GO_POSITION_PROPERTY_NAME_STR)
                        && isAuto(placement.second));
            }
            clearChanged(placement.second);
        }
        // A label turned or moved by the user: its axes aligns it and makes room for it.
        // A title given back to its axes takes its place again.
        if (placementChanged) {
            GOAxis* axis = getParentAxis();
            if (axis && axisLabelText(this)) {
                axis->labelOrientationChanged();
            } else if (axis && positionBackToAuto && isAxisDecorationText(axis, this)) {
                axis->syncTitleTextLayout();
                axis->refitPlotBox();
            }
        }
    }
    convertLabelFontSizeFromAxesUnits(this, stateInitialized);
    convertFontSizeOnUserUnitsChange(this);
    const std::vector<std::wstring>& fontProperties = fontStatePropertyNames();
    const std::vector<std::wstring>& textProperties = textContentPropertyNames();
    bool subplotTextFontModeChanged = isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)
        && hasChanged(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
    // A user font value turns its mode to manual, unless the same set gave the mode.
    if (!isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)) {
        for (const auto& fontMode : fontModePropertyPairs()) {
            if (stateInitialized && hasChanged(fontMode.first) && !hasChanged(fontMode.second)) {
                toManual(fontMode.second);
            }
            clearChanged(fontMode.second);
        }
        if (stateInitialized && haveProperty(GO_COLOR_MODE_PROPERTY_NAME_STR)
            && hasChanged(GO_COLOR_PROPERTY_NAME_STR)
            && !hasChanged(GO_COLOR_MODE_PROPERTY_NAME_STR)) {
            toManual(GO_COLOR_MODE_PROPERTY_NAME_STR);
        }
        // Clear the Color change flag like the blocks above: a stale flag would
        // re-run the auto->manual flip on a later updateState and override a
        // ColorMode restored by openfig (or set together with Color).
        clearChanged(GO_COLOR_PROPERTY_NAME_STR);
    }
    bool fontChanged
        = !stateInitialized || hasChanged(fontProperties) || subplotTextFontModeChanged;
    bool textChanged = !stateInitialized || hasChanged(textProperties);
    if (!fontChanged && !textChanged) {
        return;
    }

    if (isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR) && hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        toManual(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
    }

    if (fontChanged) {
        if (!stateInitialized || hasChanged(GO_FONT_NAME_PROPERTY_NAME_STR)) {
            GOStringProperty* fontname
                = static_cast<GOStringProperty*>(findProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
            fnt.family = resolveRootFontName(fontname->data());
        }
        if (!stateInitialized || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)
            || hasChanged(GO_FONT_UNITS_PROPERTY_NAME_STR) || subplotTextFontModeChanged) {
            GOScalarProperty* fontsize
                = static_cast<GOScalarProperty*>(findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
            GOFontUnitsProperty* fontUnits
                = static_cast<GOFontUnitsProperty*>(findProperty(GO_FONT_UNITS_PROPERTY_NAME_STR));
            double fontSize = fontsize->data();
            if (!fontUnits->isEqual(GO_PROPERTY_VALUE_PIXELS_STR)) {
                fontSize = fontSizeInPoints(this);
            }
            if (isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)) {
                fontSize *= subplotTextQtFontScale(this);
            }
            if (fontUnits->isEqual(GO_PROPERTY_VALUE_PIXELS_STR)) {
                fnt.pixelSize = std::round(fontSize);
                fnt.pointSizeF = 0;
            } else {
                fnt.pointSizeF = goFontPointsToPointSize(fontSize);
                fnt.pixelSize = 0;
            }
            if (isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)) {
                fnt.stretch = subplotTextQtFontStretch(this) / 100.0;
            }
        }
        if (!stateInitialized || hasChanged(GO_FONT_SMOOTHING_PROPERTY_NAME_STR)) {
            GOOnOffProperty* fontSmoothingProperty
                = static_cast<GOOnOffProperty*>(findProperty(GO_FONT_SMOOTHING_PROPERTY_NAME_STR));
            fnt.antialias = fontSmoothingProperty->asBool();
        }
        if (!stateInitialized || hasChanged(GO_FONT_ANGLE_PROPERTY_NAME_STR)) {
            GOFontAngleProperty* fontangle
                = static_cast<GOFontAngleProperty*>(findProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR));
            fnt.italic = fontangle->isEqual(GO_PROPERTY_VALUE_ITALIC_STR)
                || fontangle->isEqual(GO_PROPERTY_VALUE_OBLIQUE_STR);
        }
        if (!stateInitialized || hasChanged(GO_FONT_WEIGHT_PROPERTY_NAME_STR)) {
            GOFontWeightProperty* fontweight = static_cast<GOFontWeightProperty*>(
                findProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR));
            int weight = FontSpec::WeightNormal;
            if (fontweight->isEqual(GO_PROPERTY_VALUE_BOLD_STR)) {
                weight = FontSpec::WeightBold;
            }
            if (fontweight->isEqual(GO_PROPERTY_VALUE_LIGHT_STR)) {
                weight = FontSpec::WeightLight;
            }
            if (fontweight->isEqual(GO_PROPERTY_VALUE_DEMI_STR)) {
                weight = FontSpec::WeightDemiBold;
            }
            fnt.setWeight(weight);
        }
    }
    if (textChanged) {
        GOStringProperty* txt
            = static_cast<GOStringProperty*>(findProperty(GO_STRING_PROPERTY_NAME_STR));
        GOTextInterpreterProperty* textInterpreter = static_cast<GOTextInterpreterProperty*>(
            findProperty(GO_INTERPRETER_PROPERTY_NAME_STR));
        texScript = false;
        latexScript = false;
        const TEXT_INTERPRETER_FORMAT interpreter = textInterpreter->getAsEnum();
        if (interpreter == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP) {
            // LaTeX is set by the math layout; a string it cannot read is drawn as it is
            text = txt->data();
            if (text.find(L'\n') == std::wstring::npos && latexIsReadable(text)) {
                texScript = true;
                latexScript = true;
            }
        } else if (interpreter == TEXT_INTERPRETER_FORMAT::TEX_MARKUP) {
            const std::wstring raw = txt->data();
            // Lay out the runs of a single-line string. A multi-line string keeps the
            // Unicode-glyph approximation, since the run layout does not model line breaks;
            // a string the interpreter cannot read is drawn as it is.
            if (texUsesRunLayout(raw)) {
                texScript = true;
                text = raw;
            } else {
                text = texToUnicode(raw);
            }
        } else {
            text = txt->data();
        }
    }
    double textWidth = 0.;
    double textHeight = 0.;
    double descent = goFontDescent(fnt);
    if (texScript) {
        // a marked-up string keeps the fractional advance of its runs
        TexBlockLayout layout = markupBlockLayout(text, latexScript, fnt);
        textWidth = layout.totalWidth;
        textHeight = layout.topAbove + layout.botBelow;
        descent = layout.botBelow;
    } else {
        int width = 0;
        int height = 0;
        measureGOText(text, fnt, width, height);
        textWidth = width;
        textHeight = height;
    }
    // An empty string occupies nothing (Qt reported [0 -1 0 0] here).
    const bool emptyBox = text.empty() || textWidth <= 0;
    double left = 0.;
    double bottom = emptyBox ? 0. : -descent;
    double width = emptyBox ? 0. : textWidth;
    double height = emptyBox ? 0. : textHeight;
    setFourVectorDefault(GO_BOUNDING_BOX_PROPERTY_NAME_STR, left, bottom, width, height);
    stateInitialized = true;
    clearChanged(fontProperties);
    clearChanged(textProperties);
    // Sweep the orientation flags (marked modified by the setup-time defaults on
    // the first pass) so a later pass does not read them as a user change. Genuine
    // user changes are caught and cleared by the auto->manual block at the top of
    // updateState.
    clearChanged(GO_ROTATION_PROPERTY_NAME_STR);
    clearChanged(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    clearChanged(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    // A title/subtitle string appearing or disappearing changes the title's
    // vertical offset (it shifts up for a subtitle), so recompute the title layout
    // on text changes too.
    markParentTitleLayoutChanged(this, wasStateInitialized && (fontChanged || textChanged));
    // A label or a title changes the room the axes needs around its plot box.
    if (fontChanged || textChanged) {
        GOAxis* axis = getParentAxis();
        if (axis && isAxisDecorationText(axis, this)) {
            axis->syncUiAxesInnerPosition();
            axis->refitPlotBox();
        }
    }
}
//=============================================================================
// A FontSize the user gives to an x, y or z label of a uiaxes not shown yet is in the font
// units of the axes (pixels); it is kept in those of the label.
static void
convertLabelFontSizeFromAxesUnits(GOText* text, bool stateInitialized)
{
    if (!stateInitialized || text->isFontSizeSettled()
        || !text->hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)
        || text->hasChanged(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)
        || !text->isAuto(GO_FONT_UNITS_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    GOAxis* axis = text->getParentAxis();
    if (!axis || !axis->usesUiAxesLayout() || !axisLabelText(text)) {
        return;
    }
    auto* units = static_cast<GOFontUnitsProperty*>(
        text->findProperty(GO_FONT_UNITS_PROPERTY_NAME_STR, false));
    auto* size = dynamic_cast<GOFontSizeProperty*>(
        text->findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR, false));
    if (!units || !size) {
        return;
    }
    if (text->hasChanged(GO_FONT_UNITS_PROPERTY_NAME_STR)) {
        // A FontSize given after FontUnits in the same set is already in the new units.
        if (size->getSetOrder() > units->getSetOrder()) {
            return;
        }
        units->takePendingFrom();
    }
    const std::wstring axesUnits = axis->findStringProperty(GO_FONT_UNITS_PROPERTY_NAME_STR);
    size->data(convertFontSizeUnits(
        size->data(), axesUnits, units->data(), fontUnitsReferenceHeight(text)));
}
//=============================================================================
// The text box is anchored by its bottom for the 'baseline' and 'cap' alignments: how far
// down the anchor goes, in pixels, to put the baseline or the top of the capitals on it. A
// marked-up text has its bottom on the anchor for 'baseline', its top for 'cap'.
static double
baselineAnchorDrop(GraphicsObject* text, const FontSpec& font, bool markup)
{
    if (markup) {
        return 0.;
    }
    // capital height of the sans-serif faces, in em
    static const double CAP_HEIGHT_EM = 0.716;
    const std::wstring vertical = text->findStringProperty(GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    if (vertical == GO_PROPERTY_VALUE_BASELINE_STR) {
        return goFontDescent(font);
    }
    if (vertical == GO_PROPERTY_VALUE_CAP_STR) {
        return goFontDescent(font) + std::round(CAP_HEIGHT_EM * fontSpecPixelSize(font));
    }
    return 0.;
}
//=============================================================================
static void
convertFontSizeOnUserUnitsChange(GOText* text)
{
    // A user FontUnits keeps the font size, unless FontSize came after it in the same set.
    auto* units = static_cast<GOFontUnitsProperty*>(
        text->findProperty(GO_FONT_UNITS_PROPERTY_NAME_STR, false));
    auto* size = dynamic_cast<GOFontSizeProperty*>(
        text->findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR, false));
    if (!units || !size) {
        return;
    }
    std::wstring from = units->takePendingFrom();
    if (from.empty() || size->getSetOrder() > units->getSetOrder()) {
        return;
    }
    size->data(
        convertFontSizeUnits(size->data(), from, units->data(), fontUnitsReferenceHeight(text)));
}
//=============================================================================
} // namespace Nelson
//=============================================================================
