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
#include <cwctype>
#include <cmath>
#include <iomanip>
#include <sstream>
#include "GOBubbleLegend.hpp"
#include "GOCommonProperties.hpp"
#include "GOAxesLayoutManager.hpp"
#include "GOChartDecorators.hpp"
#include "GOFontSpecHelpers.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOAutoFlatColorProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOFigure.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOLegendLayout.hpp"
#include "GOLayoutOptions.hpp"
#include "GOPickablePartsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarAlphaProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOStringVectorProperty.hpp"
#include "GOText.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOUIComponentUnits.hpp"
#include "GOPositionHelpers.hpp"
#include "UnitsConversionHelpers.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "RenderHelpers.hpp"
#include "GOSurfaceScale.hpp"
#include "TexToUnicode.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    const std::vector<std::wstring> BUBBLE_LEGEND_LOCATION_DICT = { GO_PROPERTY_VALUE_NORTH_STR,
        GO_PROPERTY_VALUE_SOUTH_STR, GO_PROPERTY_VALUE_EAST_STR, GO_PROPERTY_VALUE_WEST_STR,
        L"northeast", L"northwest", L"southeast", L"southwest", GO_PROPERTY_VALUE_NORTHOUTSIDE_STR,
        GO_PROPERTY_VALUE_SOUTHOUTSIDE_STR, GO_PROPERTY_VALUE_EASTOUTSIDE_STR,
        GO_PROPERTY_VALUE_WESTOUTSIDE_STR, L"northeastoutside", L"northwestoutside",
        L"southeastoutside", L"southwestoutside", GO_PROPERTY_VALUE_NONE_STR, L"layout", L"n", L"s",
        L"e", L"w", L"ne", L"nw", L"se", L"sw" };
    //=============================================================================
    class GOBubbleLegendLocationProperty : public GORestrictedStringProperty
    {
    public:
        GOBubbleLegendLocationProperty() : GORestrictedStringProperty(BUBBLE_LEGEND_LOCATION_DICT)
        {
        }
    };
    //=============================================================================
    // NumBubbles takes 2 or 3
    class GOBubbleCountProperty : public GOScalarPositiveIntegerValueProperty
    {
    public:
        void
        set(ArrayOf arg) override
        {
            double value = arg.isEmpty() ? 0. : arg.asDoubleScalar();
            if (value != 2. && value != 3.) {
                Error(L"Nelson:graphics:bubblelegend:invalidNumBubbles",
                    L"NumBubbles must be 2 or 3.");
            }
            GOScalarPositiveIntegerValueProperty::set(arg);
        }
    };
    //=============================================================================
    class GOBubbleLegendStringProperty : public GORestrictedStringProperty
    {
    public:
        GOBubbleLegendStringProperty(const std::vector<std::wstring>& dict)
            : GORestrictedStringProperty(dict)
        {
        }
    };
    //=============================================================================
    std::wstring
    canonicalLocation(const std::wstring& value)
    {
        if (value == L"n") {
            return GO_PROPERTY_VALUE_NORTH_STR;
        }
        if (value == L"s") {
            return GO_PROPERTY_VALUE_SOUTH_STR;
        }
        if (value == L"e") {
            return GO_PROPERTY_VALUE_EAST_STR;
        }
        if (value == L"w") {
            return GO_PROPERTY_VALUE_WEST_STR;
        }
        if (value == L"ne") {
            return L"northeast";
        }
        if (value == L"nw") {
            return L"northwest";
        }
        if (value == L"se") {
            return L"southeast";
        }
        if (value == L"sw") {
            return L"southwest";
        }
        return value;
    }
    //=============================================================================
    bool
    hasText(GraphicsObject* go)
    {
        return go && go->haveProperty(GO_STRING_PROPERTY_NAME_STR)
            && !go->findStringProperty(GO_STRING_PROPERTY_NAME_STR).empty();
    }
    //=============================================================================
    std::wstring
    formatLimitLabel(double value)
    {
        if (!std::isfinite(value)) {
            return L"";
        }
        double rounded = std::round(value);
        std::wostringstream stream;
        if (std::abs(value - rounded) < 1e-9) {
            stream << static_cast<long long>(rounded);
        } else {
            stream << std::setprecision(6) << value;
        }
        return stream.str();
    }
    //=============================================================================
    void
    updateSizeRangeFromValues(
        const std::vector<double>& values, bool& hasValue, double& minValue, double& maxValue)
    {
        for (double value : values) {
            if (!std::isfinite(value)) {
                continue;
            }
            value = std::max(0., value);
            if (!hasValue) {
                minValue = value;
                maxValue = value;
                hasValue = true;
            } else {
                minValue = std::min(minValue, value);
                maxValue = std::max(maxValue, value);
            }
        }
    }
    //=============================================================================
    std::pair<double, double>
    bubbleValueRange(GraphicsObject* peer)
    {
        double minSize = 0.;
        double maxSize = 1.;
        if (peer
            && peer->findStringProperty(GO_BUBBLE_LIMITS_MODE_INTERNAL_PROPERTY_NAME_STR)
                == GO_PROPERTY_VALUE_MANUAL_STR) {
            std::vector<double> limits
                = peer->findVectorDoubleProperty(GO_BUBBLE_LIMITS_INTERNAL_PROPERTY_NAME_STR);
            if (limits.size() >= 2 && limits[1] > limits[0]) {
                return { limits[0], limits[1] };
            }
        }
        bool hasValue = false;
        auto* children = peer ? static_cast<GOGObjectsProperty*>(
                                    peer->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false))
                              : nullptr;
        if (children) {
            for (int64 handle : children->data()) {
                GraphicsObject* child = findGraphicsObject(handle, false);
                if (!child || child->getType() != GO_PROPERTY_VALUE_BUBBLE_CHART_STR) {
                    continue;
                }
                updateSizeRangeFromValues(
                    child->findVectorDoubleProperty(GO_SIZE_DATA_PROPERTY_NAME_STR), hasValue,
                    minSize, maxSize);
            }
        }
        if (!hasValue) {
            return { 0., 1. };
        }
        if (minSize == maxSize) {
            if (maxSize > 0.) {
                minSize = maxSize * 0.9;
            } else {
                maxSize = 1.;
            }
        }
        return { minSize, maxSize };
    }
    //=============================================================================
    std::vector<double>
    bubbleDiameterRange(GraphicsObject* peer)
    {
        if (!peer) {
            return { 3., 50. };
        }
        std::vector<double> range
            = peer->findVectorDoubleProperty(GO_BUBBLE_SIZE_RANGE_INTERNAL_PROPERTY_NAME_STR);
        if (range.size() < 2 || range[0] <= 0. || range[1] <= range[0]) {
            return { 3., 50. };
        }
        return range;
    }
    //=============================================================================
    constexpr double BUBBLE_RENDER_DIAMETER_SCALE = 1.0;
    //=============================================================================
    // Spacing of the legend, in pixels (a point is 4/3 pixel).
    constexpr double PIXELS_PER_POINT = 4.0 / 3.0;
    constexpr double LEGEND_PAD_VERTICAL = 10.0 * PIXELS_PER_POINT;
    constexpr double LEGEND_PAD_HORIZONTAL = 8.0 * PIXELS_PER_POINT;
    constexpr double LEGEND_BUBBLE_GAP = 8.0 * PIXELS_PER_POINT;
    constexpr double LEGEND_BRACKET_GAP = 10.0 * PIXELS_PER_POINT;
    constexpr double LEGEND_BRACKET_TICK = 5.0 * PIXELS_PER_POINT;
    constexpr double LEGEND_BRACKET_LABEL_GAP = 5.0 * PIXELS_PER_POINT;
    constexpr double LEGEND_LABEL_GAP = 8.0 * PIXELS_PER_POINT;
    constexpr double LEGEND_ROW_PAD = 12.47;
    constexpr double LEGEND_TITLE_GAP = 5.0;
    // room on each side of a title wider than the bubbles
    constexpr double LEGEND_TITLE_PAD_HORIZONTAL = 2.25 * PIXELS_PER_POINT;
    //=============================================================================
    // Geometry of a bubble legend: bubbles in display order (top to bottom, or left to
    // right), the labels of the first and last bubbles, the title band and the box size.
    struct BubbleLegendLayout
    {
        bool horizontal = false;
        bool telescopic = false;
        std::vector<double> diameterPoints;
        std::vector<double> diameterPixels;
        std::wstring firstLabel;
        std::wstring lastLabel;
        double firstLabelWidth = 0.;
        double lastLabelWidth = 0.;
        std::wstring title;
        double titleBand = 0.;
        double width = 0.;
        double height = 0.;
    };
    //=============================================================================
    GraphicsObject*
    firstBubbleChart(GraphicsObject* peer)
    {
        auto* children = peer ? static_cast<GOGObjectsProperty*>(
                                    peer->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false))
                              : nullptr;
        if (!children) {
            return nullptr;
        }
        for (int64 handle : children->data()) {
            GraphicsObject* child = findGraphicsObject(handle, false);
            if (child && child->getType() == GO_PROPERTY_VALUE_BUBBLE_CHART_STR) {
                return child;
            }
        }
        return nullptr;
    }
    //=============================================================================
    int
    bubbleChartCount(GraphicsObject* peer)
    {
        auto* children = peer ? static_cast<GOGObjectsProperty*>(
                                    peer->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false))
                              : nullptr;
        if (!children) {
            return 0;
        }
        int count = 0;
        for (int64 handle : children->data()) {
            GraphicsObject* child = findGraphicsObject(handle, false);
            if (child && child->getType() == GO_PROPERTY_VALUE_BUBBLE_CHART_STR) {
                ++count;
            }
        }
        return count;
    }
    //=============================================================================
    bool
    hasEdgeLayoutTile(GraphicsObject* object)
    {
        auto* layoutProperty = object ? dynamic_cast<GOGObjectsProperty*>(object->findProperty(
                                            GO_LAYOUT_PROPERTY_NAME_STR, false))
                                      : nullptr;
        if (!layoutProperty || layoutProperty->data().empty()) {
            return false;
        }
        GraphicsObject* layoutOptions = findGraphicsObject(layoutProperty->data()[0], false);
        if (!layoutOptions || !layoutOptions->isType(L"layoutoptions")) {
            return false;
        }
        auto* tileProperty = dynamic_cast<GOArrayOfProperty*>(
            layoutOptions->findProperty(GO_TILE_PROPERTY_NAME_STR, false));
        if (!tileProperty) {
            return false;
        }
        ArrayOf value = tileProperty->get();
        if (!value.isRowVectorCharacterArray() && !value.isScalarStringArray()) {
            return false;
        }
        std::wstring tile = value.asWideString();
        std::transform(tile.begin(), tile.end(), tile.begin(), ::towlower);
        return tile == L"east" || tile == L"west" || tile == L"north" || tile == L"south";
    }
    //=============================================================================
    std::vector<double>
    firstCDataColor(GraphicsObject* bubble)
    {
        if (!bubble || !bubble->haveProperty(GO_C_DATA_PROPERTY_NAME_STR)) {
            return { 0., 0.4470, 0.7410 };
        }
        ArrayOf cdata = bubble->findArrayOfProperty(GO_C_DATA_PROPERTY_NAME_STR);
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
    std::vector<double>
    bubbleMarkerColor(GraphicsObject* bubble, const std::wstring& propertyName,
        const std::vector<double>& fallback)
    {
        if (!bubble || !bubble->haveProperty(propertyName)) {
            return fallback;
        }
        auto* colorProperty
            = dynamic_cast<GOAutoFlatColorProperty*>(bubble->findProperty(propertyName, false));
        if (!colorProperty || colorProperty->isEqual(GO_PROPERTY_VALUE_FLAT_STR)
            || colorProperty->isEqual(GO_PROPERTY_VALUE_AUTO_STR)) {
            return fallback;
        }
        std::vector<double> color = colorProperty->colorSpec();
        return color.size() >= 3 ? color : fallback;
    }
    //=============================================================================
    double
    bubbleMarkerAlpha(GraphicsObject* bubble, const std::wstring& propertyName, double fallback)
    {
        if (!bubble || !bubble->haveProperty(propertyName)) {
            return fallback;
        }
        auto* alphaProperty
            = dynamic_cast<GOScalarAlphaProperty*>(bubble->findProperty(propertyName, false));
        return alphaProperty ? alphaProperty->data() : fallback;
    }
    //=============================================================================
} // namespace
//=============================================================================
static BubbleLegendLayout
bubbleLegendLayout(GOBubbleLegend* legend, GraphicsObject* peer, const FontSpec& font);
//=============================================================================
std::wstring
GOBubbleLegend::getType()
{
    return GO_PROPERTY_VALUE_BUBBLE_LEGEND_STR;
}
//=============================================================================
GOBubbleLegend::GOBubbleLegend()
{
    constructProperties();
    setupDefaults();
    clearAllChanged();
}
//=============================================================================
GOBubbleLegend::~GOBubbleLegend()
{
    forgetAxesLayoutDecoration(this);
    deleteInternalHandles();
}
//=============================================================================
void
GOBubbleLegend::deleteInternalHandles()
{
    for (int64 handle : { m_layoutHandle }) {
        if (handle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(handle)) {
            GraphicsObject* object = findGraphicsObject(handle, false);
            if (object) {
                freeGraphicsObject(handle);
                delete object;
            }
        }
    }
}
//=============================================================================
void
GOBubbleLegend::constructProperties()
{
    registerProperty(new GOBubbleCountProperty, GO_NUM_BUBBLES_PROPERTY_NAME_STR);
    registerProperty(new GOBubbleLegendStringProperty({ GO_PROPERTY_VALUE_VERTICAL_STR,
                         GO_PROPERTY_VALUE_HORIZONTAL_STR, L"telescopic" }),
        GO_STYLE_PROPERTY_NAME_STR);
    registerProperty(new GOBubbleLegendStringProperty({ L"descending", L"ascending" }),
        GO_BUBBLE_SIZE_ORDER_PROPERTY_NAME_STR);
    registerProperty(new GOStringVectorProperty(true), GO_LIMIT_LABELS_PROPERTY_NAME_STR);
    registerProperty(new GOBubbleLegendLocationProperty, GO_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_TITLE_PROPERTY_NAME_STR, false);
    registerProperty(new GOOnOffProperty, GO_BOX_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOFontWeightProperty, GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOTextInterpreterProperty, GO_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_TEXT_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    registerBaseProperties(this);
    registerStandardContainerProperties(this);
    registerProperty(new GOOnOffProperty, GO_SELECTED_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_HIT_TEST_PROPERTY_NAME_STR);
    registerProperty(new GOPickablePartsProperty, GO_PICKABLE_PARTS_PROPERTY_NAME_STR);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOBubbleLegend::setupDefaults()
{
    setScalarPositiveIntegerValueDefault(GO_NUM_BUBBLES_PROPERTY_NAME_STR, 3);
    setRestrictedStringDefault(GO_STYLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_VERTICAL_STR);
    setRestrictedStringDefault(GO_BUBBLE_SIZE_ORDER_PROPERTY_NAME_STR, L"descending");
    setRestrictedStringDefault(GO_LOCATION_PROPERTY_NAME_STR, L"northeast");
    setRestrictedStringDefault(GO_BOX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 1, 1, 1);
    setThreeVectorDefault(
        GO_EDGE_COLOR_PROPERTY_NAME_STR, 0.129411764705882, 0.129411764705882, 0.129411764705882);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, L"Helvetica");
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 9);
    setRestrictedStringDefault(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setFourVectorDefault(
        GO_POSITION_PROPERTY_NAME_STR, 0.786157658128247, 0.385312408084396, 0.13, 0.26);
    setThreeVectorDefault(
        GO_TEXT_COLOR_PROPERTY_NAME_STR, 0.129411764705882, 0.129411764705882, 0.129411764705882);
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setRestrictedStringDefault(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HIT_TEST_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_VISIBLE_STR);
    updateFont();
}
//=============================================================================
int64
GOBubbleLegend::getPeerAxesHandle() const
{
    return m_peerAxesHandle;
}
//=============================================================================
void
GOBubbleLegend::setPeerAxesHandle(int64 handle)
{
    m_peerAxesHandle = handle;
}
//=============================================================================
void
GOBubbleLegend::updateFont()
{
    m_font = FontSpec {};
    m_font.family = findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    m_font.pointSizeF = findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    m_font.italic = findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR) == L"italic";
    m_font.setWeight(findStringProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR) == L"bold"
            ? FontSpec::WeightBold
            : FontSpec::WeightNormal);
}
//=============================================================================
int64
GOBubbleLegend::createTitle(int64 bubbleLegendHandle, const std::wstring& titleText)
{
    GOText* title = new GOText;
    int64 titleHandle = assignGraphicsObject(title);
    title->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, bubbleLegendHandle);
    title->setStringDefault(GO_STRING_PROPERTY_NAME_STR, titleText);
    title->setStringDefault(
        GO_FONT_NAME_PROPERTY_NAME_STR, findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
    title->setScalarDoubleDefault(
        GO_FONT_SIZE_PROPERTY_NAME_STR, findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
    title->setRestrictedStringDefault(
        GO_FONT_ANGLE_PROPERTY_NAME_STR, findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR));
    title->setRestrictedStringDefault(
        GO_FONT_WEIGHT_PROPERTY_NAME_STR, findStringProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR));
    std::vector<double> textColor = findVectorDoubleProperty(GO_TEXT_COLOR_PROPERTY_NAME_STR);
    if (textColor.size() >= 3) {
        title->setThreeVectorDefault(
            GO_COLOR_PROPERTY_NAME_STR, textColor[0], textColor[1], textColor[2]);
    }
    title->updateState();
    m_titleHandle = titleHandle;
    setGoProperty(GO_TITLE_PROPERTY_NAME_STR, titleHandle);
    return titleHandle;
}
//=============================================================================
int64
GOBubbleLegend::createLayoutOptions(int64 bubbleLegendHandle, const std::wstring& edgeTile)
{
    GOLayoutOptions* opts = new GOLayoutOptions;
    int64 optsHandle = assignGraphicsObject(opts);
    opts->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, bubbleLegendHandle);
    GOGenericProperty* tileProp = opts->findProperty(GO_TILE_PROPERTY_NAME_STR, false);
    if (tileProp) {
        if (!edgeTile.empty()) {
            tileProp->set(ArrayOf::characterArray(edgeTile));
        } else {
            tileProp->set(ArrayOf::doubleScalar(0.0));
        }
    }
    m_layoutHandle = optsHandle;
    setGoProperty(GO_LAYOUT_PROPERTY_NAME_STR, optsHandle);
    return optsHandle;
}
//=============================================================================
std::pair<double, double>
GOBubbleLegend::preferredSizeInPixels() const
{
    auto* self = const_cast<GOBubbleLegend*>(this);
    BubbleLegendLayout layout = bubbleLegendLayout(self, self->peerAxes(), m_font);
    return { layout.width, layout.height };
}
//=============================================================================
std::vector<double>
GOBubbleLegend::positionAsPixels(RenderInterface& gc)
{
    return positionAsPixels(gc.width(), gc.height());
}
//=============================================================================
std::vector<double>
GOBubbleLegend::positionAsPixels(double width, double height)
{
    std::vector<double> pos = findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    std::wstring units = findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    if (units == GO_PROPERTY_VALUE_PIXELS_STR && pos.size() >= 4) {
        return positionOnSurface(this, units, pos, 1.0, width, height);
    }
    if (hasEdgeLayoutTile(this) && pos.size() >= 4) {
        return { pos[0] * width, pos[1] * height, pos[2] * width, pos[3] * height };
    }
    std::pair<double, double> preferred = preferredSizeInPixels();
    double w = pos.size() >= 4 && pos[2] > 0 ? pos[2] * width : preferred.first;
    double h = pos.size() >= 4 && pos[3] > 0 ? pos[3] * height : preferred.second;
    std::wstring location = canonicalLocation(findStringProperty(GO_LOCATION_PROPERTY_NAME_STR));
    // the automatic layout placed it around or inside its axes
    if (m_autoLayoutApplied && location != GO_PROPERTY_VALUE_NONE_STR && pos.size() >= 4
        && pos[2] > 0 && pos[3] > 0) {
        return { pos[0] * width, pos[1] * height, w, h };
    }
    double x = width - w - 16.0;
    double y = height - h - 16.0;
    if (location.find(L"east") != std::wstring::npos) {
        x = width - w - 12.0;
        y = (height - h) / 2.0;
    } else if (location.find(L"west") != std::wstring::npos) {
        x = 12.0;
        y = (height - h) / 2.0;
    } else if (location.find(L"north") != std::wstring::npos) {
        x = (width - w) / 2.0;
        y = height - h - 12.0;
    } else if (location.find(L"south") != std::wstring::npos) {
        x = (width - w) / 2.0;
        y = 12.0;
    }
    if (location == GO_PROPERTY_VALUE_NONE_STR && pos.size() >= 4) {
        x = pos[0] * width;
        y = pos[1] * height;
    }
    return { x, y, w, h };
}
//=============================================================================
void
GOBubbleLegend::restorePeerAxesPosition()
{
    releaseAxesLayoutSlot(peerAxes(), this);
}
//=============================================================================
GraphicsObject*
GOBubbleLegend::peerAxes()
{
    if (m_peerAxesHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(m_peerAxesHandle)) {
        return nullptr;
    }
    return findGraphicsObject(m_peerAxesHandle, false);
}
//=============================================================================
void
GOBubbleLegend::updateAutoLayout()
{
    if (applyLegendLayoutTile(this, m_peerAxesHandle, preferredSizeInPixels())) {
        return;
    }
    GraphicsObject* peer = peerAxes();
    std::wstring loc = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
    if (loc == GO_PROPERTY_VALUE_NONE_STR) {
        releaseAxesLayoutSlot(peer, this);
        return;
    }
    if (!getParentFigure()) {
        return;
    }
    double hostW = 0;
    double hostH = 0;
    decorationHostSizeInPixels(this, hostW, hostH);
    auto [pixelW, pixelH] = preferredSizeInPixels();
    std::vector<double> placed
        = layoutDecorationAroundAxes(peer, this, loc, pixelW, pixelH, hostW, hostH);
    if (placed.size() < 4) {
        return;
    }
    // the layout works in normalized units, Position is stored in the Units of the legend
    convertPositionPixelOrigin(GO_PROPERTY_VALUE_NORMALIZED_STR,
        findStringProperty(GO_UNITS_PROPERTY_NAME_STR), placed, hostW, hostH);
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, placed[0], placed[1], placed[2], placed[3]);
    clearChanged(GO_POSITION_PROPERTY_NAME_STR);
    m_autoLayoutApplied = true;
}
//=============================================================================
void
GOBubbleLegend::updateUnits()
{
    if (!hasChanged(GO_UNITS_PROPERTY_NAME_STR)) {
        return;
    }
    // properties apply in argument order: a Position given after Units is in the new units
    if (positionSetAfterUnits(this, GO_POSITION_PROPERTY_NAME_STR)) {
        clearChanged(GO_UNITS_PROPERTY_NAME_STR);
        return;
    }
    const bool positionChanged = hasChanged(GO_POSITION_PROPERTY_NAME_STR);
    auto* unitsProperty = static_cast<GOUnitsProperty*>(findProperty(GO_UNITS_PROPERTY_NAME_STR));
    double width = 0;
    double height = 0;
    decorationHostSizeInPixels(this, width, height);
    std::vector<double> position = findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (position.size() >= 4) {
        convertPositionPixelOrigin(
            unitsProperty->getPreviousUnits(), unitsProperty->data(), position, width, height);
        setFourVectorDefault(
            GO_POSITION_PROPERTY_NAME_STR, position[0], position[1], position[2], position[3]);
    }
    if (!positionChanged) {
        clearChanged(GO_POSITION_PROPERTY_NAME_STR);
    }
    clearChanged(GO_UNITS_PROPERTY_NAME_STR);
}
//=============================================================================
void
GOBubbleLegend::drawBackground(RenderInterface& gc, const std::vector<double>& pos)
{
    std::vector<double> color = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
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
GOBubbleLegend::drawTitle(RenderInterface& gc, const std::vector<double>& pos, double& y)
{
    // y: top of the area left to the bubbles
    y = pos[1] + pos[3];
    BubbleLegendLayout layout = bubbleLegendLayout(this, peerAxes(), m_font);
    if (layout.title.empty()) {
        return;
    }
    FontSpec titleFont = m_font;
    titleFont.setWeight(FontSpec::WeightBold);
    gc.putText(pos[0] + pos[2] / 2.0, y - 2.75 - layout.titleBand / 2.0, layout.title,
        findVectorDoubleProperty(GO_TEXT_COLOR_PROPERTY_NAME_STR), RenderInterface::Mean,
        RenderInterface::Mean, titleFont, 0);
    y -= layout.titleBand + LEGEND_TITLE_GAP;
    gc.color(findVectorDoubleProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR));
    gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
    gc.line(pos[0], y, pos[0] + pos[2], y);
}
//=============================================================================
void
GOBubbleLegend::drawBubbles(RenderInterface& gc, const std::vector<double>& pos, double y)
{
    GraphicsObject* peer = peerAxes();
    BubbleLegendLayout layout = bubbleLegendLayout(this, peer, m_font);
    const size_t count = layout.diameterPixels.size();
    if (count == 0) {
        return;
    }
    GraphicsObject* bubble = firstBubbleChart(peer);
    std::vector<double> baseColor = firstCDataColor(bubble);
    bool neutralColor = bubbleChartCount(peer) > 1;
    std::vector<double> edge = neutralColor
        ? std::vector<double> { 0.4, 0.4, 0.4 }
        : bubbleMarkerColor(bubble, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, baseColor);
    std::vector<double> face = neutralColor
        ? std::vector<double> { 0.4, 0.4, 0.4 }
        : bubbleMarkerColor(bubble, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, baseColor);
    edge.push_back(
        neutralColor ? 1. : bubbleMarkerAlpha(bubble, GO_MARKER_EDGE_ALPHA_PROPERTY_NAME_STR, 1.));
    face.push_back(
        neutralColor ? 1. : bubbleMarkerAlpha(bubble, GO_MARKER_FACE_ALPHA_PROPERTY_NAME_STR, 0.6));
    const double lineWidth = findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR);
    const std::vector<double> textColor = findVectorDoubleProperty(GO_TEXT_COLOR_PROPERTY_NAME_STR);
    const double left = pos[0];
    const double middleY = (y + pos[1]) / 2.0;
    double maxD = 0.;
    for (double d : layout.diameterPixels) {
        maxD = std::max(maxD, d);
    }
    gc.lineWidth(lineWidth);
    if (layout.horizontal) {
        // first label, bubbles from left to right, last label
        double x = left + LEGEND_ROW_PAD;
        if (!layout.firstLabel.empty()) {
            gc.putText(x, middleY, layout.firstLabel, textColor, RenderInterface::Min,
                RenderInterface::Mean, m_font, 0);
        }
        x += layout.firstLabelWidth + LEGEND_LABEL_GAP;
        for (size_t k = 0; k < count; ++k) {
            const double d = layout.diameterPixels[k];
            DrawSymbol(gc, RenderInterface::Circle, x + d / 2.0, middleY, 0,
                layout.diameterPoints[k], edge, face, lineWidth);
            x += d + (k + 1 < count ? LEGEND_BUBBLE_GAP : 0.);
        }
        x += LEGEND_LABEL_GAP;
        if (!layout.lastLabel.empty()) {
            gc.putText(x, middleY, layout.lastLabel, textColor, RenderInterface::Min,
                RenderInterface::Mean, m_font, 0);
        }
        return;
    }
    const double centerX = left + LEGEND_PAD_HORIZONTAL + maxD / 2.0;
    if (layout.telescopic) {
        // bubbles share their bottom; the largest one is filled, the others inside it are
        // outlined (the fill does not build up)
        const double base = middleY - maxD / 2.0;
        std::vector<double> noFace = { -1., -1., -1., 0. };
        std::vector<size_t> order(count);
        for (size_t k = 0; k < count; ++k) {
            order[k] = k;
        }
        std::sort(order.begin(), order.end(), [&](size_t a, size_t b) {
            return layout.diameterPixels[a] > layout.diameterPixels[b];
        });
        for (size_t k : order) {
            const double d = layout.diameterPixels[k];
            DrawSymbol(gc, RenderInterface::Circle, centerX, base + d / 2.0, 0,
                layout.diameterPoints[k], edge, k == order.front() ? face : noFace, lineWidth);
        }
        const bool firstIsLargest = layout.diameterPixels.front() >= layout.diameterPixels.back();
        const std::wstring& largestLabel = firstIsLargest ? layout.firstLabel : layout.lastLabel;
        const std::wstring& smallestLabel = firstIsLargest ? layout.lastLabel : layout.firstLabel;
        const double labelX = left + LEGEND_PAD_HORIZONTAL + maxD + LEGEND_LABEL_GAP;
        if (!largestLabel.empty()) {
            gc.putText(labelX, base + maxD, largestLabel, textColor, RenderInterface::Min,
                RenderInterface::Max, m_font, 0);
        }
        if (!smallestLabel.empty()) {
            gc.putText(labelX, base, smallestLabel, textColor, RenderInterface::Min,
                RenderInterface::Min, m_font, 0);
        }
        return;
    }
    // a column of bubbles, then a bracket from the first center to the last one
    double contentHeight = 0.;
    for (double d : layout.diameterPixels) {
        contentHeight += d;
    }
    contentHeight += LEGEND_BUBBLE_GAP * static_cast<double>(count - 1);
    double top = middleY + contentHeight / 2.0;
    std::vector<double> centersY(count);
    for (size_t k = 0; k < count; ++k) {
        const double d = layout.diameterPixels[k];
        centersY[k] = top - d / 2.0;
        DrawSymbol(gc, RenderInterface::Circle, centerX, centersY[k], 0, layout.diameterPoints[k],
            edge, face, lineWidth);
        top -= d + LEGEND_BUBBLE_GAP;
    }
    const double bracketX = left + LEGEND_PAD_HORIZONTAL + maxD + LEGEND_BRACKET_GAP;
    const double firstY = centersY.front();
    const double lastY = centersY.back();
    gc.color(findVectorDoubleProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR));
    gc.lineWidth(lineWidth);
    gc.line(bracketX, firstY, bracketX, lastY);
    gc.line(bracketX - LEGEND_BRACKET_TICK, firstY, bracketX, firstY);
    gc.line(bracketX - LEGEND_BRACKET_TICK, lastY, bracketX, lastY);
    const double labelX = bracketX + LEGEND_BRACKET_LABEL_GAP;
    if (!layout.firstLabel.empty()) {
        gc.putText(labelX, firstY, layout.firstLabel, textColor, RenderInterface::Min,
            RenderInterface::Mean, m_font, 0);
    }
    if (!layout.lastLabel.empty()) {
        gc.putText(labelX, lastY, layout.lastLabel, textColor, RenderInterface::Min,
            RenderInterface::Mean, m_font, 0);
    }
}
//=============================================================================
void
GOBubbleLegend::updateState()
{
    updateUnits();
    bool fontSizeFollowed = followPeerAxesFontSize(this, m_peerAxesHandle);
    if (fontSizeFollowed || hasChanged(GO_FONT_NAME_PROPERTY_NAME_STR)
        || hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR) || hasChanged(GO_FONT_ANGLE_PROPERTY_NAME_STR)
        || hasChanged(GO_FONT_WEIGHT_PROPERTY_NAME_STR)) {
        updateFont();
    }
    if (hasChanged(GO_LOCATION_PROPERTY_NAME_STR)) {
        setRestrictedStringDefault(GO_LOCATION_PROPERTY_NAME_STR,
            canonicalLocation(findStringProperty(GO_LOCATION_PROPERTY_NAME_STR)));
    }
    auto* limitLabels = static_cast<GOStringVectorProperty*>(
        findProperty(GO_LIMIT_LABELS_PROPERTY_NAME_STR, false));
    if (limitLabels) {
        if (hasChanged(GO_LIMIT_LABELS_PROPERTY_NAME_STR)) {
            m_userLimitLabels = !limitLabels->data().empty();
            clearChanged(GO_LIMIT_LABELS_PROPERTY_NAME_STR);
        }
        // {smallest; largest} of the size data
        if (!m_userLimitLabels) {
            auto [minValue, maxValue] = bubbleValueRange(peerAxes());
            limitLabels->data(
                std::vector<std::wstring> { formatLimitLabel(minValue), formatLimitLabel(maxValue) });
        }
    }
    updateAutoLayout();
}
//=============================================================================
void
GOBubbleLegend::paintMe(RenderInterface& gc)
{
    updateState();
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::vector<double> pos = positionAsPixels(gc);
    gc.setupDirectDraw();
    drawBackground(gc, pos);
    double y = pos[1] + pos[3];
    drawTitle(gc, pos, y);
    drawBubbles(gc, pos, y);
    if (stringCheck(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
        && stringCheck(GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        gc.color(0.0, 0.4470, 0.7410);
        gc.lineWidth(1.0);
        gc.rect(pos[0] - 3.0, pos[1] - 3.0, pos[0] + pos[2] + 3.0, pos[1] + pos[3] + 3.0);
    }
    gc.releaseDirectDraw();
}
//=============================================================================
bool
GOBubbleLegend::hitTest(double x, double y, double width, double height)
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
static BubbleLegendLayout
bubbleLegendLayout(GOBubbleLegend* legend, GraphicsObject* peer, const FontSpec& font)
{
    BubbleLegendLayout layout;
    auto* numBubblesProperty = static_cast<GOScalarPositiveIntegerValueProperty*>(
        legend->findProperty(GO_NUM_BUBBLES_PROPERTY_NAME_STR));
    const int count = std::max(1, static_cast<int>(numBubblesProperty->data()));
    const std::wstring style = legend->findStringProperty(GO_STYLE_PROPERTY_NAME_STR);
    layout.horizontal = style == GO_PROPERTY_VALUE_HORIZONTAL_STR;
    layout.telescopic = style == L"telescopic";
    const bool ascending
        = legend->findStringProperty(GO_BUBBLE_SIZE_ORDER_PROPERTY_NAME_STR) == L"ascending";
    // diameters (points) spread over the size range, the area growing linearly
    std::vector<double> diameterRange = bubbleDiameterRange(peer);
    const double minD = diameterRange[0] * BUBBLE_RENDER_DIAMETER_SCALE;
    const double maxD = diameterRange[1] * BUBBLE_RENDER_DIAMETER_SCALE;
    for (int k = 0; k < count; ++k) {
        double t = count == 1 ? 1.0 : static_cast<double>(k) / static_cast<double>(count - 1);
        if (!ascending) {
            t = 1.0 - t;
        }
        const double d = std::sqrt(minD * minD + t * (maxD * maxD - minD * minD));
        layout.diameterPoints.push_back(d);
        layout.diameterPixels.push_back(pointsToPixels(d));
    }
    // LimitLabels: {smallest, largest}
    std::vector<std::wstring> limitLabels
        = legend->findStringVectorProperty(GO_LIMIT_LABELS_PROPERTY_NAME_STR);
    std::wstring minLabel;
    std::wstring maxLabel;
    if (limitLabels.size() >= 2) {
        minLabel = limitLabels[0];
        maxLabel = limitLabels[1];
    } else {
        auto [minValue, maxValue] = bubbleValueRange(peer);
        minLabel = formatLimitLabel(minValue);
        maxLabel = formatLimitLabel(maxValue);
    }
    if (count == 1) {
        layout.firstLabel = maxLabel;
    } else {
        layout.firstLabel = ascending ? minLabel : maxLabel;
        layout.lastLabel = ascending ? maxLabel : minLabel;
    }
    auto textWidth = [&](const std::wstring& text, const FontSpec& spec) {
        if (text.empty()) {
            return 0.;
        }
        int width = 0;
        int height = 0;
        measureGOText(text, spec, width, height);
        return static_cast<double>(width);
    };
    layout.firstLabelWidth = textWidth(layout.firstLabel, font);
    layout.lastLabelWidth = textWidth(layout.lastLabel, font);
    const double labelWidth = std::max(layout.firstLabelWidth, layout.lastLabelWidth);
    // title band
    int64 titleHandle = legend->findGoProperty(GO_TITLE_PROPERTY_NAME_STR);
    GraphicsObject* title
        = titleHandle >= HANDLE_OFFSET_OBJECT ? findGraphicsObject(titleHandle, false) : nullptr;
    double titleWidth = 0.;
    if (hasText(title)) {
        layout.title = title->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
        if (legend->findStringProperty(GO_INTERPRETER_PROPERTY_NAME_STR)
            == GO_PROPERTY_VALUE_TEX_STR) {
            layout.title = texToUnicode(layout.title);
        }
        FontSpec titleFont = font;
        titleFont.setWeight(FontSpec::WeightBold);
        int width = 0;
        int height = 0;
        measureGOText(layout.title, titleFont, width, height);
        titleWidth = static_cast<double>(width);
        // a line of 1.5 times the font size in points
        layout.titleBand = 1.5 * font.pointSizeF;
    }
    double largest = 0.;
    double sum = 0.;
    for (double d : layout.diameterPixels) {
        largest = std::max(largest, d);
        sum += d;
    }
    const double gaps = LEGEND_BUBBLE_GAP * static_cast<double>(count - 1);
    if (layout.horizontal) {
        layout.width = 2.0 * LEGEND_ROW_PAD + layout.firstLabelWidth + layout.lastLabelWidth
            + 2.0 * LEGEND_LABEL_GAP + sum + gaps;
        layout.height = largest + 2.0 * LEGEND_PAD_VERTICAL;
    } else if (layout.telescopic) {
        layout.width = 2.0 * LEGEND_PAD_HORIZONTAL + largest + LEGEND_LABEL_GAP + labelWidth;
        layout.height = largest + 2.0 * LEGEND_PAD_VERTICAL;
    } else {
        layout.width = 2.0 * LEGEND_PAD_HORIZONTAL + largest + LEGEND_BRACKET_GAP
            + LEGEND_BRACKET_LABEL_GAP + labelWidth;
        layout.height = sum + gaps + 2.0 * LEGEND_PAD_VERTICAL;
    }
    layout.height += layout.titleBand;
    layout.width = std::max(layout.width, titleWidth + 2.0 * LEGEND_TITLE_PAD_HORIZONTAL);
    return layout;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
