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
#include <array>
#include <cmath>
#include "GOColorBar.hpp"
#include "RenderHelpers.hpp"
#include "GOCommonProperties.hpp"
#include "GOAxesLayoutManager.hpp"
#include "GOChartDecorators.hpp"
#include "GOFontSpecHelpers.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOAxisHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorBarGeometry.hpp"
#include "GOColorProperty.hpp"
#include "GOFigure.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOInOutProperty.hpp"
#include "GOLayoutOptions.hpp"
#include "GONormalReverseProperty.hpp"
#include "GOPickablePartsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOUIComponentUnits.hpp"
#include "GOStringProperty.hpp"
#include "GOStringVectorProperty.hpp"
#include "GOText.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GOVectorProperty.hpp"
#include "StringHelpers.hpp"
#include "TexToUnicode.hpp"
#include "GOTexLayout.hpp"
#include "LatexMathLayout.hpp"
#include "UnitsConversionHelpers.hpp"
#include "i18n.hpp"
#include "GODefaultContextMenu.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static TEXT_INTERPRETER_FORMAT
textInterpreter(GraphicsObject* object, const wchar_t* name);
static void
putInterpretedText(RenderInterface& gc, double x, double y, const std::wstring& text,
    TEXT_INTERPRETER_FORMAT format, const std::vector<double>& color,
    RenderInterface::AlignmentFlag xalign, RenderInterface::AlignmentFlag yalign,
    const FontSpec& font, double rotation);
static std::vector<double>
colorBarMinorTicks(
    const std::vector<double>& limits, bool logScale, const std::vector<double>& given);
//=============================================================================
static const std::vector<std::wstring> COLORBAR_LOCATION_DICT
    = { GO_PROPERTY_VALUE_EASTOUTSIDE_STR, GO_PROPERTY_VALUE_WESTOUTSIDE_STR,
          GO_PROPERTY_VALUE_NORTHOUTSIDE_STR, GO_PROPERTY_VALUE_SOUTHOUTSIDE_STR,
          GO_PROPERTY_VALUE_EAST_STR, GO_PROPERTY_VALUE_WEST_STR, GO_PROPERTY_VALUE_NORTH_STR,
          GO_PROPERTY_VALUE_SOUTH_STR, GO_PROPERTY_VALUE_MANUAL_STR, L"layout" };
//=============================================================================
static const std::vector<std::wstring> COLORBAR_TICK_DIRECTION_DICT = { GO_PROPERTY_VALUE_IN_STR,
    GO_PROPERTY_VALUE_OUT_STR, GO_PROPERTY_VALUE_BOTH_STR, GO_PROPERTY_VALUE_NONE_STR };
//=============================================================================
class GOColorBarLocationProperty : public GORestrictedStringProperty
{
public:
    GOColorBarLocationProperty() : GORestrictedStringProperty(COLORBAR_LOCATION_DICT) { }
    void
    set(ArrayOf arg) override
    {
        if (!arg.isRowVectorCharacterArray() && !arg.isScalarStringArray()) {
            Error(L"Nelson:graphics:expectedStringProperty", L"Expecting a string for property.");
        }
        std::wstring value(arg.asWideString());
        StringHelpers::to_lower(value);
        GORestrictedStringProperty::set(ArrayOf::characterArray(value));
    }
};
//=============================================================================
class GOColorBarTickDirectionProperty : public GORestrictedStringProperty
{
public:
    GOColorBarTickDirectionProperty() : GORestrictedStringProperty(COLORBAR_TICK_DIRECTION_DICT) { }
    void
    set(ArrayOf arg) override
    {
        if (!arg.isRowVectorCharacterArray() && !arg.isScalarStringArray()) {
            Error(L"Nelson:graphics:expectedStringProperty", L"Expecting a string for property.");
        }
        std::wstring value(arg.asWideString());
        StringHelpers::to_lower(value);
        GORestrictedStringProperty::set(ArrayOf::characterArray(value));
    }
};
//=============================================================================
static bool
isHorizontalLocation(const std::wstring& loc)
{
    return loc == GO_PROPERTY_VALUE_NORTH_STR || loc == GO_PROPERTY_VALUE_SOUTH_STR
        || loc == GO_PROPERTY_VALUE_NORTHOUTSIDE_STR || loc == GO_PROPERTY_VALUE_SOUTHOUTSIDE_STR;
}
//=============================================================================
static bool
isSameColorBarPosition(const std::vector<double>& a, const std::vector<double>& b);
//=============================================================================
static bool
isOutsideLocation(const std::wstring& loc)
{
    return loc == GO_PROPERTY_VALUE_EASTOUTSIDE_STR || loc == GO_PROPERTY_VALUE_WESTOUTSIDE_STR
        || loc == GO_PROPERTY_VALUE_NORTHOUTSIDE_STR || loc == GO_PROPERTY_VALUE_SOUTHOUTSIDE_STR;
}
//=============================================================================
static std::vector<double>
genericColorBarPosition(const std::vector<double>& base, const std::wstring& loc)
{
    double x = base[0];
    double y = base[1];
    double w = base[2];
    double h = base[3];
    double inset = 0.015;
    double thickV = std::max(0.012, std::min(0.025, w * 0.0256));
    double thickH = std::max(0.018, std::min(0.035, h * 0.0359));

    if (loc == GO_PROPERTY_VALUE_NORTH_STR) {
        return { x + inset * w, y + h - thickH - inset * h, w * (1 - 2 * inset), thickH };
    }
    if (loc == GO_PROPERTY_VALUE_SOUTH_STR) {
        return { x + inset * w, y + inset * h, w * (1 - 2 * inset), thickH };
    }
    if (loc == GO_PROPERTY_VALUE_WEST_STR) {
        return { x + inset * w, y + inset * h, thickV, h * (1 - 2 * inset) };
    }
    return { x + w - thickV - inset * w, y + inset * h, thickV, h * (1 - 2 * inset) };
}
//=============================================================================
static std::vector<double>
visibleTicks(const std::vector<double>& ticks, const std::vector<double>& limits)
{
    std::vector<double> result;
    if (limits.size() < 2) {
        return result;
    }
    double low = std::min(limits[0], limits[1]);
    double high = std::max(limits[0], limits[1]);
    double tolerance = std::max(1e-12, std::fabs(high - low) * 1e-12);
    for (double tick : ticks) {
        if (std::isfinite(tick) && tick >= low - tolerance && tick <= high + tolerance) {
            if (std::fabs(tick - low) <= tolerance) {
                tick = low;
            } else if (std::fabs(tick - high) <= tolerance) {
                tick = high;
            }
            result.push_back(tick);
        }
    }
    return result;
}
//=============================================================================
std::wstring
GOColorBar::getType()
{
    return GO_PROPERTY_VALUE_COLORBAR_STR;
}
//=============================================================================
GOColorBar::GOColorBar()
{
    constructProperties();
    setupDefaults();
    clearAllChanged();
}
//=============================================================================
GOColorBar::~GOColorBar()
{
    forgetAxesLayoutDecoration(this);
    if (m_labelHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(m_labelHandle)) {
        deleteGraphicsObject(m_labelHandle, false, false);
    }
    if (m_titleHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(m_titleHandle)) {
        deleteGraphicsObject(m_titleHandle, false, false);
    }
    GOGObjectsProperty* layout
        = static_cast<GOGObjectsProperty*>(findProperty(GO_LAYOUT_PROPERTY_NAME_STR, false));
    if (layout && !layout->data().empty()) {
        int64 layoutHandle = layout->data()[0];
        if (layoutHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(layoutHandle)) {
            GraphicsObject* layoutObject = findGraphicsObject(layoutHandle, false);
            if (layoutObject) {
                freeGraphicsObject(layoutHandle);
                delete layoutObject;
            }
        }
    }
}
//=============================================================================
void
GOColorBar::constructProperties()
{
    registerBaseProperties(this);
    registerProperty(new GOGObjectsProperty, GO_LABEL_PROPERTY_NAME_STR, false);
    registerProperty(new GOGObjectsProperty, GO_TITLE_PROPERTY_NAME_STR, false, false);
    registerProperty(new GOOnOffProperty, GO_BOX_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GONormalReverseProperty, GO_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOFontWeightProperty, GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_LIMITS_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOColorBarLocationProperty, GO_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOInOutProperty, GO_AXIS_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_AXIS_LOCATION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOColorBarTickDirectionProperty, GO_TICK_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOTextInterpreterProperty, GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GOStringVectorProperty(true), GO_TICK_LABELS_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_TICK_LABELS_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_TICK_LENGTH_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty(true), GO_TICKS_PROPERTY_NAME_STR);
    // minor tick values a chart gives its colorbar (a heatmap with log color scaling)
    registerProperty(
        new GOVectorProperty(true), GO_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOAutoManualProperty, GO_TICKS_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_CHILDREN_PROPERTY_NAME_STR, false);
    registerProperty(new GOGObjectsProperty, GO_PARENT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR);
    registerProperty(new GODefaultContextMenuProperty(this, GO_PROPERTY_VALUE_COLORBAR_STR),
        GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TAG_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SELECTED_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_HIT_TEST_PROPERTY_NAME_STR);
    registerProperty(new GOPickablePartsProperty, GO_PICKABLE_PARTS_PROPERTY_NAME_STR);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOColorBar::setupDefaults()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_BOX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setThreeVectorDefault(
        GO_COLOR_PROPERTY_NAME_STR, 0.129411764705882, 0.129411764705882, 0.129411764705882);
    setRestrictedStringDefault(GO_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, L"Helvetica");
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 9);
    setRestrictedStringDefault(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setTwoVectorDefault(GO_LIMITS_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(GO_LIMITS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setRestrictedStringDefault(GO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EASTOUTSIDE_STR);
    setFourVectorDefault(
        GO_POSITION_PROPERTY_NAME_STR, 0.867896825396826, 0.11, 0.0198412698412699, 0.815);
    setRestrictedStringDefault(GO_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUT_STR);
    setRestrictedStringDefault(GO_AXIS_LOCATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_TICK_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_IN_STR);
    setStringDefault(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setRestrictedStringDefault(GO_TICK_LABELS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_TICK_LENGTH_PROPERTY_NAME_STR, 0.01);
    setVectorDoubleDefault(GO_TICKS_PROPERTY_NAME_STR, {});
    setRestrictedStringDefault(GO_TICKS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, L"Colorbar");
    setRestrictedStringDefault(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HIT_TEST_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_VISIBLE_STR);
    updateFont();
}
//=============================================================================
int64
GOColorBar::getPeerAxesHandle() const
{
    return m_peerAxesHandle;
}
//=============================================================================
void
GOColorBar::setPeerAxesHandle(int64 handle)
{
    m_peerAxesHandle = handle;
}
//=============================================================================
void
GOColorBar::setLabelHandle(int64 handle)
{
    m_labelHandle = handle;
    setGoProperty(GO_LABEL_PROPERTY_NAME_STR, handle);
}
//=============================================================================
int64
GOColorBar::getLabelHandle() const
{
    return m_labelHandle;
}
//=============================================================================
int64
GOColorBar::createLabel(int64 colorBarHandle)
{
    GOText* label = new GOText;
    int64 labelHandle = assignGraphicsObject(label);
    label->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, colorBarHandle);
    label->setStringDefault(GO_STRING_PROPERTY_NAME_STR, L"");
    label->setStringDefault(
        GO_FONT_NAME_PROPERTY_NAME_STR, findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
    label->setScalarDoubleDefault(
        GO_FONT_SIZE_PROPERTY_NAME_STR, findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
    std::vector<double> color = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    if (color.size() >= 3) {
        label->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, color[0], color[1], color[2]);
    }
    label->updateState();
    setLabelHandle(labelHandle);
    createTitle(colorBarHandle);
    return labelHandle;
}
//=============================================================================
int64
GOColorBar::createTitle(int64 colorBarHandle)
{
    if (m_titleHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(m_titleHandle)) {
        return m_titleHandle;
    }
    GOText* title = new GOText;
    int64 titleHandle = assignGraphicsObject(title);
    title->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, colorBarHandle);
    title->setStringDefault(GO_STRING_PROPERTY_NAME_STR, L"");
    title->setStringDefault(
        GO_FONT_NAME_PROPERTY_NAME_STR, findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
    title->setScalarDoubleDefault(
        GO_FONT_SIZE_PROPERTY_NAME_STR, findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
    title->setThreeVectorDefault(
        GO_COLOR_PROPERTY_NAME_STR, 0.129411764705882, 0.129411764705882, 0.129411764705882);
    title->setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POINTS_STR);
    title->setRestrictedStringDefault(
        GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR);
    title->setRestrictedStringDefault(
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR);
    title->setThreeVectorDefault(GO_POSITION_PROPERTY_NAME_STR, 0, 0, 0);
    title->updateState();
    m_titleHandle = titleHandle;
    setGoProperty(GO_TITLE_PROPERTY_NAME_STR, titleHandle);
    return titleHandle;
}
//=============================================================================
int64
GOColorBar::getTitleHandle() const
{
    return m_titleHandle;
}
//=============================================================================
int64
GOColorBar::createLayoutOptions(int64 colorBarHandle, const std::wstring& edgeTile)
{
    GOLayoutOptions* opts = new GOLayoutOptions;
    int64 optsHandle = assignGraphicsObject(opts);
    opts->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, colorBarHandle);
    GOGenericProperty* tileProp = opts->findProperty(GO_TILE_PROPERTY_NAME_STR, false);
    if (tileProp) {
        if (!edgeTile.empty()) {
            tileProp->set(ArrayOf::characterArray(edgeTile));
        } else {
            tileProp->set(ArrayOf::doubleScalar(0.0));
        }
    }
    setGoProperty(GO_LAYOUT_PROPERTY_NAME_STR, optsHandle);
    return optsHandle;
}
//=============================================================================
bool
GOColorBar::isVertical() const
{
    auto* self = const_cast<GOColorBar*>(this);
    return !isHorizontalLocation(self->findStringProperty(GO_LOCATION_PROPERTY_NAME_STR));
}
//=============================================================================
bool
GOColorBar::isOutside() const
{
    auto* self = const_cast<GOColorBar*>(this);
    return isOutsideLocation(self->findStringProperty(GO_LOCATION_PROPERTY_NAME_STR));
}
//=============================================================================
void
GOColorBar::restorePeerAxesPosition()
{
    if (m_peerAxesHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(m_peerAxesHandle)) {
        return;
    }
    releaseAxesLayoutSlot(findGraphicsObject(m_peerAxesHandle, false), this);
}
//=============================================================================
void
GOColorBar::applyLocationToPeerAxes()
{
    if (m_peerAxesHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(m_peerAxesHandle)) {
        return;
    }
    GraphicsObject* peer = findGraphicsObject(m_peerAxesHandle, false);
    if (!peer) {
        return;
    }
    std::wstring loc = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
    if (loc == GO_PROPERTY_VALUE_MANUAL_STR || loc == L"layout") {
        return;
    }
    double figureWidth = GO_DEFAULT_FIGURE_WIDTH;
    double figureHeight = GO_DEFAULT_FIGURE_HEIGHT;
    decorationHostSizeInPixels(this, figureWidth, figureHeight);
    bool peerInLayout = isColorBarPeerInTiledLayout(peer);
    std::vector<double> cbPos;
    if (isOutsideLocation(loc) && !peerInLayout) {
        // Outside: the colorbar stacks on its side with the outside legends.
        cbPos = layoutColorBarAroundAxes(peer, this, loc, figureWidth, figureHeight);
    } else {
        releaseAxesLayoutSlot(peer, this);
        std::vector<double> base = peer->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (base.size() < 4) {
            return;
        }
        bool peer3D = isColorBarPeer3D(peer);
        if (peerInLayout) {
            base = tiledColorBarPeerPosition(peer, base);
            peer->setFourVectorDefault(
                GO_POSITION_PROPERTY_NAME_STR, base[0], base[1], base[2], base[3]);
            requestPeerAxesUpdate(peer);
            cbPos = tiledColorBarPosition(base, loc, peer3D);
        } else {
            cbPos = isDefaultColorBarAxesPosition(base)
                ? defaultColorBarPosition(base, loc, figureWidth, figureHeight)
                : genericColorBarPosition(base, loc);
            cbPos = constrainedColorBarPosition(peer, loc, cbPos, base, figureWidth, figureHeight);
        }
    }
    if (cbPos.size() < 4) {
        return;
    }
    // the layout works in normalized units, Position is stored in the Units of the colorbar
    convertPositionPixelOrigin(GO_PROPERTY_VALUE_NORMALIZED_STR,
        findStringProperty(GO_UNITS_PROPERTY_NAME_STR), cbPos, figureWidth, figureHeight);
    if (!isSameColorBarPosition(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR), cbPos)) {
        setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, cbPos[0], cbPos[1], cbPos[2], cbPos[3]);
    }
    clearChanged(GO_POSITION_PROPERTY_NAME_STR);
    m_autoLayoutPosition = cbPos;
}
//=============================================================================
void
GOColorBar::updateModes()
{
    if (hasChanged(GO_LIMITS_PROPERTY_NAME_STR)) {
        toManual(GO_LIMITS_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_TICKS_PROPERTY_NAME_STR)) {
        toManual(GO_TICKS_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_TICK_LABELS_PROPERTY_NAME_STR)) {
        toManual(GO_TICK_LABELS_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_AXIS_LOCATION_PROPERTY_NAME_STR)) {
        toManual(GO_AXIS_LOCATION_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_POSITION_PROPERTY_NAME_STR)) {
        GOFigure* fig = getParentFigure();
        std::wstring loc = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
        if (fig && fig->resized() && loc != GO_PROPERTY_VALUE_MANUAL_STR) {
            clearChanged(GO_POSITION_PROPERTY_NAME_STR);
            return;
        }
        // A Position change equal to the value the automatic layout last applied
        // is self-induced, not a user override: switching to 'manual' here would
        // call restorePeerAxesPosition() and grow the peer axes back over the
        // colorbar. Only a genuine (different) Position becomes a manual override.
        if (loc != GO_PROPERTY_VALUE_MANUAL_STR
            && isSameColorBarPosition(
                findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR), m_autoLayoutPosition)) {
            clearChanged(GO_POSITION_PROPERTY_NAME_STR);
            return;
        }
        restorePeerAxesPosition();
        setRestrictedStringDefault(GO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    }
}
//=============================================================================
void
GOColorBar::updateAutoAxisLocation()
{
    if (!isAuto(GO_AXIS_LOCATION_MODE_PROPERTY_NAME_STR)) {
        return;
    }
    std::wstring loc = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
    setRestrictedStringDefault(GO_AXIS_LOCATION_PROPERTY_NAME_STR,
        (isOutside() || loc == L"layout" || loc == GO_PROPERTY_VALUE_MANUAL_STR)
            ? GO_PROPERTY_VALUE_OUT_STR
            : GO_PROPERTY_VALUE_IN_STR);
}
//=============================================================================
void
GOColorBar::updateAutoLimits()
{
    if (!isAuto(GO_LIMITS_MODE_PROPERTY_NAME_STR) || m_peerAxesHandle < HANDLE_OFFSET_OBJECT
        || isDeletedGraphicsObject(m_peerAxesHandle)) {
        return;
    }
    GraphicsObject* peer = findGraphicsObject(m_peerAxesHandle, false);
    if (!peer || !peer->haveProperty(GO_C_LIM_PROPERTY_NAME_STR)) {
        return;
    }
    std::vector<double> clim = peer->findVectorDoubleProperty(GO_C_LIM_PROPERTY_NAME_STR);
    if (clim.size() >= 2) {
        setTwoVectorDefault(GO_LIMITS_PROPERTY_NAME_STR, clim[0], clim[1]);
    }
}
//=============================================================================
void
GOColorBar::updateAutoTicks()
{
    std::vector<double> limits = findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR);
    if (limits.size() < 2 || limits[0] == limits[1]) {
        return;
    }
    GOTextInterpreterProperty* interpreter = static_cast<GOTextInterpreterProperty*>(
        findProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR));
    std::vector<double> ticks;
    wstringVector labels;
    const bool logScale = isLogScale(limits);
    if (isAuto(GO_TICKS_MODE_PROPERTY_NAME_STR)) {
        double start = limits[0];
        double stop = limits[1];
        int tickCount = 10;
        // a log ruler takes its limits as decades
        formatAxisAuto(interpreter->getAsEnum(), logScale ? std::log10(limits[0]) : limits[0],
            logScale ? std::log10(limits[1]) : limits[1], tickCount, logScale, start, stop, ticks,
            labels);
        ticks = visibleTicks(ticks, limits);
        static_cast<GOVectorProperty*>(findProperty(GO_TICKS_PROPERTY_NAME_STR))->data(ticks);
    } else {
        ticks = findVectorDoubleProperty(GO_TICKS_PROPERTY_NAME_STR);
        ticks = visibleTicks(ticks, limits);
    }
    if (isAuto(GO_TICK_LABELS_MODE_PROPERTY_NAME_STR)) {
        formatAxisTickLabels(interpreter->getAsEnum(), ticks, logScale, labels);
        static_cast<GOStringVectorProperty*>(findProperty(GO_TICK_LABELS_PROPERTY_NAME_STR))
            ->data(labels);
    }
}
//=============================================================================
bool
GOColorBar::isLogScale(const std::vector<double>& limits)
{
    if (limits.size() < 2 || !(limits[0] > 0) || !(limits[1] > 0)
        || m_peerAxesHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(m_peerAxesHandle)) {
        return false;
    }
    return AxisColorScaleIsLog(findGraphicsObject(m_peerAxesHandle, false));
}
//=============================================================================
void
GOColorBar::updateFont()
{
    std::wstring fontName = findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    double fontSize = findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    std::wstring fontAngle = findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR);
    std::wstring fontWeight = findStringProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    m_font = FontSpec {};
    m_font.family = fontName;
    m_font.pointSizeF = fontSize;
    m_font.italic
        = fontAngle == GO_PROPERTY_VALUE_ITALIC_STR || fontAngle == GO_PROPERTY_VALUE_OBLIQUE_STR;
    if (fontWeight == GO_PROPERTY_VALUE_BOLD_STR) {
        m_font.setWeight(FontSpec::WeightBold);
    } else if (fontWeight == GO_PROPERTY_VALUE_LIGHT_STR) {
        m_font.setWeight(FontSpec::WeightLight);
    } else if (fontWeight == GO_PROPERTY_VALUE_DEMI_STR) {
        m_font.setWeight(FontSpec::WeightDemiBold);
    } else {
        m_font.setWeight(FontSpec::WeightNormal);
    }
    m_font.antialias = true;
}
//=============================================================================
void
GOColorBar::updateLabelDefaults()
{
    if (m_labelHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(m_labelHandle)) {
        return;
    }
    GraphicsObject* label = findGraphicsObject(m_labelHandle, false);
    if (!label) {
        return;
    }
    std::vector<double> color = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    if (color.size() >= 3) {
        label->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, color[0], color[1], color[2]);
    }
    label->setStringDefault(
        GO_FONT_NAME_PROPERTY_NAME_STR, findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
    label->setScalarDoubleDefault(
        GO_FONT_SIZE_PROPERTY_NAME_STR, findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
    label->setRestrictedStringDefault(
        GO_FONT_ANGLE_PROPERTY_NAME_STR, findStringProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR));
    label->setRestrictedStringDefault(
        GO_FONT_WEIGHT_PROPERTY_NAME_STR, findStringProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR));
    label->setStringDefault(GO_INTERPRETER_PROPERTY_NAME_STR,
        findStringProperty(GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR));
    label->updateState();
}
//=============================================================================
void
GOColorBar::updateState()
{
    updateUnits();
    updateModes();
    if (hasChanged(GO_LOCATION_PROPERTY_NAME_STR)
        || hasChanged(GO_AXIS_LOCATION_PROPERTY_NAME_STR)) {
        // reading the ruler side drops a side given for the previous location
        GOGenericProperty* side = findProperty(L"YAxisLocation", false);
        if (side) {
            side->toWideString();
        }
    }
    std::wstring location = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
    bool tiledPeer = location != GO_PROPERTY_VALUE_MANUAL_STR && location != L"layout"
        && m_peerAxesHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(m_peerAxesHandle)
        && isColorBarPeerInTiledLayout(findGraphicsObject(m_peerAxesHandle, false));
    // an outside colorbar follows its peer and the decorations stacked with it
    if (hasChanged(GO_LOCATION_PROPERTY_NAME_STR) || tiledPeer || isOutsideLocation(location)) {
        applyLocationToPeerAxes();
    }
    if (hasChanged(GO_LOCATION_PROPERTY_NAME_STR) || hasChanged(GO_LAYOUT_PROPERTY_NAME_STR)
        || location == L"layout") {
        updateLayoutTile();
    }
    updateAutoAxisLocation();
    updateAutoLimits();
    updateAutoTicks();
    followPeerAxesFontSize(this, m_peerAxesHandle);
    updateFont();
    updateLabelDefaults();
    clearAllChanged();
}
//=============================================================================
std::vector<double>
GOColorBar::currentColorMap()
{
    // a colormap given to the colorbar itself
    GOArrayOfProperty* own
        = dynamic_cast<GOArrayOfProperty*>(findProperty(GO_COLOR_MAP_PROPERTY_NAME_STR, false));
    if (own && !own->data().isEmpty()) {
        ArrayOf values(own->data());
        const bool bytes = values.dataClass() == NLS_UINT8;
        values.promoteType(NLS_DOUBLE);
        const double* data = static_cast<const double*>(values.dataPointer());
        // m x 3 column-major array to RGB triples
        const indexType rows = values.rows();
        const double scale = bytes ? 1.0 / 255.0 : 1.0;
        std::vector<double> colors(rows * 3);
        for (indexType row = 0; row < rows; ++row) {
            for (indexType channel = 0; channel < 3; ++channel) {
                colors[row * 3 + channel] = data[row + channel * rows] * scale;
            }
        }
        return colors;
    }
    if (m_peerAxesHandle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(m_peerAxesHandle)) {
        GraphicsObject* peer = findGraphicsObject(m_peerAxesHandle, false);
        if (peer && peer->haveProperty(GO_COLOR_MAP_PROPERTY_NAME_STR)) {
            return peer->findVectorDoubleProperty(GO_COLOR_MAP_PROPERTY_NAME_STR);
        }
    }
    GOFigure* fig = getParentFigure();
    if (fig) {
        return fig->findVectorDoubleProperty(GO_COLOR_MAP_PROPERTY_NAME_STR);
    }
    return { 0, 0, 1, 1, 1, 0 };
}
//=============================================================================
void
GOColorBar::drawRamp(RenderInterface& gc, const std::vector<double>& pos)
{
    std::vector<double> cmap = currentColorMap();
    size_t count = cmap.size() / 3;
    if (count == 0 || pos[2] <= 0 || pos[3] <= 0) {
        return;
    }
    bool reverse = stringCheck(GO_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_REVERSE_STR);
    const bool vertical = isVertical();
    // one flat band per colormap entry, as the reference draws it: an image of one
    // pixel per entry keeps sharp edges between bands at any export scale
    std::vector<unsigned char> rgba(count * 4, 255);
    for (size_t k = 0; k < count; ++k) {
        // image rows run from the top, columns from the left
        size_t entry = vertical ? (reverse ? k : count - 1 - k) : (reverse ? count - 1 - k : k);
        for (int c = 0; c < 3; ++c) {
            double value = std::max(0.0, std::min(1.0, cmap[entry * 3 + c]));
            rgba[k * 4 + c] = static_cast<unsigned char>(std::lround(value * 255.0));
        }
    }
    RGBAImageView view;
    view.width = vertical ? 1 : static_cast<int>(count);
    view.height = vertical ? static_cast<int>(count) : 1;
    view.bytesPerLine = view.width * 4;
    view.pixels = rgba.data();
    view.opaque = true;
    gc.drawImage(pos[0], pos[1], pos[0] + pos[2], pos[1] + pos[3], view);
}
//=============================================================================
void
GOColorBar::drawFrameAndTicks(RenderInterface& gc, const std::vector<double>& pos)
{
    std::vector<double> color = findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    std::vector<double> limits = findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR);
    std::vector<double> ticks = findVectorDoubleProperty(GO_TICKS_PROPERTY_NAME_STR);
    wstringVector labels = findStringVectorProperty(GO_TICK_LABELS_PROPERTY_NAME_STR);
    if (color.size() < 3 || limits.size() < 2 || limits[0] == limits[1]) {
        return;
    }
    bool reverse = stringCheck(GO_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_REVERSE_STR);
    bool out = stringCheck(GO_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUT_STR);
    std::wstring tickDirection = findStringProperty(GO_TICK_DIRECTION_PROPERTY_NAME_STR);
    std::wstring loc = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
    double tickLen = findScalarDoubleProperty(GO_TICK_LENGTH_PROPERTY_NAME_STR)
        * (isVertical() ? pos[3] : pos[2]);
    tickLen = std::max(2.0, tickLen);
    double textGap = 5.0;
    const TEXT_INTERPRETER_FORMAT labelFormat
        = textInterpreter(this, GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR);
    gc.color(color);
    gc.lineWidth(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
    if (stringCheck(GO_BOX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        gc.rect(pos[0], pos[1], pos[0] + pos[2], pos[1] + pos[3]);
    }
    // Keep the ruler side a standalone segment. The web canvas can otherwise lose the vertical
    // side of a polyline frame at fractional pixel coordinates, which also hides its ticks.
    if (isVertical()) {
        const double edge = rulerSide(loc, out) == L"left" ? pos[0] : pos[0] + pos[2];
        gc.line(edge, pos[1], edge, pos[1] + pos[3]);
    } else {
        const double edge = rulerSide(loc, out) == L"top" ? pos[1] + pos[3] : pos[1];
        gc.line(pos[0], edge, pos[0] + pos[2], edge);
    }
    const bool logScale = isLogScale(limits);
    for (size_t k = 0; k < ticks.size(); ++k) {
        double t = logScale ? (std::log10(ticks[k]) - std::log10(limits[0]))
                / (std::log10(limits[1]) - std::log10(limits[0]))
                            : (ticks[k] - limits[0]) / (limits[1] - limits[0]);
        if (!std::isfinite(t) || t < -1e-12 || t > 1 + 1e-12) {
            continue;
        }
        t = std::max(0.0, std::min(1.0, t));
        if (reverse) {
            t = 1.0 - t;
        }
        const std::wstring label = k < labels.size() ? labels[k] : L"";
        if (isVertical()) {
            bool leftSide = rulerSide(loc, out) == L"left";
            double y = pos[1] + t * pos[3];
            double edge = leftSide ? pos[0] : pos[0] + pos[2];
            double inward = leftSide ? edge + tickLen : edge - tickLen;
            double outward = leftSide ? edge - tickLen : edge + tickLen;
            bool drawTick = tickDirection != GO_PROPERTY_VALUE_NONE_STR;
            bool drawOutward = tickDirection == GO_PROPERTY_VALUE_OUT_STR
                || tickDirection == GO_PROPERTY_VALUE_BOTH_STR;
            if (drawTick) {
                if (tickDirection == GO_PROPERTY_VALUE_BOTH_STR) {
                    gc.line(inward, y, outward, y);
                } else if (tickDirection == GO_PROPERTY_VALUE_OUT_STR) {
                    gc.line(edge, y, outward, y);
                } else {
                    gc.line(edge, y, inward, y);
                }
            }
            double tx = leftSide ? edge - textGap - (drawOutward ? tickLen : 0.0)
                                 : edge + textGap + (drawOutward ? tickLen : 0.0);
            putInterpretedText(gc, tx, y, label, labelFormat, color,
                leftSide ? RenderInterface::Max : RenderInterface::Min, RenderInterface::Mean,
                m_font, 0);
        } else {
            bool topSide = rulerSide(loc, out) == L"top";
            double x = pos[0] + t * pos[2];
            double edge = topSide ? pos[1] + pos[3] : pos[1];
            double inward = topSide ? edge - tickLen : edge + tickLen;
            double outward = topSide ? edge + tickLen : edge - tickLen;
            bool drawTick = tickDirection != GO_PROPERTY_VALUE_NONE_STR;
            bool drawOutward = tickDirection == GO_PROPERTY_VALUE_OUT_STR
                || tickDirection == GO_PROPERTY_VALUE_BOTH_STR;
            if (drawTick) {
                if (tickDirection == GO_PROPERTY_VALUE_BOTH_STR) {
                    gc.line(x, inward, x, outward);
                } else if (tickDirection == GO_PROPERTY_VALUE_OUT_STR) {
                    gc.line(x, edge, x, outward);
                } else {
                    gc.line(x, edge, x, inward);
                }
            }
            double ty = topSide ? edge + textGap + (drawOutward ? tickLen : 0.0)
                                : edge - textGap - (drawOutward ? tickLen : 0.0);
            putInterpretedText(gc, x, ty, label, labelFormat, color, RenderInterface::Mean,
                topSide ? RenderInterface::Min : RenderInterface::Max, m_font, 0);
        }
    }
    // minor ticks: half as long, without labels
    if (tickDirection == GO_PROPERTY_VALUE_NONE_STR) {
        return;
    }
    const double minorLen = std::max(2.0, tickLen / 2.0);
    const bool firstSide
        = isVertical() ? rulerSide(loc, out) == L"left" : rulerSide(loc, out) == L"top";
    for (double value : colorBarMinorTicks(limits, logScale,
             findVectorDoubleProperty(GO_MINOR_TICK_VALUES_INTERNAL_PROPERTY_NAME_STR))) {
        double t = logScale ? (std::log10(value) - std::log10(limits[0]))
                / (std::log10(limits[1]) - std::log10(limits[0]))
                            : (value - limits[0]) / (limits[1] - limits[0]);
        if (!std::isfinite(t) || t < -1e-12 || t > 1 + 1e-12) {
            continue;
        }
        t = std::max(0.0, std::min(1.0, reverse ? 1.0 - t : t));
        // first side: left of a vertical bar, top of a horizontal one
        const double edge = isVertical() ? (firstSide ? pos[0] : pos[0] + pos[2])
                                         : (firstSide ? pos[1] + pos[3] : pos[1]);
        const double sign = isVertical() ? (firstSide ? 1.0 : -1.0) : (firstSide ? -1.0 : 1.0);
        const double inward = edge + sign * minorLen;
        const double outward = edge - sign * minorLen;
        const double from = tickDirection == GO_PROPERTY_VALUE_OUT_STR ? edge : inward;
        const double to = tickDirection == GO_PROPERTY_VALUE_IN_STR ? edge : outward;
        if (isVertical()) {
            const double y = pos[1] + t * pos[3];
            gc.line(from, y, to, y);
        } else {
            const double x = pos[0] + t * pos[2];
            gc.line(x, from, x, to);
        }
    }
}
//=============================================================================
void
GOColorBar::drawLabel(RenderInterface& gc, const std::vector<double>& pos)
{
    if (m_labelHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(m_labelHandle)) {
        return;
    }
    GraphicsObject* label = findGraphicsObject(m_labelHandle, false);
    if (!label || label->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::wstring txt = label->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
    if (txt.empty()) {
        return;
    }
    const TEXT_INTERPRETER_FORMAT format = textInterpreter(label, GO_INTERPRETER_PROPERTY_NAME_STR);
    FontSpec labelFont;
    labelFont.family = label->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    labelFont.pointSizeF = label->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    std::vector<double> color = label->findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    bool out = stringCheck(GO_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUT_STR);
    std::wstring loc = findStringProperty(GO_LOCATION_PROPERTY_NAME_STR);
    if (isVertical()) {
        bool leftSide = rulerSide(loc, out) == L"left";
        double x = leftSide ? pos[0] - 27.4 : pos[0] + pos[2] + 27.4;
        putInterpretedText(gc, x, pos[1] + pos[3] / 2.0, txt, format, color, RenderInterface::Mean,
            RenderInterface::Mean, labelFont, 90);
    } else {
        bool topSide = rulerSide(loc, out) == L"top";
        double y = topSide ? pos[1] + pos[3] + 34.0 : pos[1] - 34.0;
        putInterpretedText(gc, pos[0] + pos[2] / 2.0, y, txt, format, color, RenderInterface::Mean,
            RenderInterface::Mean, labelFont, 0);
    }
}
//=============================================================================
std::wstring
GOColorBar::rulerSide(const std::wstring& location, bool out)
{
    // the side given to the hidden YAxisLocation, else the one of Location and AxisLocation
    GOGenericProperty* given = findProperty(L"YAxisLocation", false);
    if (given) {
        return given->toWideString();
    }
    if (isVertical()) {
        bool west = location == GO_PROPERTY_VALUE_WEST_STR
            || location == GO_PROPERTY_VALUE_WESTOUTSIDE_STR;
        return west == out ? L"left" : L"right";
    }
    bool north
        = location == GO_PROPERTY_VALUE_NORTH_STR || location == GO_PROPERTY_VALUE_NORTHOUTSIDE_STR;
    return north == out ? L"top" : L"bottom";
}
//=============================================================================
void
GOColorBar::drawTitle(RenderInterface& gc, const std::vector<double>& pos)
{
    if (m_titleHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(m_titleHandle)) {
        return;
    }
    GraphicsObject* title = findGraphicsObject(m_titleHandle, false);
    if (!title) {
        return;
    }
    // centered on the bar, 3.15 points above its top edge, in points from its corner
    const double pointsPerPixel = 0.75;
    const double gapPoints = 3.15;
    GOGenericProperty* position = title->findProperty(GO_POSITION_PROPERTY_NAME_STR, false);
    const bool autoPosition = !title->haveProperty(GO_POSITION_MODE_PROPERTY_NAME_STR)
        || title->isAuto(GO_POSITION_MODE_PROPERTY_NAME_STR);
    if (position && autoPosition) {
        position->set(ArrayOf::doubleRowVector(
            { pos[2] / 2.0 * pointsPerPixel, pos[3] * pointsPerPixel + gapPoints, 0.0 }));
        position->clearModified();
    }
    if (title->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::wstring txt = title->findStringProperty(GO_STRING_PROPERTY_NAME_STR);
    if (txt.empty()) {
        return;
    }
    const TEXT_INTERPRETER_FORMAT format = textInterpreter(title, GO_INTERPRETER_PROPERTY_NAME_STR);
    std::vector<double> anchor = title->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (anchor.size() < 2) {
        return;
    }
    FontSpec titleFont;
    titleFont.family = title->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR);
    titleFont.pointSizeF = title->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR);
    if (title->stringCheck(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOLD_STR)) {
        titleFont.setWeight(FontSpec::WeightBold);
    }
    titleFont.italic
        = title->stringCheck(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ITALIC_STR);
    titleFont.antialias = true;
    std::vector<double> color = title->findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
    putInterpretedText(gc, pos[0] + anchor[0] / pointsPerPixel, pos[1] + anchor[1] / pointsPerPixel,
        txt, format, color, RenderInterface::Mean, RenderInterface::Min, titleFont, 0);
}
//=============================================================================
void
GOColorBar::drawSelectionHighlight(RenderInterface& gc, const std::vector<double>& pos)
{
    if (!stringCheck(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
        || stringCheck(GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    // a frame on its box with handles at the corners, drawn by the figure over everything
    GOFigure* figure = getParentFigure();
    if (figure == nullptr || pos.size() < 4) {
        return;
    }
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
//=============================================================================
void
GOColorBar::paintMe(RenderInterface& gc)
{
    updateState();
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::vector<double> pos = positionAsPixels(gc);
    gc.setupDirectDraw();
    drawRamp(gc, pos);
    drawFrameAndTicks(gc, pos);
    drawLabel(gc, pos);
    drawTitle(gc, pos);
    drawSelectionHighlight(gc, pos);
    gc.releaseDirectDraw();
}
//=============================================================================
static bool
isSameColorBarPosition(const std::vector<double>& a, const std::vector<double>& b)
{
    if (a.size() < 4 || b.size() < 4) {
        return false;
    }
    for (size_t k = 0; k < 4; ++k) {
        if (std::fabs(a[k] - b[k]) > 1e-9) {
            return false;
        }
    }
    return true;
}
//=============================================================================
// The interpreter a text property of the object names; 'tex' when it has none.
static TEXT_INTERPRETER_FORMAT
textInterpreter(GraphicsObject* object, const wchar_t* name)
{
    auto* property = dynamic_cast<GOTextInterpreterProperty*>(object->findProperty(name, false));
    return property ? property->getAsEnum() : TEXT_INTERPRETER_FORMAT::TEX_MARKUP;
}
//=============================================================================
// A text drawn with its interpreter: 'latex' set as math when it reads on one line (as text
// otherwise), 'tex' with its symbols and scripts, 'none' as it is.
static void
putInterpretedText(RenderInterface& gc, double x, double y, const std::wstring& text,
    TEXT_INTERPRETER_FORMAT format, const std::vector<double>& color,
    RenderInterface::AlignmentFlag xalign, RenderInterface::AlignmentFlag yalign,
    const FontSpec& font, double rotation)
{
    if (format == TEXT_INTERPRETER_FORMAT::LATEX_MARKUP) {
        TexBlockLayout layout;
        if (!text.empty() && text.find(L'\n') == std::wstring::npos
            && buildLatexBlockLayout(text, font, layout)) {
            drawTexBlockLayout(gc, x, y, layout, color, xalign, yalign, rotation);
            return;
        }
        gc.putText(x, y, latexToUnicode(text), color, xalign, yalign, font, rotation);
        return;
    }
    if (format == TEXT_INTERPRETER_FORMAT::TEX_MARKUP && texUsesRunLayout(text)) {
        // scripts raised and lowered, as a text object sets them
        drawTexBlockLayout(
            gc, x, y, buildTexBlockLayout(texToRuns(text), font), color, xalign, yalign, rotation);
        return;
    }
    gc.putText(x, y, format == TEXT_INTERPRETER_FORMAT::TEX_MARKUP ? texToUnicode(text) : text,
        color, xalign, yalign, font, rotation);
}
//=============================================================================
//=============================================================================
// Minor ticks of a colorbar: those a chart gave it, else 2 to 9 times each power of ten on a log
// ruler (the reference turns them on there); a linear colorbar has none.
static std::vector<double>
colorBarMinorTicks(
    const std::vector<double>& limits, bool logScale, const std::vector<double>& given)
{
    if (!given.empty()) {
        return given;
    }
    std::vector<double> values;
    if (!logScale || limits.size() < 2 || !(limits[0] > 0) || !(limits[1] > limits[0])) {
        return values;
    }
    const int first = static_cast<int>(std::floor(std::log10(limits[0])));
    const int last = static_cast<int>(std::ceil(std::log10(limits[1])));
    for (int e = first; e <= last && values.size() < 2000; ++e) {
        for (int k = 2; k <= 9; ++k) {
            const double value = k * std::pow(10.0, e);
            if (value >= limits[0] && value <= limits[1]) {
                values.push_back(value);
            }
        }
    }
    return values;
}
} // namespace Nelson
//=============================================================================
