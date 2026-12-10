//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOUIToolbar.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static void
registerToolCommonProperties(GraphicsObject* go);
static void
setupToolCommonDefaults(GraphicsObject* go);
//=============================================================================
GOUIToolbar::GOUIToolbar()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUIToolbar::getType()
{
    return GO_PROPERTY_VALUE_UITOOLBAR_STR;
}
//=============================================================================
std::string
GOUIToolbar::getClassName()
{
    return GO_CLASS_NAME_UI_TOOLBAR_STR;
}
//=============================================================================
void
GOUIToolbar::paintMe(RenderInterface& gc)
{
}
//=============================================================================
void
GOUIToolbar::constructProperties()
{
    registerToolCommonProperties(this);
    registerProperty(new GOColorProperty, GO_BACKGROUND_COLOR_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOUIToolbar::setupDefaults()
{
    setupToolCommonDefaults(this);
    setThreeVectorDefault(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR, 0.96078431372549, 0.96078431372549,
        0.96078431372549);
    clearAllChanged();
}
//=============================================================================
GOUIToolButton::GOUIToolButton(bool isToggleTool) : toggleTool(isToggleTool)
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUIToolButton::getType()
{
    return toggleTool ? GO_PROPERTY_VALUE_UITOGGLETOOL_STR : GO_PROPERTY_VALUE_UIPUSHTOOL_STR;
}
//=============================================================================
std::string
GOUIToolButton::getClassName()
{
    return toggleTool ? GO_CLASS_NAME_UI_TOGGLETOOL_STR : GO_CLASS_NAME_UI_PUSHTOOL_STR;
}
//=============================================================================
void
GOUIToolButton::paintMe(RenderInterface& gc)
{
}
//=============================================================================
bool
GOUIToolButton::isToggleTool() const
{
    return toggleTool;
}
//=============================================================================
void
GOUIToolButton::constructProperties()
{
    registerToolCommonProperties(this);
    registerProperty(new GOStringProperty, GO_TOOLTIP_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_C_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_ICON_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_CLICKED_CALLBACK_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_ENABLE_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_SEPARATOR_PROPERTY_NAME_STR);
    if (toggleTool) {
        registerProperty(new GOOnOffProperty, GO_STATE_PROPERTY_NAME_STR);
        registerProperty(new GOCallbackProperty, GO_ON_CALLBACK_PROPERTY_NAME_STR);
        registerProperty(new GOCallbackProperty, GO_OFF_CALLBACK_PROPERTY_NAME_STR);
    }
    sortProperties();
}
//=============================================================================
void
GOUIToolButton::setupDefaults()
{
    setupToolCommonDefaults(this);
    setStringDefault(GO_TOOLTIP_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    static_cast<GOArrayOfProperty*>(findProperty(GO_C_DATA_PROPERTY_NAME_STR))
        ->data(ArrayOf::empty());
    static_cast<GOArrayOfProperty*>(findProperty(GO_ICON_PROPERTY_NAME_STR))
        ->data(ArrayOf::characterArray(L""));
    setRestrictedStringDefault(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_SEPARATOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    if (toggleTool) {
        setRestrictedStringDefault(GO_STATE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    }
    clearAllChanged();
}
//=============================================================================
void
GOUIToolButton::updateState()
{
    if (!toggleTool || !hasChanged(GO_STATE_PROPERTY_NAME_STR)) {
        return;
    }
    clearChanged(GO_STATE_PROPERTY_NAME_STR);
    const bool on = stringCheck(GO_STATE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    if (on != lastState) {
        runStateCallback(on);
    }
}
//=============================================================================
void
GOUIToolButton::onUserClick()
{
    if (!stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        return;
    }
    setCurrentObject(findGraphicsObjectHandle(this));
    if (toggleTool) {
        const bool on = !stringCheck(GO_STATE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        findProperty(GO_STATE_PROPERTY_NAME_STR)
            ->set(
                ArrayOf::characterArray(on ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR));
        clearChanged(GO_STATE_PROPERTY_NAME_STR);
        runStateCallback(on);
    }
    auto* clicked = static_cast<GOCallbackProperty*>(
        findProperty(GO_CLICKED_CALLBACK_PROPERTY_NAME_STR, false));
    if (clicked != nullptr && !clicked->get().isEmpty()) {
        clicked->pushEvent(this, L"ActionData", L"Action");
    }
}
//=============================================================================
void
GOUIToolButton::showState(bool on)
{
    findProperty(GO_STATE_PROPERTY_NAME_STR)
        ->set(ArrayOf::characterArray(on ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR));
    clearChanged(GO_STATE_PROPERTY_NAME_STR);
    lastState = on;
}
//=============================================================================
void
GOUIToolButton::runStateCallback(bool on)
{
    lastState = on;
    auto* callback = static_cast<GOCallbackProperty*>(findProperty(
        on ? GO_ON_CALLBACK_PROPERTY_NAME_STR : GO_OFF_CALLBACK_PROPERTY_NAME_STR, false));
    if (callback != nullptr && !callback->get().isEmpty()) {
        callback->pushEvent(this, L"ActionData", L"Action");
    }
}
//=============================================================================
static void
registerToolCommonProperties(GraphicsObject* go)
{
    registerBaseProperties(go);
    registerStandardContainerProperties(go);
    go->registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    go->registerProperty(new GOCallbackProperty, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR);
    go->registerProperty(new GOGObjectsProperty, GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    go->registerProperty(new GOOnOffProperty, GO_CLIPPING_PROPERTY_NAME_STR);
}
//=============================================================================
static void
setupToolCommonDefaults(GraphicsObject* go)
{
    go->setStringDefault(GO_TYPE_PROPERTY_NAME_STR, go->getType());
    go->setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    go->setRestrictedStringDefault(
        GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    go->setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    go->setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    go->setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    go->setRestrictedStringDefault(GO_CLIPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    go->setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
