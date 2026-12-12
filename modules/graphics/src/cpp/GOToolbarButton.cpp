//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOToolbarButton.hpp"
#include "GOAxesToolbar.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    // Value takes 'on', 'off', true, false, 1 or 0.
    class ToolbarValueProperty : public GOOnOffProperty
    {
    public:
        void
        set(ArrayOf arg) override
        {
            if (arg.isScalar() && arg.isNumeric() && !arg.isComplex()) {
                const double value = arg.asDoubleScalar();
                if (value == 0 || value == 1) {
                    arg = ArrayOf::logicalScalar(value == 1);
                }
            }
            GOOnOffProperty::set(arg);
        }
    };
}
//=============================================================================
GOToolbarButton::GOToolbarButton(bool isStateButton) : stateButton(isStateButton)
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOToolbarButton::getType()
{
    return stateButton ? GO_PROPERTY_VALUE_TOOLBAR_STATE_BUTTON_STR
                       : GO_PROPERTY_VALUE_TOOLBAR_PUSH_BUTTON_STR;
}
//=============================================================================
std::string
GOToolbarButton::getClassName()
{
    return stateButton ? GO_CLASS_NAME_TOOLBAR_STATE_BUTTON_STR
                       : GO_CLASS_NAME_TOOLBAR_PUSH_BUTTON_STR;
}
//=============================================================================
void
GOToolbarButton::paintMe(RenderInterface& /*gc*/)
{
}
//=============================================================================
void
GOToolbarButton::constructProperties()
{
    registerBaseProperties(this);
    registerProperty(new GOGObjectsProperty, GO_CHILDREN_PROPERTY_NAME_STR, false);
    registerProperty(new GOGObjectsProperty, GO_PARENT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TAG_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TOOLTIP_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_ICON_PROPERTY_NAME_STR);
    if (stateButton) {
        registerProperty(new ToolbarValueProperty, GO_VALUE_PROPERTY_NAME_STR);
        registerProperty(new GOCallbackProperty, GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR);
    } else {
        registerProperty(new GOCallbackProperty, GO_BUTTON_PUSHED_FCN_PROPERTY_NAME_STR);
    }
    // hidden: the mode or action of a button axtoolbar made ('zoomin', 'pan', ...)
    registerProperty(new GOStringProperty, GO_TOOLBAR_ACTION_PROPERTY_NAME_STR, true, false);
    sortProperties();
}
//=============================================================================
void
GOToolbarButton::setupDefaults()
{
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setStringDefault(GO_TOOLTIP_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setStringDefault(GO_TOOLBAR_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    static_cast<GOArrayOfProperty*>(findProperty(GO_ICON_PROPERTY_NAME_STR))
        ->data(ArrayOf::characterArray(GO_PROPERTY_VALUE_NONE_STR));
    if (stateButton) {
        setRestrictedStringDefault(GO_VALUE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    }
    clearAllChanged();
}
//=============================================================================
void
GOToolbarButton::onUserClick()
{
    const ArrayOf axes = toolbarAxes();
    if (!stateButton) {
        auto* pushed = static_cast<GOCallbackProperty*>(
            findProperty(GO_BUTTON_PUSHED_FCN_PROPERTY_NAME_STR, false));
        if (pushed != nullptr && !pushed->get().isEmpty()) {
            ArrayOfVector values;
            values.push_back(axes);
            pushed->pushEvent(this, L"ButtonPushedEventData", L"ButtonPushed", { L"Axes" }, values);
        }
        onUserSelect();
        return;
    }
    const bool previous = stringCheck(GO_VALUE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    findProperty(GO_VALUE_PROPERTY_NAME_STR)
        ->set(ArrayOf::characterArray(
            previous ? GO_PROPERTY_VALUE_OFF_STR : GO_PROPERTY_VALUE_ON_STR));
    clearChanged(GO_VALUE_PROPERTY_NAME_STR);
    auto* changed = static_cast<GOCallbackProperty*>(
        findProperty(GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR, false));
    if (changed != nullptr && !changed->get().isEmpty()) {
        ArrayOfVector values;
        values.push_back(axes);
        values.push_back(ArrayOf::logicalScalar(!previous));
        values.push_back(ArrayOf::logicalScalar(previous));
        changed->pushEvent(this, L"ValueChangedEventData", L"ValueChanged",
            { L"Axes", L"Value", L"PreviousValue" }, values);
    }
    onUserSelect();
}
//=============================================================================
void
GOToolbarButton::onUserSelect()
{
    if (GOAxesToolbar* toolbar = axesToolbar()) {
        toolbar->onUserSelect(findGraphicsObjectHandle(this), toolbarAxes());
    }
}
//=============================================================================
// the axes toolbar of the button, directly or through its export dropdown
GOAxesToolbar*
GOToolbarButton::axesToolbar()
{
    GraphicsObject* parent = findGraphicsObject(findGoProperty(GO_PARENT_PROPERTY_NAME_STR), false);
    if (parent != nullptr && dynamic_cast<GOAxesToolbar*>(parent) == nullptr) {
        parent = findGraphicsObject(parent->findGoProperty(GO_PARENT_PROPERTY_NAME_STR), false);
    }
    return dynamic_cast<GOAxesToolbar*>(parent);
}
//=============================================================================
// the axes of the toolbar, for the event data
ArrayOf
GOToolbarButton::toolbarAxes()
{
    GOAxesToolbar* toolbar = axesToolbar();
    GraphicsObject* axis = toolbar
        ? findGraphicsObject(toolbar->findGoProperty(GO_PARENT_PROPERTY_NAME_STR), false)
        : nullptr;
    return axis != nullptr ? graphicsObjectHandle(findGraphicsObjectHandle(axis))
                           : GOGObjectsProperty().get();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
