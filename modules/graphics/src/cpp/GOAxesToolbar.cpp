//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOAxesToolbar.hpp"
#include "GOCommonProperties.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
GOAxesToolbar::GOAxesToolbar()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOAxesToolbar::getType()
{
    return GO_PROPERTY_VALUE_AXES_TOOLBAR_STR;
}
//=============================================================================
void
GOAxesToolbar::constructProperties()
{
    registerProperty(new GOCallbackProperty, GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_CHILDREN_PROPERTY_NAME_STR, false);
    registerProperty(new GOGObjectsProperty, GO_PARENT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    registerBaseProperties(this);
    registerProperty(new GOStringProperty, GO_TAG_PROPERTY_NAME_STR);
    // hidden: 'on' for the toolbar an axes starts with, which takes no button of its own
    registerProperty(new GOOnOffProperty, GO_DEFAULT_TOOLBAR_PROPERTY_NAME_STR, true, false);
    sortProperties();
}
//=============================================================================
void
GOAxesToolbar::setupDefaults()
{
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setRestrictedStringDefault(GO_DEFAULT_TOOLBAR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
void
GOAxesToolbar::paintMe(RenderInterface& /*gc*/)
{
}
//=============================================================================
void
GOAxesToolbar::onUserSelect(int64 button, const ArrayOf& axes)
{
    const int64 previous = lastSelection;
    lastSelection = button;
    auto* callback = static_cast<GOCallbackProperty*>(
        findProperty(GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR, false));
    if (callback == nullptr || callback->get().isEmpty()) {
        return;
    }
    ArrayOfVector values;
    values.push_back(axes);
    values.push_back(graphicsObjectHandle(button));
    values.push_back(previous >= 0 && !isDeletedGraphicsObject(previous)
            ? graphicsObjectHandle(previous)
            : GOGObjectsProperty().get());
    callback->pushEvent(this, L"SelectionChangedEventData", L"SelectionChanged",
        { L"Axes", L"Selection", L"PreviousSelection" }, values);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
