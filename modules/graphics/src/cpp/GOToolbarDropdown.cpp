//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOToolbarDropdown.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
GOToolbarDropdown::GOToolbarDropdown()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOToolbarDropdown::getType()
{
    return GO_PROPERTY_VALUE_TOOLBAR_DROPDOWN_STR;
}
//=============================================================================
std::string
GOToolbarDropdown::getClassName()
{
    return GO_CLASS_NAME_TOOLBAR_DROPDOWN_STR;
}
//=============================================================================
void
GOToolbarDropdown::paintMe(RenderInterface& /*gc*/)
{
}
//=============================================================================
void
GOToolbarDropdown::constructProperties()
{
    registerBaseProperties(this);
    registerProperty(new GOGObjectsProperty, GO_CHILDREN_PROPERTY_NAME_STR, false);
    registerProperty(new GOGObjectsProperty, GO_PARENT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_CONTEXT_MENU_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TAG_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_ICON_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOToolbarDropdown::setupDefaults()
{
    // an empty Type
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    static_cast<GOArrayOfProperty*>(findProperty(GO_ICON_PROPERTY_NAME_STR))
        ->data(ArrayOf::characterArray(GO_PROPERTY_VALUE_NONE_STR));
    clearAllChanged();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
