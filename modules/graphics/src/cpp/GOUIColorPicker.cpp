//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOUIColorPicker.h"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
GOUIColorPicker::GOUIColorPicker()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUIColorPicker::getType()
{
    return GO_PROPERTY_VALUE_UICOLORPICKER_STR;
}
//=============================================================================
std::string
GOUIColorPicker::getClassName()
{
    return GO_CLASS_NAME_UI_COLORPICKER_STR;
}
//=============================================================================
void
GOUIColorPicker::constructProperties()
{
    registerUIComponentCommonProperties(false, true);
    registerProperty(new GOColorProperty, GO_VALUE_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_ICON_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOUIColorPicker::setupDefaults()
{
    setupUIComponentCommonDefaults(100, 100, 38, 22, false, true);
    setThreeVectorDefault(GO_VALUE_PROPERTY_NAME_STR, 1, 0, 0);
    GOArrayOfProperty* icon
        = static_cast<GOArrayOfProperty*>(findProperty(GO_ICON_PROPERTY_NAME_STR));
    icon->data(ArrayOf::characterArray(L""));
}
//=============================================================================
} // namespace Nelson
//=============================================================================
