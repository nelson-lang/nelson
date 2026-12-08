//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOUIHyperlink.h"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOAlignHorizProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOStringVectorProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
GOUIHyperlink::GOUIHyperlink()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUIHyperlink::getType()
{
    return GO_PROPERTY_VALUE_UIHYPERLINK_STR;
}
//=============================================================================
std::string
GOUIHyperlink::getClassName()
{
    return GO_CLASS_NAME_UI_HYPERLINK_STR;
}
//=============================================================================
void
GOUIHyperlink::constructProperties()
{
    registerUIComponentCommonProperties(true, true);
    registerProperty(new GOUITextVectorProperty, GO_TEXT_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_URL_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_VISITED_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_HYPERLINK_CLICKED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_WORD_WRAP_PROPERTY_NAME_STR);
    registerProperty(new GOAlignHorizProperty, GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty({ GO_PROPERTY_VALUE_CENTER_STR,
                         GO_PROPERTY_VALUE_TOP_STR, GO_PROPERTY_VALUE_BOTTOM_STR }),
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR);
    sortProperties();
}
//=============================================================================
void
GOUIHyperlink::setupDefaults()
{
    setupUIComponentCommonDefaults(100, 100, 70, 22, true, true);
    GOStringVectorProperty* text
        = static_cast<GOStringVectorProperty*>(findProperty(GO_TEXT_PROPERTY_NAME_STR));
    text->data(L"Hyperlink");
    setStringDefault(GO_URL_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOLD_STR);
    setThreeVectorDefault(
        GO_FONT_COLOR_PROPERTY_NAME_STR, 0.066666666666667, 0.443137254901961, 0.745098039215686);
    setThreeVectorDefault(GO_VISITED_COLOR_PROPERTY_NAME_STR, 0.521568627450980, 0.086274509803922,
        0.819607843137255);
    setRestrictedStringDefault(GO_WORD_WRAP_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(
        GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR);
    setRestrictedStringDefault(
        GO_VERTICAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR);
    auto* background
        = static_cast<GOColorProperty*>(findProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR));
    background->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_NONE_STR));
    background->clearModified();
}
//=============================================================================
bool
GOUIHyperlink::isVisited() const
{
    return visited;
}
//=============================================================================
void
GOUIHyperlink::markVisited()
{
    visited = true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
