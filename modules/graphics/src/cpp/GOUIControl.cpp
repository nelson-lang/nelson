//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "GOUIControl.h"
#include "GOThemeColors.hpp"
#include "GOPropertyValues.hpp"
#include "GOPropertyNames.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOPositionHelpers.hpp"
#include "GOFontUnitsProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// A FontUnits change converts FontSize to the new units, like an axes/text.
static void
convertUIControlFontUnits(GOUIControl* control)
{
    auto* units = static_cast<GOFontUnitsProperty*>(
        control->findProperty(GO_FONT_UNITS_PROPERTY_NAME_STR, false));
    auto* size = dynamic_cast<GOFontSizeProperty*>(
        control->findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR, false));
    if (!units || !size) {
        return;
    }
    std::wstring from = units->takePendingFrom();
    if (from.empty()) {
        return;
    }
    // A FontSize given after FontUnits in the same set is already in the new units.
    if (size->getSetOrder() < units->getSetOrder()) {
        double height = fontUnitsReferenceHeight(control);
        size->data(convertFontSizeUnits(size->data(), from, units->data(), height));
    }
}
//=============================================================================
static UIControlBindingFactory uiControlBindingFactory = nullptr;
//=============================================================================
void
setUIControlBindingFactory(UIControlBindingFactory factory)
{
    uiControlBindingFactory = factory;
}
//=============================================================================
UIControlBindingFactory
getUIControlBindingFactory()
{
    return uiControlBindingFactory;
}
//=============================================================================
static UIControlKeyInjector uiControlKeyInjector = nullptr;
//=============================================================================
void
setUIControlKeyInjector(UIControlKeyInjector injector)
{
    uiControlKeyInjector = injector;
}
//=============================================================================
UIControlKeyInjector
getUIControlKeyInjector()
{
    return uiControlKeyInjector;
}
//=============================================================================
GOUIControl::GOUIControl()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOUIControl::~GOUIControl()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    deleteWidget();
}
//=============================================================================
std::wstring
GOUIControl::getType()
{
    return GO_PROPERTY_VALUE_UICONTROL_STR;
}
//=============================================================================
void
GOUIControl::updateState()
{
    convertUIControlFontUnits(this);
    syncButtonGroupSelection();
    const std::wstring style = findStringProperty(GO_STYLE_PROPERTY_NAME_STR);
    if ((style == GO_PROPERTY_VALUE_LISTBOX_STR || style == GO_PROPERTY_VALUE_POPUPMENU_STR)
        && findScalarDoubleProperty(GO_VALUE_PROPERTY_NAME_STR) == 0) {
        setScalarDoubleDefault(GO_VALUE_PROPERTY_NAME_STR, 1);
    }
    // Text-entry and list widgets take the input background of the theme (white or near
    // black), the other styles its surface gray. The Style is not known when defaults are
    // set: a background the user did not choose follows each change of Style.
    if (hasChanged(GO_STYLE_PROPERTY_NAME_STR)) {
        applyThemeColors(this, isDarkThemed(this));
    }
    bool positionChanged = hasChanged(GO_POSITION_PROPERTY_NAME_STR)
        || hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR)
        || hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    syncSimplePositionTriplet(this);
    if (positionChanged) {
        findProperty(GO_POSITION_PROPERTY_NAME_STR)->setModified(true);
    }
    // Headless figure host (desktop): no widget backend is registered; the
    // web path reads/writes properties only (describeForWeb / applyWebAction).
    if (!binding && parentGoWindow && !parentGoWindow->isHeadlessHost()
        && uiControlBindingFactory) {
        binding = uiControlBindingFactory(this);
    }
    if (!binding) {
        // No widget (web host): convert Position on a Units change, as GOUIComponent does.
        onUnitsChanged(false);
        clearAllChanged();
        return;
    }
    // A Style change destroys the current widget and creates the one matching the new Style.
    bool isNewWidget = false;
    if (hasChanged(GO_STYLE_PROPERTY_NAME_STR)) {
        binding->destroy();
        if (binding->create()) {
            isNewWidget = true;
            clearChanged(GO_STYLE_PROPERTY_NAME_STR);
        }
    }
    if (!binding->exists()) {
        clearAllChanged();
        return;
    }
    binding->applyState(isNewWidget);
    binding->setFocus();
}
//=============================================================================
void
GOUIControl::buildWidget(GOFigureHost* f)
{
    parentGoWindow = f;
}
//=============================================================================
void
GOUIControl::deleteWidget()
{
    if (binding) {
        binding->hide();
        delete binding;
        binding = nullptr;
    }
}
//=============================================================================
void
GOUIControl::show()
{
    if (binding) {
        binding->show();
    }
}
//=============================================================================
void
GOUIControl::hide()
{
    if (binding) {
        binding->hide();
    }
}
//=============================================================================
void
GOUIControl::setFocus()
{
    if (binding) {
        binding->setFocus();
    }
}
//=============================================================================
double
GOUIControl::fontSizeInPixels(double controlHeight)
{
    return convertFontSizeUnits(findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR),
        findStringProperty(GO_FONT_UNITS_PROPERTY_NAME_STR), GO_PROPERTY_VALUE_PIXELS_STR,
        controlHeight);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
