//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOUIControl.h"
#include "GOFigure.hpp"
#include "RenderInterface.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOUnitsProperty.hpp"
#include "GOStringVectorProperty.hpp"
#include "GOHelpers.hpp"
#include "GOCallbackProperty.hpp"
#include "GOFigureMouseEvents.hpp"
#include "RenderWeb.hpp"
#include "GOUIWebChildren.hpp"
#include "UnitsConversionHelpers.hpp"
#include "characters_encoding.hpp"
#include "GORoot.hpp"
#include "StringHelpers.hpp"
#include <algorithm>
#include <cmath>
#include <nlohmann/json.hpp>
//=============================================================================
namespace Nelson {
//=============================================================================
static std::string
cssColor(const std::vector<double>& color, const char* fallback)
{
    if (color.size() < 3) {
        return fallback;
    }
    return "rgb(" + std::to_string(std::lround(color[0] * 255.0)) + ","
        + std::to_string(std::lround(color[1] * 255.0)) + ","
        + std::to_string(std::lround(color[2] * 255.0)) + ")";
}
//=============================================================================
// Describes the control so the web frontend can build a real HTML widget for it. A blitted
// snapshot of the Qt widget cannot be clicked and ties the web path to Qt.
void
GOUIControl::describeForWeb(RenderWeb& renderer, const std::vector<double>& position)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    WebUIControl control;
    control.handle = static_cast<long long>(findGraphicsObjectHandle(this));
    control.style = wstring_to_utf8(findStringProperty(GO_STYLE_PROPERTY_NAME_STR));
    control.tooltip = wstring_to_utf8(findStringProperty(GO_TOOLTIP_PROPERTY_NAME_STR));
    auto* unitsProperty
        = dynamic_cast<GOUnitsProperty*>(findProperty(GO_UNITS_PROPERTY_NAME_STR, false));
    if (unitsProperty != nullptr) {
        control.units = wstring_to_utf8(unitsProperty->data());
    }
    control.x = position[0];
    control.w = position[2];
    control.h = position[3];
    // Nelson positions controls from the bottom-left; the page uses top-left.
    double layoutHeight = renderer.height();
    if (control.units == "pixels") {
        GOFigure* figure = parentGoWindow ? parentGoWindow->hostFigure() : getParentFigure();
        if (figure != nullptr) {
            std::vector<double> figurePosition
                = figure->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
            if (figurePosition.size() >= 4) {
                layoutHeight = figurePosition[3];
            }
        }
    }
    control.y = layoutHeight - position[1] - position[3];
    if (!uiClipWebControl(renderer, control, position, 1.0)) {
        return;
    }
    // 'inactive' keeps the control looking normal (enabled) but non-interactive;
    // only 'off' greys it out.
    control.enabled = !stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    control.inactive = stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_INACTIVE_STR);
    control.value = findScalarDoubleProperty(GO_VALUE_PROPERTY_NAME_STR);
    control.minimum = findScalarDoubleProperty(GO_MIN_PROPERTY_NAME_STR);
    control.maximum = findScalarDoubleProperty(GO_MAX_PROPERTY_NAME_STR);
    control.fontSize = fontSizeInPixels(control.h);
    control.fontFamily = webFontFamily(this);
    control.bold = stringCheck(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOLD_STR);
    control.italic = !stringCheck(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    control.horizontalAlignment
        = wstring_to_utf8(findStringProperty(GO_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR));
    // the text of a 'text' control sits at the top
    if (control.style == "text") {
        control.verticalAlignment = "top";
    }
    control.background
        = cssColor(findVectorDoubleProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR), "");
    control.foreground
        = cssColor(findVectorDoubleProperty(GO_FOREGROUND_COLOR_PROPERTY_NAME_STR), "");

    // String is a GOStringVectorProperty: a single label for most styles and the
    // entry list for the menu-like ones. Read it directly (findStringProperty on
    // a vector property is not valid).
    GOStringVectorProperty* stringProp
        = dynamic_cast<GOStringVectorProperty*>(findProperty(GO_STRING_PROPERTY_NAME_STR, false));
    if (stringProp != nullptr) {
        wstringVector lines = stringProp->data();
        const std::wstring menuStyle = findStringProperty(GO_STYLE_PROPERTY_NAME_STR);
        if (lines.size() == 1
            && (menuStyle == GO_PROPERTY_VALUE_POPUPMENU_STR
                || menuStyle == GO_PROPERTY_VALUE_LISTBOX_STR)
            && lines[0].find(L'|') != std::wstring::npos) {
            // String set before Style became a menu keeps its '|' separators.
            const std::wstring joined = lines[0];
            lines.clear();
            size_t start = 0;
            size_t bar;
            while ((bar = joined.find(L'|', start)) != std::wstring::npos) {
                lines.push_back(joined.substr(start, bar - start));
                start = bar + 1;
            }
            lines.push_back(joined.substr(start));
        }
        if (lines.size() > 1) {
            for (const std::wstring& item : lines) {
                control.items.push_back(wstring_to_utf8(item));
            }
        } else if (lines.size() == 1) {
            control.text = wstring_to_utf8(lines[0]);
            control.items.push_back(control.text);
        }
    }
    const std::wstring style = findStringProperty(GO_STYLE_PROPERTY_NAME_STR);
    if (style == GO_PROPERTY_VALUE_SLIDER_STR) {
        // the page steps the slider with the keyboard as the engine does
        std::vector<double> steps = findVectorDoubleProperty(GO_SLIDER_STEP_PROPERTY_NAME_STR);
        if (steps.size() >= 2) {
            control.extraJson = nlohmann::json { { "sliderStep", { steps[0], steps[1] } } }.dump();
        }
    } else if (style == GO_PROPERTY_VALUE_LISTBOX_STR) {
        const double top = findScalarDoubleProperty(GO_LISTBOX_TOP_PROPERTY_NAME_STR);
        if (top > 1) {
            control.extraJson = nlohmann::json { { "listboxTop", top } }.dump();
        }
    }
    renderer.addControl(control);
}
//=============================================================================
void
GOUIControl::applyWebAction(double value, const std::string& text)
{
    const std::wstring style = findStringProperty(GO_STYLE_PROPERTY_NAME_STR);
    bool managedByGroup = false;
    // Mirror the state produced in the browser onto the object: user callbacks
    // read these properties, and a pushbutton carries no state of its own.
    if (style == GO_PROPERTY_VALUE_EDIT_STR) {
        setStringDefault(GO_STRING_PROPERTY_NAME_STR, utf8_to_wstring(text));
    } else if (style != GO_PROPERTY_VALUE_PUSHBUTTON_STR && style != GO_PROPERTY_VALUE_TEXT_STR) {
        findProperty(GO_VALUE_PROPERTY_NAME_STR)->set(ArrayOf::doubleScalar(value));
        findProperty(GO_VALUE_PROPERTY_NAME_STR)->setModified(true);
        managedByGroup = onGroupButtonClicked();
    }
    int64 thisHandle = findGraphicsObjectHandle(this);
    if (thisHandle != -1) {
        setCurrentObject(thisHandle);
    }
    GOCallbackProperty* goCallback
        = (GOCallbackProperty*)findProperty(GO_CALLBACK_PROPERTY_NAME_STR);
    if (goCallback && !managedByGroup) {
        // Enqueue on the CallbackQueue like the Qt widgets do. The web terminal returns from
        // getLine when the queue is non-empty, so the CLI REPL drains it through
        // Evaluator::processCliCallbacks, the same path adv-cli uses.
        goCallback->pushEvent(this, L"ActionData", L"Action");
    }
}
//=============================================================================
bool
GOUIControl::webButtonDown(int button)
{
    const bool left = button == 1;
    // a left press on an enabled control is a click: it runs Callback, not ButtonDownFcn
    if (left && stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        return false;
    }
    setFigureSelectionType(
        getParentFigure(), left ? GO_PROPERTY_VALUE_NORMAL_STR : GO_PROPERTY_VALUE_ALT_STR);
    int64 thisHandle = findGraphicsObjectHandle(this);
    if (thisHandle != -1) {
        setCurrentObject(thisHandle);
    }
    auto* callback = dynamic_cast<GOCallbackProperty*>(
        findProperty(GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, false));
    if (callback == nullptr || callback->get().isEmpty()) {
        return false;
    }
    callback->pushEvent(this, L"MouseData", L"ButtonDown");
    return true;
}
//=============================================================================
void
GOUIControl::paintMe(RenderInterface& gc)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }
    std::wstring renderName = gc.getRenderName();
    std::vector<double> sizevec(findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR));
    if (sizevec.size() < 4) {
        return;
    }
    GOUnitsProperty* unitsProperty = (GOUnitsProperty*)findProperty(GO_UNITS_PROPERTY_NAME_STR);
    std::wstring currentUnits = unitsProperty->data();
    if (currentUnits != GO_PROPERTY_VALUE_PIXELS_STR) {
        auto [pixelX, pixelY]
            = convertToPixels(currentUnits, sizevec[0], sizevec[1], gc.width(), gc.height());
        auto [pixelW, pixelH]
            = convertToPixels(currentUnits, sizevec[2], sizevec[3], gc.width(), gc.height());
        sizevec[0] = pixelX;
        sizevec[1] = pixelY;
        sizevec[2] = pixelW;
        sizevec[3] = pixelH;
    }
    if (renderName == L"Web") {
        auto* web = dynamic_cast<RenderWeb*>(&gc);
        if (web != nullptr) {
            const bool scrolled = uiBeginFigureScroll(this, *web, sizevec);
            describeForWeb(*web, sizevec);
            if (scrolled) {
                uiEndFigureScroll(*web);
            }
        }
        return;
    }
    if (binding && binding->exists()) {
        if (renderName != L"GL" && renderName != L"Image" && renderName != L"SVG") {
            binding->renderSnapshot(gc);
        }
    }
}
//=============================================================================
// FontName as a CSS family list: the scalable family the native widget draws, then a generic one
std::string
webFontFamily(GraphicsObject* object)
{
    return webFontFamily(object->findStringProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
}
//=============================================================================
std::string
webFontFamily(const std::wstring& fontName)
{
    std::wstring family = resolveUIFontName(fontName);
    family.erase(std::remove_if(family.begin(), family.end(),
                     [](wchar_t c) { return c == L'"' || c == L'\\' || c == L';'; }),
        family.end());
    if (family.empty()) {
        return {};
    }
    const std::wstring fixedWidth
        = getGraphicsRootObject()->findStringProperty(GO_FIXED_WIDTH_FONT_NAME_PROPERTY_NAME_STR);
    const bool monospace = StringHelpers::iequals(family, fixedWidth)
        || StringHelpers::icontains(family, L"courier") || StringHelpers::icontains(family, L"mono")
        || StringHelpers::icontains(family, L"consol");
    const bool serif = StringHelpers::icontains(family, L"times")
        || (StringHelpers::icontains(family, L"serif")
            && !StringHelpers::icontains(family, L"sans"));
    // Keep FontName as the user requested it, but draw the standard MATLAB
    // families with the same bundled faces used by FontMetrics and PDF export.
    if (monospace && (StringHelpers::iequals(family, L"Courier New")
                         || StringHelpers::iequals(family, L"Consolas")
                         || StringHelpers::iequals(family, L"monospace")
                         || StringHelpers::iequals(family, L"Liberation Mono"))) {
        return "\"Liberation Mono\", monospace";
    }
    if (serif && (StringHelpers::iequals(family, L"Times New Roman")
                    || StringHelpers::iequals(family, L"serif")
                    || StringHelpers::iequals(family, L"Liberation Serif"))) {
        return "\"Liberation Serif\", serif";
    }
    if (StringHelpers::iequals(family, L"Arial")
        || StringHelpers::iequals(family, L"Helvetica")
        || StringHelpers::iequals(family, L"sans-serif")
        || StringHelpers::iequals(family, L"Liberation Sans")) {
        return "\"Liberation Sans\", sans-serif";
    }
    const char* generic = monospace ? "monospace" : (serif ? "serif" : "sans-serif");
    return "\"" + wstring_to_utf8(family) + "\", " + generic;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
