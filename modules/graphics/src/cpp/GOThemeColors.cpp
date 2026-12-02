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
#include <mutex>
#include <set>
#include <unordered_map>
#include "GOThemeColors.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOFigure.hpp"
#include "GOHeldDefaultProperties.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Reference values: light and dark gray levels out of 255.
static constexpr double LIGHT_SURFACE = 245.0 / 255.0;
static constexpr double DARK_SURFACE = 33.0 / 255.0;
static constexpr double LIGHT_INPUT = 1.0;
static constexpr double DARK_INPUT = 18.0 / 255.0;
static constexpr double LIGHT_FOREGROUND = 33.0 / 255.0;
static constexpr double DARK_FOREGROUND = 217.0 / 255.0;
static constexpr double COLOR_TOLERANCE = 1e-6;
//=============================================================================
enum class ThemeSlot
{
    Surface,
    Input,
    Foreground,
    TableRows
};
//=============================================================================
struct ThemeColorEntry
{
    std::wstring name;
    ThemeSlot slot;
    // a uicontrol changes slot with its Style: both backgrounds are its own
    bool anyBackground;
};
//=============================================================================
static std::mutex&
registryMutex()
{
    static std::mutex mutex;
    return mutex;
}
//=============================================================================
// Colors chosen by the user, per object. Only a color equal to a theme value follows the
// theme, so an object never seen here (loaded, copied) keeps its own colors.
static std::unordered_map<const GraphicsObject*, std::set<std::wstring>>&
userColors()
{
    static std::unordered_map<const GraphicsObject*, std::set<std::wstring>> colors;
    return colors;
}
//=============================================================================
static std::vector<double>
gray(double level)
{
    return { level, level, level };
}
//=============================================================================
ThemeChromeColors
themeChromeColors(bool dark)
{
    ThemeChromeColors colors;
    colors.dark = dark;
    colors.surface = gray(dark ? DARK_SURFACE : LIGHT_SURFACE);
    colors.input = gray(dark ? DARK_INPUT : LIGHT_INPUT);
    colors.foreground = gray(dark ? DARK_FOREGROUND : LIGHT_FOREGROUND);
    colors.tabBar = gray(dark ? 51.0 / 255.0 : 0.878);
    colors.tabBorder = gray(dark ? 97.0 / 255.0 : 0.690);
    colors.rowNumber = gray(dark ? 140.0 / 255.0 : 114.0 / 255.0);
    return colors;
}
//=============================================================================
bool
isDarkThemed(GraphicsObject* object)
{
    if (object == nullptr) {
        return false;
    }
    GOFigure* figure = dynamic_cast<GOFigure*>(object);
    if (figure == nullptr) {
        figure = object->getParentFigure();
    }
    return figure != nullptr
        && figure->stringCheck(GO_THEME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DARK_STR);
}
//=============================================================================
ThemeChromeColors
themeChromeColorsOf(GraphicsObject* object)
{
    return themeChromeColors(isDarkThemed(object));
}
//=============================================================================
bool
isThemeContainer(GraphicsObject* object)
{
    if (object == nullptr) {
        return false;
    }
    const std::wstring type = object->getType();
    return type == GO_PROPERTY_VALUE_UIPANEL_STR || type == GO_PROPERTY_VALUE_UIBUTTONGROUP_STR
        || type == GO_PROPERTY_VALUE_UITAB_STR || type == GO_PROPERTY_VALUE_UITABGROUP_STR
        || type == GO_PROPERTY_VALUE_UIGRIDLAYOUT_STR;
}
//=============================================================================
static bool
isInputComponentType(const std::wstring& type)
{
    return type == GO_PROPERTY_VALUE_UIEDITFIELD_STR
        || type == GO_PROPERTY_VALUE_UINUMERICEDITFIELD_STR
        || type == GO_PROPERTY_VALUE_UITEXTAREA_STR || type == GO_PROPERTY_VALUE_UILISTBOX_STR
        || type == GO_PROPERTY_VALUE_UISPINNER_STR || type == GO_PROPERTY_VALUE_UIDATEPICKER_STR
        || type == GO_PROPERTY_VALUE_UITREE_STR || type == GO_PROPERTY_VALUE_UICHECKBOXTREE_STR;
}
//=============================================================================
static bool
isInputControlStyle(GraphicsObject* control)
{
    const std::wstring style = control->findStringProperty(GO_STYLE_PROPERTY_NAME_STR);
    return style == GO_PROPERTY_VALUE_EDIT_STR || style == GO_PROPERTY_VALUE_POPUPMENU_STR
        || style == GO_PROPERTY_VALUE_LISTBOX_STR;
}
//=============================================================================
static std::vector<ThemeColorEntry>
themeColorEntries(GraphicsObject* object)
{
    std::vector<ThemeColorEntry> entries;
    const std::wstring type = object->getType();
    const bool isControl = type == GO_PROPERTY_VALUE_UICONTROL_STR;
    const bool isTable = type == GO_PROPERTY_VALUE_UITABLE_STR;
    const bool isContainer = type == GO_PROPERTY_VALUE_UIPANEL_STR
        || type == GO_PROPERTY_VALUE_UIBUTTONGROUP_STR || type == GO_PROPERTY_VALUE_UITAB_STR;
    const bool isComponent = type.rfind(L"ui", 0) == 0;
    if (!isComponent || type == GO_PROPERTY_VALUE_UIMENU_STR
        || type == GO_PROPERTY_VALUE_UICONTEXTMENU_STR) {
        return entries;
    }
    if (object->haveProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR)) {
        if (isTable) {
            entries.push_back(
                { GO_BACKGROUND_COLOR_PROPERTY_NAME_STR, ThemeSlot::TableRows, false });
        } else if (isControl) {
            entries.push_back({ GO_BACKGROUND_COLOR_PROPERTY_NAME_STR,
                isInputControlStyle(object) ? ThemeSlot::Input : ThemeSlot::Surface, true });
        } else {
            entries.push_back({ GO_BACKGROUND_COLOR_PROPERTY_NAME_STR,
                isInputComponentType(type) ? ThemeSlot::Input : ThemeSlot::Surface, false });
        }
    }
    if ((isControl || isTable || isContainer)
        && object->haveProperty(GO_FOREGROUND_COLOR_PROPERTY_NAME_STR)) {
        entries.push_back({ GO_FOREGROUND_COLOR_PROPERTY_NAME_STR, ThemeSlot::Foreground, false });
    }
    if (object->haveProperty(GO_FONT_COLOR_PROPERTY_NAME_STR)) {
        entries.push_back({ GO_FONT_COLOR_PROPERTY_NAME_STR, ThemeSlot::Foreground, false });
    }
    return entries;
}
//=============================================================================
static double
slotLevel(ThemeSlot slot, bool dark)
{
    switch (slot) {
    case ThemeSlot::Input:
        return dark ? DARK_INPUT : LIGHT_INPUT;
    case ThemeSlot::Foreground:
        return dark ? DARK_FOREGROUND : LIGHT_FOREGROUND;
    case ThemeSlot::Surface:
    default:
        return dark ? DARK_SURFACE : LIGHT_SURFACE;
    }
}
//=============================================================================
static bool
isGrayLevel(const std::vector<double>& rgb, double level)
{
    return rgb.size() == 3 && std::fabs(rgb[0] - level) <= COLOR_TOLERANCE
        && std::fabs(rgb[1] - level) <= COLOR_TOLERANCE
        && std::fabs(rgb[2] - level) <= COLOR_TOLERANCE;
}
//=============================================================================
// A color the theme may replace: one of the values it gives in either theme.
static bool
isThemeValue(const ThemeColorEntry& entry, const std::vector<double>& rgb)
{
    std::vector<ThemeSlot> slots { entry.slot };
    if (entry.anyBackground) {
        slots = { ThemeSlot::Surface, ThemeSlot::Input };
    }
    for (ThemeSlot slot : slots) {
        if (isGrayLevel(rgb, slotLevel(slot, false)) || isGrayLevel(rgb, slotLevel(slot, true))) {
            return true;
        }
    }
    return false;
}
//=============================================================================
static ArrayOf
tableRowsMatrix(bool dark)
{
    const double first = dark ? DARK_INPUT : LIGHT_INPUT;
    const double second = dark ? DARK_SURFACE : LIGHT_SURFACE;
    ArrayOf matrix = ArrayOf::doubleMatrix2d(2, 3);
    double* values = (double*)matrix.dataPointer();
    for (int k = 0; k < 3; ++k) {
        values[2 * k] = first;
        values[2 * k + 1] = second;
    }
    return matrix;
}
//=============================================================================
static bool
isTableThemeRows(const ArrayOf& value)
{
    if (value.isEmpty() || value.rows() != 2 || value.columns() != 3) {
        return false;
    }
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    const double* values = (const double*)asDouble.dataPointer();
    for (bool dark : { false, true }) {
        const double first = dark ? DARK_INPUT : LIGHT_INPUT;
        const double second = dark ? DARK_SURFACE : LIGHT_SURFACE;
        bool same = true;
        for (int k = 0; k < 3 && same; ++k) {
            same = std::fabs(values[2 * k] - first) <= COLOR_TOLERANCE
                && std::fabs(values[2 * k + 1] - second) <= COLOR_TOLERANCE;
        }
        if (same) {
            return true;
        }
    }
    return false;
}
//=============================================================================
static bool
isSameMatrix(const ArrayOf& a, const ArrayOf& b)
{
    if (a.rows() != b.rows() || a.columns() != b.columns()) {
        return false;
    }
    ArrayOf left(a);
    ArrayOf right(b);
    left.promoteType(NLS_DOUBLE);
    right.promoteType(NLS_DOUBLE);
    const double* l = (const double*)left.dataPointer();
    const double* r = (const double*)right.dataPointer();
    for (indexType k = 0; k < left.elementCount(); ++k) {
        if (std::fabs(l[k] - r[k]) > COLOR_TOLERANCE) {
            return false;
        }
    }
    return true;
}
//=============================================================================
static bool
isUserColor(GraphicsObject* object, const std::wstring& name)
{
    std::lock_guard<std::mutex> lock(registryMutex());
    auto found = userColors().find(object);
    return found != userColors().end() && found->second.count(name) > 0;
}
//=============================================================================
static bool
applyThemeColor(GraphicsObject* object, const ThemeColorEntry& entry, bool dark)
{
    if (isUserColor(object, entry.name) || hasUserDefaultFor(object, entry.name)) {
        return false;
    }
    GOGenericProperty* property = object->findProperty(entry.name, false);
    if (property == nullptr) {
        return false;
    }
    if (entry.slot == ThemeSlot::TableRows) {
        auto* rows = dynamic_cast<GOArrayOfProperty*>(property);
        if (rows == nullptr || !isTableThemeRows(rows->data())) {
            return false;
        }
        ArrayOf target = tableRowsMatrix(dark);
        if (isSameMatrix(rows->data(), target)) {
            return false;
        }
        rows->data(target);
        property->setModified(true);
        return true;
    }
    auto* color = dynamic_cast<GOColorProperty*>(property);
    if (color == nullptr || color->isNone()) {
        return false;
    }
    const std::vector<double> current = color->data();
    if (!isThemeValue(entry, current)) {
        return false;
    }
    const double level = slotLevel(entry.slot, dark);
    if (isGrayLevel(current, level)) {
        return false;
    }
    object->setThreeVectorDefault(entry.name, level, level, level);
    property->setModified(true);
    return true;
}
//=============================================================================
bool
applyThemeColors(GraphicsObject* object, bool dark)
{
    if (object == nullptr) {
        return false;
    }
    bool changed = false;
    for (const ThemeColorEntry& entry : themeColorEntries(object)) {
        changed = applyThemeColor(object, entry, dark) || changed;
    }
    return changed;
}
//=============================================================================
void
applyThemeColorsAtCreation(GraphicsObject* object)
{
    if (object == nullptr) {
        return;
    }
    const std::vector<ThemeColorEntry> entries = themeColorEntries(object);
    {
        std::lock_guard<std::mutex> lock(registryMutex());
        std::set<std::wstring>& chosen = userColors()[object];
        chosen.clear();
        for (const ThemeColorEntry& entry : entries) {
            if (object->hasChanged(entry.name)) {
                chosen.insert(entry.name);
            }
        }
    }
    if (isDarkThemed(object)) {
        applyThemeColors(object, true);
    }
}
//=============================================================================
void
markThemeColorSetByUser(GraphicsObject* object, const std::wstring& propertyName)
{
    if (object == nullptr
        || (propertyName != GO_BACKGROUND_COLOR_PROPERTY_NAME_STR
            && propertyName != GO_FOREGROUND_COLOR_PROPERTY_NAME_STR
            && propertyName != GO_FONT_COLOR_PROPERTY_NAME_STR)) {
        return;
    }
    std::lock_guard<std::mutex> lock(registryMutex());
    userColors()[object].insert(propertyName);
}
//=============================================================================
void
forgetThemeColors(GraphicsObject* object)
{
    std::lock_guard<std::mutex> lock(registryMutex());
    userColors().erase(object);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
