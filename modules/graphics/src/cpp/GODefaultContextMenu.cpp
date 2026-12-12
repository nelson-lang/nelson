//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GODefaultContextMenu.hpp"
#include "GOContextMenu.hpp"
#include "GOMenu.hpp"
#include "GOMenuBuilder.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOCallbackProperty.hpp"
#include "GraphicsObject.hpp"
#include "AnonymousMacroFunctionDef.hpp"
#include <utility>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    struct MenuItem
    {
        const wchar_t* text;
        const wchar_t* tag;
        bool separator;
        bool enabled;
        bool checked;
        bool action;
        std::vector<MenuItem> items;
    };
    using MenuItems = std::vector<MenuItem>;
}
//=============================================================================
static const wchar_t* DATATIP_MENU_TAG = L"DataCursorModeContextMenu";
//=============================================================================
static MenuItems
legendItems();
static MenuItems
colorbarItems();
static MenuItems
datatipItems();
static go_handle
buildContextMenu(const std::wstring& tag, const MenuItems& items, go_handle figure);
static void
buildItems(go_handle parent, const MenuItems& items);
static MenuItem
leaf(const wchar_t* text, const wchar_t* tag, bool separator = false);
static go_handle
sharedDatatipMenu(GraphicsObject* tip);
static ArrayOf
onOff(bool value);
//=============================================================================
ArrayOf
GODefaultContextMenuProperty::get()
{
    if (!given && _data.empty()) {
        go_handle menu = -1;
        if (kind == GO_PROPERTY_VALUE_LEGEND_STR) {
            menu = buildContextMenu(L"defaultlegendcontextmenu", legendItems(), -1);
            built = menu;
        } else if (kind == GO_PROPERTY_VALUE_COLORBAR_STR) {
            menu = buildContextMenu(L"defaultContextMenu", colorbarItems(), -1);
            built = menu;
        } else {
            menu = sharedDatatipMenu(owner);
        }
        if (menu >= 0) {
            given = true;
            _data = { menu };
        }
    }
    return GOGObjectsProperty::get();
}
//=============================================================================
void
GODefaultContextMenuProperty::set(ArrayOf arg)
{
    given = true;
    GOGObjectsProperty::set(arg);
}
//=============================================================================
int64
GODefaultContextMenuProperty::ownedMenu()
{
    if (built < 0 || findGraphicsObject(built, false) == nullptr) {
        return -1;
    }
    return built;
}
//=============================================================================
static MenuItem
leaf(const wchar_t* text, const wchar_t* tag, bool separator)
{
    return MenuItem { text, tag, separator, true, false, true, {} };
}
//=============================================================================
static MenuItems
legendItems()
{
    MenuItems lineWidths;
    for (const auto& [width, tag] : std::vector<std::pair<const wchar_t*, const wchar_t*>> {
             { L"0.5", L"scribe:legend:linewidth:0.5" }, { L"1.0", L"scribe:legend:linewidth:1.0" },
             { L"2.0", L"scribe:legend:linewidth:2.0" }, { L"3.0", L"scribe:legend:linewidth:3.0" },
             { L"4.0", L"scribe:legend:linewidth:4.0" }, { L"5.0", L"scribe:legend:linewidth:5.0" },
             { L"6.0", L"scribe:legend:linewidth:6.0" }, { L"7.0", L"scribe:legend:linewidth:7.0" },
             { L"8.0", L"scribe:legend:linewidth:8.0" }, { L"9.0", L"scribe:legend:linewidth:9.0" },
             { L"10.0", L"scribe:legend:linewidth:10.0" },
             { L"11.0", L"scribe:legend:linewidth:11.0" },
             { L"12.0", L"scribe:legend:linewidth:12.0" } }) {
        lineWidths.push_back(leaf(width, tag));
    }
    return {
        leaf(L"Delete", L"scribe:legend:delete"),
        leaf(L"Edit Title", L"scribe:legend:edittitle", true),
        leaf(L"Color...", L"scribe:legend:color"),
        leaf(L"Edge Color...", L"scribe:legend:edgecolor"),
        { L"Line Width", L"scribe:legend:linewidth", false, true, false, false, lineWidths },
        leaf(L"Font...", L"scribe:legend:font"),
        { L"Interpreter", L"scribe:legend:interpreter", false, true, false, false,
            { leaf(L"latex", L"scribe:legend:interpreter:latex"),
                leaf(L"tex", L"scribe:legend:interpreter:tex"),
                leaf(L"none", L"scribe:legend:interpreter:none") } },
        { L"Location", L"scribe:legend:location", false, true, false, false,
            { leaf(L"Northeast", L"scribe:legend:location:northeast"),
                leaf(L"Northwest", L"scribe:legend:location:northwest"),
                leaf(L"Southeast", L"scribe:legend:location:southeast"),
                leaf(L"Southwest", L"scribe:legend:location:southwest"),
                leaf(L"East Outside", L"scribe:legend:location:eastoutside"),
                leaf(L"Northeast Outside", L"scribe:legend:location:northeastoutside"),
                leaf(L"Best", L"scribe:legend:location:best") } },
        { L"Orientation", L"scribe:legend:orientation", false, true, false, false,
            { leaf(L"Vertical", L"scribe:legend:orientation:vertical"),
                leaf(L"Horizontal", L"scribe:legend:orientation:horizontal") } },
        { L"Number of Columns", L"scribe:legend:numcolumns", false, false, false, false,
            { leaf(L"Auto", L"scribe:legend:numcolumns:auto"),
                leaf(L"1", L"scribe:legend:numcolumns:1"),
                leaf(L"2", L"scribe:legend:numcolumns:2"),
                leaf(L"3", L"scribe:legend:numcolumns:3"),
                leaf(L"4", L"scribe:legend:numcolumns:4"),
                leaf(L"5", L"scribe:legend:numcolumns:5"),
                leaf(L"6", L"scribe:legend:numcolumns:6") } },
        leaf(L"Open Property Inspector", L"scribe:legend:propedit", true),
    };
}
//=============================================================================
static MenuItems
colorbarItems()
{
    MenuItem parula = leaf(L"parula(default)", L"scribe:colorbar:colormap:parula");
    parula.checked = true;
    MenuItem shift
        = leaf(L"Interactive Colormap Shift", L"scribe:colorbar:interactivecolormapshift");
    shift.enabled = false;
    MenuItem editor = leaf(L"Open Colormap Editor", L"scribe:colorbar:editcolormap");
    editor.enabled = false;
    return {
        leaf(L"Delete", L"scribe:colorbar:delete"),
        { L"Location", L"scribe:colorbar:location", true, true, false, false,
            { leaf(L"East Outside", L"scribe:colorbar:location:eastoutside"),
                leaf(L"West Outside", L"scribe:colorbar:location:westoutside"),
                leaf(L"North Outside", L"scribe:colorbar:location:northoutside"),
                leaf(L"South Outside", L"scribe:colorbar:location:southoutside"),
                leaf(L"East", L"scribe:colorbar:location:east"),
                leaf(L"West", L"scribe:colorbar:location:west") } },
        { L"Standard Colormaps", L"scribe:colorbar:colormap", true, true, false, false,
            { leaf(L"cool", L"scribe:colorbar:colormap:cool"),
                leaf(L"gray", L"scribe:colorbar:colormap:gray"),
                leaf(L"hot", L"scribe:colorbar:colormap:hot"),
                leaf(L"hsv", L"scribe:colorbar:colormap:hsv"),
                leaf(L"jet", L"scribe:colorbar:colormap:jet"),
                leaf(L"turbo", L"scribe:colorbar:colormap:turbo"), parula } },
        shift,
        editor,
        leaf(L"Open Property Inspector", L"scribe:colorbar:propedit", true),
    };
}
//=============================================================================
static MenuItems
datatipItems()
{
    MenuItem editText = leaf(L"Edit...", L"DataCursorEditText");
    editText.enabled = false;
    return {
        leaf(L"Edit Content and Style...", L"EditProperties"),
        { L"Selection Style", L"DataCursorSelectionStyle", false, true, false, false,
            { leaf(L"Mouse Position", L"DataCursorMousePosition"),
                leaf(L"Snap to Nearest Data Vertex", L"DataCursorSnapDataVertex") } },
        leaf(L"Delete Current Data Tip            Delete", L"DataCursorDeleteDatatip"),
        leaf(L"Delete All Data Tips", L"DataCursorDeleteAll"),
        leaf(L"Export Cursor Data to Workspace...", L"DataCursorExport", true),
        { L"Update Function", L"UpdateFunction", false, true, false, false,
            { editText, leaf(L"Choose from File...", L"DataCursorSelectText"),
                leaf(L"Delete", L"DataCursorDeleteText") } },
    };
}
//=============================================================================
static go_handle
buildContextMenu(const std::wstring& tag, const MenuItems& items, go_handle figure)
{
    GOContextMenu* contextMenu = new GOContextMenu;
    go_handle handle = assignGraphicsObject(contextMenu);
    if (figure >= 0) {
        setGraphicsMenuParent(handle, figure);
    }
    contextMenu->findProperty(GO_TAG_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(tag));
    contextMenu->findProperty(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR)
        ->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_OFF_STR));
    buildItems(handle, items);
    contextMenu->updateState();
    return handle;
}
//=============================================================================
static void
buildItems(go_handle parent, const MenuItems& items)
{
    // the items run one action, which reads the Tag of the item chosen
    function_handle action;
    action.anonymousHandle = reinterpret_cast<nelson_handle*>(
        new AnonymousMacroFunctionDef("nelson.graphics.internal.defaultContextMenuAction"));
    ArrayOf callback = ArrayOf::functionHandle(action);
    double position = 1;
    for (const MenuItem& item : items) {
        GOMenu* menu = new GOMenu;
        go_handle handle = assignGraphicsObject(menu);
        // placed by Position among the items already there
        menu->setScalarDoubleDefault(GO_POSITION_PROPERTY_NAME_STR, position++);
        setGraphicsMenuParent(handle, parent);
        menu->findProperty(GO_TEXT_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(item.text));
        menu->findProperty(GO_TAG_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(item.tag));
        menu->findProperty(GO_SEPARATOR_PROPERTY_NAME_STR)->set(onOff(item.separator));
        menu->findProperty(GO_ENABLE_PROPERTY_NAME_STR)->set(onOff(item.enabled));
        menu->findProperty(GO_CHECKED_PROPERTY_NAME_STR)->set(onOff(item.checked));
        if (item.action) {
            menu->findProperty(GO_MENU_SELECTED_FCN_PROPERTY_NAME_STR)->set(callback);
        }
        buildItems(handle, item.items);
        menu->updateState();
        menu->clearAllChanged();
    }
}
//=============================================================================
static go_handle
sharedDatatipMenu(GraphicsObject* tip)
{
    GraphicsObject* figure = tip ? tip->getParentFigure() : nullptr;
    if (figure == nullptr) {
        return -1;
    }
    auto* children
        = dynamic_cast<GOGObjectsProperty*>(figure->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    if (children != nullptr) {
        for (int64 child : children->data()) {
            GraphicsObject* object = findGraphicsObject(child, false);
            if (object != nullptr && object->isType(GO_PROPERTY_VALUE_UICONTEXTMENU_STR)
                && object->findStringProperty(GO_TAG_PROPERTY_NAME_STR) == DATATIP_MENU_TAG) {
                return child;
            }
        }
    }
    return buildContextMenu(DATATIP_MENU_TAG, datatipItems(), findGraphicsObjectHandle(figure));
}
//=============================================================================
static ArrayOf
onOff(bool value)
{
    return ArrayOf::characterArray(value ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
