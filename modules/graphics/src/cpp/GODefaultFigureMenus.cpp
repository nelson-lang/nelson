//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GODefaultFigureMenus.hpp"
#include "GOFigureHost.hpp"
#include "GOMenu.hpp"
#include "GOMenuBuilder.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOGObjectsProperty.hpp"
#include "GraphicsObject.hpp"
#include "AnonymousMacroFunctionDef.hpp"
#include <unordered_set>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    struct FigureMenuItem
    {
        const wchar_t* tag;
        const wchar_t* text;
        const wchar_t* accelerator;
        bool separator;
        // run by the engine; the window runs the others
        bool engine;
        std::vector<FigureMenuItem> items;
    };
    using FigureMenuItems = std::vector<FigureMenuItem>;
}
//=============================================================================
static std::unordered_set<int64> defaultMenus;
//=============================================================================
static const FigureMenuItems&
figureMenuItems();
static std::vector<int64>
defaultMenusOf(GraphicsObject* figure);
static void
buildFigureMenus(int64 parent, const FigureMenuItems& items, const ArrayOf& action, bool top);
//=============================================================================
void
syncDefaultFigureMenus(GraphicsObject* figure)
{
    auto* fig = dynamic_cast<GOFigure*>(figure);
    if (fig == nullptr) {
        return;
    }
    bool wanted = fig->stringCheck(GO_MENU_BAR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FIGURE_STR)
        && !isUiFigure(fig);
    std::vector<int64> present = defaultMenusOf(fig);
    if (wanted && present.empty()) {
        function_handle action;
        action.anonymousHandle = reinterpret_cast<nelson_handle*>(
            new AnonymousMacroFunctionDef("nelson.graphics.internal.defaultFigureMenuAction"));
        buildFigureMenus(findGraphicsObjectHandle(fig), figureMenuItems(),
            ArrayOf::functionHandle(action), true);
    } else if (!wanted && !present.empty()) {
        for (int64 handle : present) {
            defaultMenus.erase(handle);
            deleteGraphicsObject(handle, false, true);
        }
        // the window drops these menus from its bar
        if (GOFigureHost* host = fig->getHost()) {
            host->rebuildHostMenus();
        }
    }
}
//=============================================================================
bool
isDefaultFigureMenu(int64 handle)
{
    return defaultMenus.count(handle) > 0;
}
//=============================================================================
static const FigureMenuItems&
figureMenuItems()
{
    static const FigureMenuItems items = {
        { L"figMenuFile", L"&File", L"", false, false,
            {
                { L"figMenuNewFigure", L"New Figure", L"", false, true, {} },
                { L"figMenuOpen", L"&Open...", L"O", false, true, {} },
                { L"figMenuFileClose", L"&Close", L"W", false, false, {} },
                { L"figMenuFileSave", L"&Save", L"S", true, true, {} },
                { L"figMenuFileSaveAs", L"Save &As...", L"", false, false, {} },
                { L"figMenuFileExportPng", L"Export &PNG...", L"", true, false, {} },
                { L"printMenu", L"&Print...", L"P", false, false, {} },
            } },
        { L"figMenuEdit", L"&Edit", L"", false, false,
            {
                { L"figMenuEditUndo", L"&Undo", L"Z", false, false, {} },
                { L"figMenuEditRedo", L"&Redo", L"Y", false, false, {} },
                { L"figMenuEditCut", L"Cu&t", L"X", true, false, {} },
                { L"figMenuEditCopy", L"&Copy", L"C", false, false, {} },
                { L"figMenuEditPaste", L"&Paste", L"V", false, false, {} },
                { L"figMenuEditDelete", L"Delete", L"", false, false, {} },
                { L"figMenuEditSelectAll", L"&Select All", L"A", true, false, {} },
                { L"figMenuEditCopyFigure", L"Copy &Figure", L"", true, false, {} },
                { L"figMenuEditGCF", L"F&igure Properties...", L"", true, false, {} },
                { L"figMenuEditGCA", L"&Axes Properties...", L"", false, true, {} },
                { L"figMenuEditGCO", L"Current Ob&ject Properties...", L"", false, true, {} },
            } },
        { L"figMenuView", L"&View", L"", false, false,
            {
                { L"figMenuFigureToolbar", L"&Figure Toolbar", L"", false, true, {} },
                { L"figMenuCameraToolbar", L"&Camera Toolbar", L"", false, true, {} },
                { L"figMenuPlotDetails", L"Plot &Details Bar", L"", false, false, {} },
                { L"figMenuPropertyInspector", L"Property Inspector", L"", true, true, {} },
            } },
        { L"figMenuInsert", L"&Insert", L"", false, false,
            {
                { L"figMenuInsertXLabel", L"&X Label", L"", false, false, {} },
                { L"figMenuInsertYLabel", L"&Y Label", L"", false, false, {} },
                { L"figMenuInsertZLabel", L"&Z Label", L"", false, false, {} },
                { L"figMenuInsertTitle", L"&Title", L"", false, false, {} },
                { L"figMenuInsertLegend", L"&Legend", L"", true, false, {} },
                { L"figMenuInsertColorbar", L"&Colorbar", L"", false, false, {} },
                { L"figMenuInsertLine", L"Li&ne", L"", true, false, {} },
                { L"figMenuInsertArrow", L"A&rrow", L"", false, false, {} },
                { L"figMenuInsertTextArrow", L"T&ext Arrow", L"", false, false, {} },
                { L"figMenuInsertArrow2", L"Dou&ble Arrow", L"", false, false, {} },
                { L"figMenuInsertTextbox", L"TextB&ox", L"", false, false, {} },
                { L"figMenuInsertRectangle", L"Rectan&gle", L"", false, false, {} },
                { L"figMenuInsertEllipse", L"Elli&pse", L"", false, false, {} },
                { L"figMenuInsertLight", L"L&ight", L"", true, false, {} },
            } },
        { L"figMenuTools", L"&Tools", L"", false, false,
            {
                { L"figMenuToolsPlotedit", L"&Edit Plot", L"", false, false, {} },
                { L"figLinked", L"&Link", L"", false, true, {} },
                { L"figDataManagerBrushTools", L"B&rushing", L"", false, false, {} },
                { L"figMenuZoomIn", L"Zoom &In", L"", true, false, {} },
                { L"figMenuZoomOut", L"Zoom &Out", L"", false, false, {} },
                { L"figMenuPan", L"&Pan", L"", false, false, {} },
                { L"figMenuRotate3D", L"&Rotate 3D", L"", false, false, {} },
                { L"figMenuDatatip", L"&Data Tips", L"", false, false, {} },
                { L"figMenuResetView", L"Reset &View", L"", true, false, {} },
                { L"figMenuFit", L"&Fit", L"", false, false, {} },
            } },
        { L"figMenuHelp", L"&Help", L"", false, false,
            {
                { L"figMenuHelpGraphics", L"&Graphics Help", L"", false, true, {} },
                { L"figMenuHelpAnnotatingGraphs", L"&Annotating Graphs", L"", true, true, {} },
                { L"figMenuHelpPrintingExport", L"Printing and &Exporting", L"", false, true, {} },
            } },
    };
    return items;
}
//=============================================================================
static std::vector<int64>
defaultMenusOf(GraphicsObject* figure)
{
    std::vector<int64> found;
    auto* children
        = dynamic_cast<GOGObjectsProperty*>(figure->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    if (children != nullptr) {
        for (int64 child : children->data()) {
            if (defaultMenus.count(child) > 0 && findGraphicsObject(child, false) != nullptr) {
                found.push_back(child);
            }
        }
    }
    return found;
}
//=============================================================================
static void
buildFigureMenus(int64 parent, const FigureMenuItems& items, const ArrayOf& action, bool top)
{
    const ArrayOf off = ArrayOf::characterArray(GO_PROPERTY_VALUE_OFF_STR);
    double position = 1;
    for (const FigureMenuItem& item : items) {
        GOMenu* menu = new GOMenu;
        int64 handle = assignGraphicsObject(menu);
        menu->setScalarDoubleDefault(GO_POSITION_PROPERTY_NAME_STR, position++);
        setGraphicsMenuParent(handle, parent);
        menu->findProperty(GO_TEXT_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(item.text));
        menu->findProperty(GO_TAG_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(item.tag));
        menu->findProperty(GO_ACCELERATOR_PROPERTY_NAME_STR)
            ->set(ArrayOf::characterArray(item.accelerator));
        menu->findProperty(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR)->set(off);
        if (item.separator) {
            menu->findProperty(GO_SEPARATOR_PROPERTY_NAME_STR)
                ->set(ArrayOf::characterArray(GO_PROPERTY_VALUE_ON_STR));
        }
        if (item.engine) {
            menu->findProperty(GO_MENU_SELECTED_FCN_PROPERTY_NAME_STR)->set(action);
        }
        if (top) {
            defaultMenus.insert(handle);
        }
        buildFigureMenus(handle, item.items, action, false);
        menu->clearAllChanged();
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
