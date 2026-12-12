//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "StandaloneChartHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "NelsonException.hpp"
#include "GOFigure.hpp"
#include "GOFiguresManager.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOTiledChartLayout.hpp"
#include "LayoutHelpers.hpp"
#include "RefreshFigure.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static int64
parentFigureHandle();
static void
appendChild(GraphicsObject* container, int64 childHandle);
static int64
applyProperties(GraphicsObject* object, const ArrayOfVector& argIn);
static GraphicsObject*
chartContainer(int64 parentHandle);
static void
placeInTile(GOTiledChartLayout* layout, int64 layoutHandle, GOFigure* fig, GraphicsObject* chart,
    int64 chartHandle);
//=============================================================================
ArrayOfVector
createStandaloneChart(GraphicsObject* chart, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    int64 chartHandle = assignGraphicsObject(chart);
    int64 parentHandle = applyProperties(chart, argIn);
    GraphicsObject* container = chartContainer(parentHandle);
    if (!container) {
        parentHandle = parentFigureHandle();
        container = findGOFigure(parentHandle);
    }
    GOFigure* fig = nullptr;
    if (container) {
        chart->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, parentHandle);
        appendChild(container, chartHandle);
        fig = container->isType(GO_PROPERTY_VALUE_FIGURE_STR) ? static_cast<GOFigure*>(container)
                                                              : container->getParentFigure();
        if (auto* layout = dynamic_cast<GOTiledChartLayout*>(container)) {
            placeInTile(layout, parentHandle, fig, chart, chartHandle);
        }
    }
    chart->updateState();
    if (fig) {
        fig->setRenderingStateInvalid(true);
        if (!fig->isDrawLater()) {
            refreshFigure(fig);
        }
    }
    retval << graphicsObjectHandle(chartHandle);
    return retval;
}
//=============================================================================
static int64
parentFigureHandle()
{
    getCurrentGOFigure();
    return getCurrentFigure();
}
//=============================================================================
static void
appendChild(GraphicsObject* container, int64 childHandle)
{
    GOGObjectsProperty* children
        = static_cast<GOGObjectsProperty*>(container->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    std::vector<int64> handles(children->data());
    handles.push_back(childHandle);
    children->data(handles);
}
//=============================================================================
static int64
applyProperties(GraphicsObject* object, const ArrayOfVector& argIn)
{
    if (argIn.size() % 2 != 0) {
        Error(L"Nelson:graphics:nameValuePair", L"Name-value arguments must be paired.");
    }
    int64 parentHandle = parentFigureHandle();
    for (indexType k = 0; k < argIn.size(); k += 2) {
        if (!argIn[k].isRowVectorCharacterArray() && !argIn[k].isScalarStringArray()) {
            Error(L"Nelson:graphics:propertyNameNotText",
                L"Property name must be a string scalar or character row vector.");
        }
        std::wstring propname = argIn[k].asWideString();
        ArrayOf value = argIn[k + 1];
        if (!object->isWritable(propname) && object->haveProperty(propname)) {
            Error(L"Nelson:graphics:readOnlyProperty", L"Property is read-only: %s", propname);
        }
        try {
            if (propname == GO_PARENT_PROPERTY_NAME_STR) {
                parentHandle = value.asGraphicsObjectScalar();
            }
            object->findProperty(propname)->set(value);
        } catch (const NelsonException& e) {
            RaiseError(formatI18nMessage(
                           Nelson::resolveMessageTemplate(
                               L"Nelson:graphics:gotErrorProperty", L"Got error for property: %s"),
                           propname)
                    + L"\n" + e.what(),
                L"Nelson:graphics:propertyError");
        }
    }
    return parentHandle;
}
//=============================================================================
// A figure, a ui container or a tiled layout; nullptr when the figure is gone.
static GraphicsObject*
chartContainer(int64 parentHandle)
{
    if (parentHandle < HANDLE_OFFSET_OBJECT) {
        return findGOFigure(parentHandle);
    }
    GraphicsObject* container
        = isDeletedGraphicsObject(parentHandle) ? nullptr : findGraphicsObject(parentHandle, false);
    const bool valid = container
        && (container->isType(GO_PROPERTY_VALUE_UIPANEL_STR)
            || container->isType(GO_PROPERTY_VALUE_UITAB_STR)
            || container->isType(GO_PROPERTY_VALUE_UIBUTTONGROUP_STR)
            || container->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR));
    if (!valid) {
        Error(L"Nelson:graphics:invalidChartParent",
            L"Parent must be a figure, a ui container or a tiled layout.");
    }
    return container;
}
//=============================================================================
// The chart takes the tile of the current axes of the layout, else the next empty tile.
static void
placeInTile(GOTiledChartLayout* layout, int64 layoutHandle, GOFigure* fig, GraphicsObject* chart,
    int64 chartHandle)
{
    GOTiledChartLayout::TileSpanInfo info { 0, 1, 1 };
    int64 current = fig ? fig->findGoProperty(GO_CURRENT_AXES_PROPERTY_NAME_STR) : 0;
    if (current >= HANDLE_OFFSET_OBJECT && current != chartHandle
        && !isDeletedGraphicsObject(current)) {
        GraphicsObject* currentObject = findGraphicsObject(current, false);
        if (currentObject
            && currentObject->findGoProperty(GO_PARENT_PROPERTY_NAME_STR) == layoutHandle) {
            info = layout->getTileSpanInfo(current);
        }
    }
    if (info.tile < 1) {
        info = GOTiledChartLayout::TileSpanInfo { layout->findNextEmptyTile(1, 1), 1, 1 };
    }
    setLayoutOptions(chart, chartHandle, info.tile, info.spanRows, info.spanCols, L"");
    layout->registerChildTile(chartHandle, info.tile, info.spanRows, info.spanCols);
    layout->updateChildPositions();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
