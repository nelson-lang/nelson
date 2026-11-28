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
#include <algorithm>
#include "tiledlayoutBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "GOFigure.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GOTiledChartLayout.hpp"
#include "GOLayoutOptions.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GraphicsObject.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "RefreshFigure.hpp"
#include "StringHelpers.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static bool
isArrangementValue(const std::wstring& value);
static int
positiveIntegerScalar(const ArrayOf& arg, const std::wstring& name);
static std::pair<int, int>
positiveGridVector(const ArrayOf& arg, const std::wstring& name);
static GOFigure*
findParentFigureFromHandle(int64 handle);
static int64
resolveParent(const ArrayOfVector& argIn, size_t& pos, GOFigure*& fig);
static int64
resolveParentObject(const ArrayOf& arg, GOFigure*& fig);
static bool
isParentName(const ArrayOf& arg);
static bool
isLayoutContainer(GraphicsObject* go);
static void
clearAxesAndLayouts(GraphicsObject* parent);
static std::wstring
canonicalPropertyName(GraphicsObject* go, const std::wstring& requested);
static ArrayOf
normalizedPropertyValue(const std::wstring& propertyName, const ArrayOf& value);
static void
addHandleToChildren(GraphicsObject* parent, int64 childHandle);
static void
createNestedLayoutOptions(GOTiledChartLayout* layout, int64 layoutHandle);
//=============================================================================
ArrayOfVector
tiledlayoutBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;

    size_t pos = 0;
    GOFigure* fig = nullptr;
    int64 parentHandle = resolveParent(argIn, pos, fig);

    if (!fig || parentHandle == -1) {
        Error(L"Nelson:tiledlayout:invalidParentHandle", L"Invalid parent handle.");
    }

    // A layout replaces the axes and the layouts of the figure, panel or tab that holds it.
    GraphicsObject* parentObject
        = parentHandle < HANDLE_OFFSET_OBJECT ? fig : findGraphicsObject(parentHandle, false);
    const bool nested
        = parentObject != nullptr && parentObject->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR);
    if (parentObject == nullptr
        || (!nested && parentObject != fig && !isLayoutContainer(parentObject))) {
        Error(L"Nelson:tiledlayout:invalidParent",
            L"Parent must be a figure, a panel, a tab or a TiledChartLayout.");
    }
    if (!nested) {
        clearAxesAndLayouts(parentObject);
        fig->setCurrentTiledLayout(-1);
    }

    int gridM = 1;
    int gridN = 1;
    std::wstring arrangement = GO_PROPERTY_VALUE_FLOW_STR;

    if (pos < argIn.size()) {
        const ArrayOf& first = argIn[pos];
        if (first.isNumeric() && !first.isComplex()) {
            gridM = positiveIntegerScalar(first, L"m");
            ++pos;
            if (pos >= argIn.size() || !argIn[pos].isNumeric() || argIn[pos].isComplex()) {
                Error(L"Nelson:tiledlayout:missingGridDimensions",
                    L"tiledlayout(m,n) requires both m and n grid dimensions.");
            }
            gridN = positiveIntegerScalar(argIn[pos], L"n");
            ++pos;
            arrangement = GO_PROPERTY_VALUE_FIXED_STR;
        } else if ((first.isScalarStringArray() || first.isRowVectorCharacterArray())
            && isArrangementValue(first.asWideString())) {
            arrangement = first.asWideString();
            ++pos;
        }
    }

    GOTiledChartLayout* layout = new GOTiledChartLayout;
    int64 layoutHandle = assignGraphicsObject(layout);
    layout->initializeTextObjects(layoutHandle);
    layout->setGridSizeInternal(gridM, gridN, false);
    layout->setTileArrangementInternal(arrangement);

    while (pos < argIn.size()) {
        if (pos + 1 >= argIn.size()) {
            Error(L"Nelson:graphics:nameValuePair", L"Name-value arguments must be paired.");
        }
        if (!argIn[pos].isScalarStringArray() && !argIn[pos].isRowVectorCharacterArray()) {
            Error(L"Nelson:graphics:propertyNameNotText",
                L"Property name must be a string scalar or character row vector.");
        }

        if (isParentName(argIn[pos])) {
            // resolved before the layout was created
            pos += 2;
            continue;
        }
        std::wstring propName = canonicalPropertyName(layout, argIn[pos].asWideString());
        if (propName == GO_TILE_ARRANGEMENT_PROPERTY_NAME_STR) {
            Error(L"Nelson:tiledlayout:readOnlyProperty", L"Property is read-only: %s", propName);
        }

        if (propName == GO_GRID_SIZE_PROPERTY_NAME_STR) {
            auto [rows, cols] = positiveGridVector(argIn[pos + 1], propName);
            layout->setGridSizeFromUser(rows, cols);
        } else {
            if (!layout->isWritable(propName) && layout->haveProperty(propName)) {
                Error(
                    L"Nelson:tiledlayout:readOnlyProperty", L"Property is read-only: %s", propName);
            }
            ArrayOf value = normalizedPropertyValue(propName, argIn[pos + 1]);
            layout->findProperty(propName)->set(value);
        }
        pos += 2;
    }

    layout->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, parentHandle);

    addHandleToChildren(parentObject, layoutHandle);
    if (nested) {
        createNestedLayoutOptions(layout, layoutHandle);
    }

    fig->setCurrentTiledLayout(layoutHandle);
    layout->updateState();
    fig->setRenderingStateInvalid(true);

    if (nLhs > 0) {
        retval << graphicsObjectHandle(layoutHandle);
    }
    return retval;
}
//=============================================================================
bool
isArrangementValue(const std::wstring& value)
{
    return value == GO_PROPERTY_VALUE_FLOW_STR || value == GO_PROPERTY_VALUE_VERTICAL_STR
        || value == GO_PROPERTY_VALUE_HORIZONTAL_STR;
}
//=============================================================================
int
positiveIntegerScalar(const ArrayOf& arg, const std::wstring& name)
{
    if (!arg.isNumeric() || arg.isComplex() || !arg.isScalar()) {
        Error(L"Nelson:graphics:invalidInteger", L"%s must be a positive integer scalar.", name);
    }
    int value = arg.asInt32Scalar(false, true);
    if (value < 1) {
        Error(L"Nelson:graphics:invalidInteger", L"%s must be a positive integer scalar.", name);
    }
    return value;
}
//=============================================================================
std::pair<int, int>
positiveGridVector(const ArrayOf& arg, const std::wstring& name)
{
    if (!arg.isNumeric() || arg.isComplex() || arg.elementCount() != 2) {
        Error(L"Nelson:tiledlayout:invalidGridSize",
            L"%s must be a two-element positive integer vector.", name);
    }
    std::vector<double> values = arg.asDoubleVector();
    int rows = (int)values[0];
    int cols = (int)values[1];
    if (rows < 1 || cols < 1 || values[0] != std::floor(values[0])
        || values[1] != std::floor(values[1])) {
        Error(L"Nelson:tiledlayout:invalidGridSize",
            L"%s must be a two-element positive integer vector.", name);
    }
    return { rows, cols };
}
//=============================================================================
GOFigure*
findParentFigureFromHandle(int64 handle)
{
    if (handle < 0) {
        return nullptr;
    }
    if (handle < HANDLE_OFFSET_OBJECT) {
        return findGOFigure(handle);
    }
    GraphicsObject* go = findGraphicsObject(handle, false);
    if (!go) {
        return nullptr;
    }
    if (go->getType() == GO_PROPERTY_VALUE_AXES_STR) {
        return go->getParentFigure();
    }
    GOGObjectsProperty* parent
        = dynamic_cast<GOGObjectsProperty*>(go->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    if (!parent || parent->data().empty()) {
        return nullptr;
    }
    return findParentFigureFromHandle(parent->data()[0]);
}
//=============================================================================
int64
resolveParent(const ArrayOfVector& argIn, size_t& pos, GOFigure*& fig)
{
    pos = 0;
    fig = nullptr;

    if (!argIn.empty() && argIn[0].isGraphicsObject()) {
        int64 parentHandle = resolveParentObject(argIn[0], fig);
        if (parentHandle == -1) {
            Error(L"Nelson:tiledlayout:invalidParent",
                L"Parent must be a figure, a panel, a tab or a TiledChartLayout.");
        }
        pos = 1;
        return parentHandle;
    }
    // tiledlayout(..., 'Parent', parent)
    for (size_t k = 0; k + 1 < argIn.size(); ++k) {
        if (isParentName(argIn[k])) {
            int64 parentHandle
                = argIn[k + 1].isGraphicsObject() ? resolveParentObject(argIn[k + 1], fig) : -1;
            if (parentHandle == -1) {
                Error(L"Nelson:tiledlayout:invalidParent",
                    L"Parent must be a figure, a panel, a tab or a TiledChartLayout.");
            }
            return parentHandle;
        }
    }

    int64 id = getCurrentFigure();
    if (id == NO_FIGURE) {
        id = createNewFigure();
    } else {
        // A new top-level tiledlayout replaces the content of the current figure: its existing
        // axes and tiled layouts (and their tiles) are deleted first.
        GOFigure* existingFig = findGOFigure(id);
        if (existingFig) {
            clearAxesAndLayouts(existingFig);
        }
    }
    fig = findGOFigure(id);
    return id;
}
//=============================================================================
// Handle of a figure, of a panel, of a tab or of a tiled layout that can hold the new
// layout, with the figure it belongs to; -1 for any other object.
int64
resolveParentObject(const ArrayOf& arg, GOFigure*& fig)
{
    if (!arg.isScalar()) {
        return -1;
    }
    int64 h = arg.asGraphicsObjectScalar();
    if (h == HANDLE_ROOT_OBJECT) {
        return -1;
    }
    if (h >= HANDLE_OFFSET_OBJECT) {
        GraphicsObject* candidate
            = isDeletedGraphicsObject(h) ? nullptr : findGraphicsObject(h, false);
        if (!candidate
            || (!candidate->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR)
                && !isLayoutContainer(candidate))) {
            return -1;
        }
    }
    fig = findParentFigureFromHandle(h);
    return fig ? h : -1;
}
//=============================================================================
bool
isParentName(const ArrayOf& arg)
{
    if (!arg.isScalarStringArray() && !arg.isRowVectorCharacterArray()) {
        return false;
    }
    std::wstring name = arg.asWideString();
    StringHelpers::to_lower(name);
    return name == L"parent";
}
//=============================================================================
bool
isLayoutContainer(GraphicsObject* go)
{
    return go != nullptr
        && (go->isType(GO_PROPERTY_VALUE_UIPANEL_STR) || go->isType(GO_PROPERTY_VALUE_UITAB_STR));
}
//=============================================================================
void
clearAxesAndLayouts(GraphicsObject* parent)
{
    GOGObjectsProperty* chProp = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!chProp) {
        return;
    }
    std::vector<int64> children = chProp->data();
    std::vector<int64> toRemove;
    for (int64 ch : children) {
        if (isDeletedGraphicsObject(ch)) {
            continue;
        }
        GraphicsObject* go = findGraphicsObject(ch, false);
        if (!go) {
            continue;
        }
        std::wstring t = go->getType();
        if (t == GO_PROPERTY_VALUE_AXES_STR || t == GO_PROPERTY_VALUE_TILED_LAYOUT_STR) {
            toRemove.push_back(ch);
        }
    }
    for (int64 ch : toRemove) {
        deleteGraphicsObject(ch, false, true);
    }
    std::vector<int64> retained;
    retained.reserve(children.size());
    for (int64 ch : children) {
        if (std::find(toRemove.begin(), toRemove.end(), ch) == toRemove.end()
            && !isDeletedGraphicsObject(ch)) {
            retained.push_back(ch);
        }
    }
    chProp->data(retained);
}
//=============================================================================
std::wstring
canonicalPropertyName(GraphicsObject* go, const std::wstring& requested)
{
    if (go->haveProperty(requested)) {
        return requested;
    }
    for (const auto& fieldName : go->fieldnames()) {
        if (fieldName == requested) {
            return fieldName;
        }
    }
    Error(L"Nelson:tiledlayout:unknownProperty", L"Unknown property: %s", requested);
    return requested;
}
//=============================================================================
ArrayOf
normalizedPropertyValue(const std::wstring& propertyName, const ArrayOf& value)
{
    if (!value.isScalarStringArray() && !value.isRowVectorCharacterArray()) {
        return value;
    }
    std::wstring str = value.asWideString();
    if (propertyName == GO_TILE_SPACING_PROPERTY_NAME_STR) {
        if (str == GO_PROPERTY_VALUE_NORMAL_STR) {
            str = GO_PROPERTY_VALUE_LOOSE_STR;
        }
        if (str == GO_PROPERTY_VALUE_LOOSE_STR || str == GO_PROPERTY_VALUE_COMPACT_STR
            || str == GO_PROPERTY_VALUE_TIGHT_STR || str == GO_PROPERTY_VALUE_NONE_STR) {
            return ArrayOf::characterArray(str);
        }
    } else if (propertyName == GO_PADDING_PROPERTY_NAME_STR) {
        if (str == L"normal") {
            str = GO_PROPERTY_VALUE_LOOSE_STR;
        } else if (str == L"none") {
            str = GO_PROPERTY_VALUE_TIGHT_STR;
        }
        if (str == GO_PROPERTY_VALUE_LOOSE_STR || str == GO_PROPERTY_VALUE_COMPACT_STR
            || str == GO_PROPERTY_VALUE_TIGHT_STR) {
            return ArrayOf::characterArray(str);
        }
    } else if (propertyName == GO_TILE_INDEXING_PROPERTY_NAME_STR
        || propertyName == GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR
        || propertyName == GO_UNITS_PROPERTY_NAME_STR
        || propertyName == GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR
        || propertyName == GO_VISIBLE_PROPERTY_NAME_STR) {
        return ArrayOf::characterArray(str);
    }
    return value;
}
//=============================================================================
void
addHandleToChildren(GraphicsObject* parent, int64 childHandle)
{
    GOGObjectsProperty* chProp = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!chProp) {
        return;
    }
    std::vector<int64> children = chProp->data();
    if (std::find(children.begin(), children.end(), childHandle) == children.end()) {
        children.push_back(childHandle);
        chProp->data(children);
    }
}
//=============================================================================
void
createNestedLayoutOptions(GOTiledChartLayout* layout, int64 layoutHandle)
{
    GOLayoutOptions* opts = new GOLayoutOptions;
    int64 optsHandle = assignGraphicsObject(opts);
    opts->setGoProperty(GO_PARENT_PROPERTY_NAME_STR, layoutHandle);
    layout->setGoProperty(GO_LAYOUT_PROPERTY_NAME_STR, optsHandle);
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
