//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOToolbarBuilder.hpp"
#include "GOCallbackProperty.hpp"
#include "GOFiguresManager.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOUIToolbar.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "NelsonException.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static go_handle
toolParentHandle(ArrayOfVector& args, bool forToolbar);
static void
attachToParent(go_handle childHandle, go_handle parentHandle);
static void
applyToolProperties(GraphicsObject* object, ArrayOfVector args);
static void
refreshFigureToolbars(go_handle parentHandle);
//=============================================================================
go_handle
ToolbarBuilder(const ArrayOfVector& argIn)
{
    ArrayOfVector args(argIn);
    go_handle parentHandle = toolParentHandle(args, true);
    auto* toolbar = new GOUIToolbar;
    go_handle handle = assignGraphicsObject(toolbar);
    attachToParent(handle, parentHandle);
    applyToolProperties(toolbar, args);
    toolbar->updateState();
    auto* create = static_cast<GOCallbackProperty*>(
        toolbar->findProperty(GO_CREATE_FCN_PROPERTY_NAME_STR, false));
    if (create != nullptr) {
        create->executeNow(toolbar);
    }
    refreshFigureToolbars(parentHandle);
    return handle;
}
//=============================================================================
go_handle
ToolButtonBuilder(const ArrayOfVector& argIn, bool isToggleTool)
{
    ArrayOfVector args(argIn);
    go_handle parentHandle = toolParentHandle(args, false);
    auto* tool = new GOUIToolButton(isToggleTool);
    go_handle handle = assignGraphicsObject(tool);
    attachToParent(handle, parentHandle);
    applyToolProperties(tool, args);
    tool->updateState();
    auto* create = static_cast<GOCallbackProperty*>(
        tool->findProperty(GO_CREATE_FCN_PROPERTY_NAME_STR, false));
    if (create != nullptr) {
        create->executeNow(tool);
    }
    refreshFigureToolbars(parentHandle);
    return handle;
}
//=============================================================================
// The parent given first or as a Parent pair. A toolbar defaults to the current
// figure, a tool to the last toolbar of the current figure (created if needed).
static go_handle
toolParentHandle(ArrayOfVector& args, bool forToolbar)
{
    go_handle parentHandle = HANDLE_UNASSIGNED_OBJECT;
    if (!args.empty() && args[0].isGraphicsObject()) {
        parentHandle = args[0].asGraphicsObjectScalar();
        args.pop_front();
    }
    if (args.size() % 2 != 0) {
        Error(L"Nelson:graphics:pvPairsExpected", L"Property/value pairs expected.");
    }
    for (size_t k = 0; k + 1 < args.size(); k += 2) {
        if (args[k].isRowVectorCharacterArray() || args[k].isScalarStringArray()) {
            if (args[k].asWideString() == GO_PARENT_PROPERTY_NAME_STR) {
                parentHandle = args[k + 1].asGraphicsObjectScalar();
            }
        }
    }
    if (parentHandle == HANDLE_UNASSIGNED_OBJECT) {
        go_handle figureHandle = getCurrentFigure();
        if (figureHandle == NO_FIGURE) {
            figureHandle = createNewFigure();
        }
        if (forToolbar) {
            return figureHandle;
        }
        GraphicsObject* figure = graphicsObjectFromHandle(figureHandle, false);
        auto* children = static_cast<GOGObjectsProperty*>(
            figure->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (children != nullptr) {
            for (int64 child : children->data()) {
                GraphicsObject* object = graphicsObjectFromHandle(child, false);
                if (object != nullptr && object->isType(GO_PROPERTY_VALUE_UITOOLBAR_STR)) {
                    return child;
                }
            }
        }
        return ToolbarBuilder(ArrayOfVector());
    }
    GraphicsObject* parent = graphicsObjectFromHandle(parentHandle, false);
    if (forToolbar) {
        if (parent == nullptr || !parent->isType(GO_PROPERTY_VALUE_FIGURE_STR)) {
            Error(L"Nelson:uitoolbar:invalidParent", L"Figure parent expected for a toolbar.");
        }
    } else if (parent == nullptr || !parent->isType(GO_PROPERTY_VALUE_UITOOLBAR_STR)) {
        Error(L"Nelson:uitoolbar:invalidToolParent", L"Toolbar parent expected for a tool.");
    }
    return parentHandle;
}
//=============================================================================
// Newest child first, as Children lists it.
static void
attachToParent(go_handle childHandle, go_handle parentHandle)
{
    GraphicsObject* child = graphicsObjectFromHandle(childHandle, true);
    GraphicsObject* parent = graphicsObjectFromHandle(parentHandle, true);
    static_cast<GOGObjectsProperty*>(child->findProperty(GO_PARENT_PROPERTY_NAME_STR))
        ->data({ parentHandle });
    auto* children
        = static_cast<GOGObjectsProperty*>(parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    std::vector<int64> values(children->data());
    values.insert(values.begin(), childHandle);
    children->data(values);
}
//=============================================================================
static void
applyToolProperties(GraphicsObject* object, ArrayOfVector args)
{
    while (args.size() >= 2) {
        const std::wstring name = object->resolvePartialPropertyName(args[0].asWideString());
        if (name != GO_PARENT_PROPERTY_NAME_STR) {
            if (!object->haveProperty(name)) {
                Error(L"Nelson:graphics:unrecognizedProperty", L"Unrecognized property: %s", name);
            }
            if (!object->isWritable(name)) {
                Error(L"Nelson:graphics:readOnlyProperty", L"Property is read-only: %s", name);
            }
            try {
                object->findProperty(name)->set(args[1]);
            } catch (const NelsonException& e) {
                RaiseError(formatI18nMessage(
                               Nelson::resolveMessageTemplate(L"Nelson:graphics:gotErrorProperty",
                                   L"Got error for property: %s"),
                               name)
                        + L"\n" + e.what(),
                    L"Nelson:uitoolbar:propertyError");
            }
        }
        args.pop_front();
        args.pop_front();
    }
}
//=============================================================================
static void
refreshFigureToolbars(go_handle parentHandle)
{
    GraphicsObject* parent = graphicsObjectFromHandle(parentHandle, false);
    if (parent == nullptr) {
        return;
    }
    GOFigure* figure = parent->isType(GO_PROPERTY_VALUE_FIGURE_STR) ? static_cast<GOFigure*>(parent)
                                                                    : parent->getParentFigure();
    if (figure == nullptr) {
        return;
    }
    GOFigureHost* window = findGOWindows(findGraphicsObjectHandle(figure));
    if (window != nullptr) {
        window->rebuildHostMenus();
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
