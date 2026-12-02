//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <memory>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>
#include "GOHeldDefaultProperties.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORoot.hpp"
#include "GraphicsObjectFactory.hpp"
#include "StringHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
using HeldDefaults = std::vector<std::pair<std::wstring, ArrayOf>>;
//=============================================================================
static std::unordered_map<GraphicsObject*, HeldDefaults>&
heldDefaultsRegistry()
{
    static std::unordered_map<GraphicsObject*, HeldDefaults> registry;
    return registry;
}
//=============================================================================
static bool
isRemoveValue(const ArrayOf& value);
static void
validateDefaultValue(const std::wstring& name, const ArrayOf& value);
static bool
findHeldDefault(GraphicsObject* holder, const std::wstring& name, ArrayOf& value);
//=============================================================================
bool
canHoldDefaultProperties(GraphicsObject* holder)
{
    if (!holder) {
        return false;
    }
    const std::wstring type = holder->getType();
    return type == GO_PROPERTY_VALUE_FIGURE_STR || type == GO_PROPERTY_VALUE_UIPANEL_STR
        || type == GO_PROPERTY_VALUE_UITAB_STR || type == GO_PROPERTY_VALUE_UITABGROUP_STR
        || type == GO_PROPERTY_VALUE_UIGRIDLAYOUT_STR;
}
//=============================================================================
bool
hasHeldDefaultProperties()
{
    return !heldDefaultsRegistry().empty();
}
//=============================================================================
void
setHeldDefaultProperty(GraphicsObject* holder, const std::wstring& name, const ArrayOf& value)
{
    if (!getGraphicsRootObject()->isDefaultPropertyName(name)) {
        Error(L"Nelson:graphics:unrecognizedDefaultProperty", L"Unrecognized default property: %s",
            name);
    }
    auto& registry = heldDefaultsRegistry();
    if (isRemoveValue(value)) {
        auto held = registry.find(holder);
        if (held != registry.end()) {
            HeldDefaults& entries = held->second;
            for (auto it = entries.begin(); it != entries.end(); ++it) {
                if (it->first == name) {
                    entries.erase(it);
                    break;
                }
            }
            if (entries.empty()) {
                registry.erase(held);
            }
        }
        return;
    }
    validateDefaultValue(name, value);
    HeldDefaults& entries = registry[holder];
    for (auto& entry : entries) {
        if (entry.first == name) {
            entry.second = value;
            return;
        }
    }
    entries.emplace_back(name, value);
}
//=============================================================================
bool
getHeldDefaultProperty(GraphicsObject* holder, const std::wstring& name, ArrayOf& value)
{
    if (!getGraphicsRootObject()->isDefaultPropertyName(name)) {
        return false;
    }
    if (findHeldDefault(holder, name, value)) {
        return true;
    }
    return getGraphicsRootObject()->getDefaultProperty(name, value);
}
//=============================================================================
void
applyHeldDefaultProperties(GraphicsObject* go, GraphicsObject* parent,
    const std::function<bool(const std::wstring&)>& skipProperty)
{
    auto& registry = heldDefaultsRegistry();
    if (!go || registry.empty()) {
        return;
    }
    const std::wstring objectType = go->getType();
    std::unordered_set<std::wstring> applied;
    for (GraphicsObject* holder = parent; holder; holder = graphicsObjectParent(holder)) {
        auto held = registry.find(holder);
        if (held == registry.end()) {
            continue;
        }
        for (const auto& entry : held->second) {
            std::wstring targetType;
            std::wstring propertyName;
            if (!splitGraphicsDefaultPropertyName(entry.first, targetType, propertyName)
                || targetType != objectType || applied.count(propertyName) != 0) {
                continue;
            }
            // the nearest holder wins
            applied.insert(propertyName);
            if ((skipProperty && skipProperty(propertyName)) || !go->haveProperty(propertyName)
                || !go->isWritable(propertyName)) {
                continue;
            }
            GOGenericProperty* property = go->findProperty(propertyName, false);
            if (!property) {
                continue;
            }
            property->set(entry.second);
            // as a default of the root, the value is not a choice made on this object
            if (propertyName != GO_POSITION_PROPERTY_NAME_STR
                && propertyName != GO_INNER_POSITION_PROPERTY_NAME_STR
                && propertyName != GO_OUTER_POSITION_PROPERTY_NAME_STR) {
                property->clearModified();
            }
        }
    }
}
//=============================================================================
bool
hasUserDefaultFor(GraphicsObject* go, const std::wstring& propertyName)
{
    ArrayOf value;
    return findUserDefaultFor(go, propertyName, value);
}
//=============================================================================
bool
findUserDefaultFor(GraphicsObject* go, const std::wstring& propertyName, ArrayOf& value)
{
    if (!go) {
        return false;
    }
    const std::wstring name = graphicsDefaultPropertyName(go->getType(), propertyName);
    if (name.empty()) {
        return false;
    }
    return findHeldDefault(graphicsObjectParent(go), name, value)
        || findRootUserDefaultProperty(name, value);
}
//=============================================================================
void
forgetHeldDefaultProperties(GraphicsObject* holder)
{
    auto& registry = heldDefaultsRegistry();
    if (!registry.empty()) {
        registry.erase(holder);
    }
}
//=============================================================================
GraphicsObject*
graphicsObjectParent(GraphicsObject* go)
{
    if (!go) {
        return nullptr;
    }
    GOGObjectsProperty* parent
        = static_cast<GOGObjectsProperty*>(go->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    if (!parent || parent->data().empty()) {
        return nullptr;
    }
    int64 handle = parent->data()[0];
    if (handle == HANDLE_ROOT_OBJECT) {
        return nullptr;
    }
    if (handle < HANDLE_OFFSET_OBJECT) {
        return findGOFigure(handle);
    }
    return findGraphicsObject(handle, false);
}
//=============================================================================
bool
isRemoveValue(const ArrayOf& value)
{
    if (!value.isRowVectorCharacterArray() && !value.isScalarStringArray()) {
        return false;
    }
    return StringHelpers::iequals(value.asWideString(), L"remove");
}
//=============================================================================
void
validateDefaultValue(const std::wstring& name, const ArrayOf& value)
{
    // A wrong name or value is reported when the default is set, not when it is used.
    std::wstring objectType;
    std::wstring propertyName;
    if (!splitGraphicsDefaultPropertyName(name, objectType, propertyName)
        || objectType == GO_PROPERTY_VALUE_FIGURE_STR) {
        return;
    }
    std::unique_ptr<GraphicsObject> probe(newGraphicsObjectForType(objectType, nullptr, true));
    if (!probe) {
        return;
    }
    if (!probe->haveProperty(propertyName) || !probe->isWritable(propertyName)) {
        Error(L"Nelson:graphics:unrecognizedDefaultProperty", L"Unrecognized default property: %s",
            name);
    }
    probe->findProperty(propertyName)->set(value);
}
//=============================================================================
bool
findHeldDefault(GraphicsObject* holder, const std::wstring& name, ArrayOf& value)
{
    auto& registry = heldDefaultsRegistry();
    if (registry.empty()) {
        return false;
    }
    for (; holder; holder = graphicsObjectParent(holder)) {
        auto held = registry.find(holder);
        if (held == registry.end()) {
            continue;
        }
        for (const auto& entry : held->second) {
            if (entry.first == name) {
                value = entry.second;
                return true;
            }
        }
    }
    return false;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
