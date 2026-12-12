//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOUITree.h"
#include "GOFigure.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOCallbackProperty.hpp"
#include "GOChartDecorators.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOUITreeNode.h"
#include "GOHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include <algorithm>
#include <unordered_set>
//=============================================================================
namespace Nelson {
//=============================================================================
static std::vector<int64>
childNodeHandles(GraphicsObject* parent);
static void
collectNodeHandles(GraphicsObject* parent, std::vector<int64>& nodes);
static ArrayOf
nodeHandlesArray(const std::vector<int64>& handles);
static std::vector<int64>
leafNodeHandles(const std::vector<int64>& handles);
//=============================================================================
GOUITree::GOUITree(bool isCheckboxTree) : checkboxStyle(isCheckboxTree)
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
std::wstring
GOUITree::getType()
{
    return checkboxStyle ? GO_PROPERTY_VALUE_UICHECKBOXTREE_STR : GO_PROPERTY_VALUE_UITREE_STR;
}
//=============================================================================
std::string
GOUITree::getClassName()
{
    return checkboxStyle ? GO_CLASS_NAME_UI_CHECKBOXTREE_STR : GO_CLASS_NAME_UI_TREE_STR;
}
//=============================================================================
void
GOUITree::constructProperties()
{
    registerUIComponentCommonProperties(true, true, true);
    registerProperty(new GOGObjectsOrEmptyProperty, GO_SELECTED_NODES_PROPERTY_NAME_STR);
    if (checkboxStyle) {
        registerProperty(new GOGObjectsProperty, GO_CHECKED_NODES_PROPERTY_NAME_STR);
        registerProperty(new GOCallbackProperty, GO_CHECKED_NODES_CHANGED_FCN_PROPERTY_NAME_STR);
    } else {
        registerProperty(new GOOnOffProperty, GO_MULTISELECT_PROPERTY_NAME_STR);
    }
    registerProperty(new GOOnOffProperty, GO_EDITABLE_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_NODE_EXPANDED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_NODE_COLLAPSED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_NODE_TEXT_CHANGED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_CLICKED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_DOUBLE_CLICKED_FCN_PROPERTY_NAME_STR);
    registerProperty(
        new GOStyleConfigurationsProperty, GO_STYLE_CONFIGURATIONS_PROPERTY_NAME_STR, false);
    sortProperties();
}
//=============================================================================
void
GOUITree::setupDefaults()
{
    setupUIComponentCommonDefaults(20, 20, 150, 300, true, true);
    setThreeVectorDefault(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR, 1, 1, 1);
    if (!checkboxStyle) {
        setRestrictedStringDefault(GO_MULTISELECT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    }
    setRestrictedStringDefault(GO_EDITABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
void
GOUITree::updateState()
{
    if (checkboxStyle && hasChanged(GO_CHECKED_NODES_PROPERTY_NAME_STR)) {
        normalizeCheckedNodes(true);
        clearChanged(GO_CHECKED_NODES_PROPERTY_NAME_STR);
    }
    GOUIComponent::updateState();
}
//=============================================================================
void
GOUITree::normalizeCheckedNodes(bool validate)
{
    auto* checkedProperty = dynamic_cast<GOGObjectsProperty*>(
        findProperty(GO_CHECKED_NODES_PROPERTY_NAME_STR, false));
    if (checkedProperty == nullptr) {
        return;
    }
    std::vector<int64> nodes;
    collectNodeHandles(this, nodes);
    const std::unordered_set<int64> inTree(nodes.begin(), nodes.end());
    std::vector<int64> checked;
    std::unordered_set<int64> isChecked;
    for (int64 handle : checkedProperty->data()) {
        if (inTree.count(handle) == 0) {
            if (validate) {
                Error(L"Nelson:uitree:invalidCheckedNodes",
                    L"CheckedNodes must be empty or nodes of this tree.");
            }
            continue;
        }
        if (isChecked.insert(handle).second) {
            checked.push_back(handle);
        }
    }
    // descendants of a checked node, in tree order after it
    for (size_t k = 0; k < checked.size(); ++k) {
        for (int64 child : childNodeHandles(findGraphicsObject(checked[k], false))) {
            if (isChecked.insert(child).second) {
                checked.push_back(child);
            }
        }
    }
    // a node whose children are all checked, deepest first
    for (auto it = nodes.rbegin(); it != nodes.rend(); ++it) {
        if (isChecked.count(*it) != 0) {
            continue;
        }
        std::vector<int64> children = childNodeHandles(findGraphicsObject(*it, false));
        if (!children.empty() && std::all_of(children.begin(), children.end(), [&](int64 child) {
                return isChecked.count(child) != 0;
            })) {
            isChecked.insert(*it);
            checked.push_back(*it);
        }
    }
    checkedProperty->data(checked);
}
//=============================================================================
void
GOUITree::renameNode(GraphicsObject* node, const std::wstring& text)
{
    auto* treeNode = dynamic_cast<GOUITreeNode*>(node);
    if (treeNode == nullptr || treeNode->getOwningTree() != this
        || !stringCheck(GO_EDITABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        return;
    }
    const std::wstring previous = node->findStringProperty(GO_TEXT_PROPERTY_NAME_STR);
    if (previous == text) {
        return;
    }
    GOGenericProperty* textProperty = node->findProperty(GO_TEXT_PROPERTY_NAME_STR);
    textProperty->set(ArrayOf::characterArray(text));
    textProperty->setModified(true);
    ArrayOfVector fieldValues;
    fieldValues << graphicsObjectHandle(findGraphicsObjectHandle(node));
    fieldValues << ArrayOf::characterArray(text);
    fieldValues << ArrayOf::characterArray(previous);
    emitCallbackEvent(GO_NODE_TEXT_CHANGED_FCN_PROPERTY_NAME_STR, L"NodeTextChangedData",
        L"NodeTextChanged", { L"Node", L"Text", L"PreviousText" }, fieldValues);
}
//=============================================================================
void
GOUITree::setNodeChecked(GraphicsObject* node, bool checked)
{
    auto* checkedProperty = dynamic_cast<GOGObjectsProperty*>(
        findProperty(GO_CHECKED_NODES_PROPERTY_NAME_STR, false));
    auto* treeNode = dynamic_cast<GOUITreeNode*>(node);
    if (checkedProperty == nullptr || treeNode == nullptr || treeNode->getOwningTree() != this) {
        return;
    }
    const int64 nodeHandle = findGraphicsObjectHandle(node);
    const std::vector<int64> previous = checkedProperty->data();
    std::vector<int64> next = previous;
    if (checked) {
        if (std::find(next.begin(), next.end(), nodeHandle) == next.end()) {
            next.push_back(nodeHandle);
        }
    } else {
        std::unordered_set<int64> removed;
        std::vector<int64> branch = { nodeHandle };
        collectNodeHandles(node, branch);
        removed.insert(branch.begin(), branch.end());
        GraphicsObject* current = node;
        while (current != nullptr && current != this) {
            auto* parentProperty = dynamic_cast<GOGObjectsProperty*>(
                current->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
            if (parentProperty == nullptr || parentProperty->data().empty()) {
                break;
            }
            removed.insert(parentProperty->data()[0]);
            current = findGraphicsObject(parentProperty->data()[0], false);
        }
        next.erase(std::remove_if(next.begin(), next.end(),
                       [&](int64 handle) { return removed.count(handle) != 0; }),
            next.end());
    }
    checkedProperty->data(next);
    normalizeCheckedNodes(false);
    const std::vector<int64> now = checkedProperty->data();
    if (now == previous) {
        return;
    }
    syncExpandedState();
    ArrayOfVector fieldValues;
    fieldValues.push_back(nodeHandlesArray(now));
    fieldValues.push_back(nodeHandlesArray(previous));
    fieldValues.push_back(nodeHandlesArray(leafNodeHandles(now)));
    fieldValues.push_back(nodeHandlesArray(leafNodeHandles(previous)));
    emitCallbackEvent(GO_CHECKED_NODES_CHANGED_FCN_PROPERTY_NAME_STR, L"CheckedNodesChangedData",
        L"CheckedNodesChanged",
        { L"CheckedNodes", L"PreviousCheckedNodes", L"LeafCheckedNodes",
            L"PreviousLeafCheckedNodes" },
        fieldValues);
}
//=============================================================================
void
GOUITree::rebuildTree()
{
    if (checkboxStyle) {
        normalizeCheckedNodes(false);
    }
    if (binding && binding->exists()) {
        binding->applyState(true);
    }
}
//=============================================================================
void
GOUITree::syncExpandedState()
{
    if (binding && binding->exists()) {
        pendingExpandSync = true;
        binding->applyState(false);
        pendingExpandSync = false;
    }
    GOFigure* fig = getParentFigure();
    if (fig) {
        fig->setRenderingStateInvalid(true);
        if (!fig->isDrawLater()) {
            fig->repaint();
        }
    }
}
//=============================================================================
static std::vector<int64>
childNodeHandles(GraphicsObject* parent)
{
    std::vector<int64> children;
    if (parent == nullptr) {
        return children;
    }
    auto* childrenProperty = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (childrenProperty == nullptr) {
        return children;
    }
    for (int64 handle : childrenProperty->data()) {
        if (!isDeletedGraphicsObject(handle)
            && dynamic_cast<GOUITreeNode*>(findGraphicsObject(handle, false)) != nullptr) {
            children.push_back(handle);
        }
    }
    return children;
}
//=============================================================================
// the nodes under parent, each one before its children
static void
collectNodeHandles(GraphicsObject* parent, std::vector<int64>& nodes)
{
    for (int64 child : childNodeHandles(parent)) {
        nodes.push_back(child);
        collectNodeHandles(findGraphicsObject(child, false), nodes);
    }
}
//=============================================================================
static ArrayOf
nodeHandlesArray(const std::vector<int64>& handles)
{
    GOGObjectsProperty property;
    property.data(handles);
    return property.get();
}
//=============================================================================
static std::vector<int64>
leafNodeHandles(const std::vector<int64>& handles)
{
    std::vector<int64> leaves;
    for (int64 handle : handles) {
        if (childNodeHandles(findGraphicsObject(handle, false)).empty()) {
            leaves.push_back(handle);
        }
    }
    return leaves;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
