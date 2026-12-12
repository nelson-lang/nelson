//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define FMT_HEADER_ONLY
#include <atomic>
#include <cmath>
#include <limits>
#include <algorithm>
#include <cwctype>
#include <unordered_set>
#include <fmt/format.h>
#include <fmt/xchar.h>
#include "GOHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "GOList.hpp"
#include "GOFiguresManager.hpp"
#include "GORoot.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "StringHelpers.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorBar.hpp"
#include "GOBubbleLegend.hpp"
#include "GOLegend.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOAxis.hpp"
#include "GOUIContainer.h"
#include "GOUIControl.h"
#include "GOFontUnitsProperty.hpp"
#include "GOUITree.h"
#include "GOUITreeNode.h"
#include "GODefaultContextMenu.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static wstringVector
numbersAsText(const ArrayOf& value);
//=============================================================================
static GOList<GraphicsObject*> objectset;
// Figures made by uifigure or by a ui component without parent.
static std::unordered_set<GOFigure*> uiFigures;
//=============================================================================
static bool
isCharacterMatrix(const ArrayOf& arg);
//=============================================================================
static wstringVector
characterMatrixRows(const ArrayOf& arg);
//=============================================================================
static int64
decorationPeerHandle(GraphicsObject* object);
//=============================================================================
// Legend and colorbar FontSize relative to the peer axes FontSize.
constexpr double DECORATION_FONT_SIZE_RATIO = 0.9;
//=============================================================================
static void
clearAxesToolbarReference(GraphicsObject* object, int64 handle)
{
    if (!object || !object->isType(GO_PROPERTY_VALUE_AXES_TOOLBAR_STR)) {
        return;
    }
    GOGObjectsProperty* parent = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    if (!parent || parent->data().empty()) {
        return;
    }
    int64 parentHandle = parent->data()[0];
    if (parentHandle < HANDLE_OFFSET_OBJECT) {
        return;
    }
    GraphicsObject* parentObject = findGraphicsObject(parentHandle, false);
    if (!parentObject || !parentObject->isType(GO_PROPERTY_VALUE_AXES_STR)) {
        return;
    }
    GOGObjectsProperty* toolbar = static_cast<GOGObjectsProperty*>(
        parentObject->findProperty(GO_TOOLBAR_PROPERTY_NAME_STR, false));
    if (!toolbar || toolbar->data().empty() || toolbar->data()[0] != handle) {
        return;
    }
    toolbar->data({});
}
//=============================================================================
static void
deleteDecorationsForPeer(int64 peerHandle, GraphicsObject* peer)
{
    std::vector<GraphicsObject*> holders;
    for (int64 figureHandle : getFigureGraphicsObjects()) {
        holders.push_back(findGOFigure(figureHandle));
    }
    int64 holderHandle = HANDLE_UNASSIGNED_OBJECT;
    holders.push_back(axesDecorationHolder(peer, holderHandle));
    for (GraphicsObject* holder : holders) {
        GOGObjectsProperty* children = holder
            ? static_cast<GOGObjectsProperty*>(
                  holder->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false))
            : nullptr;
        if (!children) {
            continue;
        }
        std::vector<int64> childHandles(children->data());
        for (int64 child : childHandles) {
            if (decorationPeerHandle(findGraphicsObject(child, false)) == peerHandle) {
                deleteGraphicsObject(child, false, true);
            }
        }
    }
}
//=============================================================================
static void
restoreColorBarPeerPosition(GraphicsObject* object)
{
    GOColorBar* colorBar = dynamic_cast<GOColorBar*>(object);
    if (colorBar) {
        colorBar->restorePeerAxesPosition();
    }
}
//=============================================================================
static void
restoreLegendPeerPosition(GraphicsObject* object)
{
    GOLegend* legend = dynamic_cast<GOLegend*>(object);
    if (legend) {
        legend->restorePeerAxesPosition();
    }
    GOBubbleLegend* bubbleLegend = dynamic_cast<GOBubbleLegend*>(object);
    if (bubbleLegend) {
        bubbleLegend->restorePeerAxesPosition();
    }
}
//=============================================================================
static void
clearLegendPeerReference(GraphicsObject* object)
{
    GOLegend* legend = dynamic_cast<GOLegend*>(object);
    if (!legend) {
        return;
    }
    int64 peerHandle = legend->getPeerAxesHandle();
    if (peerHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(peerHandle)) {
        return;
    }
    GraphicsObject* peer = findGraphicsObject(peerHandle, false);
    if (!peer) {
        return;
    }
    GOGObjectsProperty* legendProperty
        = static_cast<GOGObjectsProperty*>(peer->findProperty(GO_LEGEND_PROPERTY_NAME_STR, false));
    if (legendProperty) {
        legendProperty->data({});
    }
}
//=============================================================================
static void
clearColorBarPeerReference(GraphicsObject* object, int64 handle)
{
    GOColorBar* colorBar = dynamic_cast<GOColorBar*>(object);
    if (!colorBar) {
        return;
    }
    int64 peerHandle = colorBar->getPeerAxesHandle();
    if (peerHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(peerHandle)) {
        return;
    }
    GraphicsObject* peer = findGraphicsObject(peerHandle, false);
    GOGObjectsProperty* colorBarProperty = peer
        ? dynamic_cast<GOGObjectsProperty*>(
              peer->findProperty(GO_COLORBAR_PROPERTY_NAME_STR, false))
        : nullptr;
    if (colorBarProperty && colorBarProperty->data().size() == 1
        && colorBarProperty->data()[0] == handle) {
        colorBarProperty->data({});
    }
}
//=============================================================================
void
clearFigureCurrentReferences(int64 handle)
{
    std::vector<int64> figures = getFigureGraphicsObjects();
    for (int64 figureHandle : figures) {
        GOFigure* figure = findGOFigure(figureHandle);
        if (!figure) {
            continue;
        }
        for (const auto& propertyName :
            { GO_CURRENT_OBJECT_PROPERTY_NAME_STR, GO_CURRENT_AXES_PROPERTY_NAME_STR }) {
            GOGObjectsProperty* property
                = static_cast<GOGObjectsProperty*>(figure->findProperty(propertyName, false));
            if (property && !property->data().empty() && property->data()[0] == handle) {
                property->data({});
            }
        }
    }
}
//=============================================================================
static void
clearParentInternalObjectReference(GraphicsObject* object, int64 handle)
{
    if (!object) {
        return;
    }
    GOGObjectsProperty* parent = static_cast<GOGObjectsProperty*>(
        object->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    if (!parent || parent->data().empty()) {
        return;
    }
    int64 parentHandle = parent->data()[0];
    GraphicsObject* parentObject = nullptr;
    if (parentHandle >= HANDLE_OFFSET_OBJECT) {
        parentObject = findGraphicsObject(parentHandle, false);
    } else if (parentHandle >= 0) {
        parentObject = static_cast<GraphicsObject*>(findGOFigure(parentHandle));
    }
    if (!parentObject) {
        return;
    }
    for (const auto& propertyName :
        { GO_TITLE_PROPERTY_NAME_STR, GO_SUBTITLE_PROPERTY_NAME_STR, GO_X_LABEL_PROPERTY_NAME_STR,
            GO_Y_LABEL_PROPERTY_NAME_STR, GO_Z_LABEL_PROPERTY_NAME_STR, GO_LABEL_PROPERTY_NAME_STR,
            GO_LAYOUT_PROPERTY_NAME_STR, GO_X_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR,
            GO_Y_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR,
            GO_Y_SECONDARY_LABEL_SECONDARY_INTERNAL_PROPERTY_NAME_STR,
            GO_Z_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR }) {
        GOGObjectsProperty* property
            = dynamic_cast<GOGObjectsProperty*>(parentObject->findProperty(propertyName, false));
        if (property && !property->data().empty() && property->data()[0] == handle) {
            property->data({});
        }
    }
}
//=============================================================================
bool
isDeletedGraphicsObject(int64 handle)
{
    if (isUnassignedGraphicsObject(handle)) {
        return true;
    }
    if (handle == HANDLE_ROOT_OBJECT) {
        return false;
    }
    if (handle >= HANDLE_OFFSET_OBJECT) {
        return (findGraphicsObject(handle, false) == nullptr);
    }
    return (getFigure(handle) == nullptr);
}
//=============================================================================
bool
isUnassignedGraphicsObject(int64 handle)
{
    return handle == HANDLE_UNASSIGNED_OBJECT;
}
//=============================================================================
void
freeGraphicsObject(int64 handle)
{
    forgetGraphicsAppData(handle);
    objectset.deleteGO(handle - HANDLE_OFFSET_OBJECT);
}
//=============================================================================
std::map<nelson_handle, std::map<std::wstring, ArrayOf>>&
graphicsAppDataStore()
{
    static std::map<nelson_handle, std::map<std::wstring, ArrayOf>> store;
    return store;
}
//=============================================================================
void
forgetGraphicsAppData(int64 handle)
{
    graphicsAppDataStore().erase(static_cast<nelson_handle>(handle));
}
//=============================================================================
void
checkIdValidity(int64 id)
{
    bool isValidId = (id >= 0 && id < (int64)std::numeric_limits<int>::max());
    if (!isValidId) {
        Error("Nelson:figure:invalidId", "Invalid figure id.");
    }
}
//=============================================================================
ArrayOf
uniformizeStringVector(const ArrayOf& arg, wstringVector& asWideStringVector, bool pipeDelimited)
{
    if (arg.isRowVectorCharacterArray()) {
        std::wstring str = arg.asWideString();
        if (pipeDelimited && StringHelpers::contains(str, L"|")) {
            Tokenize(str, asWideStringVector, L"|");
        } else {
            asWideStringVector.push_back(str);
        }
    } else if (isCharacterMatrix(arg)) {
        asWideStringVector = characterMatrixRows(arg);
    } else if (arg.isStringArray() || arg.isCellArrayOfCharacterVectors()) {
        asWideStringVector = arg.asWideStringVector();
    } else if (arg.isNumeric() && !arg.isEmpty() && !arg.isSparse()) {
        asWideStringVector = numbersAsText(arg);
    } else if (arg.isEmpty()) {
        // Accept any empty value (e.g. []) as an empty string: xlabel([]) / set(h,'String',[])
        // clears the text. A restricted string-vector property still rejects "" afterwards if not
        // allowed.
        asWideStringVector.push_back(L"");
    } else {
        Error(L"Nelson:graphics:invalidDelimitedString",
            L"The value must be a '|' delimited character vector, character matrix, string array, "
            L"or cell array of character vectors.");
    }
    Dimensions dims(asWideStringVector.size(), 1);
    ArrayOf* elements
        = (ArrayOf*)ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, asWideStringVector.size());
    ArrayOf res(NLS_CELL_ARRAY, dims, elements);
    for (indexType k = 0; k < dims.elementCount(); k++) {
        elements[k] = ArrayOf::characterArray(asWideStringVector[k]);
    }
    return res;
}
//=============================================================================
void
Tokenize(const std::wstring& str, std::vector<std::wstring>& tokens, const std::wstring& delimiters)
{
    std::wstring::size_type lastPos = str.find_first_not_of(delimiters, 0);
    std::wstring::size_type pos = str.find_first_of(delimiters, lastPos);

    while (std::wstring::npos != pos || std::wstring::npos != lastPos) {
        tokens.push_back(str.substr(lastPos, pos - lastPos));
        lastPos = str.find_first_not_of(delimiters, pos);
        pos = str.find_first_of(delimiters, lastPos);
    }
}
//=============================================================================
void
validateGO(int64 handle)
{
    if (handle == 0 || isUnassignedGraphicsObject(handle)) {
        return;
    }
    if (handle >= HANDLE_OFFSET_OBJECT) {
        findGraphicsObject(handle);
    } else {
        findGOFigure(handle);
    }
}
//=============================================================================
GraphicsObject*
graphicsObjectFromHandle(int64 handle, bool throwError)
{
    if (isUnassignedGraphicsObject(handle)) {
        if (throwError) {
            Error(L"Nelson:graphics:invalidHandle", L"Invalid handle.");
        }
        return nullptr;
    }
    GraphicsObject* fp = nullptr;
    if (handle == HANDLE_ROOT_OBJECT) {
        fp = getGraphicsRootObject();
        fp->updateState();
    } else if (handle >= HANDLE_OFFSET_OBJECT) {
        fp = findGraphicsObject(handle, throwError);
    } else {
        fp = static_cast<GraphicsObject*>(findGOFigure(handle));
    }
    if (!fp && throwError) {
        Error(L"Nelson:graphics:invalidHandle", L"Invalid handle.");
    }
    return fp;
}
//=============================================================================
ArrayOf
graphicsObjectHandle(int64 handle, bool throwError)
{
    GraphicsObject* object = graphicsObjectFromHandle(handle, throwError);
    if (!object) {
        return ArrayOf::graphicsObject(handle);
    }
    return ArrayOf::graphicsObject(handle, object->getClassName());
}
//=============================================================================
static LinkedPropertiesNotifier linkedPropertiesNotifier = nullptr;
//=============================================================================
void
setLinkedPropertiesNotifier(LinkedPropertiesNotifier notifier)
{
    linkedPropertiesNotifier = notifier;
}
//=============================================================================
void
notifyLinkedPropertiesSet(int64 handle, const std::vector<std::wstring>& names)
{
    if (linkedPropertiesNotifier != nullptr) {
        linkedPropertiesNotifier(handle, names);
    }
}
//=============================================================================
static LinkedLimitsQuery linkedLimitsQuery = nullptr;
//=============================================================================
void
setLinkedLimitsQuery(LinkedLimitsQuery query)
{
    linkedLimitsQuery = query;
}
//=============================================================================
LinkedLimits
linkedLimitsOf(int64 handle)
{
    return linkedLimitsQuery != nullptr ? linkedLimitsQuery(handle) : LinkedLimits();
}
//=============================================================================
ArrayOf
graphicsObjectVector(const std::vector<int64>& handles)
{
    if (handles.size() == 1) {
        return graphicsObjectHandle(handles[0], false);
    }
    std::vector<go_handle> goHandles;
    goHandles.reserve(handles.size());
    std::string className;
    bool homogeneousClass = !handles.empty();
    for (size_t k = 0; k < handles.size(); ++k) {
        goHandles.push_back(static_cast<go_handle>(handles[k]));
        GraphicsObject* object = graphicsObjectFromHandle(handles[k], false);
        std::string currentClassName = object ? object->getClassName() : std::string();
        if (currentClassName.empty()) {
            homogeneousClass = false;
        } else if (k == 0) {
            className = currentClassName;
        } else if (currentClassName != className) {
            homogeneousClass = false;
        }
    }
    return ArrayOf::graphicsObject(
        goHandles, Dimensions(handles.size(), 1), homogeneousClass ? className : std::string());
}
//=============================================================================
bool
stacksChildren(GraphicsObject* object)
{
    if (!object) {
        return false;
    }
    // Only the container types below are reordered. Other objects keep the stored handle order:
    // tab groups, trees and grid layouts follow insertion order, menus are already stored in the
    // reported order, and chart children fill fixed roles that the chart reads back by position.
    return object->isType(GO_PROPERTY_VALUE_ROOT_STR)
        || object->isType(GO_PROPERTY_VALUE_FIGURE_STR)
        || object->isType(GO_PROPERTY_VALUE_AXES_STR)
        || object->isType(GO_PROPERTY_VALUE_POLAR_AXES_STR)
        || object->isType(GO_PROPERTY_VALUE_HGGROUP_STR)
        || object->isType(GO_PROPERTY_VALUE_HGTRANSFORM_STR)
        || object->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR)
        || object->isType(GO_PROPERTY_VALUE_UIPANEL_STR)
        || object->isType(GO_PROPERTY_VALUE_UITAB_STR)
        || object->isType(GO_PROPERTY_VALUE_UIBUTTONGROUP_STR);
}
//=============================================================================
bool
isHostedChart(GraphicsObject* object)
{
    return object
        && (object->isType(GO_PROPERTY_VALUE_HEATMAP_STR)
            || object->isType(GO_PROPERTY_VALUE_PARALLEL_PLOT_STR));
}
//=============================================================================
int64
chartOfHostAxes(int64 axesHandle)
{
    if (axesHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(axesHandle)) {
        return -1;
    }
    GraphicsObject* axis = findGraphicsObject(axesHandle, false);
    if (!axis || !axis->isType(GO_PROPERTY_VALUE_AXES_STR)) {
        return -1;
    }
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return -1;
    }
    for (int64 childHandle : children->data()) {
        if (isHostedChart(findGraphicsObject(childHandle, false))) {
            return childHandle;
        }
    }
    return -1;
}
//=============================================================================
std::vector<int64>
chartOwnedHandles(GraphicsObject* chart)
{
    std::vector<int64> owned;
    if (!isHostedChart(chart)) {
        return owned;
    }
    GOAxis* host = chart->getParentAxis();
    if (!host) {
        return owned;
    }
    // The drawing code records the colorbar or the legend it created in the chart state.
    const std::string decoration
        = chart->isType(GO_PROPERTY_VALUE_HEATMAP_STR) ? "Colorbar" : "Legend";
    GOGenericProperty* userData = chart->findProperty(GO_USER_DATA_PROPERTY_NAME_STR, false);
    if (userData) {
        ArrayOf state = userData->get();
        if (state.isStruct() && state.isScalar() && state.isField(decoration)) {
            ArrayOf value = state.field(decoration);
            if (value.isGraphicsObject() && value.isScalar()) {
                const int64 handle = *static_cast<const int64*>(value.dataPointer());
                if (handle >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(handle)) {
                    owned.push_back(handle);
                }
            }
        }
    }
    owned.push_back(findGraphicsObjectHandle(host));
    return owned;
}
//=============================================================================
GraphicsObject*
targetedChart(const ArrayOfVector& argIn)
{
    if (!argIn.empty() && argIn[0].isGraphicsObject()) {
        if (!argIn[0].isScalar()) {
            return nullptr;
        }
        const int64 handle = *static_cast<const int64*>(argIn[0].dataPointer());
        if (handle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(handle)) {
            return nullptr;
        }
        GraphicsObject* object = findGraphicsObject(handle, false);
        return isHostedChart(object) ? object : nullptr;
    }
    if (getCurrentFigure() == -1) {
        return nullptr;
    }
    GOFigure* fig = getCurrentGOFigure();
    if (!fig) {
        return nullptr;
    }
    const int64 chart = chartOfHostAxes(fig->findGoProperty(GO_CURRENT_AXES_PROPERTY_NAME_STR));
    return chart == -1 ? nullptr : findGraphicsObject(chart, false);
}
//=============================================================================
std::vector<int64>
presentCharts(const std::vector<int64>& handles)
{
    std::vector<int64> charts(handles.size(), -1);
    std::unordered_set<int64> hidden;
    bool anyChart = false;
    for (size_t k = 0; k < handles.size(); ++k) {
        charts[k] = chartOfHostAxes(handles[k]);
        if (charts[k] == -1) {
            continue;
        }
        anyChart = true;
        for (int64 owned : chartOwnedHandles(findGraphicsObject(charts[k], false))) {
            if (owned != handles[k]) {
                hidden.insert(owned);
            }
        }
    }
    if (!anyChart) {
        return handles;
    }
    std::vector<int64> presented;
    presented.reserve(handles.size());
    for (size_t k = 0; k < handles.size(); ++k) {
        if (charts[k] != -1) {
            presented.push_back(charts[k]);
        } else if (hidden.find(handles[k]) == hidden.end()) {
            presented.push_back(handles[k]);
        }
    }
    return presented;
}
//=============================================================================
std::vector<int64>
reportedChildren(GraphicsObject* object)
{
    if (!object) {
        return {};
    }
    if (object->isType(GO_PROPERTY_VALUE_ROOT_STR)) {
        // Root.Children is already visibility-filtered; enumeration needs all figures.
        std::vector<int64> handles = getFigureGraphicsObjects();
        std::reverse(handles.begin(), handles.end());
        return handles;
    }
    if (object->isType(GO_PROPERTY_VALUE_SCATTER_HISTOGRAM_STR)
        || object->isType(GO_PROPERTY_VALUE_STACKED_LINE_CHART_STR)
        || object->isType(GO_PROPERTY_VALUE_BUBBLE_CLOUD_STR)
        || object->isType(GO_PROPERTY_VALUE_HEATMAP_STR)
        || object->isType(GO_PROPERTY_VALUE_PARALLEL_PLOT_STR)) {
        return {};
    }
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return {};
    }
    std::vector<int64> handles = presentCharts(children->data());
    if (stacksChildren(object)) {
        std::reverse(handles.begin(), handles.end());
    }
    return handles;
}
//=============================================================================
bool
isVisibleGraphicsHandle(int64 handle)
{
    GraphicsObject* fp = graphicsObjectFromHandle(handle, false);
    if (!fp) {
        return false;
    }
    GOGenericProperty* hp = fp->findProperty(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, false);
    if (!hp) {
        return true;
    }
    return StringHelpers::iequals(hp->get().asWideString(), GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
void
setCurrentObject(int64 handle)
{
    if (isUnassignedGraphicsObject(handle) || isDeletedGraphicsObject(handle)) {
        return;
    }
    GraphicsObject* fp = graphicsObjectFromHandle(handle, false);
    GOFigure* fig = nullptr;
    if (!fp) {
        return;
    }
    if (fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)) {
        fig = static_cast<GOFigure*>(fp);
    } else {
        fig = fp->getParentFigure();
        if (!fig) {
            fig = getCurrentGOFigure();
        }
    }
    if (fig) {
        fig->setGoProperty(GO_CURRENT_OBJECT_PROPERTY_NAME_STR, handle);
    }
}
//=============================================================================
bool
deleteGraphicsObject(int64 handle, bool repaintParentFigure, bool removeRefInParent)
{
    GraphicsObject* gp = findGraphicsObject(handle, false);
    if (!gp) {
        return false;
    }

    GOOnOffProperty* goOnOff
        = (GOOnOffProperty*)gp->findProperty(GO_BEING_DELETED_PROPERTY_NAME_STR, false);
    if (goOnOff) {
        goOnOff->data(GO_PROPERTY_VALUE_ON_STR);
    }
    GOCallbackProperty* goCallback
        = (GOCallbackProperty*)gp->findProperty(GO_DELETE_FCN_PROPERTY_NAME_STR, false);
    if (goCallback) {
        goCallback->executeNow(gp, L"EventData", L"ObjectBeingDestroyed");
    }

    // the default menu of a legend or a colorbar has no parent: it goes with them
    auto* defaultMenu = dynamic_cast<GODefaultContextMenuProperty*>(
        gp->findProperty(GO_CONTEXT_MENU_PROPERTY_NAME_STR, false));
    if (defaultMenu && defaultMenu->ownedMenu() >= 0) {
        deleteGraphicsObject(defaultMenu->ownedMenu(), false, false);
    }

    GOGObjectsProperty* hp = (GOGObjectsProperty*)gp->findProperty(GO_CHILDREN_PROPERTY_NAME_STR);
    if (hp) {
        std::vector<int64> children(hp->data());
        if (!children.empty()) {
            for (auto c : children) {
                deleteGraphicsObject(c, false, true);
            }
            children.clear();
            hp->data(children);
        }
    }

    if (removeRefInParent) {
        // A removed child may have driven the automatic limits; the owning axes refreshes lazily.
        GOAxis* owner = gp->getParentAxis();
        if (owner && owner != gp) {
            owner->markStateDirty();
        }
        GOGObjectsProperty* gop
            = (GOGObjectsProperty*)gp->findProperty(GO_PARENT_PROPERTY_NAME_STR);
        if (gop) {
            std::vector<int64> parentHandles(gop->data());
            if (!parentHandles.empty()) {
                for (auto h : parentHandles) {
                    GraphicsObject* gh = nullptr;
                    if (h >= HANDLE_OFFSET_OBJECT) {
                        gh = findGraphicsObject(h, false);
                    } else if (h >= 0) {
                        gh = static_cast<GraphicsObject*>(findGOFigure(h));
                    }
                    if (gh) {
                        hp = (GOGObjectsProperty*)gh->findProperty(GO_CHILDREN_PROPERTY_NAME_STR);
                        if (hp) {
                            std::vector<int64> childrenParent(hp->data());
                            std::vector<int64> filtered;
                            filtered.reserve(childrenParent.size());
                            for (auto c : childrenParent) {
                                if (c != handle) {
                                    filtered.push_back(c);
                                }
                            }
                            hp->data(filtered);
                        }
                    }
                }
            }
        }
    }
    clearAxesToolbarReference(gp, handle);
    restoreColorBarPeerPosition(gp);
    restoreLegendPeerPosition(gp);
    clearLegendPeerReference(gp);
    clearColorBarPeerReference(gp, handle);
    clearParentInternalObjectReference(gp, handle);
    if (auto* treeNode = dynamic_cast<GOUITreeNode*>(gp)) {
        // a deleted node leaves the CheckedNodes of its tree
        GOUITree* tree = treeNode->getOwningTree();
        auto* checked = tree ? dynamic_cast<GOGObjectsProperty*>(
                                   tree->findProperty(GO_CHECKED_NODES_PROPERTY_NAME_STR, false))
                             : nullptr;
        if (checked != nullptr) {
            std::vector<int64> kept(checked->data());
            kept.erase(std::remove(kept.begin(), kept.end(), handle), kept.end());
            checked->data(kept);
        }
    }
    if (gp->isType(GO_PROPERTY_VALUE_AXES_STR) || gp->isType(GO_PROPERTY_VALUE_POLAR_AXES_STR)) {
        deleteDecorationsForPeer(handle, gp);
    }
    clearFigureCurrentReferences(handle);
    freeGraphicsObject(handle);
    if (repaintParentFigure) {
        GOFigure* parentFigure = nullptr;
        if (!gp->isType(GO_PROPERTY_VALUE_FIGURE_STR) && !gp->isType(GO_PROPERTY_VALUE_ROOT_STR)) {
            parentFigure = gp->getParentFigure();
        }
        if (parentFigure) {
            if (!parentFigure->isDrawLater()) {
                parentFigure->repaint();
            }
        }
    }
    delete gp;
    return true;
}
//=============================================================================
GraphicsObject*
findGraphicsObject(int64 handle, bool throwError)
{
    return objectset.findGO(handle - HANDLE_OFFSET_OBJECT, throwError);
}
//=============================================================================
bool
highlightsSelection(GraphicsObject* object)
{
    if (!object) {
        return true;
    }
    auto* property = static_cast<GOStringProperty*>(
        object->findProperty(GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, false));
    return !property || !property->isEqual(GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
// GOPolarAxes derives from GOAxis; a tiled layout can hold other tiled layouts. A chart
// that draws its own axes (stackedplot, piechart, donutchart, scatterhistogram,
// bubblecloud) counts as an axes, and so does an annotation, even hidden (reference).
static bool
holdsAxes(GraphicsObject* parent, int depth)
{
    if (parent == nullptr || depth > 16) {
        return false;
    }
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return false;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (dynamic_cast<GOAxis*>(child) != nullptr) {
            return true;
        }
        if (child
            && (child->isType(GO_PROPERTY_VALUE_STACKED_LINE_CHART_STR)
                || child->isType(GO_PROPERTY_VALUE_PIE_CHART_STR)
                || child->isType(GO_PROPERTY_VALUE_DONUT_CHART_STR)
                || child->isType(GO_PROPERTY_VALUE_SCATTER_HISTOGRAM_STR)
                || child->isType(GO_PROPERTY_VALUE_BUBBLE_CLOUD_STR))) {
            return true;
        }
        if (child
            && (child->isType(GO_PROPERTY_VALUE_LINE_SHAPE_STR)
                || child->isType(GO_PROPERTY_VALUE_ARROW_SHAPE_STR)
                || child->isType(GO_PROPERTY_VALUE_DOUBLEARROW_SHAPE_STR)
                || child->isType(GO_PROPERTY_VALUE_TEXTARROW_SHAPE_STR)
                || child->isType(GO_PROPERTY_VALUE_RECTANGLE_SHAPE_STR)
                || child->isType(GO_PROPERTY_VALUE_ELLIPSE_SHAPE_STR)
                || child->isType(GO_PROPERTY_VALUE_TEXTBOX_SHAPE_STR))) {
            return true;
        }
        if (child && child->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR)
            && holdsAxes(child, depth + 1)) {
            return true;
        }
    }
    return false;
}
//=============================================================================
// A uicontrol or a UI component among the children of the figure, unless hidden.
static bool
showsUIComponent(GOFigure* figure)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        figure->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return false;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr) {
            continue;
        }
        const bool isComponent = child->isType(GO_PROPERTY_VALUE_UICONTROL_STR)
            || dynamic_cast<GOUIComponent*>(child) != nullptr;
        if (isComponent
            && !child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            return true;
        }
    }
    return false;
}
//=============================================================================
bool
figureFrameAtDeviceResolution(GOFigure* figure)
{
    return figure != nullptr && holdsAxes(figure, 0) && !showsUIComponent(figure);
}
//=============================================================================
bool
legendIconHidden(GraphicsObject* object)
{
    if (!object) {
        return false;
    }
    // Peek at the stored decorator handles without materializing them: an untouched chain is
    // empty and means the default ('on'), so the object stays legendable.
    auto* annotation = dynamic_cast<GOGObjectsProperty*>(
        object->findProperty(GO_ANNOTATION_PROPERTY_NAME_STR, false));
    if (!annotation || annotation->data().empty()) {
        return false;
    }
    GraphicsObject* eventData = findGraphicsObject(annotation->data()[0], false);
    auto* information = eventData ? dynamic_cast<GOGObjectsProperty*>(eventData->findProperty(
                                        GO_LEGEND_INFORMATION_PROPERTY_NAME_STR, false))
                                  : nullptr;
    if (!information || information->data().empty()) {
        return false;
    }
    GraphicsObject* entry = findGraphicsObject(information->data()[0], false);
    return entry
        && entry->stringCheck(GO_ICON_DISPLAY_STYLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
bool
isLegendableChild(GraphicsObject* object)
{
    if (!object) {
        return false;
    }
    if (object->haveProperty(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR)
        && StringHelpers::iequals(
            object->findStringProperty(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR),
            std::wstring(GO_PROPERTY_VALUE_OFF_STR))) {
        return false;
    }
    if (legendIconHidden(object)) {
        return false;
    }
    static const std::unordered_set<std::wstring> legendableTypes = {
        GO_PROPERTY_VALUE_LINE_STR,
        GO_PROPERTY_VALUE_STAIR_STR,
        GO_PROPERTY_VALUE_ANIMATED_LINE_STR,
        GO_PROPERTY_VALUE_SCATTER_STR,
        GO_PROPERTY_VALUE_COMPASS_PLOT_STR,
        GO_PROPERTY_VALUE_PATCH_STR,
        GO_PROPERTY_VALUE_SURFACE_STR,
        GO_PROPERTY_VALUE_CONTOUR_STR,
        GO_PROPERTY_VALUE_HGGROUP_STR,
        GO_PROPERTY_VALUE_HGTRANSFORM_STR,
        GO_PROPERTY_VALUE_IMAGE_STR,
        GO_PROPERTY_VALUE_BAR_STR,
        GO_PROPERTY_VALUE_HISTOGRAM_STR,
        GO_PROPERTY_VALUE_AREA_STR,
        GO_PROPERTY_VALUE_BUBBLE_CHART_STR,
        GO_PROPERTY_VALUE_RAIN_CLOUD_PLOT_STR,
        GO_PROPERTY_VALUE_ERRORBAR_STR,
        GO_PROPERTY_VALUE_QUIVER_STR,
        GO_PROPERTY_VALUE_STEM_STR,
        GO_PROPERTY_VALUE_CONSTANTREGION_STR,
        GO_PROPERTY_VALUE_POLARREGION_STR,
        // function plots (fplot, fplot3, fimplicit, fcontour, fsurf, fimplicit3)
        GO_PROPERTY_VALUE_FUNCTION_LINE_STR,
        GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_LINE_STR,
        GO_PROPERTY_VALUE_IMPLICIT_FUNCTION_LINE_STR,
        GO_PROPERTY_VALUE_FUNCTION_CONTOUR_STR,
        GO_PROPERTY_VALUE_FUNCTION_SURFACE_STR,
        GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR,
        GO_PROPERTY_VALUE_IMPLICIT_FUNCTION_SURFACE_STR,
    };
    return legendableTypes.count(object->getType()) > 0;
}
//=============================================================================
std::wstring
takeGeneratedLegendLabel(std::set<std::wstring>& used)
{
    for (size_t index = 1;; ++index) {
        std::wstring label = L"data" + std::to_wstring(index);
        if (used.insert(label).second) {
            return label;
        }
    }
}
//=============================================================================
bool
axisDefaultInteractivityOff(GraphicsObject* axis)
{
    if (!axis) {
        return false;
    }
    // disableDefaultInteractivity sets the hidden flag.
    if (axis->findProperty(GO_DEFAULT_INTERACTIVITY_INTERNAL_PROPERTY_NAME_STR, false)
        && axis->stringCheck(
            GO_DEFAULT_INTERACTIVITY_INTERNAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return true;
    }
    // ax.Interactions = [] disables them too.
    const AxesInteractionSet interactions = axesInteractionSet(axis);
    return interactions.custom && interactions.kinds.empty();
}
//=============================================================================
bool
AxesInteractionSet::has(const std::wstring& kind) const
{
    return std::find(kinds.begin(), kinds.end(), kind) != kinds.end();
}
//=============================================================================
std::wstring
AxesInteractionSet::dimensionsOf(const std::wstring& kind) const
{
    auto it = dimensions.find(kind);
    return it == dimensions.end() ? std::wstring(L"xyz") : it->second;
}
//=============================================================================
static std::wstring
interactionText(const ArrayOf& value)
{
    ArrayOf text = value;
    if (text.isClassType() && text.classType() == "nelson.lang.OnOffSwitchState") {
        text = text.field("Name");
    }
    if (text.isRowVectorCharacterArray() || text.isScalarStringArray()) {
        return text.asWideString();
    }
    return std::wstring();
}
//=============================================================================
std::vector<std::wstring>
interactionKinds(const ArrayOf& value)
{
    std::vector<std::wstring> kinds;
    if (!value.isClassType() || value.isEmpty() || value.classType() != "AxesInteraction") {
        return kinds;
    }
    for (const ArrayOf& kind : value.fieldAsList("Kind")) {
        kinds.push_back(interactionText(kind));
    }
    return kinds;
}
//=============================================================================
AxesInteractionSet
axesInteractionSet(GraphicsObject* axis)
{
    AxesInteractionSet set;
    GOGenericProperty* property
        = axis ? axis->findProperty(GO_INTERACTIONS_PROPERTY_NAME_STR, false) : nullptr;
    if (property == nullptr) {
        return set;
    }
    // ax.Interactions set by hand turns InteractionsMode to 'manual'; 'auto' gives the
    // default set back.
    GOGenericProperty* mode = axis->findProperty(GO_INTERACTIONS_MODE_PROPERTY_NAME_STR, false);
    set.custom = mode != nullptr
        ? axis->stringCheck(GO_INTERACTIONS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR)
        : property->isModified();
    if (!set.custom) {
        return set;
    }
    const ArrayOf value = property->get();
    try {
        set.kinds = interactionKinds(value);
        if (set.kinds.size() == 1 && set.kinds[0] == L"default") {
            set.custom = false;
            set.kinds.clear();
            return set;
        }
        if (set.kinds.empty()) {
            return set;
        }
        const ArrayOfVector dimensions = value.fieldAsList("Dimensions");
        const ArrayOfVector snaps = value.fieldAsList("SnapToDataVertex");
        for (size_t k = 0; k < set.kinds.size(); ++k) {
            if (k < dimensions.size()) {
                set.dimensions[set.kinds[k]] = interactionText(dimensions[k]);
            }
            if (set.kinds[k] == L"datatip" && k < snaps.size()) {
                set.snapToDataVertex = interactionText(snaps[k]) != GO_PROPERTY_VALUE_OFF_STR;
            }
        }
    } catch (...) {
        set.kinds.clear();
    }
    return set;
}
//=============================================================================
bool
axisInteractionSupported(GraphicsObject* axis, const std::string& option)
{
    GOGenericProperty* property
        = axis ? axis->findProperty(GO_INTERACTION_OPTIONS_PROPERTY_NAME_STR, false) : nullptr;
    if (property == nullptr) {
        return true;
    }
    ArrayOf options = property->get();
    if (!options.isClassType() || !options.isScalar()) {
        return true;
    }
    try {
        ArrayOf state = options.field(option);
        if (state.isClassType() && state.classType() == "nelson.lang.OnOffSwitchState") {
            state = state.field("Name");
        }
        if (state.isRowVectorCharacterArray()) {
            return state.asWideString() != GO_PROPERTY_VALUE_OFF_STR;
        }
        if (state.isLogical() && state.isScalar()) {
            return state.asLogicalScalar();
        }
    } catch (...) {
        // a polar axes has no pan, zoom or rotate options
    }
    return true;
}
//=============================================================================
GOFigure*
findGOFigure(int64 handle)
{
    int64 id = handle;
    checkIdValidity(id);
    GOFigureHost* window = getFigure(id);
    if (window) {
        return window->hostFigure();
    }
    return nullptr;
}
//=============================================================================
GOFigureHost*
findGOWindows(int64 handle)
{
    int64 id = handle;
    checkIdValidity(id);
    return getFigure(id);
}
//=============================================================================
int64
assignGraphicsObject(GraphicsObject* hp)
{
    return (objectset.assignGO(hp) + HANDLE_OFFSET_OBJECT);
}
//=============================================================================
int64
findGraphicsObjectHandle(GraphicsObject* hp)
{
    if (!hp) {
        return -1;
    }
    int64 handle = objectset.findHandle(hp);
    if (handle != -1) {
        return handle + HANDLE_OFFSET_OBJECT;
    }
    std::map<int64, GOFigureHost*> figures = getFigureList();
    for (const auto& it : figures) {
        if (it.second && it.second->hostFigure() == hp) {
            return it.first;
        }
    }
    return -1;
}
//=============================================================================
GraphicsObject*
axesDecorationHolder(GraphicsObject* peer, int64& holderHandle)
{
    int64 parentHandle = peer ? peer->findGoProperty(GO_PARENT_PROPERTY_NAME_STR) : -1;
    GraphicsObject* parent
        = parentHandle >= HANDLE_OFFSET_OBJECT ? findGraphicsObject(parentHandle, false) : nullptr;
    // tiled layouts are skipped: the holder is what holds the outermost layout
    int guard = 0;
    while (parent && parent->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR) && guard++ < 16) {
        parentHandle = parent->findGoProperty(GO_PARENT_PROPERTY_NAME_STR);
        parent = parentHandle >= HANDLE_OFFSET_OBJECT ? findGraphicsObject(parentHandle, false)
                                                      : nullptr;
    }
    if (dynamic_cast<GOUIContainer*>(parent)) {
        holderHandle = parentHandle;
        return parent;
    }
    GOFigure* fig = peer ? peer->getParentFigure() : nullptr;
    holderHandle = fig ? findGraphicsObjectHandle(fig) : HANDLE_UNASSIGNED_OBJECT;
    return fig;
}
//=============================================================================
bool
followPeerAxesFontSize(GraphicsObject* decoration, int64 peerHandle)
{
    if (!decoration || !decoration->haveProperty(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
        return false;
    }
    // A FontSize set by the user switches to manual.
    if (decoration->hasChanged(GO_FONT_SIZE_PROPERTY_NAME_STR)
        && !decoration->hasChanged(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
        decoration->toManual(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR);
        return false;
    }
    if (!decoration->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)
        || peerHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(peerHandle)) {
        return false;
    }
    GraphicsObject* peer = findGraphicsObject(peerHandle, false);
    if (!peer || !peer->haveProperty(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        return false;
    }
    // a decoration has no FontUnits: its size is in points whatever those of the axes
    double fontSize = DECORATION_FONT_SIZE_RATIO * fontSizeInPoints(peer);
    if (!std::isfinite(fontSize) || fontSize <= 0
        || fontSize == decoration->findScalarDoubleProperty(GO_FONT_SIZE_PROPERTY_NAME_STR)) {
        return false;
    }
    decoration->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontSize);
    return true;
}
//=============================================================================
void
followAxesFontSizeInDecorations(GraphicsObject* axes)
{
    int64 holderHandle = HANDLE_UNASSIGNED_OBJECT;
    GraphicsObject* holder = axesDecorationHolder(axes, holderHandle);
    GOGObjectsProperty* children = holder ? static_cast<GOGObjectsProperty*>(holder->findProperty(
                                                GO_CHILDREN_PROPERTY_NAME_STR, false))
                                          : nullptr;
    if (!children) {
        return;
    }
    int64 axesHandle = findGraphicsObjectHandle(axes);
    for (int64 child : children->data()) {
        GraphicsObject* object = findGraphicsObject(child, false);
        if (object && decorationPeerHandle(object) == axesHandle) {
            followPeerAxesFontSize(object, axesHandle);
        }
    }
}
//=============================================================================
void
markTextFontWrittenAuto(
    GraphicsObject* text, const std::wstring& name, const std::wstring& modeName)
{
    GOGenericProperty* property = text->findProperty(name, false);
    if (property) {
        property->setModified(true);
    }
    if (!modeName.empty() && text->haveProperty(modeName)) {
        text->setRestrictedStringDefault(modeName, GO_PROPERTY_VALUE_AUTO_STR);
        text->findProperty(modeName)->setModified(true);
    }
}
//=============================================================================
void
appendChildHandle(GraphicsObject* parent, int64 childHandle)
{
    GOGObjectsProperty* children
        = static_cast<GOGObjectsProperty*>(parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    std::vector<int64> values = children->data();
    if (std::find(values.begin(), values.end(), childHandle) == values.end()) {
        values.push_back(childHandle);
        children->data(values);
    }
}
//=============================================================================
// A character matrix carries one entry per row, the way cellstr reads it. A row
// vector is not one: it keeps the '|' delimited reading.
bool
isCharacterMatrix(const ArrayOf& arg)
{
    if (!arg.isCharacterArray() || arg.isEmpty()) {
        return false;
    }
    Dimensions dims = arg.dimensions();
    return dims.is2D() && dims.rows() > 1;
}
//=============================================================================
wstringVector
characterMatrixRows(const ArrayOf& arg)
{
    Dimensions dims = arg.dimensions();
    const indexType rows = dims.rows();
    const indexType columns = dims.columns();
    const charType* ptr = static_cast<const charType*>(arg.dataPointer());
    wstringVector result;
    result.reserve(rows);
    for (indexType i = 0; i < rows; i++) {
        std::wstring line;
        line.reserve(columns);
        for (indexType j = 0; j < columns; j++) {
            line.push_back(ptr[i + j * rows]);
        }
        // The shorter rows of a character matrix are padded with blanks; cellstr
        // drops that padding and a text label must not render it either.
        while (!line.empty() && (line.back() == 0 || iswspace(line.back()))) {
            line.pop_back();
        }
        result.push_back(line);
    }
    return result;
}
//=============================================================================
int64
decorationPeerHandle(GraphicsObject* object)
{
    if (auto* colorBar = dynamic_cast<GOColorBar*>(object)) {
        return colorBar->getPeerAxesHandle();
    }
    if (auto* legend = dynamic_cast<GOLegend*>(object)) {
        return legend->getPeerAxesHandle();
    }
    if (auto* bubbleLegend = dynamic_cast<GOBubbleLegend*>(object)) {
        return bubbleLegend->getPeerAxesHandle();
    }
    return HANDLE_UNASSIGNED_OBJECT;
}
//=============================================================================
void
markUiFigure(GOFigure* fig)
{
    if (fig) {
        uiFigures.insert(fig);
    }
}
//=============================================================================
void
forgetUiFigure(GOFigure* fig)
{
    uiFigures.erase(fig);
}
//=============================================================================
bool
isUiFigure(GOFigure* fig)
{
    return fig != nullptr && uiFigures.count(fig) != 0;
}
//=============================================================================
uint64_t
nextGeometryToken()
{
    static std::atomic<uint64_t> next { 1 };
    return next.fetch_add(1, std::memory_order_relaxed);
}
//=============================================================================
void
raiseAxesAmongChildren(GraphicsObject* parent, int64 axesHandle)
{
    if (!parent) {
        return;
    }
    GOGObjectsProperty* cp
        = (GOGObjectsProperty*)parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false);
    if (!cp) {
        return;
    }
    auto isUiComponent = [](int64 handle) {
        GraphicsObject* object = findGraphicsObject(handle, false);
        return dynamic_cast<GOUIComponent*>(object) != nullptr
            || dynamic_cast<GOUIControl*>(object) != nullptr;
    };
    std::vector<int64> children(cp->data());
    children.erase(std::remove(children.begin(), children.end(), axesHandle), children.end());
    // stored bottom-to-top
    size_t position = children.size();
    while (position > 0 && isUiComponent(children[position - 1])) {
        position--;
    }
    children.insert(children.begin() + position, axesHandle);
    cp->data(children);
}
//=============================================================================
// one line per element, the real part written as %g
static wstringVector
numbersAsText(const ArrayOf& value)
{
    ArrayOf numbers(value);
    numbers.promoteType(NLS_DCOMPLEX);
    const double* parts = static_cast<const double*>(numbers.dataPointer());
    wstringVector lines;
    const indexType count = numbers.elementCount();
    lines.reserve(static_cast<size_t>(count));
    for (indexType k = 0; k < count; ++k) {
        const double real = parts[2 * k];
        if (std::isnan(real)) {
            lines.push_back(L"NaN");
        } else if (std::isinf(real)) {
            lines.push_back(real > 0 ? L"Inf" : L"-Inf");
        } else {
            lines.push_back(fmt::format(L"{:g}", real));
        }
    }
    return lines;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
