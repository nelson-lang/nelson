//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include <limits>
#include "GOBubbleCloud.hpp"
#include "GOChartDecorators.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOAutoFlatColorProperty.hpp"
#include "GOColorProperty.hpp"
#include "GORestrictedStringColorProperty.hpp"
#include "GOFigure.hpp"
#include "GOChartDecorators.hpp"
#include "GOColorProperty.hpp"
#include "GOColorVectorProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOLegend.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorProperty.hpp"
#include "GOPositionHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static int
handleIndex(const std::vector<int64>& handles, int64 handle)
{
    for (int k = 0; k < handles.size(); ++k) {
        if (handles[k] == handle) {
            return k;
        }
    }
    return -1;
}
//=============================================================================
static void
resizePixelLegendToFitTitle(GOLegend* legend)
{
    if (!legend || !legend->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR)) {
        return;
    }
    std::vector<double> position = legend->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (position.size() < 4) {
        return;
    }
    auto preferredSize = legend->preferredSizeInPixels();
    double width = std::max(position[2], std::ceil(preferredSize.first));
    double height = std::max(position[3], std::ceil(preferredSize.second));
    double right = position[0] + position[2];
    double top = position[1] + position[3];
    legend->setFourVectorDefault(
        GO_POSITION_PROPERTY_NAME_STR, right - width, top - height, width, height);
    legend->clearChanged(GO_POSITION_PROPERTY_NAME_STR);
}
//=============================================================================
static const wchar_t* EDGE_COLOR_DICT[4] = { GO_PROPERTY_VALUE_NONE_STR, GO_PROPERTY_VALUE_FLAT_STR,
    GO_PROPERTY_VALUE_COLORSPEC_STR, 0 };
//=============================================================================
GOBubbleCloud::GOBubbleCloud() : GOGroup()
{
    registerProperty(new GOVectorProperty, GO_SIZE_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_LABEL_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_GROUP_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_LEGEND_TITLE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_FACE_COLOR_PROPERTY_NAME_STR);
    registerProperty(
        new GORestrictedStringColorProperty(EDGE_COLOR_DICT), GO_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_OUTER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_INNER_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GORectanglePositionProperty, GO_POSITION_PROPERTY_NAME_STR);
    registerProperty(new GOSourceTableProperty, GO_SOURCE_TABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_SIZE_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_LABEL_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_GROUP_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_FONT_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0., std::numeric_limits<double>::infinity()),
        GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOColorVectorProperty, GO_COLOR_ORDER_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0., 1.), GO_FACE_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_LEGEND_VISIBLE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0., std::numeric_limits<double>::infinity()),
        GO_MAX_DISPLAY_BUBBLES_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty({ GO_PROPERTY_VALUE_OUTERPOSITION_STR,
                         GO_PROPERTY_VALUE_INNERPOSITION_STR }),
        GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR);
    registerProperty(new GOLayoutOptionsProperty, GO_LAYOUT_PROPERTY_NAME_STR);
    sortProperties();
    // get lists neither the interaction nor the identification properties of a chart
    for (const wchar_t* name :
        { GO_ANNOTATION_PROPERTY_NAME_STR, GO_BEING_DELETED_PROPERTY_NAME_STR,
            GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR,
            GO_CHILDREN_PROPERTY_NAME_STR, GO_CONTEXT_MENU_PROPERTY_NAME_STR,
            GO_CREATE_FCN_PROPERTY_NAME_STR, GO_DELETE_FCN_PROPERTY_NAME_STR,
            GO_DISPLAY_NAME_PROPERTY_NAME_STR, GO_HIT_TEST_PROPERTY_NAME_STR,
            GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PICKABLE_PARTS_PROPERTY_NAME_STR,
            GO_SELECTED_PROPERTY_NAME_STR, GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR,
            GO_TAG_PROPERTY_NAME_STR, GO_TYPE_PROPERTY_NAME_STR, GO_USER_DATA_PROPERTY_NAME_STR }) {
        setPropertyVisible(name, false);
    }

    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BUBBLE_CLOUD_STR);
    setVectorDoubleDefault(GO_SIZE_DATA_PROPERTY_NAME_STR, {});
    findProperty(GO_LABEL_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_GROUP_DATA_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    setStringDefault(GO_TITLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_LEGEND_TITLE_PROPERTY_NAME_STR, L"");
    setRestrictedStringColorDefault(
        GO_FACE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FLAT_STR, 0, 0, 0);
    setRestrictedStringColorDefault(GO_EDGE_COLOR_PROPERTY_NAME_STR,
        GO_PROPERTY_VALUE_COLORSPEC_STR, 0.129411764705882, 0.129411764705882, 0.129411764705882);
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, 0, 0, 1, 1);
    setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, 0.13, 0.11, 0.775, 0.815);
    findProperty(GO_SOURCE_TABLE_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_SIZE_VARIABLE_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_LABEL_VARIABLE_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    findProperty(GO_GROUP_VARIABLE_PROPERTY_NAME_STR)->set(ArrayOf::empty());
    setThreeVectorDefault(
        GO_FONT_COLOR_PROPERTY_NAME_STR, 0.129411764705882, 0.129411764705882, 0.129411764705882);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10);
    // the colors of the axes
    static_cast<GOVectorProperty*>(findProperty(GO_COLOR_ORDER_PROPERTY_NAME_STR))
        ->data({ 0.066, 0.443, 0.745, 0.866, 0.329, 0.0, 0.929, 0.694, 0.125, 0.521, 0.086, 0.819,
            0.231, 0.666, 0.196, 0.184, 0.745, 0.937, 0.819, 0.015, 0.545 });
    setScalarDoubleDefault(GO_FACE_ALPHA_PROPERTY_NAME_STR, 0.6);
    setRestrictedStringDefault(GO_LEGEND_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setScalarDoubleDefault(GO_MAX_DISPLAY_BUBBLES_PROPERTY_NAME_STR, 1000);
    setRestrictedStringDefault(
        GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR);
    clearAllChanged();
}
//=============================================================================
std::wstring
GOBubbleCloud::getType()
{
    return GO_PROPERTY_VALUE_BUBBLE_CLOUD_STR;
}
//=============================================================================
void
GOBubbleCloud::updateState()
{
    if (hasChanged(GO_EDGE_COLOR_PROPERTY_NAME_STR)) {
        syncBubbleEdgeColor();
    }
    syncChartPositionUnits(this, false);
    layoutHostedChartPosition(this, hostedAxes(), m_layoutFigureWidth, m_layoutFigureHeight);
    syncChartPositionUnits(this);
    GOGroup::updateState();
    syncLegendTitle();
}
//=============================================================================
// The bubbles are drawn in an axes child of the chart.
GraphicsObject*
GOBubbleCloud::hostedAxes()
{
    auto* children
        = static_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return nullptr;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child != nullptr && child->isType(GO_PROPERTY_VALUE_AXES_STR)) {
            return child;
        }
    }
    return nullptr;
}
//=============================================================================
// The bubbles (patches of the inner axes) take the edge color of the chart; 'flat' edges take
// the color of their group, which the drawing of the cloud gives them.
void
GOBubbleCloud::syncBubbleEdgeColor()
{
    GOGenericProperty* edge = findProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR);
    if (static_cast<GORestrictedStringColorProperty*>(edge)->isEqual(GO_PROPERTY_VALUE_FLAT_STR)) {
        return;
    }
    std::vector<GraphicsObject*> pending { this };
    while (!pending.empty()) {
        GraphicsObject* parent = pending.back();
        pending.pop_back();
        GOGObjectsProperty* childrenProperty = static_cast<GOGObjectsProperty*>(
            parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (!childrenProperty) {
            continue;
        }
        for (int64 handle : childrenProperty->data()) {
            GraphicsObject* child = findGraphicsObject(handle, false);
            if (!child) {
                continue;
            }
            if (child->getType() == GO_PROPERTY_VALUE_AXES_STR) {
                pending.push_back(child);
                continue;
            }
            if (child->getType() != GO_PROPERTY_VALUE_PATCH_STR) {
                continue;
            }
            child->findProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR)->set(edge->get());
            child->updateState();
        }
    }
}
//=============================================================================
void
GOBubbleCloud::syncLegendTitle()
{
    GOFigure* fig = getParentFigure();
    if (!fig) {
        return;
    }
    int64 cloudHandle = findGraphicsObjectHandle(this);
    GOGObjectsProperty* childrenProperty
        = static_cast<GOGObjectsProperty*>(fig->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!childrenProperty) {
        return;
    }
    std::vector<int64> children = childrenProperty->data();
    GOGObjectsProperty* chartChildrenProperty
        = static_cast<GOGObjectsProperty*>(findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    std::vector<int64> chartChildren
        = chartChildrenProperty ? chartChildrenProperty->data() : std::vector<int64>();
    int cloudIndex = handleIndex(children, cloudHandle);
    if (cloudIndex < 0) {
        return;
    }
    std::wstring legendTitle = findStringProperty(GO_LEGEND_TITLE_PROPERTY_NAME_STR);
    GOLegend* selectedLegend = nullptr;
    int64 selectedLegendHandle = 0;
    int selectedDistance = std::numeric_limits<int>::max();
    for (auto handle : children) {
        GraphicsObject* object = findGraphicsObject(handle, false);
        auto* legend = dynamic_cast<GOLegend*>(object);
        if (!legend) {
            continue;
        }
        int peerIndex = handleIndex(children, legend->getPeerAxesHandle());
        int distance = 0;
        if (peerIndex < 0) {
            if (handleIndex(chartChildren, legend->getPeerAxesHandle()) < 0) {
                continue;
            }
        } else {
            distance = std::abs(peerIndex - cloudIndex);
        }
        if (distance < selectedDistance) {
            selectedDistance = distance;
            selectedLegend = legend;
            selectedLegendHandle = handle;
        }
    }
    if (!selectedLegend) {
        return;
    }
    int64 titleHandle = selectedLegend->findGoProperty(GO_TITLE_PROPERTY_NAME_STR);
    if (titleHandle < HANDLE_OFFSET_OBJECT) {
        titleHandle = selectedLegend->createTitle(selectedLegendHandle);
    }
    GraphicsObject* title = findGraphicsObject(titleHandle, false);
    if (!title) {
        return;
    }
    title->findProperty(GO_STRING_PROPERTY_NAME_STR)->set(ArrayOf::characterArray(legendTitle));
    title->updateState();
    selectedLegend->updateState();
    resizePixelLegendToFitTitle(selectedLegend);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
