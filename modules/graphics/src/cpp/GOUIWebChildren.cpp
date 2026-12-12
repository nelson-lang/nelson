//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOUIWebChildren.hpp"
#include "GOAxis.hpp"
#include "GOFigure.hpp"
#include "GOFigureHost.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOUIComponent.h"
#include "GOUIComponentUnits.hpp"
#include "GOUIComponentWebGeometry.hpp"
#include "GOUIContainer.h"
#include "GOUIPanel.h"
#include "GOUIControl.h"
#include "GOUITab.h"
#include "GOUITabGroup.h"
#include "GOVectorProperty.hpp"
#include "GOPropertyValues.hpp"
#include "RenderWeb.hpp"
#include "SizeChangedDispatcher.hpp"
#include <nlohmann/json.hpp>
#include <algorithm>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    // Thickness of a scroll bar, in pixels.
    constexpr double scrollBarThickness = 17;
    // What a scrollable container shows of its children.
    struct ScrollView
    {
        std::vector<double> viewport; // content area {x, y, w, h} in the container frame
        double barWidth = 0; // vertical bar along the right side, 0 when none
        double barHeight = 0; // horizontal bar along the bottom, 0 when none
        // range of the location: below 1 for a grid layout, which overflows downward
        double minY = 1;
        double maxX = 1;
        double maxY = 1;
        double x = 1; // ScrollableViewportLocation, kept in its range
        double y = 1;
        // What the bars leave of the viewport, in the container frame: the content is
        // shown and cut there, its origin at the lower-left corner.
        std::vector<double>
        visible() const
        {
            return { viewport[0], viewport[1] + barHeight, viewport[2] - barWidth,
                viewport[3] - barHeight };
        }
    };
}
//=============================================================================
static bool
ownSizeInPixels(GOUIComponent* component, double& width, double& height);
static void
resizeTabPages(GOUIComponent* tabGroup);
static bool
uiScrollView(GraphicsObject* container, double frameWidth, double frameHeight, ScrollView& view);
static void
addScrollbars(GraphicsObject* container, RenderWeb& renderer, const std::vector<double>& position,
    const ScrollView& view);
//=============================================================================
bool
uiContainerHasAxesChild(GraphicsObject* container)
{
    auto* childProperty = dynamic_cast<GOGObjectsProperty*>(
        container->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (childProperty == nullptr) {
        return false;
    }
    for (int64 childHandle : childProperty->data()) {
        GraphicsObject* child = findGraphicsObject(childHandle, false);
        if (dynamic_cast<GOAxis*>(child) != nullptr) {
            return true;
        }
    }
    return false;
}
//=============================================================================
void
uiDescribeChildrenForWeb(
    GraphicsObject* container, RenderWeb& renderer, const std::vector<double>& position)
{
    auto* childProperty = dynamic_cast<GOGObjectsProperty*>(
        container->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (childProperty == nullptr) {
        return;
    }
    // the drawn title band of a panel hides the top of its children
    auto* panel = dynamic_cast<GOUIPanel*>(container);
    const bool underBand = panel != nullptr && panel->hiddenContentTop() > 0;
    if (underBand) {
        renderer.pushControlClip({ position[0], position[1], position[2],
            std::max(0.0, position[3] - panel->drawnTopInset() - 1.0) });
    }
    ScrollView view;
    const bool scrolling = uiScrollView(container, position[2], position[3], view);
    if (scrolling) {
        const std::vector<double> visible = view.visible();
        renderer.pushControlClip(
            { position[0] + visible[0], position[1] + visible[1], visible[2], visible[3] });
    }
    for (int64 childHandle : childProperty->data()) {
        GraphicsObject* child = findGraphicsObject(childHandle, false);
        auto* component = dynamic_cast<GOUIComponent*>(child);
        auto* control = dynamic_cast<GOUIControl*>(child);
        if (component == nullptr && control == nullptr) {
            continue;
        }
        std::vector<double> childPosition
            = child->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (childPosition.size() != 4) {
            continue;
        }
        uiComponentPositionInParentFrame(child, childPosition, position[2], position[3]);
        childPosition[0] += position[0] - (scrolling ? view.x - 1 : 0);
        childPosition[1] += position[1] - (scrolling ? view.y - 1 - view.barHeight : 0);
        if (component != nullptr) {
            component->describeForWeb(renderer, childPosition);
        } else {
            control->describeForWeb(renderer, childPosition);
        }
    }
    if (scrolling) {
        renderer.popControlClip();
        addScrollbars(container, renderer, position, view);
    }
    if (underBand) {
        renderer.popControlClip();
    }
}
//=============================================================================
bool
uiClipWebControl(const RenderWeb& renderer, WebUIControl& control,
    const std::vector<double>& position, double scale)
{
    const std::vector<double>& clip = renderer.controlClip();
    if (clip.size() != 4 || position.size() < 4 || position[2] <= 0 || position[3] <= 0) {
        return true;
    }
    const double left = std::max(0.0, clip[0] - position[0]);
    const double right = std::max(0.0, position[0] + position[2] - clip[0] - clip[2]);
    const double bottom = std::max(0.0, clip[1] - position[1]);
    const double top = std::max(0.0, position[1] + position[3] - clip[1] - clip[3]);
    if (left + right >= position[2] || top + bottom >= position[3]) {
        return false;
    }
    if (left > 0 || right > 0 || bottom > 0 || top > 0) {
        control.clipInset = { top * scale, right * scale, bottom * scale, left * scale };
    }
    return true;
}
//=============================================================================
bool
uiScrollableExtent(GraphicsObject* container, std::vector<double>& extent)
{
    double width = 0;
    double height = 0;
    if (auto* figure = dynamic_cast<GOFigure*>(container)) {
        width = figure->getWidth();
        height = figure->getHeight();
    } else if (!uiComponentOwnSizeInPixels(
                   dynamic_cast<GOUIComponent*>(container), width, height)) {
        return false;
    }
    ScrollView view;
    if (!uiScrollView(container, width, height, view)) {
        return false;
    }
    extent = { 1, view.minY, view.maxX, view.maxY };
    return true;
}
//=============================================================================
void
uiNotifyWebContainerGeometry(GOUIComponent* container)
{
    if (container == nullptr) {
        return;
    }
    const std::wstring type = container->getType();
    if (type == GO_PROPERTY_VALUE_UIGRIDLAYOUT_STR) {
        // Lays its children out, then notifies them.
        container->updateState();
        return;
    }
    auto* tabPage = dynamic_cast<GOUITab*>(container);
    if (type == GO_PROPERTY_VALUE_UITABGROUP_STR) {
        resizeTabPages(container);
    } else if (tabPage != nullptr) {
        // A tab reports the page its group gives it.
        tabPage->onPageResized(0, 0);
    }
    bool resized = false;
    if (tabPage == nullptr && container->haveProperty(GO_SIZE_CHANGED_FCN_PROPERTY_NAME_STR)) {
        double width = 0;
        double height = 0;
        if (ownSizeInPixels(container, width, height)) {
            resized = recordContainerPixelSize(container, width, height);
        }
    }
    // A uifigure container also reports a pure move.
    const bool moved = consumeContainerMove(container);
    uiNotifyWebChildContainers(container);
    if (resized || moved) {
        notifySizeChanged(container);
    }
}
//=============================================================================
void
uiNotifyWebChildContainers(GraphicsObject* parent)
{
    auto* childProperty = parent ? dynamic_cast<GOGObjectsProperty*>(
                                       parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false))
                                 : nullptr;
    if (childProperty == nullptr) {
        return;
    }
    // A callback can delete a sibling: walk a copy and look each handle up again.
    const std::vector<int64> handles = childProperty->data();
    for (int64 childHandle : handles) {
        uiNotifyWebContainerGeometry(
            dynamic_cast<GOUIComponent*>(findGraphicsObject(childHandle, false)));
    }
}
//=============================================================================
void
uiNotifyWebContainerSizes(GOFigure* figure)
{
    GOFigureHost* host = figure ? figure->getHost() : nullptr;
    if (host == nullptr || !host->isHeadlessHost()) {
        return;
    }
    uiNotifyWebChildContainers(figure);
}
//=============================================================================
bool
ownSizeInPixels(GOUIComponent* component, double& width, double& height)
{
    std::vector<double> position
        = component->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (position.size() != 4) {
        return false;
    }
    double parentWidth = 0;
    double parentHeight = 0;
    uiComponentParentSizeInPixels(component, parentWidth, parentHeight);
    uiComponentPositionInPixels(component, position, parentWidth, parentHeight);
    width = position[2];
    height = position[3];
    return true;
}
//=============================================================================
// Sizes every page of a tab group, selected or not, as the native bindings do.
void
resizeTabPages(GOUIComponent* tabGroup)
{
    auto* childProperty = dynamic_cast<GOGObjectsProperty*>(
        tabGroup->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (childProperty == nullptr) {
        return;
    }
    const std::vector<int64> handles = childProperty->data();
    for (int64 childHandle : handles) {
        auto* tabPage = dynamic_cast<GOUITab*>(findGraphicsObject(childHandle, false));
        if (tabPage != nullptr) {
            tabPage->onPageResized(0, 0);
        }
    }
}
//=============================================================================
// The figure holding `child` when it scrolls, else nullptr.
static GOFigure*
scrollingFigureOf(GraphicsObject* child)
{
    auto* parentProperty = dynamic_cast<GOGObjectsProperty*>(
        child->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    // a figure handle is below the handles of the other objects
    if (parentProperty == nullptr || parentProperty->data().empty()
        || parentProperty->data()[0] >= HANDLE_OFFSET_OBJECT) {
        return nullptr;
    }
    GOFigure* figure = child->getParentFigure();
    return figure != nullptr
            && figure->stringCheck(GO_SCROLLABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
        ? figure
        : nullptr;
}
//=============================================================================
bool
uiBeginFigureScroll(GraphicsObject* child, RenderWeb& renderer, std::vector<double>& position)
{
    GOFigure* figure = scrollingFigureOf(child);
    ScrollView view;
    if (figure == nullptr || position.size() < 4
        || !uiScrollView(figure, figure->getWidth(), figure->getHeight(), view)) {
        return false;
    }
    position[0] -= view.x - 1;
    position[1] -= view.y - 1 - view.barHeight;
    renderer.pushControlClip(view.visible());
    return true;
}
//=============================================================================
void
uiEndFigureScroll(RenderWeb& renderer)
{
    renderer.popControlClip();
}
//=============================================================================
bool
uiScrollContentShift(GraphicsObject* container, double frameWidth, double frameHeight,
    std::vector<double>& visible, double& shiftX, double& shiftY)
{
    ScrollView view;
    if (container == nullptr || !uiScrollView(container, frameWidth, frameHeight, view)) {
        return false;
    }
    visible = { 0, view.barHeight, view.viewport[2] - view.barWidth,
        view.viewport[3] - view.barHeight };
    shiftX = 1 - view.x;
    shiftY = 1 - view.y;
    return true;
}
//=============================================================================
void
uiAddFigureScrollbars(GOFigure* figure, RenderWeb& renderer)
{
    ScrollView view;
    if (figure == nullptr || !uiScrollView(figure, figure->getWidth(), figure->getHeight(), view)) {
        return;
    }
    addScrollbars(figure, renderer, { 0, 0, view.viewport[2], view.viewport[3] }, view);
}
//=============================================================================
static bool
uiScrollView(GraphicsObject* container, double frameWidth, double frameHeight, ScrollView& view)
{
    if (!container->haveProperty(GO_SCROLLABLE_PROPERTY_NAME_STR)
        || !container->stringCheck(GO_SCROLLABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        return false;
    }
    uiContainerChildContentRect(
        dynamic_cast<GOUIContainer*>(container), frameWidth, frameHeight, view.viewport);
    if (view.viewport.size() != 4 || view.viewport[2] <= 0 || view.viewport[3] <= 0) {
        return false;
    }
    // right and top of the children, from the viewport origin
    double extentWidth = 0;
    double extentHeight = 0;
    // A grid layout lays its rows out downward from its top: what overflows lies below 0,
    // its padding included. Elsewhere the content starts at the viewport origin.
    const bool grid = container->getType() == GO_PROPERTY_VALUE_UIGRIDLAYOUT_STR;
    double lowest = 0;
    auto* childProperty = dynamic_cast<GOGObjectsProperty*>(
        container->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    for (int64 childHandle : childProperty ? childProperty->data() : std::vector<int64>()) {
        GraphicsObject* child = findGraphicsObject(childHandle, false);
        // an axes takes its outer position, labels included
        const bool axes = dynamic_cast<GOAxis*>(child) != nullptr;
        if (!axes && dynamic_cast<GOUIComponent*>(child) == nullptr
            && dynamic_cast<GOUIControl*>(child) == nullptr) {
            continue;
        }
        if (child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            continue;
        }
        std::vector<double> childPosition = child->findVectorDoubleProperty(
            axes ? GO_OUTER_POSITION_PROPERTY_NAME_STR : GO_POSITION_PROPERTY_NAME_STR);
        if (childPosition.size() != 4) {
            continue;
        }
        uiComponentPositionInParentFrame(child, childPosition, frameWidth, frameHeight);
        // the pixel position of an axes is kept from 1, the one of a ui component from 0
        if (axes && child->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR)) {
            childPosition[0] -= 1;
            childPosition[1] -= 1;
        }
        extentWidth = std::max(extentWidth, childPosition[0] + childPosition[2] - view.viewport[0]);
        extentHeight
            = std::max(extentHeight, childPosition[1] + childPosition[3] - view.viewport[1]);
        lowest = std::min(lowest, childPosition[1] - view.viewport[1]);
    }
    if (grid && lowest < 0) {
        std::vector<double> padding
            = container->findVectorDoubleProperty(GO_PADDING_PROPERTY_NAME_STR);
        view.minY = lowest - (padding.size() == 4 ? padding[1] : 0) + 1;
    }
    // A bar takes its place in the viewport, and may make the other direction overflow.
    bool overflowX = extentWidth > view.viewport[2] + 0.5;
    bool overflowY = extentHeight > view.viewport[3] + 0.5 || view.minY < 1;
    overflowX
        = overflowX || (overflowY && extentWidth > view.viewport[2] - scrollBarThickness + 0.5);
    overflowY
        = overflowY || (overflowX && extentHeight > view.viewport[3] - scrollBarThickness + 0.5);
    view.barWidth = overflowY ? scrollBarThickness : 0;
    view.barHeight = overflowX ? scrollBarThickness : 0;
    const std::vector<double> visible = view.visible();
    view.maxX = std::max(1.0, extentWidth - visible[2] + 1);
    view.maxY = std::max(1.0, extentHeight - visible[3] + 1);
    const double right = view.maxX;
    const double top = view.maxY;
    auto* location = dynamic_cast<GOVectorProperty*>(
        container->findProperty(GO_SCROLLABLE_VIEWPORT_LOCATION_PROPERTY_NAME_STR, false));
    if (location == nullptr || location->data().size() != 2) {
        return true;
    }
    // Until the location is set, the viewport shows the top-left of the content; the
    // location follows it, so a read gives what is shown.
    if (container->isAuto(GO_SCROLLABLE_VIEWPORT_LOCATION_MODE_PROPERTY_NAME_STR)) {
        view.x = 1;
        view.y = top;
        if (location->data() != std::vector<double> { view.x, view.y }) {
            location->data({ view.x, view.y });
        }
        return true;
    }
    view.x = std::clamp(location->data()[0], 1.0, right);
    view.y = std::clamp(location->data()[1], view.minY, top);
    return true;
}
//=============================================================================
// The scroll bars of a container whose children overflow its viewport: an entry of its
// own, laid over the viewport, so the page can draw them and scroll the container.
static void
addScrollbars(GraphicsObject* container, RenderWeb& renderer, const std::vector<double>& position,
    const ScrollView& view)
{
    if (view.barWidth <= 0 && view.barHeight <= 0) {
        return;
    }
    const std::vector<double> area = { position[0] + view.viewport[0],
        position[1] + view.viewport[1], view.viewport[2], view.viewport[3] };
    GOFigure* figure = container->getParentFigure();
    double layoutHeight = renderer.height();
    if (figure != nullptr) {
        std::vector<double> figurePosition
            = figure->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (figurePosition.size() >= 4) {
            layoutHeight = figurePosition[3];
        }
    }
    auto* component = dynamic_cast<GOUIComponent*>(container);
    const double scale = component != nullptr
        ? uiComponentWebPositionScale(component, figure, renderer.width(), renderer.height())
        : 1.0;
    WebUIControl bars;
    bars.handle = static_cast<long long>(findGraphicsObjectHandle(container));
    bars.style = "scrollbars";
    bars.units = "pixels";
    bars.x = area[0] * scale;
    bars.w = area[2] * scale;
    bars.h = area[3] * scale;
    bars.y = layoutHeight - (area[1] + area[3]) * scale;
    if (!uiClipWebControl(renderer, bars, area, scale)) {
        return;
    }
    const std::vector<double> visible = view.visible();
    bars.extraJson = nlohmann::json {
        { "scroll",
            { { "x", view.x }, { "y", view.y }, { "minY", view.minY }, { "maxX", view.maxX },
                { "maxY", view.maxY }, { "viewWidth", visible[2] }, { "viewHeight", visible[3] },
                { "bar", scrollBarThickness }, { "vertical", view.barWidth > 0 },
                { "horizontal", view.barHeight > 0 } } }
    }.dump();
    renderer.addControl(bars);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
