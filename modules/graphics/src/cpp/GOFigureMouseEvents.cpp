//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <array>
#include <cmath>
#include <functional>
#include <unordered_map>
#include "GOFigureMouseEvents.hpp"
#include "GOFigure.hpp"
#include "GOAxis.hpp"
#include "GOAnnotation.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorBar.hpp"
#include "GOBubbleChart.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOGroup.hpp"
#include "GOTransform.hpp"
#include "GOHelpers.hpp"
#include "GOLegend.hpp"
#include "GOImage.hpp"
#include "GOLineSeries.hpp"
#include "GOPatch.hpp"
#include "GOPropertyNames.hpp"
#include "GOScatterSeries.hpp"
#include "GOSurface.hpp"
#include "GOText.hpp"
#include "GOPropertyValues.hpp"
#include "GOTiledChartLayout.hpp"
#include "GOUIComponentUnits.hpp"
#include "GOUIContainer.h"
#include "GOUIWebChildren.hpp"
#include "GOUITab.h"
#include "GOUITabGroup.h"
#include "RenderWeb.hpp"
#include "GOAxisPixelMapping.hpp"
#include "GORuler.hpp"
#include "GOPickIndex.hpp"
#include "GOVectorProperty.hpp"
#include "UnitsConversionHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static void
figureContentPoint(GOFigure* fig, double& x, double& y);
static void
updateChildrenCurrentPoint(
    GraphicsObject* parent, double x, double y, double width, double height, double scale);
static void
updateAxesCurrentPoint(GOAxis* axis, double x, double y, double width, double height);
static double
rulerNumericOrigin(GOAxis* axis, const wchar_t* rulerProperty);
static bool
pushFigureCallback(GOFigure* fig, const std::wstring& propertyName, const std::wstring& eventType);
static bool
hasCallback(GraphicsObject* object, const std::wstring& propertyName);
static void
endPointerGesture(GOFigurePointerState& pointer);
static void
pushWindowMouseCallback(GOFigure* fig, const std::wstring& propertyName,
    const std::wstring& eventType, int64 hit, double x, double y);
static void
pushHitCallback(GraphicsObject* object, int64 hit, int button);
static bool
containerContentPoint(
    GOUIContainer* container, double width, double height, std::vector<double>& point);
static bool
visitDecorations(GraphicsObject* parent, double x, double y, double width, double height,
    const std::function<bool(GraphicsObject*, int64, double, double, double, double)>& visit);
static void
pickInChildren(GraphicsObject* parent, double x, double y, double width, double height,
    double scale, int64& bestHandle, double& bestDepth, int64& fallbackAxes);
static void
pickInAxes(GOAxis* axis, int64 axisHandle, double x, double y, double width, double height,
    int64& bestHandle, double& bestDepth, int64& fallbackAxes);
struct AxesPick;
static void
pickInObjects(AxesPick& pick, const std::vector<int64>& handles, int64 ancestorTarget,
    std::vector<GraphicsObject*>& transforms);
static bool
hitTestPainted(AxesPick& pick, GraphicsObject* object,
    const std::vector<GraphicsObject*>& transforms, double& depth);
static void
pickOwnedGroup(
    AxesPick& pick, GraphicsObject* group, int64 target, std::vector<GraphicsObject*>& transforms);
static bool
hitTestPrimitives(
    const std::vector<WebDrawPrimitive>& primitives, double x, double y, double& depth);
static int64
annotationAtPixel(GOFigure* fig, double x, double y, double width, double height);
static bool
hitFilledPolygon(GOAxis* axis, RenderWeb& gc, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs, double px, double py,
    double& polygonDepth);
static void
hitTestScatterLike(GOAxis* axis, RenderWeb& gc, GraphicsObject* object, int64 handle, bool isBubble,
    double x, double y, int64& bestHandle, double& bestDepth);
static GOPickIndex*
keptIndex(GOAxis* axis, RenderWeb& gc, GraphicsObject* series, int64 handle,
    const std::vector<const wchar_t*>& names, const std::vector<double>& extra, GOPickIndex& local,
    bool& fresh);
static GOPickIndex*
lineIndex(GOAxis* axis, RenderWeb& gc, GraphicsObject* line, int64 handle, GOPickIndex& local);
static void
faceCorners(size_t item, size_t rows, size_t* corners);
static bool
indexSurface(GOAxis* axis, RenderWeb& gc, GraphicsObject* surface, GOPickIndex& index);
static void
indexScatter(GOAxis* axis, RenderWeb& gc, GraphicsObject* object, bool isBubble, double minDiameter,
    double maxDiameter, double tolerance, GOPickIndex& index);
//=============================================================================
void
updateFigureCurrentPoint(GOFigure* fig, double x, double y)
{
    if (fig == nullptr) {
        return;
    }
    double width = fig->getLayoutWidth();
    double height = fig->getLayoutHeight();
    if (width <= 0 || height <= 0) {
        return;
    }
    std::wstring units = fig->findStringProperty(GO_UNITS_PROPERTY_NAME_STR);
    auto [cx, cy] = convertFromPixels(units, x, y, width, height);
    fig->setTwoVectorDefault(GO_CURRENT_POINT_PROPERTY_NAME_STR, cx, cy);
    figureContentPoint(fig, x, y);
    updateChildrenCurrentPoint(fig, x, y, width, height, fig->getRenderScale());
}
//=============================================================================
bool
figureListensToMotion(GOFigure* fig)
{
    if (fig != nullptr && fig->takesBlockingInput()) {
        return true;
    }
    auto* callback = fig ? dynamic_cast<GOCallbackProperty*>(fig->findProperty(
                               GO_WINDOW_BUTTON_MOTION_FCN_PROPERTY_NAME_STR, false))
                         : nullptr;
    return callback != nullptr && !callback->get().isEmpty();
}
//=============================================================================
bool
isHiddenUIContainer(GraphicsObject* object)
{
    if (dynamic_cast<GOUIContainer*>(object) == nullptr) {
        return false;
    }
    if (object->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return true;
    }
    auto* tab = dynamic_cast<GOUITab*>(object);
    if (tab == nullptr) {
        return false;
    }
    auto* parent
        = dynamic_cast<GOGObjectsProperty*>(tab->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    auto* group = parent && !parent->data().empty()
        ? dynamic_cast<GOUITabGroup*>(findGraphicsObject(parent->data()[0], false))
        : nullptr;
    return group != nullptr && group->selectedTab() != tab;
}
//=============================================================================
std::wstring
resolveSelectionType(int button, bool shiftDown, bool ctrlDown, bool doubleClick)
{
    if (doubleClick) {
        return GO_PROPERTY_VALUE_OPEN_STR;
    }
    if (button == 2) {
        return GO_PROPERTY_VALUE_ALT_STR;
    }
    if (button == 1) {
        return GO_PROPERTY_VALUE_EXTEND_STR;
    }
    if (ctrlDown) {
        return GO_PROPERTY_VALUE_ALT_STR;
    }
    if (shiftDown) {
        return GO_PROPERTY_VALUE_EXTEND_STR;
    }
    return GO_PROPERTY_VALUE_NORMAL_STR;
}
//=============================================================================
void
setFigureSelectionType(GOFigure* fig, const std::wstring& selectionType)
{
    if (fig == nullptr || selectionType.empty()) {
        return;
    }
    GOGenericProperty* property = fig->findProperty(GO_SELECTION_TYPE_PROPERTY_NAME_STR, false);
    if (property != nullptr) {
        property->set(ArrayOf::characterArray(selectionType));
        property->clearModified();
    }
}
//=============================================================================
// Default axes interactivity in a toolkit-free host: a left drag on a 3D axes rotates it, as
// the native window did. The drag lives in the pointer state of its figure.
//=============================================================================
// The 3D axes under the pointer that still has its default interactions, or null.
static GOAxis*
rotatableAxes(int64 picked)
{
    if (picked < 0) {
        return nullptr;
    }
    GraphicsObject* object = findGraphicsObject(picked, false);
    if (object == nullptr) {
        return nullptr;
    }
    GOAxis* axis = dynamic_cast<GOAxis*>(object);
    if (axis == nullptr) {
        axis = object->getParentAxis();
    }
    if (axis == nullptr || axis->is2D() || axisDefaultInteractivityOff(axis)
        || !axisInteractionSupported(axis, "RotateSupported")) {
        return nullptr;
    }
    return axis;
}
//=============================================================================
static void
beginAxesDragRotation(GOFigure* fig, int64 picked, const std::wstring& selectionType)
{
    GOFigurePointerState& pointer = fig->pointerState();
    pointer.rotateAxes = -1;
    // Only a plain left drag rotates (the pan/zoom gestures are not synthesized here), and
    // not while a function reads the mouse.
    if (selectionType != GO_PROPERTY_VALUE_NORMAL_STR || fig->takesBlockingInput()) {
        return;
    }
    GOAxis* axis = rotatableAxes(picked);
    if (axis == nullptr) {
        return;
    }
    pointer.rotateAxes = findGraphicsObjectHandle(axis);
    axis->getView(pointer.startAzimuth, pointer.startElevation);
}
//=============================================================================
// Rotates the dragged axes from the pixel offset since the press. Returns true when the
// motion drove a rotation (so it counts as delivered even without a motion callback).
static bool
applyAxesDragRotation(GOFigure* fig)
{
    GOFigurePointerState& pointer = fig->pointerState();
    if (pointer.rotateAxes < 0) {
        return false;
    }
    auto* axis = dynamic_cast<GOAxis*>(findGraphicsObject(pointer.rotateAxes, false));
    if (axis == nullptr) {
        pointer.rotateAxes = -1;
        return false;
    }
    // The same convention as the figure page: dragging right lowers the azimuth by half a
    // degree per pixel, dragging down raises the elevation by a degree per pixel (y grows
    // upward here).
    const double azimuthDegreesPerPixel = 0.5;
    const double elevationDegreesPerPixel = 1.0;
    double azimuth = pointer.startAzimuth - (pointer.x - pointer.pressX) * azimuthDegreesPerPixel;
    double elevation
        = pointer.startElevation - (pointer.y - pointer.pressY) * elevationDegreesPerPixel;
    elevation = std::clamp(elevation, -90.0, 90.0);
    axis->setView(azimuth, elevation);
    axis->updateViewState();
    return true;
}
//=============================================================================
// The axes that holds a picked object (the object itself when it is an axes), or -1.
static int64
hitAxesOf(int64 picked)
{
    GraphicsObject* object = picked >= 0 ? findGraphicsObject(picked, false) : nullptr;
    if (object == nullptr) {
        return -1;
    }
    GOAxis* axis = dynamic_cast<GOAxis*>(object);
    if (axis == nullptr) {
        axis = object->getParentAxis();
    }
    return axis != nullptr ? findGraphicsObjectHandle(axis) : -1;
}
//=============================================================================
static void
recordPointerPosition(GOFigure* fig, double x, double y)
{
    GOFigurePointerState& pointer = fig->pointerState();
    pointer.previousX = pointer.x;
    pointer.previousY = pointer.y;
    pointer.x = x;
    pointer.y = y;
}
//=============================================================================
bool
dispatchFigureMouseEvent(GOFigure* fig, const std::wstring& action, double x, double y, int button,
    bool shiftDown, bool ctrlDown, bool doubleClick)
{
    if (fig == nullptr) {
        return false;
    }
    // the point under the pointer is read through the axes as they are now
    fig->settleDirtyAxes();
    GOFigurePointerState& pointer = fig->pointerState();
    // entering and leaving only change the internal state: no callback, CurrentPoint kept
    if (action == L"enter" || action == L"leave") {
        pointer.inside = action == L"enter";
        return figureListensToMotion(fig);
    }
    // the gesture ends without a release (focus lost, pointer capture cancelled): the
    // drag state is dropped and WindowButtonUpFcn does not run
    if (action == L"cancel") {
        endPointerGesture(pointer);
        return figureListensToMotion(fig);
    }
    recordPointerPosition(fig, x, y);
    const bool listensToMotion = figureListensToMotion(fig);
    bool rotating = false;
    if (action == L"motion") {
        rotating = applyAxesDragRotation(fig);
        if (!rotating && !listensToMotion) {
            return false;
        }
    }
    updateFigureCurrentPoint(fig, x, y);
    if (action == L"press") {
        const std::wstring selectionType
            = resolveSelectionType(button, shiftDown, ctrlDown, doubleClick);
        pointer.pressX = x;
        pointer.pressY = y;
        pointer.inside = true;
        pointer.button = button + 1;
        pointer.shift = shiftDown;
        pointer.control = ctrlDown;
        pointer.clickCount = doubleClick ? 2 : 1;
        // a press ends a waitforbuttonpress pending on the figure
        if (fig->pressWait() == GOFigurePressWait::WAITING) {
            fig->pressWait() = GOFigurePressWait::MOUSE;
        }
        setFigureSelectionType(fig, selectionType);
        int64 picked = pickObjectAtPixel(fig, x, y);
        pushWindowMouseCallback(
            fig, GO_WINDOW_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, L"WindowMousePress", picked, x, y);
        pointer.hitObject = picked;
        pointer.hitAxes = hitAxesOf(picked);
        pointer.captureObject = picked;
        // a click in an axes makes it the current axes of the figure
        if (pointer.hitAxes >= 0) {
            fig->setGoProperty(GO_CURRENT_AXES_PROPERTY_NAME_STR, pointer.hitAxes);
        }
        if (picked >= 0) {
            setCurrentObject(picked);
            GraphicsObject* object = findGraphicsObject(picked, false);
            if (object != nullptr) {
                pushHitCallback(object, picked, pointer.button);
            }
        } else {
            pushFigureCallback(fig, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, L"ButtonDown");
        }
        // A click on a legend entry also fires that legend's ItemHitFcn, with the
        // entry's plotted object as Peer (same behaviour as the native window).
        fireLegendItemHit(fig, x, y, selectionType);
        beginAxesDragRotation(fig, picked, selectionType);
    } else if (action == L"motion") {
        // the object under the pointer is looked for only when a callback reads it
        if (hasCallback(fig, GO_WINDOW_BUTTON_MOTION_FCN_PROPERTY_NAME_STR)) {
            pushWindowMouseCallback(fig, GO_WINDOW_BUTTON_MOTION_FCN_PROPERTY_NAME_STR,
                L"WindowMouseMotion", pickObjectAtPixel(fig, x, y), x, y);
        }
    } else if (action == L"release") {
        if (hasCallback(fig, GO_WINDOW_BUTTON_UP_FCN_PROPERTY_NAME_STR)) {
            pushWindowMouseCallback(fig, GO_WINDOW_BUTTON_UP_FCN_PROPERTY_NAME_STR,
                L"WindowMouseRelease", pickObjectAtPixel(fig, x, y), x, y);
        }
        endPointerGesture(pointer);
    }
    return listensToMotion || rotating;
}
//=============================================================================
bool
dispatchFigureScrollEvent(
    GOFigure* fig, double x, double y, double verticalCount, double horizontalCount)
{
    if (fig == nullptr) {
        return false;
    }
    fig->settleDirtyAxes();
    recordPointerPosition(fig, x, y);
    fig->pointerState().wheelVertical = verticalCount;
    fig->pointerState().wheelHorizontal = horizontalCount;
    auto* callback = dynamic_cast<GOCallbackProperty*>(
        fig->findProperty(GO_WINDOW_SCROLL_WHEEL_FCN_PROPERTY_NAME_STR, false));
    if (callback == nullptr || callback->get().isEmpty()) {
        return false;
    }
    updateFigureCurrentPoint(fig, x, y);
    // lines scrolled by one notch, as the system default
    const double linesPerNotch = 3.0;
    // the event data carries the vertical wheel only; the horizontal one stays in the
    // pointer state
    wstringVector names = { L"VerticalScrollCount", L"VerticalScrollAmount" };
    ArrayOfVector values;
    values << ArrayOf::doubleScalar(verticalCount);
    values << ArrayOf::doubleScalar(linesPerNotch);
    callback->pushEvent(fig, L"ScrollWheelData", L"WindowScrollWheel", names, values);
    return true;
}
//=============================================================================
static bool
pushFigureCallback(GOFigure* fig, const std::wstring& propertyName, const std::wstring& eventType)
{
    auto* callback = dynamic_cast<GOCallbackProperty*>(fig->findProperty(propertyName, false));
    if (callback == nullptr || callback->get().isEmpty()) {
        return false;
    }
    callback->pushEvent(fig, L"MouseData", eventType);
    return true;
}
//=============================================================================
static void
endPointerGesture(GOFigurePointerState& pointer)
{
    pointer.button = 0;
    pointer.captureObject = -1;
    pointer.rotateAxes = -1;
}
//=============================================================================
static bool
hasCallback(GraphicsObject* object, const std::wstring& propertyName)
{
    auto* callback = dynamic_cast<GOCallbackProperty*>(object->findProperty(propertyName, false));
    return callback != nullptr && !callback->get().isEmpty();
}
//=============================================================================
// The point of the hit object's axes under the pointer, in data units: the front point of
// the axes CurrentPoint (its second row in perspective), on the z = 0 plane for a 2-D
// view. NaN when no axes was hit.
static ArrayOf
intersectionPoint(int64 hit)
{
    double* values = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, 3));
    ArrayOf result(NLS_DOUBLE, Dimensions(1, 3), values);
    values[0] = values[1] = values[2] = std::nan("");
    const int64 axesHandle = hitAxesOf(hit);
    auto* axis
        = axesHandle >= 0 ? dynamic_cast<GOAxis*>(findGraphicsObject(axesHandle, false)) : nullptr;
    GOGenericProperty* property
        = axis != nullptr ? axis->findProperty(GO_CURRENT_POINT_PROPERTY_NAME_STR, false) : nullptr;
    if (property == nullptr) {
        return result;
    }
    ArrayOf currentPoint = property->get();
    if (!currentPoint.isDoubleType() || currentPoint.elementCount() != 6) {
        return result;
    }
    const double* point = static_cast<const double*>(currentPoint.dataPointer());
    const int row
        = axis->stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR) ? 1
                                                                                                : 0;
    values[0] = point[row];
    values[1] = point[row + 2];
    values[2] = axis->is2D() ? 0.0 : point[row + 4];
    return result;
}
//=============================================================================
static ArrayOf
hitObjectOrEmpty(int64 hit)
{
    GOGObjectsProperty property;
    if (hit >= 0 && !isDeletedGraphicsObject(hit)) {
        property.append(hit);
    }
    return property.get();
}
//=============================================================================
// WindowButtonDownFcn, WindowButtonMotionFcn and WindowButtonUpFcn: WindowMouseData with
// the object under the pointer, its intersection point and the pointer in figure pixels.
static void
pushWindowMouseCallback(GOFigure* fig, const std::wstring& propertyName,
    const std::wstring& eventType, int64 hit, double x, double y)
{
    auto* callback = dynamic_cast<GOCallbackProperty*>(fig->findProperty(propertyName, false));
    if (callback == nullptr || callback->get().isEmpty()) {
        return;
    }
    wstringVector names = { L"HitObject", L"IntersectionPoint", L"Point" };
    ArrayOfVector values;
    values << hitObjectOrEmpty(hit);
    values << intersectionPoint(hit);
    values << ArrayOf::doubleRowVector(std::vector<double> { x, y });
    callback->pushEvent(fig, L"WindowMouseData", eventType, names, values);
}
//=============================================================================
// ButtonDownFcn of a graphics object: Hit with the button (1 left, 2 middle, 3 right) and
// the intersection point. A UI component gets MouseData.
static void
pushHitCallback(GraphicsObject* object, int64 hit, int button)
{
    auto* callback = dynamic_cast<GOCallbackProperty*>(
        object->findProperty(GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, false));
    if (callback == nullptr || callback->get().isEmpty()) {
        return;
    }
    if (object->getParentAxis() == nullptr && dynamic_cast<GOAxis*>(object) == nullptr) {
        callback->pushEvent(object, L"MouseData", L"ButtonDown");
        return;
    }
    wstringVector names = { L"Button", L"IntersectionPoint" };
    ArrayOfVector values;
    values << ArrayOf::doubleScalar(button);
    values << intersectionPoint(hit);
    callback->pushEvent(object, L"Hit", L"Hit", names, values);
}
//=============================================================================
// Fires a legend's ItemHitFcn when the press lands on one of its entries, with
// the entry's plotted object as Peer and the Region ('icon' or 'label').
void
fireLegendItemHit(GOFigure* fig, double x, double y, const std::wstring& selectionType)
{
    if (fig == nullptr) {
        return;
    }
    figureContentPoint(fig, x, y);
    visitDecorations(fig, x, y, fig->getLayoutWidth(), fig->getLayoutHeight(),
        [&](GraphicsObject* object, int64, double lx, double ly, double width, double height) {
            auto* legend = dynamic_cast<GOLegend*>(object);
            int64 peerHandle = 0;
            int region = 0;
            if (legend == nullptr
                || !legend->hitTestEntry(lx, ly, width, height, peerHandle, region)) {
                return false;
            }
            auto* cb = dynamic_cast<GOCallbackProperty*>(
                legend->findProperty(GO_ITEM_HIT_FCN_PROPERTY_NAME_STR, false));
            if (cb != nullptr && !cb->get().isEmpty()) {
                wstringVector fieldNames = { L"Peer", L"Region", L"SelectionType" };
                ArrayOfVector fieldValues;
                fieldValues << graphicsObjectHandle(peerHandle, false);
                fieldValues << ArrayOf::characterArray(
                    region == 0 ? std::wstring(L"icon") : std::wstring(L"label"));
                fieldValues << ArrayOf::characterArray(selectionType);
                cb->pushEvent(legend, L"ItemHitData", L"ItemHit", fieldNames, fieldValues);
            }
            return true;
        });
}
//=============================================================================
int64
decorationAtPixel(GOFigure* fig, double x, double y)
{
    int64 found = -1;
    if (fig == nullptr) {
        return found;
    }
    figureContentPoint(fig, x, y);
    visitDecorations(fig, x, y, fig->getLayoutWidth(), fig->getLayoutHeight(),
        [&](GraphicsObject* object, int64 handle, double lx, double ly, double width,
            double height) {
            auto* colorBar = dynamic_cast<GOColorBar*>(object);
            auto* legend = dynamic_cast<GOLegend*>(object);
            if ((colorBar && colorBar->hitTest(lx, ly, width, height))
                || (legend && legend->hitTest(lx, ly, width, height))) {
                found = handle;
                return true;
            }
            return false;
        });
    return found;
}
//=============================================================================
// A hidden object takes clicks only when its PickableParts is 'all'.
static bool
isHiddenFromClicks(GraphicsObject* object)
{
    return object->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false) != nullptr
        && object->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)
        && !(object->findProperty(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, false) != nullptr
            && object->stringCheck(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ALL_STR));
}
//=============================================================================
// An object is pickable unless it is hidden (and its PickableParts is not 'all'), or
// HitTest == 'off', or PickableParts == 'none'.
static bool
isPickableObject(GraphicsObject* object)
{
    if (object == nullptr) {
        return false;
    }
    if (isHiddenFromClicks(object)) {
        return false;
    }
    if (object->findProperty(GO_HIT_TEST_PROPERTY_NAME_STR, false) != nullptr
        && object->stringCheck(GO_HIT_TEST_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return false;
    }
    if (object->findProperty(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, false) != nullptr
        && object->stringCheck(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR)) {
        return false;
    }
    return true;
}
//=============================================================================
static double
pointSegmentDistance(double px, double py, double ax, double ay, double bx, double by)
{
    double dx = bx - ax;
    double dy = by - ay;
    double len2 = dx * dx + dy * dy;
    double t = (len2 > 0.0) ? ((px - ax) * dx + (py - ay) * dy) / len2 : 0.0;
    t = std::max(0.0, std::min(1.0, t));
    double cx = ax + t * dx;
    double cy = ay + t * dy;
    double ex = px - cx;
    double ey = py - cy;
    return std::sqrt(ex * ex + ey * ey);
}
//=============================================================================
// Tests the pointer against a line series: its stroke (within half the line
// width plus a tolerance) and its markers. Keeps the front-most hit (smallest
// clip-space depth); on a tie the later-drawn object wins because the caller
// walks children in draw order.
static void
hitTestLine(GOAxis* axis, RenderWeb& gc, GraphicsObject* line, int64 handle, double x, double y,
    int64& bestHandle, double& bestDepth)
{
    GOPickIndex local;
    GOPickIndex* index = lineIndex(axis, gc, line, handle, local);
    if (index == nullptr) {
        return;
    }
    const double tolerance = 4.0;
    double lineWidth = line->findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR);
    double strokeTol = std::max(lineWidth * 0.5, tolerance);
    bool hasStroke
        = !line->stringCheck(GO_LINE_STYLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR);
    bool hasMarker = line->findProperty(GO_MARKER_PROPERTY_NAME_STR, false) != nullptr
        && !line->stringCheck(GO_MARKER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR);
    double markerTol = 0.0;
    if (hasMarker) {
        markerTol = std::max(
            line->findScalarDoubleProperty(GO_MARKER_SIZE_PROPERTY_NAME_STR) * 0.5, tolerance);
    }
    const std::vector<double>& pu = index->u;
    const std::vector<double>& pv = index->v;
    const std::vector<double>& pd = index->depth;
    const std::vector<char>& clipped = index->clipped;
    const size_t n = pu.size();
    std::vector<uint32_t> items;
    index->candidates(x, y, std::max(hasStroke ? strokeTol : 0., markerTol), items);
    bool hit = false;
    double hitDepth = HUGE_VAL;
    // item i is the segment from vertex i to the next one, with the markers at both ends
    for (uint32_t i : items) {
        const size_t j = i + 1 < n ? i + 1 : i;
        if (hasStroke && j != i && !clipped[i] && !clipped[j]
            && pointSegmentDistance(x, y, pu[i], pv[i], pu[j], pv[j]) <= strokeTol) {
            double depth = std::min(pd[i], pd[j]);
            hitDepth = hit ? std::min(hitDepth, depth) : depth;
            hit = true;
        }
        if (!hasMarker) {
            continue;
        }
        for (size_t k : { static_cast<size_t>(i), j }) {
            const double ex = x - pu[k];
            const double ey = y - pv[k];
            if (!clipped[k] && std::sqrt(ex * ex + ey * ey) <= markerTol) {
                hitDepth = hit ? std::min(hitDepth, pd[k]) : pd[k];
                hit = true;
            }
        }
    }
    if (hit && hitDepth <= bestDepth) {
        bestDepth = hitDepth;
        bestHandle = handle;
    }
}
//=============================================================================
// The index a pick keeps for a series, for the data arrays named and the view; fresh
// when it must be built. A series of a polar axes is projected again at each pick (the
// view signature does not read the polar limits).
static GOPickIndex*
keptIndex(GOAxis* axis, RenderWeb& gc, GraphicsObject* series, int64 handle,
    const std::vector<const wchar_t*>& names, const std::vector<double>& extra, GOPickIndex& local,
    bool& fresh)
{
    fresh = true;
    if (axis->isType(GO_PROPERTY_VALUE_POLAR_AXES_STR)) {
        return &local;
    }
    // an array property is known by its shared buffer, a vector property by its content
    // (it can be written in place)
    std::vector<ArrayOf> data;
    std::vector<double> view = GOPickIndex::viewSignature(axis, gc);
    view.insert(view.end(), extra.begin(), extra.end());
    for (const wchar_t* name : names) {
        GOGenericProperty* property = series->findProperty(name, false);
        if (auto* array = dynamic_cast<GOArrayOfProperty*>(property)) {
            data.push_back(array->data());
        } else if (auto* vector = dynamic_cast<GOVectorProperty*>(property)) {
            data.push_back(ArrayOf::empty());
            GOPickIndex::fingerprint(vector->values(), view);
        } else {
            data.push_back(ArrayOf::empty());
        }
    }
    if (GOPickIndex* kept = GOPickIndex::find(handle, data, view)) {
        fresh = false;
        return kept;
    }
    return &GOPickIndex::create(handle, data, view);
}
//=============================================================================
// Projects the vertices of a line once and files its segments by their pixel box.
static GOPickIndex*
lineIndex(GOAxis* axis, RenderWeb& gc, GraphicsObject* line, int64 handle, GOPickIndex& local)
{
    bool fresh = true;
    GOPickIndex* index = keptIndex(axis, gc, line, handle,
        { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR, GO_Z_DATA_PROPERTY_NAME_STR },
        {}, local, fresh);
    if (!fresh) {
        return index;
    }
    std::vector<double> xs = line->findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR);
    std::vector<double> ys = line->findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR);
    std::vector<double> zs = line->findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR);
    // a line of a polar axes is drawn from its ThetaData and RData
    buildPolarLineData(line, xs, ys);
    if (xs.size() != ys.size()) {
        xs.clear();
    }
    if (zs.size() != xs.size()) {
        zs.assign(xs.size(), 0.0);
    }
    std::vector<double> mxs, mys, mzs;
    axis->reMap(xs, ys, zs, mxs, mys, mzs);
    if (mxs.size() != xs.size()) {
        mxs.clear();
        mys.clear();
        mzs.clear();
    }
    index->project(gc, mxs, mys, mzs);
    const size_t n = mxs.size();
    index->index(n > 1 ? n - 1 : n, gc.width(), gc.height(), [index, n](size_t i, double* box) {
        const size_t j = i + 1 < n ? i + 1 : i;
        box[0] = std::min(index->u[i], index->u[j]);
        box[1] = std::max(index->u[i], index->u[j]);
        box[2] = std::min(index->v[i], index->v[j]);
        box[3] = std::max(index->v[i], index->v[j]);
        return true;
    });
    return index;
}
//=============================================================================
static bool
pointInPolygon(double px, double py, const std::vector<double>& xs, const std::vector<double>& ys)
{
    size_t n = xs.size();
    if (n < 3 || ys.size() != n) {
        return false;
    }
    bool inside = false;
    for (size_t i = 0, j = n - 1; i < n; j = i++) {
        bool straddles = (ys[i] > py) != (ys[j] > py);
        if (straddles) {
            double xCross = xs[j] + (py - ys[j]) * (xs[i] - xs[j]) / (ys[i] - ys[j]);
            if (px < xCross) {
                inside = !inside;
            }
        }
    }
    return inside;
}
//=============================================================================
// Projects a filled polygon (data coordinates) and tests whether (px, py) is
// inside it. polygonDepth returns the nearest projected vertex depth.
static bool
hitFilledPolygon(GOAxis* axis, RenderWeb& gc, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs, double px, double py,
    double& polygonDepth)
{
    size_t n = xs.size();
    if (n < 3 || ys.size() != n || zs.size() != n) {
        return false;
    }
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    if (mx.size() != n) {
        return false;
    }
    std::vector<double> pxv(n), pyv(n);
    double depth = HUGE_VAL;
    for (size_t i = 0; i < n; i++) {
        double u = 0, v = 0, d = 0;
        bool clipped = false;
        gc.toPixels(mx[i], my[i], mz[i], u, v, d, clipped);
        // a face with a missing (NaN) vertex is not drawn, so it is not hit
        if (!std::isfinite(u) || !std::isfinite(v)) {
            return false;
        }
        pxv[i] = u;
        pyv[i] = v;
        depth = std::min(depth, d);
    }
    if (!pointInPolygon(px, py, pxv, pyv)) {
        return false;
    }
    polygonDepth = depth;
    return true;
}
//=============================================================================
// Image: the filled rectangle spanning its x/y extent (from getLimits).
static void
hitTestImage(GOAxis* axis, RenderWeb& gc, GraphicsObject* image, int64 handle, double x, double y,
    int64& bestHandle, double& bestDepth)
{
    std::vector<double> lims = image->getLimits();
    if (lims.size() < 4) {
        return;
    }
    std::vector<double> xs = { lims[0], lims[1], lims[1], lims[0] };
    std::vector<double> ys = { lims[2], lims[2], lims[3], lims[3] };
    std::vector<double> zs(4, 0.0);
    double depth = HUGE_VAL;
    if (hitFilledPolygon(axis, gc, xs, ys, zs, x, y, depth) && depth <= bestDepth) {
        bestDepth = depth;
        bestHandle = handle;
    }
}
//=============================================================================
// Patch: each face is a filled polygon of its vertices. Vertices is an N-by-2
// or N-by-3 column-major matrix; Faces is nFaces-by-K of 1-based vertex
// indices, NaN padding unused slots.
static void
hitTestPatch(GOAxis* axis, RenderWeb& gc, GraphicsObject* patch, int64 handle, double x, double y,
    int64& bestHandle, double& bestDepth)
{
    ArrayOf vertices = patch->findArrayOfProperty(GO_VERTICES_PROPERTY_NAME_STR);
    ArrayOf faces = patch->findArrayOfProperty(GO_FACES_PROPERTY_NAME_STR);
    if (vertices.isEmpty() || faces.isEmpty()) {
        return;
    }
    vertices.promoteType(NLS_DOUBLE);
    faces.promoteType(NLS_DOUBLE);
    indexType nVerts = vertices.rows();
    indexType vCols = vertices.columns();
    const double* v = static_cast<const double*>(vertices.dataPointer());
    indexType nFaces = faces.rows();
    indexType maxK = faces.columns();
    const double* f = static_cast<const double*>(faces.dataPointer());
    if (v == nullptr || f == nullptr || nVerts == 0 || nFaces == 0) {
        return;
    }
    bool hit = false;
    double hitDepth = HUGE_VAL;
    for (indexType j = 0; j < nFaces; j++) {
        std::vector<double> xs, ys, zs;
        xs.reserve(maxK);
        ys.reserve(maxK);
        zs.reserve(maxK);
        for (indexType k = 0; k < maxK; k++) {
            double idx = f[j + k * nFaces];
            if (std::isnan(idx) || idx < 1.0) {
                continue;
            }
            indexType vi = static_cast<indexType>(idx) - 1;
            if (vi >= nVerts) {
                continue;
            }
            xs.push_back(v[vi]);
            ys.push_back(v[vi + nVerts]);
            zs.push_back(vCols >= 3 ? v[vi + 2 * nVerts] : 0.0);
        }
        double depth = HUGE_VAL;
        if (hitFilledPolygon(axis, gc, xs, ys, zs, x, y, depth)) {
            hitDepth = hit ? std::min(hitDepth, depth) : depth;
            hit = true;
        }
    }
    if (hit && hitDepth <= bestDepth) {
        bestDepth = hitDepth;
        bestHandle = handle;
    }
}
//=============================================================================
// Surface: each grid cell is a filled quad. XData/YData are full matrices or
// the vectors of a meshgrid (X along columns, Y along rows). ZData is the
// rows-by-cols column-major grid.
static void
hitTestSurface(GOAxis* axis, RenderWeb& gc, GraphicsObject* surface, int64 handle, double x,
    double y, int64& bestHandle, double& bestDepth)
{
    GOPickIndex local;
    bool fresh = true;
    GOPickIndex* index = keptIndex(axis, gc, surface, handle,
        { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR, GO_Z_DATA_PROPERTY_NAME_STR },
        {}, local, fresh);
    if (fresh && !indexSurface(axis, gc, surface, *index)) {
        index->rows = 0;
        index->columns = 0;
    }
    const size_t rows = index->rows;
    const size_t cols = index->columns;
    if (rows < 2 || cols < 2) {
        return;
    }
    const std::vector<double>& pu = index->u;
    const std::vector<double>& pv = index->v;
    const std::vector<double>& pd = index->depth;
    std::vector<uint32_t> items;
    index->candidates(x, y, 0., items);
    bool hit = false;
    double hitDepth = HUGE_VAL;
    std::vector<double> faceU(4), faceV(4);
    for (uint32_t item : items) {
        size_t corners[4];
        faceCorners(item, rows, corners);
        double depth = HUGE_VAL;
        bool finite = true;
        for (int i = 0; i < 4; i++) {
            faceU[i] = pu[corners[i]];
            faceV[i] = pv[corners[i]];
            // a face with a missing (NaN) vertex is not drawn, so it is not hit
            finite = finite && std::isfinite(faceU[i]) && std::isfinite(faceV[i]);
            depth = std::min(depth, pd[corners[i]]);
        }
        if (finite && pointInPolygon(x, y, faceU, faceV)) {
            hitDepth = hit ? std::min(hitDepth, depth) : depth;
            hit = true;
        }
    }
    if (hit && hitDepth <= bestDepth) {
        bestDepth = hitDepth;
        bestHandle = handle;
    }
}
//=============================================================================
// The vertices of face item (columns of rows - 1 faces), in drawing order.
static void
faceCorners(size_t item, size_t rows, size_t* corners)
{
    const size_t r = item % (rows - 1);
    const size_t c = item / (rows - 1);
    corners[0] = r + c * rows;
    corners[1] = r + (c + 1) * rows;
    corners[2] = r + 1 + (c + 1) * rows;
    corners[3] = r + 1 + c * rows;
}
//=============================================================================
// Projects every vertex of a surface once and files its faces by their pixel box.
static bool
indexSurface(GOAxis* axis, RenderWeb& gc, GraphicsObject* surface, GOPickIndex& index)
{
    ArrayOf zdata = surface->findArrayOfProperty(GO_Z_DATA_PROPERTY_NAME_STR);
    if (zdata.isEmpty()) {
        return false;
    }
    zdata.promoteType(NLS_DOUBLE);
    ArrayOf xdata = surface->findArrayOfProperty(GO_X_DATA_PROPERTY_NAME_STR);
    ArrayOf ydata = surface->findArrayOfProperty(GO_Y_DATA_PROPERTY_NAME_STR);
    xdata.promoteType(NLS_DOUBLE);
    ydata.promoteType(NLS_DOUBLE);
    indexType rows = zdata.rows();
    indexType cols = zdata.columns();
    if (rows < 2 || cols < 2) {
        return false;
    }
    const double* zp = static_cast<const double*>(zdata.dataPointer());
    const double* xp = static_cast<const double*>(xdata.dataPointer());
    const double* yp = static_cast<const double*>(ydata.dataPointer());
    indexType xCount = static_cast<indexType>(xdata.elementCount());
    indexType yCount = static_cast<indexType>(ydata.elementCount());
    auto xAt = [&](indexType r, indexType c) -> double {
        if (xp == nullptr) {
            return static_cast<double>(c + 1);
        }
        if (xCount == rows * cols) {
            return xp[r + c * rows];
        }
        if (xCount == cols) {
            return xp[c];
        }
        if (xCount == rows) {
            return xp[r];
        }
        return static_cast<double>(c + 1);
    };
    auto yAt = [&](indexType r, indexType c) -> double {
        if (yp == nullptr) {
            return static_cast<double>(r + 1);
        }
        if (yCount == rows * cols) {
            return yp[r + c * rows];
        }
        if (yCount == rows) {
            return yp[r];
        }
        if (yCount == cols) {
            return yp[c];
        }
        return static_cast<double>(r + 1);
    };
    const size_t count = static_cast<size_t>(rows * cols);
    std::vector<double> xs(count), ys(count), zs(count);
    for (indexType col = 0; col < cols; col++) {
        for (indexType row = 0; row < rows; row++) {
            const size_t k = static_cast<size_t>(row + col * rows);
            xs[k] = xAt(row, col);
            ys[k] = yAt(row, col);
            zs[k] = zp[k];
        }
    }
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    if (mx.size() != count) {
        return false;
    }
    index.project(gc, mx, my, mz);
    index.rows = static_cast<size_t>(rows);
    index.columns = static_cast<size_t>(cols);
    GOPickIndex* filed = &index;
    index.index((index.rows - 1) * (index.columns - 1), gc.width(), gc.height(),
        [filed](size_t item, double* box) {
            size_t corners[4];
            faceCorners(item, filed->rows, corners);
            box[0] = box[2] = HUGE_VAL;
            box[1] = box[3] = -HUGE_VAL;
            for (size_t k : corners) {
                box[0] = std::min(box[0], filed->u[k]);
                box[1] = std::max(box[1], filed->u[k]);
                box[2] = std::min(box[2], filed->v[k]);
                box[3] = std::max(box[3], filed->v[k]);
            }
            return true;
        });
    return true;
}
//=============================================================================
// Text: the filled rectangle of its Extent (in data units). Skipped when the
// extent is not expressed in data coordinates.
static void
hitTestText(GOAxis* axis, RenderWeb& gc, GraphicsObject* text, int64 handle, double x, double y,
    int64& bestHandle, double& bestDepth)
{
    if (text->findProperty(GO_UNITS_PROPERTY_NAME_STR, false) != nullptr
        && !text->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_DATA_STR)) {
        return;
    }
    auto* textObject = dynamic_cast<GOText*>(text);
    if (textObject == nullptr) {
        return;
    }
    std::vector<double> extent = textObject->computeExtent();
    std::vector<double> pos = text->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (extent.size() < 4 || extent[2] <= 0 || extent[3] <= 0) {
        return;
    }
    double z = (pos.size() >= 3) ? pos[2] : 0.0;
    double x0 = extent[0];
    double y0 = extent[1];
    double x1 = extent[0] + extent[2];
    double y1 = extent[1] + extent[3];
    std::vector<double> xs = { x0, x1, x1, x0 };
    std::vector<double> ys = { y0, y0, y1, y1 };
    std::vector<double> zs(4, z);
    double depth = HUGE_VAL;
    if (hitFilledPolygon(axis, gc, xs, ys, zs, x, y, depth) && depth <= bestDepth) {
        bestDepth = depth;
        bestHandle = handle;
    }
}
//=============================================================================
// Scatter / bubble: a hit is a click within a marker. The marker pixel radius is
// sqrt(SizeData)/2 for a scatter (SizeData is the marker area). For a bubble
// chart SizeData is a value mapped to a pixel diameter through the axes' size
// range. A tolerance keeps small markers easy to click.
static void
hitTestScatterLike(GOAxis* axis, RenderWeb& gc, GraphicsObject* object, int64 handle, bool isBubble,
    double x, double y, int64& bestHandle, double& bestDepth)
{
    const double tolerance = 4.0;
    double minDiameter = 3.0, maxDiameter = 50.0;
    if (isBubble) {
        std::vector<double> range
            = axis->findVectorDoubleProperty(GO_BUBBLE_SIZE_RANGE_INTERNAL_PROPERTY_NAME_STR);
        if (range.size() >= 2 && range[0] > 0.0 && range[1] > range[0]) {
            minDiameter = range[0];
            maxDiameter = range[1];
        }
    }
    GOPickIndex local;
    bool fresh = true;
    GOPickIndex* index = keptIndex(axis, gc, object, handle,
        { GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR, GO_Z_DATA_PROPERTY_NAME_STR,
            GO_SIZE_DATA_PROPERTY_NAME_STR },
        { isBubble ? 1. : 0., minDiameter, maxDiameter }, local, fresh);
    if (fresh) {
        indexScatter(axis, gc, object, isBubble, minDiameter, maxDiameter, tolerance, *index);
    }
    std::vector<uint32_t> items;
    index->candidates(x, y, 0., items);
    bool hit = false;
    double hitDepth = HUGE_VAL;
    for (uint32_t i : items) {
        if (index->clipped[i]) {
            continue;
        }
        double ex = x - index->u[i];
        double ey = y - index->v[i];
        if (std::sqrt(ex * ex + ey * ey) <= index->reach[i]) {
            hitDepth = hit ? std::min(hitDepth, index->depth[i]) : index->depth[i];
            hit = true;
        }
    }
    if (hit && hitDepth <= bestDepth) {
        bestDepth = hitDepth;
        bestHandle = handle;
    }
}
//=============================================================================
// Projects the markers of a scatter or bubble chart with their pick radius in pixels,
// and files them by the box of that radius.
static void
indexScatter(GOAxis* axis, RenderWeb& gc, GraphicsObject* object, bool isBubble, double minDiameter,
    double maxDiameter, double tolerance, GOPickIndex& index)
{
    std::vector<double> xs = object->findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR);
    std::vector<double> ys = object->findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR);
    std::vector<double> zs = object->findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR);
    if (xs.size() != ys.size()) {
        xs.clear();
    }
    if (zs.size() != xs.size()) {
        zs.assign(xs.size(), 0.0);
    }
    std::vector<double> sizeData = object->findVectorDoubleProperty(GO_SIZE_DATA_PROPERTY_NAME_STR);
    double minValue = 0.0, maxValue = 1.0;
    if (isBubble && !sizeData.empty()) {
        minValue = *std::min_element(sizeData.begin(), sizeData.end());
        maxValue = *std::max_element(sizeData.begin(), sizeData.end());
        if (maxValue <= minValue) {
            maxValue = (minValue > 0.0) ? minValue : 1.0;
            minValue = (minValue > 0.0) ? minValue * 0.9 : 0.0;
        }
    }
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    if (mx.size() != xs.size()) {
        mx.clear();
        my.clear();
        mz.clear();
    }
    index.project(gc, mx, my, mz);
    const size_t n = mx.size();
    index.reach.assign(n, tolerance);
    for (size_t i = 0; i < n; i++) {
        if (isBubble) {
            double value = sizeData.empty() ? maxValue : sizeData[std::min(i, sizeData.size() - 1)];
            double diameter = maxDiameter;
            if (maxValue > minValue) {
                double normalized = (std::max(0.0, value) - minValue) / (maxValue - minValue);
                normalized = std::max(0.0, std::min(1.0, normalized));
                diameter = std::sqrt(minDiameter * minDiameter
                    + normalized * (maxDiameter * maxDiameter - minDiameter * minDiameter));
            }
            index.reach[i] = std::max(diameter * 0.5, tolerance);
        } else if (!sizeData.empty()) {
            double area = sizeData[std::min(i, sizeData.size() - 1)];
            index.reach[i] = std::max(std::sqrt(std::max(0.0, area)) * 0.5, tolerance);
        }
    }
    GOPickIndex* filed = &index;
    index.index(n, gc.width(), gc.height(), [filed](size_t i, double* box) {
        if (filed->clipped[i]) {
            return false;
        }
        box[0] = filed->u[i] - filed->reach[i];
        box[1] = filed->u[i] + filed->reach[i];
        box[2] = filed->v[i] - filed->reach[i];
        box[3] = filed->v[i] + filed->reach[i];
        return true;
    });
}
//=============================================================================
// Tests the pointer against the pickable children of one axes, using the
// axes' own projection (the surface it is painted on, width x height pixels).
struct AxesPick
{
    GOAxis* axis = nullptr;
    RenderWeb* gc = nullptr;
    double x = 0.0;
    double y = 0.0;
    double width = 0.0;
    double height = 0.0;
    // the plot box in pixels (bottom-left origin), for the objects clipped to it
    std::vector<double> box;
    bool clipTo2DBox = false;
    // in a 2-D view the drawing order alone decides between two hits
    bool flat = false;
    int64 bestHandle = -1;
    double bestDepth = HUGE_VAL;
    // hidden groups that draw a series for it (RendererState.Renderer), and that series
    std::unordered_map<int64, int64> rendererOwners;
};
//=============================================================================
// A series drawn by a hidden group keeps the group in RendererState.Renderer: a click on
// what the group draws hits the series.
static void
collectRendererOwners(const std::vector<int64>& handles, std::unordered_map<int64, int64>& owners)
{
    for (int64 handle : handles) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        GOGenericProperty* state = child != nullptr
            ? child->findProperty(GO_RENDERER_STATE_PROPERTY_NAME_STR, false)
            : nullptr;
        if (state == nullptr) {
            continue;
        }
        ArrayOf value = state->get();
        if (!value.isStruct() || !value.isScalar() || !value.isField("Renderer")) {
            continue;
        }
        ArrayOf renderer = value.field("Renderer");
        if (renderer.isGraphicsObject() && renderer.isScalar()) {
            owners[renderer.asGraphicsObjectScalar()] = handle;
        }
    }
}
//=============================================================================
static void
pickInAxes(GOAxis* axis, int64 axisHandle, double x, double y, double width, double height,
    int64& bestHandle, double& bestDepth, int64& fallbackAxes)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr || width <= 0 || height <= 0) {
        return;
    }
    RenderWeb gc(0, 0, width, height);
    axis->setupProjectionOnly(gc, false);
    AxesPick pick;
    pick.axis = axis;
    pick.gc = &gc;
    pick.x = x;
    pick.y = y;
    pick.width = width;
    pick.height = height;
    pick.box = axis->getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR);
    pick.flat = axis->is2D();
    pick.clipTo2DBox = pick.box.size() == 4 && pick.flat;
    pick.bestHandle = bestHandle;
    pick.bestDepth = bestDepth;
    // The axes itself is the fallback target when no child is hit and the
    // pointer is inside its box (last pickable axes under the pointer wins).
    if (isPickableObject(axis) && pick.box.size() == 4 && x >= pick.box[0]
        && x <= pick.box[0] + pick.box[2] && y >= pick.box[1] && y <= pick.box[1] + pick.box[3]) {
        fallbackAxes = axisHandle;
    }
    // a child with HitTest 'off' passes the click to its nearest ancestor that takes it
    const bool axesTakesHits = axis->findProperty(GO_HIT_TEST_PROPERTY_NAME_STR, false) == nullptr
        || !axis->stringCheck(GO_HIT_TEST_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    collectRendererOwners(children->data(), pick.rendererOwners);
    std::vector<GraphicsObject*> transforms;
    pickInObjects(pick, children->data(), axesTakesHits ? axisHandle : -1, transforms);
    bestHandle = pick.bestHandle;
    bestDepth = pick.bestDepth;
}
//=============================================================================
// Visits objects in drawing order: a later object hit at the same depth wins. Groups
// and transforms are walked into; ancestorTarget is the object that gets a click on a
// child whose HitTest is 'off'.
static void
pickInObjects(AxesPick& pick, const std::vector<int64>& handles, int64 ancestorTarget,
    std::vector<GraphicsObject*>& transforms)
{
    for (int64 handle : handles) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr) {
            continue;
        }
        if (isHiddenFromClicks(child)) {
            continue;
        }
        const bool takesHits = child->findProperty(GO_HIT_TEST_PROPERTY_NAME_STR, false) == nullptr
            || !child->stringCheck(GO_HIT_TEST_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
        // an internal drawing of the axes (polar grid, labels) is hidden from handles and
        // takes no click: what is under it gets the click
        if (!takesHits && child->findProperty(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, false)
            && child->stringCheck(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)
            && pick.rendererOwners.find(handle) == pick.rendererOwners.end()) {
            continue;
        }
        int64 target = takesHits ? handle : ancestorTarget;
        auto owner = pick.rendererOwners.find(handle);
        if (owner != pick.rendererOwners.end()) {
            // everything the hidden group draws belongs to its series, with the series rules
            GraphicsObject* series = findGraphicsObject(owner->second, false);
            if (series == nullptr || !isPickableObject(series)) {
                if (series == nullptr
                    || series->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)
                    || (series->findProperty(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, false)
                        && series->stringCheck(
                            GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR))) {
                    continue;
                }
                target = ancestorTarget;
            } else {
                target = owner->second;
            }
            pickOwnedGroup(pick, child, target, transforms);
            continue;
        }
        if (dynamic_cast<GOGroup*>(child) != nullptr) {
            auto* children = dynamic_cast<GOGObjectsProperty*>(
                child->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
            if (children == nullptr) {
                continue;
            }
            const bool isTransform = dynamic_cast<GOTransform*>(child) != nullptr;
            if (isTransform) {
                transforms.push_back(child);
            }
            pickInObjects(pick, children->data(), target, transforms);
            if (isTransform) {
                transforms.pop_back();
            }
            continue;
        }
        // PickableParts 'none': the click goes to what is under the object
        if (child->findProperty(GO_PICKABLE_PARTS_PROPERTY_NAME_STR, false) != nullptr
            && child->stringCheck(
                GO_PICKABLE_PARTS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR)) {
            continue;
        }
        // an object clipped to the axes is not hit outside the plot box
        const bool clipped = child->findProperty(GO_CLIPPING_PROPERTY_NAME_STR, false) == nullptr
            || child->stringCheck(GO_CLIPPING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        // a stroke at the edge of the box is still hit within the pick tolerance
        const double margin = 4.0;
        if (pick.clipTo2DBox && clipped
            && (pick.x < pick.box[0] - margin || pick.x > pick.box[0] + pick.box[2] + margin
                || pick.y < pick.box[1] - margin || pick.y > pick.box[1] + pick.box[3] + margin)) {
            continue;
        }
        int64 hitHandle = -1;
        double depth = HUGE_VAL;
        RenderWeb& gc = *pick.gc;
        const double x = pick.x;
        const double y = pick.y;
        if (!transforms.empty() || !clipped) {
            // the dedicated tests below ignore the transform matrices and stop at the limits
            if (hitTestPainted(pick, child, transforms, depth)) {
                hitHandle = handle;
            }
        } else if (dynamic_cast<GOLineSeries*>(child) != nullptr) {
            hitTestLine(pick.axis, gc, child, handle, x, y, hitHandle, depth);
        } else if (dynamic_cast<GOSurface*>(child) != nullptr) {
            // before the image test: a surface derives from the image
            hitTestSurface(pick.axis, gc, child, handle, x, y, hitHandle, depth);
        } else if (dynamic_cast<GOImage*>(child) != nullptr) {
            hitTestImage(pick.axis, gc, child, handle, x, y, hitHandle, depth);
        } else if (dynamic_cast<GOBubbleChart*>(child) != nullptr) {
            hitTestScatterLike(pick.axis, gc, child, handle, true, x, y, hitHandle, depth);
        } else if (dynamic_cast<GOScatterSeries*>(child) != nullptr) {
            hitTestScatterLike(pick.axis, gc, child, handle, false, x, y, hitHandle, depth);
        } else if (dynamic_cast<GOPatch*>(child) != nullptr) {
            hitTestPatch(pick.axis, gc, child, handle, x, y, hitHandle, depth);
        } else if (dynamic_cast<GOText*>(child) != nullptr) {
            hitTestText(pick.axis, gc, child, handle, x, y, hitHandle, depth);
        } else if (hitTestPainted(pick, child, transforms, depth)) {
            // every other series (bar, stem, stairs, errorbar, quiver, contour, rectangle,
            // constant line, animated line...) is tested against what it draws
            hitHandle = handle;
        }
        if (hitHandle >= 0 && pick.flat) {
            depth = 0.0;
        }
        if (hitHandle >= 0 && depth <= pick.bestDepth) {
            pick.bestDepth = depth;
            pick.bestHandle = target;
        }
    }
}
//=============================================================================
// Tests a hidden group that draws a series: any hit of its content goes to target.
static void
pickOwnedGroup(
    AxesPick& pick, GraphicsObject* group, int64 target, std::vector<GraphicsObject*>& transforms)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        group->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return;
    }
    // the lines of the group take hits even when their own HitTest is 'off'
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr) {
            continue;
        }
        double depth = HUGE_VAL;
        if (!hitTestPainted(pick, child, transforms, depth)) {
            continue;
        }
        if (pick.flat) {
            depth = 0.0;
        }
        if (depth <= pick.bestDepth) {
            pick.bestDepth = depth;
            pick.bestHandle = target;
        }
    }
}
//=============================================================================
// Paints the object alone with the axes projection and the enclosing transforms, then
// tests the pointer against the primitives it drew.
static bool
hitTestPainted(AxesPick& pick, GraphicsObject* object,
    const std::vector<GraphicsObject*>& transforms, double& depth)
{
    RenderWeb gc(0, 0, pick.width, pick.height);
    // the patches of a flat axes come out as polygons instead of a GPU mesh
    gc.setFlatPatchesAsPolygons(true);
    pick.axis->setupPickProjection(gc);
    size_t pushed = 0;
    for (GraphicsObject* transform : transforms) {
        auto* matrixProperty = dynamic_cast<GOArrayOfProperty*>(
            transform->findProperty(GO_MATRIX_PROPERTY_NAME_STR, false));
        if (matrixProperty == nullptr) {
            continue;
        }
        ArrayOf matrix(matrixProperty->data());
        if (matrix.isNumeric() && matrix.elementCount() == 16) {
            matrix.promoteType(NLS_DOUBLE);
            gc.pushModelMatrix(static_cast<const double*>(matrix.dataPointer()));
            pushed++;
        }
    }
    object->paintMe(gc);
    gc.flush3d();
    for (size_t k = 0; k < pushed; ++k) {
        gc.popModelMatrix();
    }
    // the primitives are in pixels from the top-left corner
    return hitTestPrimitives(gc.primitives(), pick.x, pick.height - pick.y, depth);
}
//=============================================================================
static bool
isPaintedColor(const std::string& color)
{
    return !color.empty() && color != "none" && color != "transparent";
}
//=============================================================================
// x, y: pixels from the top-left corner. A stroke is hit within half its width, at
// least 4 pixels; a filled shape inside; a marker within its radius plus 2 pixels.
static bool
hitTestPrimitives(
    const std::vector<WebDrawPrimitive>& primitives, double x, double y, double& depth)
{
    const double tolerance = 4.0;
    bool hit = false;
    auto take = [&](double primitiveDepth) {
        depth = hit ? std::min(depth, primitiveDepth) : primitiveDepth;
        hit = true;
    };
    for (const auto& p : primitives) {
        const double strokeTol = std::max(p.width * 0.5, tolerance);
        if (p.kind == "line") {
            if (pointSegmentDistance(x, y, p.x1, p.y1, p.x2, p.y2) <= strokeTol) {
                take(p.depth);
            }
        } else if (p.kind == "segments") {
            for (size_t k = 0; k + 1 < p.points.size(); k += 2) {
                if (pointSegmentDistance(x, y, p.points[k].first, p.points[k].second,
                        p.points[k + 1].first, p.points[k + 1].second)
                    <= strokeTol) {
                    take(p.depth);
                    break;
                }
            }
        } else if (p.kind == "polyline" || p.kind == "polygon") {
            const bool closed = p.kind == "polygon";
            const bool stroked = !closed || isPaintedColor(p.stroke);
            const size_t n = p.points.size();
            bool primitiveHit = false;
            if (closed && isPaintedColor(p.color) && n >= 3) {
                std::vector<double> xs(n), ys(n);
                for (size_t k = 0; k < n; ++k) {
                    xs[k] = p.points[k].first;
                    ys[k] = p.points[k].second;
                }
                primitiveHit = pointInPolygon(x, y, xs, ys);
            }
            for (size_t k = 0; stroked && !primitiveHit && k + 1 < n + (closed ? 1 : 0); ++k) {
                const auto& a = p.points[k % n];
                const auto& c = p.points[(k + 1) % n];
                primitiveHit
                    = pointSegmentDistance(x, y, a.first, a.second, c.first, c.second) <= strokeTol;
            }
            if (primitiveHit) {
                take(p.depth);
            }
        } else if (p.kind == "rect" || p.kind == "image") {
            if (x >= p.x && x <= p.x + p.w && y >= p.y && y <= p.y + p.h) {
                take(p.depth);
            }
        } else if (p.kind == "rects") {
            for (size_t k = 0; k + 3 < p.rectXYWH.size(); k += 4) {
                const double rx = p.rectXYWH[k];
                const double ry = p.rectXYWH[k + 1];
                const double rw = p.rectXYWH[k + 2];
                const double rh = p.rectXYWH[k + 3];
                if (x >= std::min(rx, rx + rw) && x <= std::max(rx, rx + rw)
                    && y >= std::min(ry, ry + rh) && y <= std::max(ry, ry + rh)) {
                    take(p.depth);
                    break;
                }
            }
        } else if (p.kind == "text" && !p.text.empty() && p.rotation == 0.0) {
            // the box of the string, from its size: about 0.6 em per character
            const double textWidth = 0.6 * p.size * static_cast<double>(p.text.size());
            double left = p.x;
            if (p.align == "center") {
                left -= textWidth / 2.0;
            } else if (p.align == "right") {
                left -= textWidth;
            }
            if (x >= left && x <= left + textWidth && y >= p.y - p.size && y <= p.y + p.size) {
                take(p.depth);
            }
        } else if (p.kind == "points") {
            for (size_t k = 0; k < p.pointRadii.size() && 2 * k + 1 < p.pointCenters.size(); ++k) {
                const double ex = x - p.pointCenters[2 * k];
                const double ey = y - p.pointCenters[2 * k + 1];
                const double radius = std::max(p.pointRadii[k] + 2.0, tolerance);
                if (ex * ex + ey * ey <= radius * radius) {
                    take(p.depth);
                    break;
                }
            }
        }
    }
    return hit;
}
//=============================================================================
static void
pickInChildren(GraphicsObject* parent, double x, double y, double width, double height,
    double scale, int64& bestHandle, double& bestDepth, int64& fallbackAxes)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr) {
            continue;
        }
        if (auto* axis = dynamic_cast<GOAxis*>(child)) {
            pickInAxes(axis, handle, x * scale, y * scale, width * scale, height * scale,
                bestHandle, bestDepth, fallbackAxes);
        } else if (auto* container = dynamic_cast<GOUIContainer*>(child)) {
            std::vector<double> c;
            if (containerContentPoint(container, width, height, c)) {
                pickInChildren(container, x - c[0], y - c[1], c[2], c[3], 1.0, bestHandle,
                    bestDepth, fallbackAxes);
            }
        } else if (dynamic_cast<GOTiledChartLayout*>(child) != nullptr) {
            pickInChildren(child, x, y, width, height, scale, bestHandle, bestDepth, fallbackAxes);
        }
    }
}
//=============================================================================
int64
pickObjectAtPixel(GOFigure* fig, double x, double y)
{
    if (fig == nullptr) {
        return -1;
    }
    double width = fig->getLayoutWidth();
    double height = fig->getLayoutHeight();
    if (width <= 0 || height <= 0) {
        return -1;
    }
    // legends and colorbars are drawn over the axes, the annotations over everything
    const int64 decoration = decorationAtPixel(fig, x, y);
    figureContentPoint(fig, x, y);
    const double scale = fig->getRenderScale();
    const int64 annotation
        = annotationAtPixel(fig, x * scale, y * scale, width * scale, height * scale);
    if (annotation >= 0) {
        return annotation;
    }
    if (decoration >= 0) {
        return decoration;
    }
    int64 bestHandle = -1;
    double bestDepth = HUGE_VAL;
    int64 fallbackAxes = -1;
    pickInChildren(fig, x, y, width, height, scale, bestHandle, bestDepth, fallbackAxes);
    // An object drawn under the pointer wins; otherwise the axes under the
    // pointer is the target (as the native window does); otherwise nothing.
    return (bestHandle >= 0) ? bestHandle : fallbackAxes;
}
//=============================================================================
// The top-most annotation of the figure under the pointer (pixels of the figure
// surface, bottom-left origin), tested against what it draws.
static int64
annotationAtPixel(GOFigure* fig, double x, double y, double width, double height)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        fig->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr || width <= 0 || height <= 0) {
        return -1;
    }
    std::vector<int64> handles(children->data());
    for (auto it = handles.rbegin(); it != handles.rend(); ++it) {
        GraphicsObject* child = findGraphicsObject(*it, false);
        if (dynamic_cast<GOAnnotation*>(child) == nullptr || !isPickableObject(child)) {
            continue;
        }
        RenderWeb gc(0, 0, width, height);
        child->paintMe(gc);
        double depth = 0.0;
        if (hitTestPrimitives(gc.primitives(), x, height - y, depth)) {
            return *it;
        }
    }
    return -1;
}
//=============================================================================
// Walks the objects that can hold axes. (x, y) and (width, height) are the
// pointer and the size of the current frame in logical pixels: the figure
// drawing area, then the content area of each nested container. scale is the
// ratio of the surface the axes of that frame are painted on: the render scale
// of the figure canvas, 1 for a container.
static void
updateChildrenCurrentPoint(
    GraphicsObject* parent, double x, double y, double width, double height, double scale)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return;
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr) {
            continue;
        }
        if (auto* axis = dynamic_cast<GOAxis*>(child)) {
            // the pointer pixel is read at its center
            updateAxesCurrentPoint(
                axis, (x - 0.5) * scale, (y - 0.5) * scale, width * scale, height * scale);
        } else if (auto* container = dynamic_cast<GOUIContainer*>(child)) {
            std::vector<double> c;
            if (containerContentPoint(container, width, height, c)) {
                updateChildrenCurrentPoint(container, x - c[0], y - c[1], c[2], c[3], 1.0);
            }
        } else if (dynamic_cast<GOTiledChartLayout*>(child) != nullptr) {
            updateChildrenCurrentPoint(child, x, y, width, height, scale);
        }
    }
}
//=============================================================================
// The two points of the view line under the pointer (GOAxisPixelMapping::currentPointRows).
static void
updateAxesCurrentPoint(GOAxis* axis, double x, double y, double width, double height)
{
    auto* currentPoint = dynamic_cast<GOArrayOfProperty*>(
        axis->findProperty(GO_CURRENT_POINT_PROPERTY_NAME_STR, false));
    if (currentPoint == nullptr) {
        return;
    }
    RenderWeb gc(0, 0, width, height);
    axis->setupProjectionOnly(gc, false);
    GOAxisPixelMapping mapping;
    if (!mapping.initialize(axis, gc)) {
        return;
    }
    GOAxisPixelMapping::Vec3 rows[2];
    if (!mapping.currentPointRows(x, y, rows[0], rows[1])) {
        return;
    }
    // a datetime ruler counts days from its ReferenceDate
    const wchar_t* rulers[3]
        = { GO_X_AXIS_PROPERTY_NAME_STR, GO_Y_AXIS_PROPERTY_NAME_STR, GO_Z_AXIS_PROPERTY_NAME_STR };
    double origin[3] = { 0., 0., 0. };
    for (int k = 0; k < 3; k++) {
        origin[k] = rulerNumericOrigin(axis, rulers[k]);
    }
    double* values = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, 6));
    ArrayOf result(NLS_DOUBLE, Dimensions(2, 3), values);
    for (int row = 0; row < 2; row++) {
        values[row] = rows[row][0] - origin[0];
        values[row + 2] = rows[row][1] - origin[1];
        values[row + 4] = rows[row][2] - origin[2];
    }
    currentPoint->data(result);
}
//=============================================================================
// The value the numbers of a ruler count from: the ReferenceDate (a serial day number)
// of a datetime ruler, 0 otherwise.
static double
rulerNumericOrigin(GOAxis* axis, const wchar_t* rulerProperty)
{
    auto* handles = dynamic_cast<GOGObjectsProperty*>(axis->findProperty(rulerProperty, false));
    if (handles == nullptr || handles->data().empty()) {
        return 0.;
    }
    auto* ruler = dynamic_cast<GORuler*>(findGraphicsObject(handles->data()[0], false));
    if (ruler == nullptr || ruler->getValueKind() != RULER_VALUE_DATETIME) {
        return 0.;
    }
    auto* reference = dynamic_cast<GOArrayOfProperty*>(
        ruler->findProperty(GO_REFERENCE_DATE_PROPERTY_NAME_STR, false));
    if (reference == nullptr) {
        return 0.;
    }
    ArrayOf value = reference->data();
    if (!value.isDoubleType() || !value.isScalar()) {
        return 0.;
    }
    const double origin = value.asDoubleScalar();
    return std::isfinite(origin) ? origin : 0.;
}
//=============================================================================
// Content area of a ui container in its parent frame (width x height): {x, y, w, h}.
bool
containerContentPoint(
    GOUIContainer* container, double width, double height, std::vector<double>& point)
{
    // Objects of a hidden tab or panel never receive the pointer.
    if (isHiddenUIContainer(container)) {
        return false;
    }
    RenderWeb parentFrame(0, 0, width, height);
    std::vector<double> frame = container->frameRect(parentFrame);
    if (frame.size() != 4 || frame[2] <= 0 || frame[3] <= 0) {
        return false;
    }
    // A uitab maps its pointer into the group page, as its children are laid out.
    std::vector<double> content;
    if (!uiContainerChildContentRect(container, frame[2], frame[3], content)
        || content.size() != 4) {
        return false;
    }
    point = { frame[0] + content[0], frame[1] + content[1], content[2], content[3] };
    // a scrolled container shows its content shifted
    std::vector<double> visible;
    double shiftX = 0;
    double shiftY = 0;
    if (uiScrollContentShift(container, frame[2], frame[3], visible, shiftX, shiftY)) {
        point[0] += shiftX;
        point[1] += visible[1] + shiftY;
    }
    return true;
}
//=============================================================================
// The pointer (x, y) of a figure, in the frame of its content: a scrolled figure shows
// its axes and ui children shifted.
static void
figureContentPoint(GOFigure* fig, double& x, double& y)
{
    std::vector<double> visible;
    double shiftX = 0;
    double shiftY = 0;
    if (uiScrollContentShift(
            fig, fig->getLayoutWidth(), fig->getLayoutHeight(), visible, shiftX, shiftY)) {
        x -= shiftX;
        y -= visible[1] + shiftY;
    }
}
//=============================================================================
// Calls visit on the children of parent and of its ui containers, top-most first,
// in the frame of each holder, until visit returns true.
bool
visitDecorations(GraphicsObject* parent, double x, double y, double width, double height,
    const std::function<bool(GraphicsObject*, int64, double, double, double, double)>& visit)
{
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr || width <= 0 || height <= 0) {
        return false;
    }
    std::vector<int64> handles(children->data());
    for (auto it = handles.rbegin(); it != handles.rend(); ++it) {
        GraphicsObject* child = findGraphicsObject(*it, false);
        if (auto* container = dynamic_cast<GOUIContainer*>(child)) {
            std::vector<double> c;
            if (containerContentPoint(container, width, height, c)
                && visitDecorations(container, x - c[0], y - c[1], c[2], c[3], visit)) {
                return true;
            }
        } else if (child != nullptr && visit(child, *it, x, y, width, height)) {
            return true;
        }
    }
    return false;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
