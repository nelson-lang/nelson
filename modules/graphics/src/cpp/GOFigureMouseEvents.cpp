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
#include "GOFigureMouseEvents.hpp"
#include "GOFigure.hpp"
#include "GOAxis.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOColorBar.hpp"
#include "GOBubbleChart.hpp"
#include "GOGObjectsProperty.hpp"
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
static bool
pushFigureCallback(GOFigure* fig, const std::wstring& propertyName, const std::wstring& eventType);
static void
pushObjectCallback(
    GraphicsObject* object, const std::wstring& propertyName, const std::wstring& eventType);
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
static bool
hitFilledPolygon(GOAxis* axis, RenderWeb& gc, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs, double px, double py,
    double& polygonDepth);
static void
hitTestScatterLike(GOAxis* axis, RenderWeb& gc, GraphicsObject* object, int64 handle, bool isBubble,
    double x, double y, int64& bestHandle, double& bestDepth);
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
// the native window did. The state of the current drag (one at a time) lives here.
namespace {
    struct AxesDragRotation
    {
        bool active = false;
        GOFigure* figure = nullptr;
        int64 axes = -1;
        double pressX = 0.0;
        double pressY = 0.0;
        double startAzimuth = 0.0;
        double startElevation = 0.0;
    };
    static AxesDragRotation s_axesDrag;
} // namespace
//=============================================================================
// The 3D axes under the pointer that still has its default interactions, or null.
static GOAxis*
rotatableAxesAtPixel(GOFigure* fig, double x, double y)
{
    const int64 picked = pickObjectAtPixel(fig, x, y);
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
beginAxesDragRotation(GOFigure* fig, double x, double y, const std::wstring& selectionType)
{
    s_axesDrag = AxesDragRotation();
    // Only a plain left drag rotates (the pan/zoom gestures are not synthesized here).
    if (selectionType != GO_PROPERTY_VALUE_NORMAL_STR) {
        return;
    }
    GOAxis* axis = rotatableAxesAtPixel(fig, x, y);
    if (axis == nullptr) {
        return;
    }
    s_axesDrag.active = true;
    s_axesDrag.figure = fig;
    s_axesDrag.axes = findGraphicsObjectHandle(axis);
    s_axesDrag.pressX = x;
    s_axesDrag.pressY = y;
    axis->getView(s_axesDrag.startAzimuth, s_axesDrag.startElevation);
}
//=============================================================================
// Rotates the dragged axes from the pixel offset since the press. Returns true when the
// motion drove a rotation (so it counts as delivered even without a motion callback).
static bool
applyAxesDragRotation(GOFigure* fig, double x, double y)
{
    if (!s_axesDrag.active || s_axesDrag.figure != fig) {
        return false;
    }
    auto* axis = dynamic_cast<GOAxis*>(findGraphicsObject(s_axesDrag.axes, false));
    if (axis == nullptr) {
        s_axesDrag.active = false;
        return false;
    }
    // Screen y grows upward here; dragging up lifts the elevation. Half a degree per pixel
    // matches the native window closely enough for the interaction to read naturally.
    const double degreesPerPixel = 0.5;
    double azimuth = s_axesDrag.startAzimuth + (x - s_axesDrag.pressX) * degreesPerPixel;
    double elevation = s_axesDrag.startElevation + (y - s_axesDrag.pressY) * degreesPerPixel;
    elevation = std::clamp(elevation, -90.0, 90.0);
    axis->setView(azimuth, elevation);
    axis->updateViewState();
    return true;
}
//=============================================================================
static void
endAxesDragRotation()
{
    s_axesDrag = AxesDragRotation();
}
//=============================================================================
bool
dispatchFigureMouseEvent(GOFigure* fig, const std::wstring& action, double x, double y,
    const std::wstring& selectionType)
{
    if (fig == nullptr) {
        return false;
    }
    const bool listensToMotion = figureListensToMotion(fig);
    bool rotating = false;
    if (action == L"motion") {
        rotating = applyAxesDragRotation(fig, x, y);
        if (!rotating && !listensToMotion) {
            return false;
        }
    }
    updateFigureCurrentPoint(fig, x, y);
    if (action == L"press") {
        setFigureSelectionType(fig, selectionType);
        pushFigureCallback(fig, GO_WINDOW_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, L"WindowMousePress");
        int64 picked = pickObjectAtPixel(fig, x, y);
        if (picked >= 0) {
            setCurrentObject(picked);
            GraphicsObject* object = findGraphicsObject(picked, false);
            if (object != nullptr) {
                pushObjectCallback(object, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, L"ButtonDown");
            }
        } else {
            pushFigureCallback(fig, GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR, L"ButtonDown");
        }
        // A click on a legend entry also fires that legend's ItemHitFcn, with the
        // entry's plotted object as Peer (same behaviour as the native window).
        fireLegendItemHit(fig, x, y, selectionType);
        beginAxesDragRotation(fig, x, y, selectionType);
    } else if (action == L"motion") {
        pushFigureCallback(
            fig, GO_WINDOW_BUTTON_MOTION_FCN_PROPERTY_NAME_STR, L"WindowMouseMotion");
    } else if (action == L"release") {
        pushFigureCallback(fig, GO_WINDOW_BUTTON_UP_FCN_PROPERTY_NAME_STR, L"WindowMouseRelease");
        endAxesDragRotation();
    }
    return listensToMotion || rotating;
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
pushObjectCallback(
    GraphicsObject* object, const std::wstring& propertyName, const std::wstring& eventType)
{
    auto* callback = dynamic_cast<GOCallbackProperty*>(object->findProperty(propertyName, false));
    if (callback == nullptr || callback->get().isEmpty()) {
        return;
    }
    callback->pushEvent(object, L"MouseData", eventType);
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
// An object is pickable unless it is hidden, or HitTest == 'off', or
// PickableParts == 'none'. Same rule as the Qt isPickable helper.
static bool
isPickableObject(GraphicsObject* object)
{
    if (object == nullptr) {
        return false;
    }
    if (object->findProperty(GO_VISIBLE_PROPERTY_NAME_STR, false) != nullptr
        && object->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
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
    std::vector<double> xs = line->findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR);
    std::vector<double> ys = line->findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR);
    std::vector<double> zs = line->findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR);
    // a line of a polar axes is drawn from its ThetaData and RData
    buildPolarLineData(line, xs, ys);
    if (xs.empty() || xs.size() != ys.size()) {
        return;
    }
    if (zs.size() != xs.size()) {
        zs.assign(xs.size(), 0.0);
    }
    std::vector<double> mxs, mys, mzs;
    axis->reMap(xs, ys, zs, mxs, mys, mzs);
    if (mxs.size() != xs.size()) {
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
    size_t n = mxs.size();
    std::vector<double> pu(n), pv(n), pd(n);
    std::vector<char> ok(n, 0);
    for (size_t i = 0; i < n; i++) {
        double u = 0, v = 0, d = 0;
        bool clipped = false;
        gc.toPixels(mxs[i], mys[i], mzs[i], u, v, d, clipped);
        ok[i] = clipped ? 0 : 1;
        pu[i] = u;
        pv[i] = v;
        pd[i] = d;
    }
    bool hit = false;
    double hitDepth = HUGE_VAL;
    if (hasStroke) {
        for (size_t i = 0; i + 1 < n; i++) {
            if (!ok[i] || !ok[i + 1]) {
                continue;
            }
            if (pointSegmentDistance(x, y, pu[i], pv[i], pu[i + 1], pv[i + 1]) <= strokeTol) {
                double depth = std::min(pd[i], pd[i + 1]);
                hitDepth = hit ? std::min(hitDepth, depth) : depth;
                hit = true;
            }
        }
    }
    if (hasMarker) {
        for (size_t i = 0; i < n; i++) {
            if (!ok[i]) {
                continue;
            }
            double ex = x - pu[i];
            double ey = y - pv[i];
            if (std::sqrt(ex * ex + ey * ey) <= markerTol) {
                hitDepth = hit ? std::min(hitDepth, pd[i]) : pd[i];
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
    ArrayOf zdata = surface->findArrayOfProperty(GO_Z_DATA_PROPERTY_NAME_STR);
    if (zdata.isEmpty()) {
        return;
    }
    zdata.promoteType(NLS_DOUBLE);
    ArrayOf xdata = surface->findArrayOfProperty(GO_X_DATA_PROPERTY_NAME_STR);
    ArrayOf ydata = surface->findArrayOfProperty(GO_Y_DATA_PROPERTY_NAME_STR);
    xdata.promoteType(NLS_DOUBLE);
    ydata.promoteType(NLS_DOUBLE);
    indexType rows = zdata.rows();
    indexType cols = zdata.columns();
    if (rows < 2 || cols < 2) {
        return;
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
    bool hit = false;
    double hitDepth = HUGE_VAL;
    for (indexType c = 0; c + 1 < cols; c++) {
        for (indexType r = 0; r + 1 < rows; r++) {
            std::vector<double> xs = { xAt(r, c), xAt(r, c + 1), xAt(r + 1, c + 1), xAt(r + 1, c) };
            std::vector<double> ys = { yAt(r, c), yAt(r, c + 1), yAt(r + 1, c + 1), yAt(r + 1, c) };
            std::vector<double> zs = { zp[r + c * rows], zp[r + (c + 1) * rows],
                zp[(r + 1) + (c + 1) * rows], zp[(r + 1) + c * rows] };
            double depth = HUGE_VAL;
            if (hitFilledPolygon(axis, gc, xs, ys, zs, x, y, depth)) {
                hitDepth = hit ? std::min(hitDepth, depth) : depth;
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
    std::vector<double> xs = object->findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR);
    std::vector<double> ys = object->findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR);
    std::vector<double> zs = object->findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR);
    if (xs.empty() || xs.size() != ys.size()) {
        return;
    }
    if (zs.size() != xs.size()) {
        zs.assign(xs.size(), 0.0);
    }
    std::vector<double> sizeData = object->findVectorDoubleProperty(GO_SIZE_DATA_PROPERTY_NAME_STR);
    const double tolerance = 4.0;
    double minValue = 0.0, maxValue = 1.0, minDiameter = 3.0, maxDiameter = 50.0;
    if (isBubble) {
        if (!sizeData.empty()) {
            minValue = *std::min_element(sizeData.begin(), sizeData.end());
            maxValue = *std::max_element(sizeData.begin(), sizeData.end());
            if (maxValue <= minValue) {
                maxValue = (minValue > 0.0) ? minValue : 1.0;
                minValue = (minValue > 0.0) ? minValue * 0.9 : 0.0;
            }
        }
        std::vector<double> range
            = axis->findVectorDoubleProperty(GO_BUBBLE_SIZE_RANGE_INTERNAL_PROPERTY_NAME_STR);
        if (range.size() >= 2 && range[0] > 0.0 && range[1] > range[0]) {
            minDiameter = range[0];
            maxDiameter = range[1];
        }
    }
    std::vector<double> mx, my, mz;
    axis->reMap(xs, ys, zs, mx, my, mz);
    if (mx.size() != xs.size()) {
        return;
    }
    bool hit = false;
    double hitDepth = HUGE_VAL;
    for (size_t i = 0; i < mx.size(); i++) {
        double u = 0, v = 0, d = 0;
        bool clipped = false;
        gc.toPixels(mx[i], my[i], mz[i], u, v, d, clipped);
        if (clipped) {
            continue;
        }
        double radius = tolerance;
        if (isBubble) {
            double value = sizeData.empty() ? maxValue : sizeData[std::min(i, sizeData.size() - 1)];
            double diameter = maxDiameter;
            if (maxValue > minValue) {
                double normalized = (std::max(0.0, value) - minValue) / (maxValue - minValue);
                normalized = std::max(0.0, std::min(1.0, normalized));
                diameter = std::sqrt(minDiameter * minDiameter
                    + normalized * (maxDiameter * maxDiameter - minDiameter * minDiameter));
            }
            radius = std::max(diameter * 0.5, tolerance);
        } else if (!sizeData.empty()) {
            double area = sizeData[std::min(i, sizeData.size() - 1)];
            radius = std::max(std::sqrt(std::max(0.0, area)) * 0.5, tolerance);
        }
        double ex = x - u;
        double ey = y - v;
        if (std::sqrt(ex * ex + ey * ey) <= radius) {
            hitDepth = hit ? std::min(hitDepth, d) : d;
            hit = true;
        }
    }
    if (hit && hitDepth <= bestDepth) {
        bestDepth = hitDepth;
        bestHandle = handle;
    }
}
//=============================================================================
// Tests the pointer against the pickable children of one axes, using the
// axes' own projection (the surface it is painted on, width x height pixels).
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
    // The axes itself is the fallback target when no child is hit and the
    // pointer is inside its box (last pickable axes under the pointer wins).
    if (isPickableObject(axis)) {
        std::vector<double> box
            = axis->getPropertyVectorAsPixels(gc, GO_POSITION_PROPERTY_NAME_STR);
        if (box.size() == 4 && x >= box[0] && x <= box[0] + box[2] && y >= box[1]
            && y <= box[1] + box[3]) {
            fallbackAxes = axisHandle;
        }
    }
    for (int64 handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child == nullptr || !isPickableObject(child)) {
            continue;
        }
        if (dynamic_cast<GOLineSeries*>(child) != nullptr) {
            hitTestLine(axis, gc, child, handle, x, y, bestHandle, bestDepth);
        } else if (dynamic_cast<GOImage*>(child) != nullptr) {
            hitTestImage(axis, gc, child, handle, x, y, bestHandle, bestDepth);
        } else if (dynamic_cast<GOSurface*>(child) != nullptr) {
            hitTestSurface(axis, gc, child, handle, x, y, bestHandle, bestDepth);
        } else if (dynamic_cast<GOBubbleChart*>(child) != nullptr) {
            hitTestScatterLike(axis, gc, child, handle, true, x, y, bestHandle, bestDepth);
        } else if (dynamic_cast<GOScatterSeries*>(child) != nullptr) {
            hitTestScatterLike(axis, gc, child, handle, false, x, y, bestHandle, bestDepth);
        } else if (dynamic_cast<GOPatch*>(child) != nullptr) {
            hitTestPatch(axis, gc, child, handle, x, y, bestHandle, bestDepth);
        } else if (dynamic_cast<GOText*>(child) != nullptr) {
            hitTestText(axis, gc, child, handle, x, y, bestHandle, bestDepth);
        }
    }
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
    int64 bestHandle = -1;
    double bestDepth = HUGE_VAL;
    int64 fallbackAxes = -1;
    figureContentPoint(fig, x, y);
    pickInChildren(
        fig, x, y, width, height, fig->getRenderScale(), bestHandle, bestDepth, fallbackAxes);
    // An object drawn under the pointer wins; otherwise the axes under the
    // pointer is the target (as the native window does); otherwise nothing.
    return (bestHandle >= 0) ? bestHandle : fallbackAxes;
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
            updateAxesCurrentPoint(axis, x * scale, y * scale, width * scale, height * scale);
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
// The view line under the pointer is cut at the depths of the nearest and
// farthest corners of the axes box: front and back points.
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
    double* values = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, 6));
    ArrayOf result(NLS_DOUBLE, Dimensions(2, 3), values);
    const double depths[2] = { mapping.nearDepth(), mapping.farDepth() };
    for (int row = 0; row < 2; row++) {
        GOAxisPixelMapping::Vec3 data { 0, 0, 0 };
        if (!mapping.windowToData(x, y, depths[row], data)) {
            return;
        }
        values[row] = data[0];
        values[row + 2] = data[1];
        values[row + 4] = data[2];
    }
    currentPoint->data(result);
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
