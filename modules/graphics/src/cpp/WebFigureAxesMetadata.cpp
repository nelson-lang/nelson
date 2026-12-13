//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "WebFigureAxesMetadata.hpp"
#include "GOAxis.hpp"
#include "GOAnnotation.hpp"
#include "GOSurfaceScale.hpp"
#include "GODataTip.hpp"
#include "GOToolbarButton.hpp"
#include "GOToolbarDropdown.hpp"
#include "GOUIComponent.h"
#include "GOUIImage.h"
#include "WebFigureBinary.hpp"
#include "RenderWeb.hpp"
#include "GOFigure.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOFigureMouseEvents.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "characters_encoding.hpp"
#include <algorithm>
#include <cmath>
#include <utility>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    // [xmin xmax ymin ymax] a bounded pan or zoom keeps the view in (NaN when not set),
    // or nothing when the gesture is not bounded.
    nlohmann::json
    navigationBounds(GraphicsObject* axis, const char* boundedOption)
    {
        ArrayOf bounded = axesInteractionOption(axis, boundedOption);
        if (!bounded.isRowVectorCharacterArray() || bounded.asWideString() != L"on") {
            return nullptr;
        }
        nlohmann::json bounds = nlohmann::json::array();
        bool any = false;
        for (const char* name : { "OuterXLimits", "OuterYLimits" }) {
            ArrayOf limits = axesInteractionOption(axis, name);
            std::vector<double> values;
            if (limits.isNumeric() && limits.elementCount() == 2) {
                limits.promoteType(NLS_DOUBLE);
                const auto* data = static_cast<const double*>(limits.dataPointer());
                values = { data[0], data[1] };
            }
            const bool set = values.size() == 2 && values[1] > values[0];
            any = any || set;
            bounds.push_back(set ? values[0] : std::nan(""));
            bounds.push_back(set ? values[1] : std::nan(""));
        }
        return any ? bounds : nlohmann::json(nullptr);
    }
    //=============================================================================
    // A button of an axes toolbar as the figure window draws it. A button axtoolbar made
    // for a mode, with no callback of the user, keeps that mode ("builtin").
    nlohmann::json
    toolbarButtonJson(GOToolbarButton* button)
    {
        nlohmann::json entry = { { "handle", findGraphicsObjectHandle(button) },
            { "kind", button->isStateButton() ? "state" : "push" },
            { "tooltip",
                wstring_to_utf8(button->findStringProperty(GO_TOOLTIP_PROPERTY_NAME_STR)) } };
        if (button->isStateButton()) {
            entry["value"]
                = button->stringCheck(GO_VALUE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        }
        const std::wstring action = button->findStringProperty(GO_TOOLBAR_ACTION_PROPERTY_NAME_STR);
        GOGenericProperty* callback
            = button->findProperty(button->isStateButton() ? GO_VALUE_CHANGED_FCN_PROPERTY_NAME_STR
                                                           : GO_BUTTON_PUSHED_FCN_PROPERTY_NAME_STR,
                false);
        if (!action.empty() && (callback == nullptr || callback->get().isEmpty())) {
            entry["builtin"] = wstring_to_utf8(action);
        }
        const ArrayOf icon = button->findArrayOfProperty(GO_ICON_PROPERTY_NAME_STR);
        std::vector<unsigned char> rgba;
        int width = 0;
        int height = 0;
        if (icon.isRowVectorCharacterArray() || icon.isScalarStringArray()) {
            const std::wstring name = icon.asWideString();
            static const std::vector<std::wstring> named = { L"export", L"brush", L"datacursor",
                L"rotate", L"pan", L"zoomin", L"zoomout", L"restoreview" };
            if (std::find(named.begin(), named.end(), name) != named.end()) {
                entry["iconName"] = wstring_to_utf8(name);
            } else if (name != GO_PROPERTY_VALUE_NONE_STR) {
                entry["iconUrl"] = imageFileDataUrl(name);
            }
        } else if (uiComponentImagePixels(button, GO_ICON_PROPERTY_NAME_STR, rgba, width, height)) {
            entry["icon"] = { { "width", width }, { "height", height },
                { "rgba", webFigureBase64Encode(rgba.data(), rgba.size()) } };
        }
        return entry;
    }
    //=============================================================================
    // The toolbar of the axes: false when it has none or hides it, "default" for the
    // toolbar an axes starts with, otherwise its visible buttons from left to right (the
    // newest first, as Children lists them).
    nlohmann::json
    axesToolbarJson(GraphicsObject* axis)
    {
        auto* property = dynamic_cast<GOGObjectsProperty*>(
            axis->findProperty(GO_TOOLBAR_PROPERTY_NAME_STR, false));
        if (!property || property->data().empty()) {
            return false;
        }
        GraphicsObject* toolbar = findGraphicsObject(property->data()[0], false);
        if (!toolbar
            || toolbar->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            return false;
        }
        if (!toolbar->stringCheck(
                GO_DEFAULT_TOOLBAR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            return "default";
        }
        nlohmann::json list = nlohmann::json::array();
        auto* children = dynamic_cast<GOGObjectsProperty*>(
            toolbar->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (children == nullptr) {
            return list;
        }
        // a click on a button whose mode the window runs still reaches SelectionChangedFcn
        GOGenericProperty* selection
            = toolbar->findProperty(GO_SELECTION_CHANGED_FCN_PROPERTY_NAME_STR, false);
        const bool selectionCallback = selection != nullptr && !selection->get().isEmpty();
        for (int64 handle : children->data()) {
            GraphicsObject* child = findGraphicsObject(handle, false);
            if (child == nullptr
                || !child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
                continue;
            }
            // the export dropdown: the window shows its own export menu
            if (dynamic_cast<GOToolbarDropdown*>(child) != nullptr) {
                nlohmann::json entry = { { "handle", handle }, { "kind", "push" },
                    { "tooltip", "Export" }, { "builtin", "export" }, { "iconName", "export" } };
                if (selectionCallback) {
                    entry["selection"] = true;
                }
                list.push_back(entry);
                continue;
            }
            auto* button = dynamic_cast<GOToolbarButton*>(child);
            if (button != nullptr) {
                nlohmann::json entry = toolbarButtonJson(button);
                if (selectionCallback && entry.contains("builtin")) {
                    entry["selection"] = true;
                }
                list.push_back(entry);
            }
        }
        return list;
    }
    //=============================================================================
    // Dimensions a pan or zoom changes and the outer limits that bound them, when they
    // differ from a free navigation in x, y and z.
    nlohmann::json
    axesNavigationJson(GraphicsObject* axis)
    {
        nlohmann::json navigation = nlohmann::json::object();
        ArrayOf dimensions = axesInteractionOption(axis, "LimitsDimensions");
        std::wstring text = L"xyz";
        if (dimensions.isRowVectorCharacterArray() || dimensions.isScalarStringArray()) {
            text = dimensions.asWideString();
        }
        if (text.find(L'x') == std::wstring::npos || text.find(L'y') == std::wstring::npos
            || text.find(L'z') == std::wstring::npos) {
            navigation["dimensions"] = wstring_to_utf8(text);
        }
        nlohmann::json pan = navigationBounds(axis, "PanLimitsBounded");
        if (!pan.is_null()) {
            navigation["panBounds"] = pan;
        }
        nlohmann::json zoom = navigationBounds(axis, "ZoomLimitsBounded");
        if (!zoom.is_null()) {
            navigation["zoomBounds"] = zoom;
        }
        if (navigation.empty()) {
            return nullptr;
        }
        if (!navigation.contains("dimensions")) {
            navigation["dimensions"] = wstring_to_utf8(text);
        }
        return navigation;
    }
    //=============================================================================
    // True when the first `count` doubles from `values` are not all equal. A
    // plot whose z coordinates are constant lies in a single plane, so it is 2D
    // (e.g. area/fill draw a flat patch with a constant z) and not rotatable.
    bool
    valuesVary(const double* values, indexType count)
    {
        for (indexType i = 1; i < count; i++) {
            if (values[i] != values[0]) {
                return true;
            }
        }
        return false;
    }
    //=============================================================================
    bool
    has3dData(GraphicsObject* object)
    {
        if (object->stringCheck(GO_TAG_PROPERTY_NAME_STR, L"__web_floor_projection__")) {
            return false;
        }
        if (auto* zs = object->findProperty(GO_Z_DATA_PROPERTY_NAME_STR, false)) {
            ArrayOf data = zs->get();
            if (!data.isEmpty()) {
                data.promoteType(NLS_DOUBLE);
                if (valuesVary(static_cast<const double*>(data.dataPointer()),
                        data.rows() * data.columns())) {
                    return true;
                }
            }
        }
        if (auto* vertices = object->findProperty(GO_VERTICES_PROPERTY_NAME_STR, false)) {
            ArrayOf data = vertices->get();
            if (!data.isEmpty() && data.columns() == 3) {
                data.promoteType(NLS_DOUBLE);
                const indexType rows = data.rows();
                const double* z = static_cast<const double*>(data.dataPointer())
                    + static_cast<size_t>(2) * rows;
                if (valuesVary(z, rows)) {
                    return true;
                }
            }
        }
        auto* children = dynamic_cast<GOGObjectsProperty*>(
            object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (children) {
            for (auto handle : children->data()) {
                auto* child = findGraphicsObject(handle, false);
                if (child && has3dData(child)) {
                    return true;
                }
            }
        }
        return false;
    }
    //=============================================================================
    // The points of the data tips of an axes and the boxes of their rows ([left top width
    // height]), in normalized top-origin figure fractions, so the panel can drag them and
    // open their menu; the tip created or moved last is current.
    nlohmann::json
    dataTipsJson(GOAxis* axis, int width, int height)
    {
        nlohmann::json result = nlohmann::json::array();
        auto* children = dynamic_cast<GOGObjectsProperty*>(
            axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        std::vector<GODataTip*> tips;
        if (children != nullptr) {
            GODataTip::visibleDataTipsOf(children->data(), tips);
        }
        if (tips.empty()) {
            return result;
        }
        RenderWeb renderer(0, 0, width, height);
        axis->setupProjectionOnly(renderer, false);
        for (GODataTip* tip : tips) {
            double px = 0., py = 0.;
            if (!tip->pointPixel(renderer, px, py)) {
                continue;
            }
            const int64 handle = findGraphicsObjectHandle(tip);
            nlohmann::json item
                = { { "handle", handle }, { "x", px / width }, { "y", 1.0 - py / height } };
            std::vector<double> box;
            if (tip->labelBox(renderer, box)) {
                item["box"] = { box[0] / width, 1.0 - (box[1] + box[3]) / height, box[2] / width,
                    box[3] / height };
            }
            if (handle == GODataTip::current()) {
                item["current"] = true;
            }
            result.push_back(std::move(item));
        }
        return result;
    }
    //=============================================================================
    // A drag of the x or y ruler of a 2-D cartesian axes pans that dimension alone: by
    // default, or as the rulerPanInteraction of ax.Interactions allows it. rulers tells
    // the side of each ruler ('bottom' or 'top', 'left' or 'right').
    void
    applyRulerPan(GraphicsObject* axis, const AxesInteractionSet& set, nlohmann::json& entry)
    {
        auto* cartesian = dynamic_cast<GOAxis*>(axis);
        if (cartesian == nullptr || cartesian->isPolarAxes() || entry["is3d"].get<bool>()
            || (set.custom && !set.has(L"rulerpan"))
            || !axisInteractionSupported(axis, "PanSupported")) {
            return;
        }
        const std::wstring own = set.custom ? set.dimensionsOf(L"rulerpan") : L"xy";
        std::string dimensions;
        nlohmann::json rulers = nlohmann::json::object();
        const std::wstring xSide = axis->findStringProperty(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR);
        if (own.find(L'x') != std::wstring::npos && (xSide == L"bottom" || xSide == L"top")) {
            dimensions.push_back('x');
            rulers["x"] = wstring_to_utf8(xSide);
        }
        const std::wstring ySide = axis->findStringProperty(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR);
        if (own.find(L'y') != std::wstring::npos && (ySide == L"left" || ySide == L"right")) {
            dimensions.push_back('y');
            rulers["y"] = wstring_to_utf8(ySide);
        }
        if (!dimensions.empty()) {
            entry["rulerPan"] = dimensions;
            entry["rulers"] = rulers;
        }
    }
    //=============================================================================
    // ax.Interactions set by hand: the gestures left out are off, the drag does what the
    // first of rotate, pan and region zoom present does (rotate first in 3-D), and the
    // Dimensions of each one narrow the navigation of its own gesture.
    void
    applyInteractionSet(GraphicsObject* axis, nlohmann::json& entry)
    {
        const AxesInteractionSet set = axesInteractionSet(axis);
        applyRulerPan(axis, set, entry);
        if (!set.custom || set.kinds.empty()) {
            return;
        }
        for (const auto& [kind, key] : { std::pair<const wchar_t*, const char*> { L"pan", "pan" },
                 { L"zoom", "wheelZoom" }, { L"rotate", "rotate" }, { L"datatip", "datatips" } }) {
            if (!set.has(kind)) {
                entry[key] = false;
            }
        }
        const bool is3d = entry["is3d"].get<bool>();
        const std::vector<std::pair<const wchar_t*, const char*>> drags = is3d
            ? std::vector<std::pair<const wchar_t*, const char*>> { { L"rotate", "rotate" },
                  { L"pan", "pan" }, { L"regionzoom", "regionzoom" } }
            : std::vector<std::pair<const wchar_t*, const char*>> { { L"pan", "pan" },
                  { L"regionzoom", "regionzoom" }, { L"rotate", "rotate" } };
        std::string drag = "none";
        for (const auto& [kind, name] : drags) {
            if (set.has(kind)) {
                drag = name;
                break;
            }
        }
        entry["drag"] = drag;
        if (set.has(L"edit")) {
            entry["edit"] = true;
        }
        nlohmann::json& navigation = entry["navigation"];
        if (navigation.is_null()) {
            navigation = { { "dimensions", "xyz" } };
        }
        const std::string limits = navigation["dimensions"].get<std::string>();
        for (const auto& [kind, key] :
            { std::pair<const wchar_t*, const char*> { L"pan", "panDimensions" },
                { L"zoom", "zoomDimensions" }, { L"regionzoom", "regionDimensions" } }) {
            const std::string own = wstring_to_utf8(set.dimensionsOf(kind));
            std::string kept;
            for (char c : limits) {
                if (own.find(c) != std::string::npos) {
                    kept.push_back(c);
                }
            }
            if (kept != limits) {
                navigation[key] = kept;
            }
        }
        if (navigation.size() == 1 && limits == "xyz") {
            entry.erase("navigation");
        }
    }
    //=============================================================================
    void
    collectAxes(GraphicsObject* object, int width, int height, nlohmann::json& axes)
    {
        if (auto* axis = dynamic_cast<GOAxis*>(object)) {
            const auto box = axis->getClientAreaAsPixels();
            if (box.size() == 4 && width > 0 && height > 0) {
                double azimuth = 0, elevation = 0;
                axis->getView(azimuth, elevation);
                nlohmann::json entry = { { "handle", findGraphicsObjectHandle(axis) },
                    { "is3d", !axis->is2D() || has3dData(axis) },
                    { "rect",
                        { box[0] / width, 1.0 - (box[1] + box[3]) / height, box[2] / width,
                            box[3] / height } },
                    { "view", { azimuth, elevation } } };
                // linkaxes and linkprop: the axes a pan or zoom of this one moves too
                const LinkedLimits linked = linkedLimitsOf(findGraphicsObjectHandle(axis));
                if (!linked.empty()) {
                    nlohmann::json list = nlohmann::json::array();
                    for (const auto& [handle, dimensions] : linked) {
                        list.push_back({ { "handle", handle },
                            { "dimensions", wstring_to_utf8(dimensions) } });
                    }
                    entry["linked"] = list;
                }
                // The outline the rotation mode turns while RotateStyle is 'box'.
                if (entry["is3d"].get<bool>()) {
                    const std::vector<double> aspect = axis->findVectorDoubleProperty(
                        GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR);
                    if (aspect.size() == 3) {
                        entry["boxAspect"] = aspect;
                    }
                }
                // Off via disableDefaultInteractivity or ax.Interactions = []: no modeless
                // drag-pan/rotate or wheel zoom.
                const nlohmann::json toolbar = axesToolbarJson(axis);
                if (toolbar != "default") {
                    entry["toolbar"] = toolbar;
                }
                if (axisDefaultInteractivityOff(axis)) {
                    entry["interactive"] = false;
                }
                // InteractionOptions turn single gestures off.
                for (const auto& [option, key] :
                    { std::pair<const char*, const char*> { "PanSupported", "pan" },
                        { "ZoomSupported", "zoom" }, { "RotateSupported", "rotate" },
                        { "DatatipsSupported", "datatips" }, { "BrushSupported", "brush" } }) {
                    if (!axisInteractionSupported(axis, option)) {
                        entry[key] = false;
                    }
                }
                // a polar axes only shows data tips: no pan, zoom or rotation
                if (axis->isPolarAxes()) {
                    entry["pan"] = false;
                    entry["zoom"] = false;
                    entry["rotate"] = false;
                }
                // RotateIndicator 'azimuthelevation': the view is shown while rotating.
                const ArrayOf indicator = axesInteractionOption(axis, "RotateIndicator");
                if ((indicator.isRowVectorCharacterArray() || indicator.isScalarStringArray())
                    && indicator.asWideString() == L"azimuthelevation") {
                    entry["rotateIndicator"] = true;
                }
                nlohmann::json navigation = axesNavigationJson(axis);
                if (!navigation.is_null()) {
                    entry["navigation"] = std::move(navigation);
                }
                applyInteractionSet(axis, entry);
                nlohmann::json tips = dataTipsJson(axis, width, height);
                if (!tips.empty()) {
                    entry["dataTips"] = std::move(tips);
                }
                axes.push_back(std::move(entry));
            }
            return;
        }
        auto* children = dynamic_cast<GOGObjectsProperty*>(
            object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (children) {
            for (auto handle : children->data()) {
                auto* child = findGraphicsObject(handle, false);
                // Axes of a hidden tab or panel never take the pointer.
                if (child && !isHiddenUIContainer(child)) {
                    collectAxes(child, width, height, axes);
                }
            }
        }
    }
    //=============================================================================
    // The annotations the figure window can drag: their Position [x y w h] in figure
    // fractions from the bottom left corner (a line, an arrow or a text arrow goes from
    // (x, y) to (x + w, y + h)) and whether they show selection handles.
    void
    collectAnnotations(GraphicsObject* object, int width, int height, nlohmann::json& shapes)
    {
        if (auto* annotation = dynamic_cast<GOAnnotation*>(object)) {
            if (annotation->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
                return;
            }
            const std::vector<double> box = positionOnSurface(annotation,
                annotation->findStringProperty(GO_UNITS_PROPERTY_NAME_STR),
                annotation->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR), 1.0, width,
                height);
            const GOAnnotationKind kind = annotation->getKind();
            const bool line = kind == GOAnnotationKind::Line || kind == GOAnnotationKind::Arrow
                || kind == GOAnnotationKind::DoubleArrow || kind == GOAnnotationKind::TextArrow;
            nlohmann::json shape = { { "handle", findGraphicsObjectHandle(annotation) },
                { "kind", line ? "line" : "box" },
                { "position",
                    { box[0] / width, box[1] / height, box[2] / width, box[3] / height } } };
            // the text of a text arrow takes the pointer as its line does
            const std::vector<double> text = annotation->textArrowBox(width, height);
            if (!text.empty()) {
                shape["textBox"]
                    = { text[0] / width, text[1] / height, text[2] / width, text[3] / height };
            }
            // Selected 'on' shows the selection handles, unless SelectionHighlight is 'off'.
            if (annotation->stringCheck(GO_SELECTED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
                && !annotation->stringCheck(
                    GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
                shape["selected"] = true;
            }
            shapes.push_back(std::move(shape));
            return;
        }
        auto* children = dynamic_cast<GOGObjectsProperty*>(
            object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (children) {
            for (auto handle : children->data()) {
                auto* child = findGraphicsObject(handle, false);
                if (child && !dynamic_cast<GOAxis*>(child) && !isHiddenUIContainer(child)) {
                    collectAnnotations(child, width, height, shapes);
                }
            }
        }
    }
    //=============================================================================
    // The zoom, pan or rotation mode of the figure in each axes: off where the axes is not
    // allowed it, and its motion narrows the dimensions a pan or zoom changes.
    void
    applyModeOptions(const GOFigureInteractionMode& mode, nlohmann::json& axes)
    {
        for (auto& entry : axes) {
            const int64 handle = entry["handle"].get<int64>();
            // a mode does what it does whatever the interactions of the axes
            if (mode.mode == L"zoom" || mode.mode == L"pan" || mode.mode == L"rotate") {
                auto navigation = entry.find("navigation");
                if (navigation != entry.end()) {
                    navigation->erase("panDimensions");
                    navigation->erase("zoomDimensions");
                    navigation->erase("regionDimensions");
                }
            }
            if (!mode.allows(handle)) {
                entry["modeAllowed"] = false;
            }
            const std::wstring motion = mode.motionIn(handle);
            if (motion == L"both") {
                continue;
            }
            const char kept = motion == L"horizontal" ? 'x' : 'y';
            nlohmann::json& navigation = entry["navigation"];
            if (navigation.is_null()) {
                navigation = nlohmann::json::object();
            }
            const std::string dimensions = navigation.contains("dimensions")
                ? navigation["dimensions"].get<std::string>()
                : std::string("xyz");
            navigation["dimensions"]
                = dimensions.find(kept) == std::string::npos ? std::string() : std::string(1, kept);
        }
    }
    //=============================================================================
    // True when the figure handles mouse presses, motion or releases itself, or when a
    // function waits for its mouse.
    bool
    figureOwnsPointer(GOFigure* figure)
    {
        if (figure->takesBlockingInput()) {
            return true;
        }
        for (const wchar_t* name : { GO_WINDOW_BUTTON_DOWN_FCN_PROPERTY_NAME_STR,
                 GO_WINDOW_BUTTON_MOTION_FCN_PROPERTY_NAME_STR,
                 GO_WINDOW_BUTTON_UP_FCN_PROPERTY_NAME_STR }) {
            auto* callback = figure->findProperty(name, false);
            if (callback && !callback->get().isEmpty()) {
                return true;
            }
        }
        return false;
    }
    //=============================================================================
    // ToolBar 'figure' shows the toolbar and 'none' hides it; 'auto' follows MenuBar, so
    // the toolbar shows only beside the menu bar.
    bool
    figureToolbarShown(GOFigure* figure)
    {
        if (figure->stringCheck(GO_TOOL_BAR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR)) {
            return figure->stringCheck(GO_MENU_BAR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FIGURE_STR);
        }
        return figure->stringCheck(GO_TOOL_BAR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FIGURE_STR);
    }
    //=============================================================================
} // namespace
//=============================================================================
void
appendWebFigureAxesMetadata(GOFigure* figure, int width, int height, nlohmann::json& result)
{
    nlohmann::json axes = nlohmann::json::array();
    collectAxes(figure, width, height, axes);
    applyModeOptions(figure->interactionMode(), axes);
    // The figure is 3D when any of its axes is. An axes is 3D when it is not seen top-down
    // (is2D() false) or carries 3D vertex/z data (has3dData), the same test collectAxes stores per
    // axes. The render backend's hasScene3d() is not used: it flags a flat patch (fill) as 3D
    // because it is drawn through the WebGL patch path.
    bool is3d = false;
    for (const auto& axis : axes) {
        is3d = is3d || axis["is3d"].get<bool>();
    }
    result["is3d"] = is3d;
    // the Insert menu offers a label, a legend or a colorbar only on an axes
    result["hasAxes"] = !axes.empty();
    // A figure with WindowButton*Fcn owns the pointer: no hover indicator, pick or drag gestures.
    if (!axes.empty() && !figureOwnsPointer(figure)) {
        result["view"] = axes[0]["view"];
        result["rotatableAxes"] = std::move(axes);
    }
    nlohmann::json shapes = nlohmann::json::array();
    if (width > 0 && height > 0 && !figureOwnsPointer(figure)) {
        collectAnnotations(figure, width, height, shapes);
    }
    if (!shapes.empty()) {
        result["annotations"] = std::move(shapes);
    }
    // The frames of the selected axes, legends, colorbars and texts, in figure pixels from
    // the top left corner [left top width height]: the plot edit mode moves and resizes
    // their objects by them.
    nlohmann::json frames = nlohmann::json::array();
    for (const GOSelectionMark& mark : figure->selectionMarks()) {
        if (mark.frame && mark.handle != 0) {
            frames.push_back({ { "handle", mark.handle },
                { "box", { mark.x0, height - mark.y1, mark.x1 - mark.x0, mark.y1 - mark.y0 } },
                { "sides", mark.sides }, { "resizable", mark.resizable } });
        }
    }
    if (!frames.empty()) {
        result["selectionFrames"] = std::move(frames);
    }
    // Without its toolbar the window shows no navigation tool and no details bar.
    if (!figureToolbarShown(figure)) {
        result["toolbarHidden"] = true;
    }
    // A figure that defines WindowScrollWheelFcn owns the wheel: the web panel
    // keeps its built-in wheel zoom off, as the native window does.
    auto* callback = figure->findProperty(GO_WINDOW_SCROLL_WHEEL_FCN_PROPERTY_NAME_STR, false);
    if (callback && !callback->get().isEmpty()) {
        result["hasScrollWheelCallback"] = true;
    }
    // The exploration mode, set from the command line or from the page: the page takes it
    // up whenever its revision changes.
    const GOFigureInteractionMode& mode = figure->interactionMode();
    result["interactionMode"] = { { "mode", wstring_to_utf8(mode.mode) },
        { "direction", wstring_to_utf8(mode.zoomDirection) },
        { "zoomMotion", wstring_to_utf8(mode.zoomMotion) },
        { "panMotion", wstring_to_utf8(mode.panMotion) }, { "revision", mode.revision } };
    if (mode.hooked()) {
        result["interactionMode"]["hooks"] = true;
    }
    if (mode.rotateStyle == L"box") {
        result["interactionMode"]["rotateStyle"] = "box";
    }
}
//=============================================================================
ArrayOf
axesInteractionOption(GraphicsObject* axis, const char* name)
{
    GOGenericProperty* property
        = axis ? axis->findProperty(GO_INTERACTION_OPTIONS_PROPERTY_NAME_STR, false) : nullptr;
    if (property == nullptr) {
        return {};
    }
    try {
        ArrayOf options = property->get();
        if (options.isClassType() && options.isScalar()) {
            ArrayOf value = options.field(name);
            if (value.isClassType() && value.classType() == "nelson.lang.OnOffSwitchState") {
                value = value.field("Name");
            }
            return value;
        }
    } catch (...) {
        // an option this kind of axes does not have
    }
    return {};
}
//=============================================================================
} // namespace Nelson
//=============================================================================
