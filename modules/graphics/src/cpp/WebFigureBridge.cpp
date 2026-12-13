//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
//
// extern "C" bridge so nelson-webview (modules/gui) can enumerate and render
// figures WITHOUT linking Qt. nlsGui loads these dynamically. They MUST be
// invoked on the GUI/interpreter thread; nlsGui marshals the call through
// its interpreter-thread task queue, so grabFrameImage() renders inline (its
// own callGuiSync would deadlock in web mode, where the main thread does not
// spin a Qt event loop).
//=============================================================================
#include "GOContextMenu.hpp"
#include "GOFiguresManager.hpp"
#include "GOFigureHost.hpp"
#include "GOFigure.hpp"
#include "GOAxis.hpp"
#include "GOUIHTML.h"
#include "GOUIControl.h"
#include "GOUIComponent.h"
#include "GOGObjectsProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorProperty.hpp"
#include "GOCallbackProperty.hpp"
#include "GOMenu.hpp"
#include "GOUIComponent.h"
#include "GOUIImage.h"
#include "GOUIToolbar.hpp"
#include "GOToolbarButton.hpp"
#include "GOToolbarDropdown.hpp"
#include "GOAxesToolbar.hpp"
#include "GOHelpers.hpp"
#include "GraphicsEnvironment.hpp"
#include "GOFigureMouseEvents.hpp"
#include "GOUIWebChildren.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "RenderWeb.hpp"
#include "WebFigureAnimation.hpp"
#include "WebFigureBinary.hpp"
#include "WebFigureBridgeExports.hpp"
#include "WebFigureCapture.hpp"
#include "WebFigureRenderMutex.hpp"
#include "WebFigureAxesMetadata.hpp"
#include "Types.hpp"
#include "characters_encoding.hpp"
#include "nlsGraphics_exports.h"
#include "GODefaultFigureMenus.hpp"
#include <nlohmann/json.hpp>
#include <chrono>
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <unordered_map>
#include <cstdlib>
#include <fstream>
#include <string>
#include <utility>
#include <vector>
//=============================================================================
// A run of this many strokes of one look travels as a single primitive.
static constexpr size_t WEB_LINE_BATCH_MIN_RUN = 64;
// A streamed flat blob of at least this many bytes is named by revision when the page holds it.
static constexpr size_t WEB_REUSED_BLOB_MIN_BYTES = 4096;
//=============================================================================
namespace Nelson {
std::recursive_mutex&
webFigureRenderMutex()
{
    static auto* mutex = new std::recursive_mutex;
    return *mutex;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
static nlohmann::json
buildMenuChildren(Nelson::GraphicsObject* parent, bool defaultMenus = false);
// The menu bar of a figure as the page takes it, kept until a uimenu or MenuBar changes.
struct FigureMenuBar
{
    uint64_t revision = 0;
    bool defaultsWanted = false;
    nlohmann::json menus;
    nlohmann::json defaultMenuTree;
    uint64_t signature = 0;
};
static const FigureMenuBar&
figureMenuBar(int64_t handle, Nelson::GOFigure* figure);
static bool
enabledForUser(Nelson::GraphicsObject* object);
static nlohmann::json
figurePointerJson(Nelson::GraphicsObject* figure);
static bool
wantsLiveValue(Nelson::GraphicsObject* object);
static bool
readOnlyField(Nelson::GraphicsObject* object);
static uint64_t
controlFlagsSignature(const std::vector<Nelson::WebUIControl>& controls);
static nlohmann::json
buildToolbarsJson(Nelson::GraphicsObject* figure);
static const std::vector<Nelson::WebDrawPrimitive>&
batchLineRuns(const std::vector<Nelson::WebDrawPrimitive>& primitives,
    std::vector<Nelson::WebDrawPrimitive>& batched);
static bool
singleStroke(const Nelson::WebDrawPrimitive& primitive);
static bool
sameStroke(const Nelson::WebDrawPrimitive& a, const Nelson::WebDrawPrimitive& b);
static bool
opaqueColor(const std::string& color);
//=============================================================================
using WebProfileClock = std::chrono::steady_clock;
//=============================================================================
static double
elapsedMilliseconds(WebProfileClock::time_point start, WebProfileClock::time_point stop)
{
    return std::chrono::duration<double, std::milli>(stop - start).count();
}
//=============================================================================
static std::string
webProfilePath()
{
#ifdef _MSC_VER
    char* path = nullptr;
    size_t pathLength = 0;
    if (_dupenv_s(&path, &pathLength, "NELSON_WEB_PROFILE_DISPLAYLIST") != 0 || path == nullptr) {
        return {};
    }
    std::string result(path);
    free(path);
    return result;
#else
    const char* path = std::getenv("NELSON_WEB_PROFILE_DISPLAYLIST");
    return path == nullptr ? std::string() : std::string(path);
#endif
}
//=============================================================================
static void
appendWebProfileLine(const std::string& path, const std::string& line)
{
    if (path.empty()) {
        return;
    }
    std::ofstream out(path, std::ios::binary | std::ios::app);
    if (out.is_open()) {
        out << line << '\n';
    }
}
//=============================================================================
// Packs indices as uint16 when they all fit, as uint32 otherwise.
static std::string
packIndexBytes(std::string& type, const std::vector<uint32_t>& indices)
{
    bool fitsUint16 = true;
    for (uint32_t index : indices) {
        if (index > 65535u) {
            fitsUint16 = false;
            break;
        }
    }
    if (fitsUint16) {
        std::vector<uint16_t> compact;
        compact.reserve(indices.size());
        for (uint32_t index : indices) {
            compact.push_back(static_cast<uint16_t>(index));
        }
        type = "uint16";
        return std::string(
            reinterpret_cast<const char*>(compact.data()), compact.size() * sizeof(uint16_t));
    }
    type = "uint32";
    return std::string(
        reinterpret_cast<const char*>(indices.data()), indices.size() * sizeof(uint32_t));
}
//=============================================================================
static void
encodeIndexPayload(std::string& payload, std::string& type, const std::vector<uint32_t>& indices)
{
    const std::string bytes = packIndexBytes(type, indices);
    payload = Nelson::webFigureBase64Encode(bytes.data(), bytes.size());
}
//=============================================================================
// Recursively describe a uimenu subtree {handle,text,separator,checked,
// disabled,hasCallback,children} for the web menu bar / context menus.
static nlohmann::json
buildMenuJson(Nelson::GraphicsObject* menu, Nelson::int64 handle, bool withTag)
{
    nlohmann::json node;
    node["handle"] = static_cast<long long>(handle);
    // the window knows the items of the default menus by their Tag
    if (withTag) {
        node["tag"] = Nelson::wstring_to_utf8(menu->findStringProperty(GO_TAG_PROPERTY_NAME_STR));
    }
    node["text"] = Nelson::wstring_to_utf8(menu->findStringProperty(GO_TEXT_PROPERTY_NAME_STR));
    if (menu->stringCheck(GO_SEPARATOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        node["separator"] = true;
    }
    if (menu->stringCheck(GO_CHECKED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        node["checked"] = true;
    }
    if (!menu->stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
        node["disabled"] = true;
    }
    const std::wstring accelerator = menu->findStringProperty(GO_ACCELERATOR_PROPERTY_NAME_STR);
    if (!accelerator.empty()) {
        node["accelerator"] = Nelson::wstring_to_utf8(accelerator);
    }
    auto* callback = dynamic_cast<Nelson::GOCallbackProperty*>(
        menu->findProperty(GO_MENU_SELECTED_FCN_PROPERTY_NAME_STR, false));
    if (callback != nullptr && !callback->get().isEmpty()) {
        node["hasCallback"] = true;
    }
    nlohmann::json children = buildMenuChildren(menu, withTag);
    if (!children.empty()) {
        node["children"] = children;
    }
    return node;
}
//=============================================================================
// The uimenu children of `parent` (a figure, a uimenu, or a uicontextmenu), in
// creation order (they are stored newest-first).
static nlohmann::json
buildMenuChildren(Nelson::GraphicsObject* parent, bool defaultMenus)
{
    // at the figure, the default menus or those of the user
    const bool atFigure = parent->getType() == GO_PROPERTY_VALUE_FIGURE_STR;
    nlohmann::json children = nlohmann::json::array();
    auto* childProperty = dynamic_cast<Nelson::GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (childProperty == nullptr) {
        return children;
    }
    // in the order of their Position
    std::vector<std::pair<Nelson::GraphicsObject*, Nelson::int64>> menus;
    for (Nelson::int64 handle : childProperty->data()) {
        Nelson::GraphicsObject* child = Nelson::findGraphicsObject(handle, false);
        if (child != nullptr && child->getType() == GO_PROPERTY_VALUE_UIMENU_STR
            && child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)
            && (!atFigure || Nelson::isDefaultFigureMenu(handle) == defaultMenus)) {
            menus.emplace_back(child, handle);
        }
    }
    std::stable_sort(menus.begin(), menus.end(), [](const auto& a, const auto& b) {
        return a.first->findScalarDoubleProperty(GO_POSITION_PROPERTY_NAME_STR)
            < b.first->findScalarDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    });
    for (const auto& menu : menus) {
        children.push_back(buildMenuJson(menu.first, menu.second, defaultMenus));
    }
    return children;
}
//=============================================================================
// The context menu (its uimenu items) attached to `object` via its ContextMenu
// property, or an empty array if none.
static nlohmann::json
buildContextMenuJson(Nelson::GraphicsObject* object)
{
    auto* contextProperty = dynamic_cast<Nelson::GOGObjectsProperty*>(
        object->findProperty(GO_CONTEXT_MENU_PROPERTY_NAME_STR, false));
    if (contextProperty == nullptr || contextProperty->data().empty()) {
        return nlohmann::json::array();
    }
    Nelson::GraphicsObject* contextMenu
        = Nelson::findGraphicsObject(contextProperty->data()[0], false);
    if (contextMenu == nullptr || contextMenu->getType() != GO_PROPERTY_VALUE_UICONTEXTMENU_STR) {
        return nlohmann::json::array();
    }
    return buildMenuChildren(contextMenu);
}
//=============================================================================
// Handle of the uicontextmenu `object` shows on a right click, or -1 if none.
static Nelson::int64
contextMenuHandleOf(Nelson::GraphicsObject* object)
{
    auto* contextProperty = dynamic_cast<Nelson::GOGObjectsProperty*>(
        object->findProperty(GO_CONTEXT_MENU_PROPERTY_NAME_STR, false));
    if (contextProperty == nullptr || contextProperty->data().empty()) {
        return -1;
    }
    Nelson::GraphicsObject* contextMenu
        = Nelson::findGraphicsObject(contextProperty->data()[0], false);
    if (contextMenu == nullptr || contextMenu->getType() != GO_PROPERTY_VALUE_UICONTEXTMENU_STR) {
        return -1;
    }
    return contextProperty->data()[0];
}
//=============================================================================
// The axes of `object` (in shown containers) that have a context menu:
// {handle,rect,contextMenu,contextMenuHandle}, rect as in rotatableAxes.
static void
collectAxesContextMenus(
    Nelson::GraphicsObject* object, int width, int height, nlohmann::json& entries)
{
    if (auto* axis = dynamic_cast<Nelson::GOAxis*>(object)) {
        const Nelson::int64 menuHandle = contextMenuHandleOf(axis);
        const auto box = axis->getClientAreaAsPixels();
        if (menuHandle >= 0 && box.size() == 4 && width > 0 && height > 0) {
            entries.push_back({ { "handle", Nelson::findGraphicsObjectHandle(axis) },
                { "rect",
                    { box[0] / width, 1.0 - (box[1] + box[3]) / height, box[2] / width,
                        box[3] / height } },
                { "contextMenu", buildContextMenuJson(axis) },
                { "contextMenuHandle", menuHandle } });
        }
        return;
    }
    auto* children = dynamic_cast<Nelson::GOGObjectsProperty*>(
        object->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return;
    }
    for (auto handle : children->data()) {
        auto* child = Nelson::findGraphicsObject(handle, false);
        if (child && !Nelson::isHiddenUIContainer(child)) {
            collectAxesContextMenus(child, width, height, entries);
        }
    }
}
//=============================================================================
// A tool addToolbarExplorationButtons made shows the mode of its figure: State follows
// the mode, so the next click turns it the other way.
static void
syncExplorationTool(Nelson::GOFigure* figure, Nelson::GraphicsObject* tool)
{
    const std::wstring tag = tool->findStringProperty(GO_TAG_PROPERTY_NAME_STR);
    const std::wstring prefix = L"Exploration.";
    if (figure == nullptr || tag.rfind(prefix, 0) != 0) {
        return;
    }
    const Nelson::GOFigureInteractionMode& mode = figure->interactionMode();
    const std::wstring name = tag.substr(prefix.size());
    bool on = false;
    if (name == L"ZoomIn" || name == L"ZoomOut") {
        on = mode.mode == L"zoom" && (mode.zoomDirection == L"out") == (name == L"ZoomOut");
    } else if (name == L"Pan") {
        on = mode.mode == L"pan";
    } else if (name == L"Rotate") {
        on = mode.mode == L"rotate";
    } else if (name == L"DataCursor") {
        on = mode.mode == L"datacursor";
    } else if (name == L"Brushing") {
        on = mode.mode == L"brush";
    } else {
        return;
    }
    auto* button = dynamic_cast<Nelson::GOUIToolButton*>(tool);
    if (button != nullptr
        && tool->stringCheck(GO_STATE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR) != on) {
        button->showState(on);
    }
}
//=============================================================================
// The visible uitoolbar children of a figure, top to bottom in creation order,
// each with its tools left to right: {handle,background,tools:[{handle,toggle,
// state,tooltip,enabled,separator,icon|iconUrl}]}.
static nlohmann::json
buildToolbarsJson(Nelson::GraphicsObject* figure)
{
    nlohmann::json toolbars = nlohmann::json::array();
    auto visibleChildren = [](Nelson::GraphicsObject* parent, const std::wstring& type,
                               const std::wstring& otherType) {
        std::vector<Nelson::GraphicsObject*> found;
        auto* children = dynamic_cast<Nelson::GOGObjectsProperty*>(
            parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (children == nullptr) {
            return found;
        }
        const std::vector<Nelson::int64> handles(children->data());
        for (auto it = handles.rbegin(); it != handles.rend(); ++it) {
            Nelson::GraphicsObject* child = Nelson::findGraphicsObject(*it, false);
            if (child != nullptr && (child->isType(type) || child->isType(otherType))
                && child->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR)) {
                found.push_back(child);
            }
        }
        return found;
    };
    for (Nelson::GraphicsObject* toolbar :
        visibleChildren(figure, GO_PROPERTY_VALUE_UITOOLBAR_STR, GO_PROPERTY_VALUE_UITOOLBAR_STR)) {
        nlohmann::json entry;
        entry["handle"] = static_cast<long long>(Nelson::findGraphicsObjectHandle(toolbar));
        std::vector<double> rgb
            = toolbar->findVectorDoubleProperty(GO_BACKGROUND_COLOR_PROPERTY_NAME_STR);
        if (rgb.size() >= 3) {
            auto to255 = [](double v) { return static_cast<int>(std::lround(v * 255.0)); };
            entry["background"] = "rgb(" + std::to_string(to255(rgb[0])) + ","
                + std::to_string(to255(rgb[1])) + "," + std::to_string(to255(rgb[2])) + ")";
        }
        nlohmann::json tools = nlohmann::json::array();
        for (Nelson::GraphicsObject* tool : visibleChildren(
                 toolbar, GO_PROPERTY_VALUE_UIPUSHTOOL_STR, GO_PROPERTY_VALUE_UITOGGLETOOL_STR)) {
            nlohmann::json item;
            item["handle"] = static_cast<long long>(Nelson::findGraphicsObjectHandle(tool));
            const bool toggle = tool->isType(GO_PROPERTY_VALUE_UITOGGLETOOL_STR);
            if (toggle) {
                syncExplorationTool(dynamic_cast<Nelson::GOFigure*>(figure), tool);
            }
            item["toggle"] = toggle;
            item["state"]
                = toggle && tool->stringCheck(GO_STATE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            item["tooltip"]
                = Nelson::wstring_to_utf8(tool->findStringProperty(GO_TOOLTIP_PROPERTY_NAME_STR));
            item["enabled"]
                = tool->stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            item["separator"]
                = tool->stringCheck(GO_SEPARATOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            // Icon wins over CData, as in the reference.
            std::vector<unsigned char> rgba;
            int width = 0;
            int height = 0;
            Nelson::ArrayOf icon = tool->findArrayOfProperty(GO_ICON_PROPERTY_NAME_STR);
            static const std::vector<std::wstring> namedIcons = { L"export", L"brush",
                L"datacursor", L"rotate", L"pan", L"zoomin", L"zoomout", L"restoreview",
                L"camera-orbit", L"camera-orbitscenelight", L"camera-pan", L"camera-dollyhv",
                L"camera-dollyfb", L"camera-zoom", L"camera-roll", L"camera-x", L"camera-y",
                L"camera-z", L"camera-none", L"camera-scenelight", L"camera-orthographic",
                L"camera-perspective", L"camera-reset", L"camera-stop" };
            if ((icon.isRowVectorCharacterArray() || icon.isScalarStringArray())
                && !icon.isEmpty()) {
                const std::wstring name = icon.asWideString();
                // the icons of the axes toolbar are drawn by the figure window
                if (std::find(namedIcons.begin(), namedIcons.end(), name) != namedIcons.end()) {
                    item["iconName"] = Nelson::wstring_to_utf8(name);
                } else {
                    item["iconUrl"] = Nelson::imageFileDataUrl(name);
                }
            } else if (Nelson::uiComponentImagePixels(
                           tool, GO_ICON_PROPERTY_NAME_STR, rgba, width, height)
                || Nelson::uiComponentImagePixels(
                    tool, GO_C_DATA_PROPERTY_NAME_STR, rgba, width, height)) {
                item["icon"] = { { "width", width }, { "height", height },
                    { "rgba", Nelson::webFigureBase64Encode(rgba.data(), rgba.size()) } };
            }
            tools.push_back(item);
        }
        entry["tools"] = tools;
        toolbars.push_back(entry);
    }
    return toolbars;
}
//=============================================================================
// Internal binary-encoding helpers. These have C++ linkage on purpose (they
// return std::string) and must stay OUT of the extern "C" block below.
namespace {
//=============================================================================
// Encode a vertex list (polyline, polygon, segments) as a base64 little-endian float32 blob
// (x0,y0,x1,y1,...). The binary form is 2-3x smaller than a JSON [[x,y],...] array and cheaper to
// produce and parse.
std::string
pointPairsBytes(const std::vector<std::pair<double, double>>& points)
{
    std::string buffer(points.size() * 8, '\0');
    for (size_t i = 0; i < points.size(); i++) {
        const float x = static_cast<float>(points[i].first);
        const float y = static_cast<float>(points[i].second);
        std::memcpy(buffer.data() + i * 8, &x, 4);
        std::memcpy(buffer.data() + i * 8 + 4, &y, 4);
    }
    return buffer;
}
//=============================================================================
// Bounding box of mesh positions (xyz triplets): minx, miny, minz, maxx, maxy, maxz.
std::array<double, 6>
meshPositionBox(const std::vector<float>& positions)
{
    std::array<double, 6> box { 0, 0, 0, 0, 0, 0 };
    const size_t n = positions.size() / 3;
    for (size_t i = 0; i < n; i++) {
        for (int a = 0; a < 3; a++) {
            const double v = positions[i * 3 + a];
            box[a] = i == 0 ? v : std::min(box[a], v);
            box[3 + a] = i == 0 ? v : std::max(box[3 + a], v);
        }
    }
    return box;
}
//=============================================================================
// Encode WebGL mesh vertex colours (RGBA in [0,1]) as base64 uint8. Colours are
// 8-bit on screen, so this is lossless for display and a quarter of the float32
// payload.
std::string
meshColorsUint8Bytes(const std::vector<float>& colors)
{
    std::string buffer(colors.size(), '\0');
    for (size_t i = 0; i < colors.size(); i++) {
        double v = colors[i];
        v = v < 0.0 ? 0.0 : (v > 1.0 ? 1.0 : v);
        buffer[i] = static_cast<char>(static_cast<unsigned char>(std::lround(v * 255.0)));
    }
    return buffer;
}
//=============================================================================
std::string
encodeMeshColorsUint8(const std::vector<float>& colors)
{
    const std::string buffer = meshColorsUint8Bytes(colors);
    return Nelson::webFigureBase64Encode(buffer.data(), buffer.size());
}
//=============================================================================
// Cache of encoded WebGL mesh payloads, keyed by a content hash of the raw geometry buffers. A
// cosmetic edit leaves the geometry identical, so the float16/base64 re-encoding (hundreds of ms
// for a dense surface) is skipped. Thread-local; the display-list build runs under
// webFigureRenderMutex().
struct CachedEncodedMesh
{
    std::string positionsBase64;
    std::array<double, 6> positionBox {};
    bool drawFaces = false;
    std::string vertexColorsU8;
    std::string triangleIndicesBase64;
    std::string triangleIndexType;
    std::string lineIndicesBase64;
    std::string lineIndexType;
    uint64_t lastUse = 0;
};
//=============================================================================
// Describes one surface grid; putResource adds the bytes of an array the page still needs.
template <typename PutResource>
static nlohmann::json
surfaceGridJson(const Nelson::WebSurfaceGrid& grid, PutResource putResource)
{
    static const char* const colorModes[] = { "color", "none", "flat", "interp" };
    static const char* const meshStyles[] = { "row", "column", "both" };
    static const char* const lightingModes[] = { "none", "flat", "gouraud", "gouraud" };
    auto modeName = [](const char* const* names, int count, int value) {
        return (value >= 0 && value < count) ? names[value] : names[0];
    };
    const std::string prefix = "g" + std::to_string(grid.handle) + ":";
    auto channelJson = [&](const char* name, const Nelson::WebSurfaceChannel& channel) {
        nlohmann::json json = { { "width", channel.width }, { "height", channel.height },
            { "offset", channel.offset } };
        const size_t byteCount = channel.values ? channel.values->size() * sizeof(float) : 0;
        putResource(json, prefix + name, channel.revision,
            channel.values ? channel.values->data() : nullptr, byteCount);
        return json;
    };
    nlohmann::json json = { { "id", grid.handle }, { "rows", grid.rows }, { "cols", grid.cols },
        { "model", grid.model }, { "projection", grid.projection }, { "viewport", grid.viewport },
        { "origin", grid.origin }, { "faceMode", modeName(colorModes, 4, grid.faceMode) },
        { "edgeMode", modeName(colorModes, 4, grid.edgeMode) }, { "faceColor", grid.faceColor },
        { "edgeColor", grid.edgeColor }, { "meshStyle", modeName(meshStyles, 3, grid.meshStyle) },
        { "lineWidth", grid.lineWidth },
        { "faceLighting", modeName(lightingModes, 4, grid.faceLighting) },
        { "edgeLighting", modeName(lightingModes, 4, grid.edgeLighting) } };
    if (!grid.edgeDash.empty()) {
        json["edgeDash"] = grid.edgeDash;
    }
    json["x"] = channelJson("x", grid.x);
    json["y"] = channelJson("y", grid.y);
    json["z"] = channelJson("z", grid.z);
    if (grid.colormap) {
        if (grid.colorIsZ) {
            json["color"] = "z";
        } else {
            json["color"] = channelJson("color", grid.color);
        }
        nlohmann::json colormap = { { "count", grid.colormap->size() / 4 } };
        putResource(colormap, prefix + "colormap", grid.colormapRevision, grid.colormap->data(),
            grid.colormap->size());
        json["colormap"] = std::move(colormap);
        json["clim"] = grid.clim;
        json["directMapping"] = grid.directMapping;
        json["colorIsFloat"] = grid.colorIsFloat;
    }
    if (grid.texture) {
        nlohmann::json texture
            = { { "width", grid.textureWidth }, { "height", grid.textureHeight } };
        putResource(texture, prefix + "texture", grid.textureRevision, grid.texture->data(),
            grid.texture->size());
        json["texture"] = std::move(texture);
    }
    if (grid.lighting.enabled && !grid.lighting.lights.empty()) {
        nlohmann::json lights = nlohmann::json::array();
        for (const RenderLight& light : grid.lighting.lights) {
            lights.push_back({ { "position", light.position }, { "color", light.color },
                { "local", light.isLocal } });
        }
        json["lighting"] = { { "lights", std::move(lights) },
            { "ambientColor", grid.lighting.ambientLightColor },
            { "ambient", grid.material.ambientStrength },
            { "diffuse", grid.material.diffuseStrength },
            { "specular", grid.material.specularStrength },
            { "exponent", grid.material.specularExponent },
            { "reflectance", grid.material.specularColorReflectance } };
    }
    if (grid.clip.enabled) {
        json["clip"] = { grid.clip.xmin, grid.clip.xmax, grid.clip.ymin, grid.clip.ymax,
            grid.clip.zmin, grid.clip.zmax };
    }
    return json;
}
//=============================================================================
// Marks the primitives serialized during its lifetime with the axes part they belong to.
class AxesPartStamp
{
public:
    AxesPartStamp(nlohmann::json& primitives, const Nelson::WebPrimitiveTag& tag)
        : m_primitives(primitives), m_tag(tag), m_first(primitives.size())
    {
    }
    ~AxesPartStamp()
    {
        for (size_t k = m_first; m_tag.part != 0 && k < m_primitives.size(); ++k) {
            m_primitives[k]["axes"] = m_tag.axes;
            m_primitives[k]["part"] = m_tag.part;
            // Data, axis lines and ticks drawn after GPU geometry say so: the page then
            // paints them over.
            if ((m_tag.part == AxesPartChildren
                    || (m_tag.part >= AxesPartLines && m_tag.part <= AxesPartTicksZ))
                && m_tag.scene > 0) {
                m_primitives[k]["after"] = m_tag.scene;
            }
        }
    }

private:
    nlohmann::json& m_primitives;
    const Nelson::WebPrimitiveTag& m_tag;
    size_t m_first;
};
//=============================================================================
static nlohmann::json
axesDecorationsJson(const Nelson::WebAxesDecorations& decorations)
{
    nlohmann::json rulers = nlohmann::json::array();
    for (const Nelson::WebAxesRuler& ruler : decorations.rulers) {
        rulers.push_back({ { "ticks", ruler.ticks }, { "minorTicks", ruler.minorTicks },
            { "labels", ruler.labels }, { "labelWidths", ruler.labelWidths },
            { "labelHeights", ruler.labelHeights }, { "color", ruler.color },
            { "grid", ruler.grid }, { "minorGrid", ruler.minorGrid },
            { "minorTick", ruler.minorTick }, { "hasLabel", ruler.hasLabel },
            { "labelRotation", ruler.labelRotation }, { "labelPlain", ruler.labelPlain },
            { "labelHeight", ruler.labelHeight }, { "labelAscent", ruler.labelAscent },
            { "labelDescent", ruler.labelDescent },
            { "labelHorizontalAlignment", ruler.labelHorizontalAlignment },
            { "labelHorizontalAuto", ruler.labelHorizontalAuto } });
    }
    return { { "background", decorations.background }, { "rulers", std::move(rulers) },
        { "xAxisAtBottom", decorations.xAxisAtBottom }, { "yAxisAtLeft", decorations.yAxisAtLeft },
        { "box", decorations.box }, { "boxFull", decorations.boxFull },
        { "lineWidth", decorations.lineWidth }, { "gridColor", decorations.gridColor },
        { "minorGridColor", decorations.minorGridColor },
        { "gridLineWidth", decorations.gridLineWidth },
        { "minorGridLineWidth", decorations.minorGridLineWidth },
        { "gridDash", decorations.gridDash }, { "minorGridDash", decorations.minorGridDash },
        { "tickLength", decorations.tickLength }, { "tickDirection", decorations.tickDirection },
        { "fontFamily", decorations.fontFamily }, { "fontSize", decorations.fontSize },
        { "fontBold", decorations.fontBold }, { "fontItalic", decorations.fontItalic },
        { "fontAscent", decorations.fontAscent }, { "fontDescent", decorations.fontDescent },
        { "outerPosition", decorations.outerPosition } };
}
//=============================================================================
// Everything the page needs to project this axes again under another view.
static nlohmann::json
axesCameraJson(const Nelson::WebAxesCamera& camera)
{
    const RenderAxesCamera& state = camera.state;
    auto values
        = [](const double* data, size_t count) { return std::vector<double>(data, data + count); };
    nlohmann::json json = { { "handle", state.handle }, { "limits", values(state.limits, 6) },
        { "dataAspectRatio", values(state.dataAspectRatio, 3) },
        { "plotBoxAspectRatio", values(state.plotBoxAspectRatio, 3) },
        { "position", values(state.position, 4) },
        { "layoutPosition", values(state.layoutPosition, 4) }, { "view", values(state.view, 2) },
        { "cameraPosition", values(state.cameraPosition, 3) },
        { "cameraTarget", values(state.cameraTarget, 3) },
        { "cameraUpVector", values(state.cameraUpVector, 3) },
        { "cameraViewAngle", state.cameraViewAngle },
        { "cameraPositionAuto", state.cameraPositionAuto },
        { "cameraTargetAuto", state.cameraTargetAuto },
        { "cameraUpVectorAuto", state.cameraUpVectorAuto },
        { "cameraViewAngleAuto", state.cameraViewAngleAuto },
        { "dataAspectRatioAuto", state.dataAspectRatioAuto },
        { "plotBoxAspectRatioAuto", state.plotBoxAspectRatioAuto },
        { "perspective", state.perspective },
        { "reverse", { state.reverse[0], state.reverse[1], state.reverse[2] } },
        { "logScale", { state.logScale[0], state.logScale[1], state.logScale[2] } },
        { "clipping", state.clipping }, { "flat", state.flat }, { "model", camera.model },
        { "projection", camera.projection }, { "viewport", camera.viewport },
        { "frame", { camera.frameWidth, camera.frameHeight } },
        { "offset", { camera.offsetX, camera.offsetBottom, camera.offsetTop } },
        { "meshMark", camera.meshMark }, { "gridMark", camera.gridMark } };
    if (camera.hasDecorations) {
        json["decorations"] = axesDecorationsJson(camera.decorations);
    }
    return json;
}
//=============================================================================
static uint64_t
fnv1aBytes(const void* data, size_t byteCount, uint64_t hash)
{
    const auto* bytes = static_cast<const uint8_t*>(data);
    for (size_t i = 0; i < byteCount; i++) {
        hash ^= bytes[i];
        hash *= 1099511628211ull;
    }
    return hash;
}
//=============================================================================
static uint64_t
meshGeometryHash(const Nelson::WebGlMesh& mesh)
{
    uint64_t hash = 1469598103934665603ull;
    hash = fnv1aBytes(mesh.positions.data(), mesh.positions.size() * sizeof(float), hash);
    hash = fnv1aBytes(mesh.vertexColors.data(), mesh.vertexColors.size() * sizeof(float), hash);
    hash = fnv1aBytes(
        mesh.triangleIndices.data(), mesh.triangleIndices.size() * sizeof(uint32_t), hash);
    hash = fnv1aBytes(mesh.lineIndices.data(), mesh.lineIndices.size() * sizeof(uint32_t), hash);
    hash ^= mesh.drawFaces ? 0x9E3779B97F4A7C15ull : 0ull;
    hash ^= mesh.lineVertexColors ? 0xC2B2AE3D27D4EB4Full : 0ull;
    return hash;
}
//=============================================================================
static const CachedEncodedMesh&
encodeMeshCached(const Nelson::WebGlMesh& mesh)
{
    static thread_local std::unordered_map<uint64_t, CachedEncodedMesh> cache;
    static thread_local uint64_t clock = 0;
    const uint64_t key = meshGeometryHash(mesh);
    const uint64_t use = ++clock;
    auto found = cache.find(key);
    if (found != cache.end()) {
        found->second.lastUse = use;
        return found->second;
    }
    constexpr size_t MAX_ENTRIES = 64;
    if (cache.size() >= MAX_ENTRIES) {
        auto oldest = cache.begin();
        for (auto it = cache.begin(); it != cache.end(); ++it) {
            if (it->second.lastUse < oldest->second.lastUse) {
                oldest = it;
            }
        }
        cache.erase(oldest);
    }
    CachedEncodedMesh encoded;
    // Float32 as they are: a JSON frame must draw the very pixels of a binary one.
    encoded.positionsBase64 = Nelson::webFigureBase64Encode(
        mesh.positions.data(), mesh.positions.size() * sizeof(float));
    encoded.positionBox = meshPositionBox(mesh.positions);
    encoded.drawFaces = mesh.drawFaces;
    if (mesh.drawFaces || mesh.lineVertexColors) {
        encoded.vertexColorsU8 = encodeMeshColorsUint8(mesh.vertexColors);
    }
    encodeIndexPayload(
        encoded.triangleIndicesBase64, encoded.triangleIndexType, mesh.triangleIndices);
    encodeIndexPayload(encoded.lineIndicesBase64, encoded.lineIndexType, mesh.lineIndices);
    encoded.lastUse = use;
    return cache.emplace(key, std::move(encoded)).first->second;
}
//=============================================================================
} // namespace
//=============================================================================
extern "C"
{
    //=============================================================================
    // The items of the context menu of any graphics object, as the page draws them:
    // a JSON array, empty without a menu. False for a handle that is no object.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiContextMenu(int64_t object, void (*sink)(void*, const char*, int), void* context)
    {
        Nelson::GraphicsObject* target
            = Nelson::findGraphicsObject(static_cast<Nelson::int64>(object), false);
        if (target == nullptr) {
            return false;
        }
        const std::string json = buildContextMenuJson(target).dump();
        sink(context, json.c_str(), static_cast<int>(json.size()));
        return true;
    }
    //=============================================================================
    // Close a figure from the desktop. The figure close-request callback decides whether
    // destruction continues.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiCloseFigure(int64_t handle)
    {
        return Nelson::closeFigure(static_cast<Nelson::int64>(handle), true);
    }
    //=============================================================================
    // Reset the current figure to "none" so the next plotting command (in the
    // next Notebook cell) creates its own figure instead of drawing into the
    // previous cell's kept-alive figure.
    NLSGRAPHICS_IMPEXP void
    nlsWebGuiClearCurrentFigure()
    {
        Nelson::notifyCurrentFigureChanged(NO_FIGURE);
    }
    //=============================================================================
    // A Notebook cell run from the Qt desktop keeps its figures headless and inline.
    NLSGRAPHICS_IMPEXP void
    nlsWebGuiBeginHeadlessFigureScope()
    {
        Nelson::beginHeadlessFigureScope();
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP void
    nlsWebGuiEndHeadlessFigureScope()
    {
        Nelson::endHeadlessFigureScope();
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP int
    nlsWebGuiListFigures(int64_t* out, int maxCount)
    {
        if (out == nullptr || maxCount <= 0) {
            return 0;
        }
        std::vector<Nelson::int64> handles = Nelson::getFigureGraphicsObjects();
        int n = 0;
        for (Nelson::int64 h : handles) {
            if (n >= maxCount) {
                break;
            }
            out[n++] = static_cast<int64_t>(h);
        }
        return n;
    }
    //=============================================================================
    // The figure's WindowStyle as an int enum (0 normal, 1 modal, 2 docked, 3 alwaysontop; -1 if
    // the figure is gone). The desktop uses it to pick a native window or a docked panel.
    NLSGRAPHICS_IMPEXP int
    nlsWebGuiGetFigureWindowStyle(int64_t handle)
    {
        Nelson::GOFigureHost* win = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (win == nullptr) {
            return -1;
        }
        Nelson::GOFigure* fig = win->hostFigure();
        if (fig == nullptr) {
            return -1;
        }
        const std::wstring style = fig->findStringProperty(GO_WINDOW_STYLE_PROPERTY_NAME_STR);
        if (style == GO_PROPERTY_VALUE_DOCKED_STR) {
            return 2;
        }
        if (style == GO_PROPERTY_VALUE_MODAL_STR) {
            return 1;
        }
        if (style == GO_PROPERTY_VALUE_ALWAYS_ON_TOP_STR) {
            return 3;
        }
        return 0;
    }
    //=============================================================================
    // The figure's on-screen size (Position width/height, pixels) so a separate
    // native window can open at the figure's own size instead of a fixed default.
    // Returns false (and leaves out* untouched) if the figure or its size is gone.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiGetFigureSize(int64_t handle, int* outWidth, int* outHeight)
    {
        Nelson::GOFigureHost* win = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (win == nullptr) {
            return false;
        }
        Nelson::GOFigure* fig = win->hostFigure();
        if (fig == nullptr) {
            return false;
        }
        std::vector<double> position = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (position.size() < 4) {
            return false;
        }
        const int w = static_cast<int>(position[2]);
        const int h = static_cast<int>(position[3]);
        if (w <= 0 || h <= 0) {
            return false;
        }
        if (outWidth != nullptr) {
            *outWidth = w;
        }
        if (outHeight != nullptr) {
            *outHeight = h;
        }
        return true;
    }
    //=============================================================================
    // The figure's Position (left, bottom, width, height) in pixels, so a native
    // window can be placed where the figure asks, not only sized. Returns false
    // (outputs untouched) when the figure or its Position is gone.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiGetFigurePosition(int64_t handle, int* outX, int* outY, int* outWidth, int* outHeight)
    {
        Nelson::GOFigureHost* win = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (win == nullptr) {
            return false;
        }
        Nelson::GOFigure* fig = win->hostFigure();
        if (fig == nullptr) {
            return false;
        }
        std::vector<double> position = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        if (position.size() < 4) {
            return false;
        }
        const int w = static_cast<int>(position[2]);
        const int h = static_cast<int>(position[3]);
        if (w <= 0 || h <= 0) {
            return false;
        }
        if (outX != nullptr) {
            *outX = static_cast<int>(position[0]);
        }
        if (outY != nullptr) {
            *outY = static_cast<int>(position[1]);
        }
        if (outWidth != nullptr) {
            *outWidth = w;
        }
        if (outHeight != nullptr) {
            *outHeight = h;
        }
        return true;
    }
    //=============================================================================
    // The figure's display title (honoring NumberTitle / Name), copied into out
    // (UTF-8, null-terminated). Returns the length written.
    NLSGRAPHICS_IMPEXP int
    nlsWebGuiGetFigureTitle(int64_t handle, char* out, int maxLen)
    {
        if (out == nullptr || maxLen <= 0) {
            return 0;
        }
        const std::string title = Nelson::wstring_to_utf8(
            Nelson::computeFigureTitle(static_cast<Nelson::int64>(handle)));
        int n = static_cast<int>(title.size());
        if (n >= maxLen) {
            n = maxLen - 1;
        }
        title.copy(out, static_cast<size_t>(n));
        out[n] = '\0';
        return n;
    }
    //=============================================================================
    // Render figure `handle` into a RenderWeb (a RenderInterface backend that records 2D draw
    // primitives) and hand the JSON {width,height,primitives} to sink.
    static bool
    renderFigureDisplayList(int64_t handle, void (*sink)(void*, const char*, int), void* ctx,
        bool compactAnimationEnabled, bool interactiveViewOnly,
        void (*attachmentSink)(void*, const char*, const unsigned char*, int) = nullptr,
        void* attachmentCtx = nullptr, bool standaloneScene = false, bool binaryFrame = false,
        bool privateState = false, bool streamedFrame = false, bool liveFrame = false)
    {
        // A private state keeps a diagnostic render from changing what the live page is
        // believed to hold.
        const int64_t stateKey = privateState ? (handle | (static_cast<int64_t>(1) << 40)) : handle;
        const std::lock_guard<std::recursive_mutex> lock(Nelson::webFigureRenderMutex());
        Nelson::WebFigureFramePayload framePayload;
        // A binary frame stores each blob raw in the payload; a JSON frame stores it as base64.
        auto putBlob = [&](nlohmann::json& target, const char* jsonKey, const char* binaryKey,
                           const void* data, size_t byteCount) {
            if (binaryFrame) {
                target[binaryKey] = framePayload.add(data, byteCount);
            } else {
                target[jsonKey] = Nelson::webFigureBase64Encode(data, byteCount);
            }
        };
        // A streamed frame names a large flat blob by its content revision and omits the bytes
        // when the previous streamed frame carried them: the page keeps that frame's blobs.
        const bool reusesFlatBlobs
            = streamedFrame && binaryFrame && compactAnimationEnabled && !standaloneScene;
        std::vector<uint64_t> flatBlobRevisions;
        auto putFlatBlob = [&](nlohmann::json& target, const char* jsonKey, const char* binaryKey,
                               const char* revisionKey, const void* data, size_t byteCount) {
            if (reusesFlatBlobs && byteCount >= WEB_REUSED_BLOB_MIN_BYTES) {
                const uint64_t revision = Nelson::webFigureBlobRevision(data, byteCount);
                target[revisionKey] = std::to_string(revision);
                flatBlobRevisions.push_back(revision);
                if (Nelson::webFigureFlatBlobKnown(stateKey, revision)) {
                    return;
                }
            }
            putBlob(target, jsonKey, binaryKey, data, byteCount);
        };
        auto emitFrame = [&](const std::string& headerJson) {
            if (sink == nullptr) {
                return;
            }
            if (binaryFrame) {
                const std::string frame = framePayload.assemble(headerJson);
                sink(ctx, frame.data(), static_cast<int>(frame.size()));
            } else {
                sink(ctx, headerJson.data(), static_cast<int>(headerJson.size()));
            }
        };
        Nelson::GOFigureHost* win = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (win == nullptr) {
            return false;
        }
        Nelson::GOFigure* fig = win->hostFigure();
        if (fig == nullptr) {
            return false;
        }
        // an axes edited since its last update is brought up to date before it is drawn
        fig->settleDirtyAxes();
        // Render size comes from the GOFigure itself (Qt-free); fall back to the Qt
        // render widget only if the figure has no size yet.
        int rw = fig->getWidth();
        int rh = fig->getHeight();
        if (rw <= 0 || rh <= 0) {
            // headless hosts have no Qt render widget: fall back to the default
            // figure size until the client pushes one.
            std::vector<double> defaultPosition = Nelson::defaultFigurePosition();
            if (defaultPosition.size() >= 4) {
                rw = static_cast<int>(defaultPosition[2]);
                rh = static_cast<int>(defaultPosition[3]);
            }
        }
        if (rw <= 0 || rh <= 0) {
            return false;
        }
        // A compact frame of a visible axes still carries its ticks and labels: a frame
        // is matrix-only just when the 2D primitives are unchanged (display signature).
        const std::string profilePath = webProfilePath();
        const auto profileStart = WebProfileClock::now();
        if (compactAnimationEnabled && !privateState) {
            std::string viewOnlyJson;
            if (Nelson::tryRenderWebFigureViewOnlyFrame(
                    handle, fig, rw, rh,
                    [](void* target, const char* data, int length) {
                        static_cast<std::string*>(target)->append(
                            data, static_cast<size_t>(length));
                    },
                    &viewOnlyJson, interactiveViewOnly)) {
                emitFrame(viewOnlyJson);
                return true;
            }
        }

        // Images travel as raw pixels: the page reads them without decoding a PNG.
        const bool encodeImagePngPayloads = false;
        Nelson::RenderWeb renderer(0, 0, rw, rh, encodeImagePngPayloads);
        renderer.setScreenPixelRatio(Nelson::GraphicsEnvironment::frameCaptureDeviceRatio());
        // A full (non-animation) display list is fetched statelessly by
        // figure.getDisplayList: the client that receives it may never have seen
        // the earlier frame that first defined a raw image token (fresh page load,
        // resize re-fetch), so the pixels must travel with every such list.
        // Streaming animation frames keep the dedup: their client is persistent.
        renderer.setAlwaysIncludeRawImagePayload(!compactAnimationEnabled);
        // The page draws the controls itself, tab bars included.
        renderer.setLiveControls(true);
        // A live page clips flat data to the axes box itself and can pan it locally.
        renderer.setFlatDataClipMargin(liveFrame && !standaloneScene ? 1.0 : 0.0);
        // A standalone scene can be zoomed without the engine: it keeps every point.
        renderer.setScreenLineDecimation(!standaloneScene);
        // A standalone export captures each 3D axes as rotatable axes3d geometry.
        if (standaloneScene) {
            renderer.beginAxes3dCapture();
        }
        fig->paintMe(renderer);
        Nelson::uiAddFigureScrollbars(fig, renderer);
        renderer.flush3d(); // emit any 3D primitives still buffered after the paint
        const auto profilePaintDone = WebProfileClock::now();

        nlohmann::json prims = nlohmann::json::array();
        std::vector<Nelson::WebDrawPrimitive> batchedPrimitives;
        const std::vector<Nelson::WebDrawPrimitive>& primitiveList
            = batchLineRuns(renderer.primitives(), batchedPrimitives);
        const bool hasWebGlMeshes = !renderer.webglMeshes().empty();
        const bool hasSurfaceGrids = !renderer.surfaceGrids().empty();
        const bool hasGpuGeometry = hasWebGlMeshes || hasSurfaceGrids;
        const bool needsDisplaySignature = !compactAnimationEnabled || hasGpuGeometry;
        const uint64_t displaySignature
            = needsDisplaySignature ? renderer.displaySignature(!compactAnimationEnabled) : 0;
        // the menus of the user and, with MenuBar 'figure', the default menus before them
        const FigureMenuBar& menuBar = figureMenuBar(handle, fig);
        const uint64_t menuSignature = menuBar.signature;
        // the page keeps its controls and menus while this is unchanged: it covers what the
        // bridge adds
        const uint64_t layoutSignature = renderer.layoutSignature()
            ^ controlFlagsSignature(renderer.controls()) ^ menuSignature;
        const bool tracksAnimationState = compactAnimationEnabled || hasGpuGeometry;
        // A standalone scene is a whole frame of its own: it follows no earlier one.
        Nelson::WebFigureAnimationFrameState animationFrame;
        if (tracksAnimationState && !standaloneScene) {
            animationFrame = Nelson::beginWebFigureAnimationFrame(
                stateKey, fig, rw, rh, displaySignature, layoutSignature, renderer.webglMeshes());
        }
        const bool matrixOnly = compactAnimationEnabled && animationFrame.matrixOnly;
        // Keep interactive controls in streamed frames. A script waiting on a button needs the
        // browser to show it, and a compact frame without uicontrols leaves the user unable to
        // continue the script. Controls are small compared with image and mesh payloads.
        const bool hasInteractiveControls = !renderer.controls().empty();
        const bool reuseStableLayout
            = compactAnimationEnabled && !animationFrame.refreshLayout && !hasInteractiveControls;
        if (!matrixOnly) {
            for (const Nelson::WebDrawPrimitive& p : primitiveList) {
                const AxesPartStamp stamp(prims, p.tag);
                const size_t firstOfPrimitive = prims.size();
                if (p.kind == "rect") {
                    prims.push_back({ { "kind", "rect" }, { "x", p.x }, { "y", p.y }, { "w", p.w },
                        { "h", p.h }, { "fill", p.color } });
                } else if (p.kind == "line") {
                    nlohmann::json seg = { { "kind", "line" }, { "x1", p.x1 }, { "y1", p.y1 },
                        { "x2", p.x2 }, { "y2", p.y2 }, { "stroke", p.color },
                        { "width", std::max(1.0, p.width) } };
                    if (!p.dash.empty()) {
                        seg["dash"] = p.dash;
                    }
                    prims.push_back(seg);
                } else if (p.kind == "segments") {
                    nlohmann::json segs = { { "kind", "segments" },
                        { "count", static_cast<uint64_t>(p.points.size()) }, { "stroke", p.color },
                        { "width", std::max(1.0, p.width) } };
                    const std::string pointBytes = pointPairsBytes(p.points);
                    putFlatBlob(segs, "pointsB64", "pointsBin", "pointsRev", pointBytes.data(),
                        pointBytes.size());
                    if (!p.dash.empty()) {
                        segs["dash"] = p.dash;
                    }
                    prims.push_back(std::move(segs));
                } else if (p.kind == "polyline") {
                    nlohmann::json poly = { { "kind", "polyline" },
                        { "count", static_cast<uint64_t>(p.points.size()) }, { "stroke", p.color },
                        { "width", std::max(1.0, p.width) } };
                    const std::string pointBytes = pointPairsBytes(p.points);
                    putFlatBlob(poly, "pointsB64", "pointsBin", "pointsRev", pointBytes.data(),
                        pointBytes.size());
                    if (!p.dash.empty()) {
                        poly["dash"] = p.dash;
                    }
                    prims.push_back(std::move(poly));
                } else if (p.kind == "polygon") {
                    nlohmann::json poly = { { "kind", "polygon" },
                        { "count", static_cast<uint64_t>(p.points.size()) }, { "fill", p.color } };
                    const std::string pointBytes = pointPairsBytes(p.points);
                    putFlatBlob(poly, "pointsB64", "pointsBin", "pointsRev", pointBytes.data(),
                        pointBytes.size());
                    if (!p.stroke.empty()) {
                        poly["stroke"] = p.stroke;
                        poly["width"] = std::max(1.0, p.width);
                    }
                    prims.push_back(std::move(poly));
                } else if (p.kind == "clip") {
                    prims.push_back({ { "kind", "clip" }, { "x", p.x }, { "y", p.y }, { "w", p.w },
                        { "h", p.h } });
                } else if (p.kind == "clipSave") {
                    prims.push_back({ { "kind", "clipSave" } });
                } else if (p.kind == "clipRestore") {
                    prims.push_back({ { "kind", "clipRestore" } });
                } else if (p.kind == "topLayer") {
                    prims.push_back({ { "kind", "topLayer" } });
                } else if (p.kind == "image") {
                    nlohmann::json imagePrim = { { "kind", "image" }, { "x", p.x }, { "y", p.y },
                        { "w", p.w }, { "h", p.h } };
                    if (!p.imageToken.empty()) {
                        imagePrim["imageId"] = p.imageToken;
                    }
                    if (!p.imageRgba.empty()) {
                        if (attachmentSink != nullptr) {
                            const std::string attachmentId = "rgba:" + std::to_string(handle) + ":"
                                + std::to_string(prims.size());
                            imagePrim["rgbaAttachment"] = attachmentId;
                            attachmentSink(attachmentCtx, attachmentId.c_str(), p.imageRgba.data(),
                                static_cast<int>(p.imageRgba.size()));
                        } else {
                            putFlatBlob(imagePrim, "rgba", "rgbaBin", "rgbaRev", p.imageRgba.data(),
                                p.imageRgba.size());
                        }
                        imagePrim["imageWidth"] = p.imageWidth;
                        imagePrim["imageHeight"] = p.imageHeight;
                    } else if (p.imagePayload || p.imageToken.empty()) {
                        imagePrim["image"] = p.image;
                    }
                    prims.push_back(std::move(imagePrim));
                } else if (p.kind == "text") {
                    nlohmann::json textPrim = { { "kind", "text" }, { "x", p.x }, { "y", p.y },
                        { "text", p.text }, { "align", p.align }, { "color", p.color },
                        { "size", p.size }, { "rotation", p.rotation } };
                    if (p.fontFamily != "sans-serif") {
                        textPrim["font"] = p.fontFamily;
                    }
                    if (p.fontBold) {
                        textPrim["bold"] = true;
                    }
                    if (p.fontItalic) {
                        textPrim["italic"] = true;
                    }
                    prims.push_back(textPrim);
                } else if (p.kind == "points") {
                    // Marker batch: N markers of one shape packed as a little-endian blob
                    // (x,y,radius as float32, then fill RGBA and outline RGBA as four bytes each =
                    // 20 bytes per point), base64-encoded. One primitive replaces N per-marker
                    // polygons. hasFace / hasEdge say which colour blocks are meaningful.
                    const size_t pointCount = p.pointRadii.size();
                    const bool hasFace = p.pointColors.size() == pointCount * 4;
                    const bool hasEdge = p.pointEdgeColors.size() == pointCount * 4;
                    std::string buffer(pointCount * 20, '\0');
                    for (size_t i = 0; i < pointCount; i++) {
                        const float x = p.pointCenters[i * 2];
                        const float y = p.pointCenters[i * 2 + 1];
                        const float r = p.pointRadii[i];
                        char* out = buffer.data() + i * 20;
                        std::memcpy(out, &x, 4);
                        std::memcpy(out + 4, &y, 4);
                        std::memcpy(out + 8, &r, 4);
                        for (int k = 0; k < 4; k++) {
                            out[12 + k] = hasFace ? static_cast<char>(p.pointColors[i * 4 + k]) : 0;
                            out[16 + k]
                                = hasEdge ? static_cast<char>(p.pointEdgeColors[i * 4 + k]) : 0;
                        }
                    }
                    nlohmann::json pointsPrim = { { "kind", "points" }, { "shape", p.pointShape },
                        { "hasFace", hasFace }, { "hasEdge", hasEdge },
                        { "edgeWidth", std::max(1.0, p.pointEdgeWidth) },
                        { "count", static_cast<uint64_t>(pointCount) } };
                    putFlatBlob(
                        pointsPrim, "data", "dataBin", "dataRev", buffer.data(), buffer.size());
                    prims.push_back(std::move(pointsPrim));
                } else if (p.kind == "rects") {
                    // Rectangle batch (bar/histogram): N axis-aligned rects packed
                    // as a little-endian binary blob (x,y,w,h as float32 = 16 bytes
                    // per rect), base64-encoded, with one shared fill/outline.
                    const size_t rectCount = p.rectXYWH.size() / 4;
                    std::string buffer(rectCount * 16, '\0');
                    for (size_t i = 0; i < rectCount; i++) {
                        std::memcpy(buffer.data() + i * 16, &p.rectXYWH[i * 4], 16);
                    }
                    nlohmann::json rectPrim
                        = { { "kind", "rects" }, { "count", static_cast<uint64_t>(rectCount) } };
                    putFlatBlob(
                        rectPrim, "data", "dataBin", "dataRev", buffer.data(), buffer.size());
                    if (!p.color.empty()) {
                        rectPrim["fill"] = p.color;
                    }
                    if (!p.stroke.empty()) {
                        rectPrim["stroke"] = p.stroke;
                        rectPrim["width"] = std::max(1.0, p.width);
                        if (!p.dash.empty()) {
                            rectPrim["dash"] = p.dash;
                        }
                    }
                    prims.push_back(std::move(rectPrim));
                }
                // What a reader needs to project a child of a 3-D axes again.
                if (prims.size() == firstOfPrimitive + 1 && !p.pointDepths.empty()) {
                    if (p.kind == "line") {
                        prims.back()["depths"] = p.pointDepths;
                    } else {
                        putFlatBlob(prims.back(), "depthsB64", "depthsBin", "depthsRev",
                            p.pointDepths.data(), p.pointDepths.size() * sizeof(float));
                    }
                }
                if (prims.size() == firstOfPrimitive + 1 && p.hasAnchor) {
                    prims.back()["anchor"] = { p.anchorX, p.anchorY, p.anchorDepth };
                }
            }
        }
        // A matrix-only frame keeps the primitives, and so the blobs, the page already has.
        // A full list may go to a page that holds no blob: the next streamed frame sends all.
        if (reusesFlatBlobs && !matrixOnly) {
            Nelson::noteWebFigureFlatBlobs(stateKey, flatBlobRevisions);
        } else if (!compactAnimationEnabled && !standaloneScene) {
            Nelson::forgetWebFigureFlatBlobs(stateKey);
        }
        nlohmann::json controls = nlohmann::json::array();
        if (!matrixOnly && !reuseStableLayout) {
            for (const Nelson::WebUIControl& c : renderer.controls()) {
                nlohmann::json item = { { "handle", c.handle }, { "style", c.style },
                    { "text", c.text }, { "x", c.x }, { "y", c.y }, { "w", c.w }, { "h", c.h },
                    { "value", c.value }, { "min", c.minimum }, { "max", c.maximum },
                    { "enabled", c.enabled }, { "fontSize", c.fontSize },
                    { "hAlign", c.horizontalAlignment }, { "vAlign", c.verticalAlignment } };
                if (c.inactive) {
                    item["inactive"] = true;
                }
                if (!c.clipInset.empty()) {
                    item["clipInset"] = c.clipInset;
                }
                if (c.bold) {
                    item["bold"] = true;
                }
                if (c.italic) {
                    item["italic"] = true;
                }
                if (!c.fontFamily.empty()) {
                    item["fontFamily"] = c.fontFamily;
                }
                // A true-color icon travels as its RGBA pixels, row by row.
                if (c.iconWidth > 0 && c.iconHeight > 0
                    && c.iconRgba.size() == static_cast<size_t>(c.iconWidth) * c.iconHeight * 4) {
                    item["icon"] = { { "width", c.iconWidth }, { "height", c.iconHeight },
                        { "rgba",
                            Nelson::webFigureBase64Encode(c.iconRgba.data(), c.iconRgba.size()) } };
                }
                if (!c.units.empty()) {
                    item["units"] = c.units;
                }
                if (!c.items.empty()) {
                    item["items"] = c.items;
                }
                if (!c.tooltip.empty()) {
                    item["tooltip"] = c.tooltip;
                }
                if (!c.background.empty()) {
                    item["background"] = c.background;
                }
                if (!c.foreground.empty()) {
                    item["foreground"] = c.foreground;
                }
                if (!c.extraJson.empty()) {
                    item["data"] = nlohmann::json::parse(c.extraJson, nullptr, false);
                }
                Nelson::GraphicsObject* controlObject
                    = Nelson::findGraphicsObject(static_cast<Nelson::int64>(c.handle), false);
                if (controlObject != nullptr) {
                    if (wantsLiveValue(controlObject)) {
                        item["changing"] = true;
                    }
                    if (readOnlyField(controlObject)) {
                        item["readOnly"] = true;
                    }
                    nlohmann::json contextMenu = buildContextMenuJson(controlObject);
                    if (!contextMenu.empty()) {
                        item["contextMenu"] = contextMenu;
                        auto* contextProperty = dynamic_cast<Nelson::GOGObjectsProperty*>(
                            controlObject->findProperty(GO_CONTEXT_MENU_PROPERTY_NAME_STR, false));
                        item["contextMenuHandle"] = contextProperty->data()[0];
                    }
                }
                controls.push_back(item);
            }
        }
        nlohmann::json webglMeshes = nlohmann::json::array();
        // Revision of every buffer the page holds once it has read this frame.
        std::vector<std::pair<std::string, uint64_t>> resources;
        if (hasWebGlMeshes) {
            for (size_t meshIndex = 0; meshIndex < renderer.webglMeshes().size(); ++meshIndex) {
                const Nelson::WebGlMesh& mesh = renderer.webglMeshes()[meshIndex];
                nlohmann::json webglMesh = { { "id", meshIndex },
                    { "revision", std::to_string(mesh.revision) }, { "model", mesh.model },
                    { "projection", mesh.projection }, { "viewport", mesh.viewport },
                    { "lineColor", mesh.lineColor }, { "lineWidth", mesh.lineWidth },
                    { "drawFaces", mesh.drawFaces }, { "lineVertexColors", mesh.lineVertexColors },
                    { "positionsLength", mesh.positionsLength },
                    { "vertexColorsLength", mesh.vertexColorsLength },
                    { "triangleIndicesLength", mesh.triangleIndicesLength },
                    { "lineIndicesLength", mesh.lineIndicesLength } };
                if (!mesh.lineDash.empty()) {
                    webglMesh["lineDash"] = mesh.lineDash;
                }
                if (mesh.clipEnabled) {
                    // In the coordinates of the positions: relative to the origin.
                    webglMesh["clip"]
                        = { mesh.clip[0] - mesh.origin[0], mesh.clip[1] - mesh.origin[0],
                              mesh.clip[2] - mesh.origin[1], mesh.clip[3] - mesh.origin[1],
                              mesh.clip[4] - mesh.origin[2], mesh.clip[5] - mesh.origin[2] };
                }
                const bool changed
                    = Nelson::webFigureAnimationMeshChanged(stateKey, meshIndex, mesh.revision);
                const bool geometryPayloadAvailable = mesh.positions.size() == mesh.positionsLength
                    && mesh.vertexColors.size() == mesh.vertexColorsLength
                    && mesh.triangleIndices.size() == mesh.triangleIndicesLength
                    && mesh.lineIndices.size() == mesh.lineIndicesLength;
                Nelson::WebMeshChannelRevisions channels;
                if (binaryFrame && tracksAnimationState
                    && Nelson::webFigureMeshChannelRevisions(
                        stateKey, meshIndex, mesh, geometryPayloadAvailable, channels)) {
                    // Raw buffers, each one sent only when the page lacks its content.
                    const bool wholeMesh = !compactAnimationEnabled;
                    const std::string prefix = "mesh:" + std::to_string(meshIndex) + ":";
                    auto wanted = [&](const char* channel, const char* field, uint64_t revision) {
                        webglMesh[field] = std::to_string(revision);
                        resources.emplace_back(prefix + channel, revision);
                        return geometryPayloadAvailable
                            && (wholeMesh
                                || !Nelson::webFigureResourceKnown(
                                    stateKey, prefix + channel, revision));
                    };
                    if (wanted("p", "positionsRevision", channels.positions)) {
                        webglMesh["positionsBin"] = framePayload.add(
                            mesh.positions.data(), mesh.positions.size() * sizeof(float));
                    }
                    const bool hasColors = mesh.drawFaces || mesh.lineVertexColors;
                    if (hasColors && wanted("c", "colorsRevision", channels.colors)) {
                        const std::string colorBytes = meshColorsUint8Bytes(mesh.vertexColors);
                        webglMesh["vertexColorsBin"]
                            = framePayload.add(colorBytes.data(), colorBytes.size());
                    }
                    if (wanted("i", "indicesRevision", channels.indices)) {
                        std::string triangleType;
                        const std::string triangleBytes
                            = packIndexBytes(triangleType, mesh.triangleIndices);
                        webglMesh["triangleIndicesBin"]
                            = framePayload.add(triangleBytes.data(), triangleBytes.size());
                        webglMesh["triangleIndexType"] = triangleType;
                        std::string lineType;
                        const std::string lineBytes = packIndexBytes(lineType, mesh.lineIndices);
                        webglMesh["lineIndicesBin"]
                            = framePayload.add(lineBytes.data(), lineBytes.size());
                        webglMesh["lineIndexType"] = lineType;
                    }
                    webglMeshes.push_back(std::move(webglMesh));
                    continue;
                }
                if (geometryPayloadAvailable
                    && (!compactAnimationEnabled || animationFrame.refreshGeometry || changed)) {
                    // Positions as normalized float16 (half the float32 payload) with the box to
                    // restore them, and vertex colours as uint8 (lossless for the 8-bit display).
                    // The client decodes both back to float32 for the GPU pipeline. The payloads
                    // are cached by geometry content, so a cosmetic edit reuses them.
                    if (binaryFrame) {
                        // Raw buffers: float32 positions, uint8 colours, packed indices.
                        webglMesh["positionsBin"] = framePayload.add(
                            mesh.positions.data(), mesh.positions.size() * sizeof(float));
                        if (mesh.drawFaces || mesh.lineVertexColors) {
                            const std::string colorBytes = meshColorsUint8Bytes(mesh.vertexColors);
                            webglMesh["vertexColorsBin"]
                                = framePayload.add(colorBytes.data(), colorBytes.size());
                        }
                        std::string triangleType;
                        const std::string triangleBytes
                            = packIndexBytes(triangleType, mesh.triangleIndices);
                        webglMesh["triangleIndicesBin"]
                            = framePayload.add(triangleBytes.data(), triangleBytes.size());
                        webglMesh["triangleIndexType"] = triangleType;
                        std::string lineType;
                        const std::string lineBytes = packIndexBytes(lineType, mesh.lineIndices);
                        webglMesh["lineIndicesBin"]
                            = framePayload.add(lineBytes.data(), lineBytes.size());
                        webglMesh["lineIndexType"] = lineType;
                        webglMeshes.push_back(std::move(webglMesh));
                        continue;
                    }
                    const CachedEncodedMesh& encoded = encodeMeshCached(mesh);
                    webglMesh["positionsBase64"] = encoded.positionsBase64;
                    webglMesh["positionBBox"] = encoded.positionBox;
                    if (encoded.drawFaces || mesh.lineVertexColors) {
                        webglMesh["vertexColorsU8"] = encoded.vertexColorsU8;
                    }
                    webglMesh["triangleIndicesBase64"] = encoded.triangleIndicesBase64;
                    webglMesh["triangleIndexType"] = encoded.triangleIndexType;
                    webglMesh["lineIndicesBase64"] = encoded.lineIndicesBase64;
                    webglMesh["lineIndexType"] = encoded.lineIndexType;
                    if (mesh.triangleIndices.size() <= 64) {
                        webglMesh["triangleIndices"] = mesh.triangleIndices;
                    }
                }
                webglMeshes.push_back(std::move(webglMesh));
            }
            Nelson::endWebFigureAnimationFrame(
                stateKey, rw, rh, displaySignature, layoutSignature, renderer.webglMeshes());
        }
        if (tracksAnimationState && !hasWebGlMeshes) {
            Nelson::endWebFigureAnimationFrame(
                stateKey, rw, rh, displaySignature, layoutSignature, renderer.webglMeshes());
        }
        nlohmann::json surfaceGrids = nlohmann::json::array();
        if (tracksAnimationState && !standaloneScene) {
#ifdef __EMSCRIPTEN__
            // A Wasm Worker can drop an earlier JSON frame while coalescing a burst, so
            // only the binary stream may omit the arrays the page already holds.
            const bool omitsKnownResources = reusesFlatBlobs;
#else
            const bool omitsKnownResources = compactAnimationEnabled;
#endif
            auto putResource = [&](nlohmann::json& target, const std::string& key,
                                   uint64_t revision, const void* data, size_t byteCount) {
                target["revision"] = std::to_string(revision);
                if (!omitsKnownResources
                    || !Nelson::webFigureResourceKnown(stateKey, key, revision)) {
                    putBlob(target, "base64", "bin", data, byteCount);
                }
                resources.emplace_back(key, revision);
            };
            for (const Nelson::WebSurfaceGrid& grid : renderer.surfaceGrids()) {
                surfaceGrids.push_back(surfaceGridJson(grid, putResource));
            }
            Nelson::noteWebFigureResources(stateKey, resources);
        }
        nlohmann::json result = { { "figureHandle", handle }, { "width", rw }, { "height", rh },
            { "primitives", prims } };
        if (!reuseStableLayout) {
            result["controls"] = std::move(controls);
        }
        if (matrixOnly) {
            result["matrixOnly"] = true;
        } else if (needsDisplaySignature) {
            result["displaySignature"] = std::to_string(displaySignature);
            result["layoutSignature"] = std::to_string(layoutSignature);
        } else {
            result["layoutSignature"] = std::to_string(layoutSignature);
        }
        if (!surfaceGrids.empty()) {
            result["surfaceGrids"] = std::move(surfaceGrids);
        }
        // The reader of a standalone scene lays out no axes: it gets no camera.
        if (!standaloneScene && !renderer.axesCameras().empty()) {
            nlohmann::json cameras = nlohmann::json::array();
            for (const Nelson::WebAxesCamera& camera : renderer.axesCameras()) {
                cameras.push_back(axesCameraJson(camera));
            }
            result["axesCameras"] = std::move(cameras);
        }
        if (!webglMeshes.empty()) {
            result["webglMeshes"] = std::move(webglMeshes);
        }
        if (matrixOnly) {
            emitFrame(result.dump());
            return true;
        }
        if (!reuseStableLayout) {
            std::vector<double> figurePosition
                = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
            if (figurePosition.size() >= 4) {
                result["controlLayoutWidth"] = figurePosition[2];
                result["controlLayoutHeight"] = figurePosition[3];
            }
            // A 'Resize','off' figure keeps its authored layout; the panel scales it
            // to fit rather than redrawing its controls at the panel size.
            result["resizable"]
                = fig->stringCheck(GO_RESIZE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
            // native control chrome (lists, scroll bars, check marks) follows the theme
            result["theme"]
                = Nelson::wstring_to_utf8(fig->findStringProperty(GO_THEME_PROPERTY_NAME_STR));
        }

        // the pointer of the figure, when it is not the arrow
        nlohmann::json pointer = figurePointerJson(fig);
        if (!pointer.is_null()) {
            result["pointer"] = pointer;
        }
        // a function waits for the mouse of the figure: the page runs none of its gestures
        if (fig->takesBlockingInput()) {
            result["blockingInput"] = true;
        }
        if (!reuseStableLayout) {
            if (!menuBar.menus.empty()) {
                result["menus"] = menuBar.menus;
            }
            // MenuBar 'figure': the default menus of the window come before those of the
            // user; an exported scene keeps them only beside menus of the user
            if (!menuBar.defaultMenuTree.empty() && (!standaloneScene || !menuBar.menus.empty())) {
                result["defaultMenus"] = true;
                result["defaultMenuTree"] = menuBar.defaultMenuTree;
            }
            nlohmann::json toolbars = buildToolbarsJson(fig);
            if (!toolbars.empty()) {
                result["toolbars"] = toolbars;
            }
            // Figure-level context menu (right-click the canvas).
            nlohmann::json figureContext = buildContextMenuJson(fig);
            if (!figureContext.empty()) {
                result["contextMenu"] = figureContext;
            }
            // Its opening runs ContextMenuOpeningFcn, items or not.
            const Nelson::int64 figureMenu = contextMenuHandleOf(fig);
            if (figureMenu >= 0) {
                result["contextMenuHandle"] = figureMenu;
            }
            nlohmann::json axesMenus = nlohmann::json::array();
            collectAxesContextMenus(fig, rw, rh, axesMenus);
            if (!axesMenus.empty()) {
                result["axesContextMenus"] = std::move(axesMenus);
            }
        }

        // Include every subplot so 2D pan and 3D rotation share hit testing.
        Nelson::appendWebFigureAxesMetadata(fig, rw, rh, result);
        // A standalone scene export wraps the same display list in a versioned
        // envelope and carries the figure background, so a replayer with no engine
        // can render the file on its own.
        if (standaloneScene) {
            result["format"] = "nelson-figure";
            result["version"] = 1;
            result["devicePixelRatio"] = 1.0;
            const std::vector<double> bg
                = fig->findVectorDoubleProperty(GO_COLOR_PROPERTY_NAME_STR);
            if (bg.size() >= 3) {
                auto to255 = [](double c) {
                    const int v = static_cast<int>(c * 255.0 + 0.5);
                    return v < 0 ? 0 : (v > 255 ? 255 : v);
                };
                result["background"] = "rgb(" + std::to_string(to255(bg[0])) + ","
                    + std::to_string(to255(bg[1])) + "," + std::to_string(to255(bg[2])) + ")";
            } else {
                result["background"] = "rgb(255,255,255)";
            }
            // Scene v2: when a 3D axes captured its base transform and decoration
            // geometry, emit the axes3d block and bump the version so the replayer
            // rotates the whole box with the surface. A scene with no axes3d stays
            // version 1 and renders exactly as before.
            const std::vector<Nelson::WebAxes3d>& axes3dEntries = renderer.axes3dEntries();
            if (!axes3dEntries.empty()) {
                nlohmann::json axes3dJson = nlohmann::json::array();
                for (const Nelson::WebAxes3d& a : axes3dEntries) {
                    nlohmann::json entry = { { "handle", a.handle }, { "model", a.model },
                        { "projection", a.projection }, { "viewport", a.viewport },
                        { "boxCentre", a.boxCentre } };
                    if (!a.boxSegments.empty()) {
                        entry["box"] = { { "segments", a.boxSegments }, { "color", a.boxColor },
                            { "width", 1 } };
                    }
                    if (!a.gridSegments.empty()) {
                        entry["grid"] = { { "segments", a.gridSegments }, { "color", a.gridColor },
                            { "width", 1 } };
                    }
                    if (!a.labels.empty()) {
                        nlohmann::json labelsJson = nlohmann::json::array();
                        for (const Nelson::WebAxes3dLabel& l : a.labels) {
                            nlohmann::json labelJson = { { "text", l.text }, { "pos", l.pos },
                                { "color", l.color }, { "size", l.size }, { "align", l.align },
                                { "baseline", l.baseline }, { "rotation", l.rotation } };
                            if (!l.math.empty()) {
                                nlohmann::json math = nlohmann::json::parse(l.math, nullptr, false);
                                if (math.is_object()) {
                                    labelJson["math"] = std::move(math);
                                }
                            }
                            labelsJson.push_back(std::move(labelJson));
                        }
                        entry["labels"] = std::move(labelsJson);
                    }
                    axes3dJson.push_back(std::move(entry));
                }
                result["axes3d"] = std::move(axes3dJson);
                result["version"] = 2;
            }
            // The picture a reader without WebGL shows in place of the meshes: the page
            // draws it, so a host without a page leaves it out.
            std::string picture;
            if (result.contains("webglMeshes")
                && Nelson::captureWebFigurePng(win, rw, rh, 1.0, rw, rh, picture)) {
                result["softwareFallbackImage"] = "data:image/png;base64," + picture;
            }
        }
        const auto profileJsonBuilt = WebProfileClock::now();

        const std::string dump = result.dump();
        const auto profileDumpDone = WebProfileClock::now();
        // Debug aid for comparing the web draw list against the Qt render: set
        // NELSON_WEB_DUMP_DISPLAYLIST to a file path to capture the last one.
#ifdef _MSC_VER
        char* dumpPath = nullptr;
        size_t dumpPathLen = 0;
        if (_dupenv_s(&dumpPath, &dumpPathLen, "NELSON_WEB_DUMP_DISPLAYLIST") == 0 && dumpPath) {
#else
        if (const char* dumpPath = std::getenv("NELSON_WEB_DUMP_DISPLAYLIST")) {
#endif
            // One file per figure handle: the client refreshes every open figure,
            // so a single shared path would only ever keep the last one.
            std::string dumpFile(dumpPath);
            const size_t dot = dumpFile.rfind('.');
            const std::string suffix = "." + std::to_string(handle);
            dumpFile = dot == std::string::npos
                ? dumpFile + suffix
                : dumpFile.substr(0, dot) + suffix + dumpFile.substr(dot);
            std::ofstream out(dumpFile, std::ios::binary | std::ios::trunc);
            if (out.is_open()) {
                out << result.dump(1);
            }
#ifdef _MSC_VER
            free(dumpPath);
#endif
        }
        emitFrame(dump);
        const auto profileSinkDone = WebProfileClock::now();
        if (!profilePath.empty()) {
            appendWebProfileLine(profilePath,
                "handle=" + std::to_string(handle) + " size=" + std::to_string(rw) + "x"
                    + std::to_string(rh) + " primitive_input="
                    + std::to_string(primitiveList.size()) + " primitive_json="
                    + std::to_string(prims.size()) + " controls=" + std::to_string(controls.size())
                    + " webgl=" + std::to_string(webglMeshes.size())
                    + " reuse_layout=" + std::to_string(reuseStableLayout ? 1 : 0)
                    + " matrix_only=" + std::to_string(matrixOnly ? 1 : 0)
                    + " bytes=" + std::to_string(dump.size()) + " paint_ms="
                    + std::to_string(elapsedMilliseconds(profileStart, profilePaintDone))
                    + " json_ms="
                    + std::to_string(elapsedMilliseconds(profilePaintDone, profileJsonBuilt))
                    + " dump_ms="
                    + std::to_string(elapsedMilliseconds(profileJsonBuilt, profileDumpDone))
                    + " sink_ms="
                    + std::to_string(elapsedMilliseconds(profileDumpDone, profileSinkDone))
                    + " total_ms="
                    + std::to_string(elapsedMilliseconds(profileStart, profileSinkDone)));
        }
        return true;
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigureDisplayList(
        int64_t handle, void (*sink)(void*, const char*, int), void* ctx)
    {
        return renderFigureDisplayList(handle, sink, ctx, false, false);
    }
    //=============================================================================
    // Same frame as nlsWebGuiRenderFigureDisplayList, kept for the modules that load it by name.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigureDisplayListNoFallback(
        int64_t handle, void (*sink)(void*, const char*, int), void* ctx)
    {
        return renderFigureDisplayList(handle, sink, ctx, false, false);
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigureScene(int64_t handle, void (*sink)(void*, const char*, int), void* ctx)
    {
        // Self-contained one-shot: no animation dedup, and the standalone envelope.
        // No session or handshake is needed afterward.
        return renderFigureDisplayList(handle, sink, ctx, false, false, nullptr, nullptr, true);
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigureAnimationFrame(
        int64_t handle, void (*sink)(void*, const char*, int), void* ctx)
    {
        // Keep the retained-mesh fast path restricted to axes that are hidden.
        // Visible axes still need the regular display-list renderer: its labels,
        // ticks and grid are view-dependent and the projection-only path can
        // expose handle-array conversions while a figure is being refreshed.
        return renderFigureDisplayList(handle, sink, ctx, true, false);
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigureInteractiveFrame(
        int64_t handle, void (*sink)(void*, const char*, int), void* ctx)
    {
        return renderFigureDisplayList(handle, sink, ctx, true, false);
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigureFrame(
        int64_t handle, int flags, void (*sink)(void*, const char*, int), void* ctx)
    {
        return renderFigureDisplayList(handle, sink, ctx, (flags & NLS_WEB_FRAME_COMPACT) != 0,
            false, nullptr, nullptr, false, (flags & NLS_WEB_FRAME_BINARY) != 0,
            (flags & NLS_WEB_FRAME_PRIVATE_STATE) != 0, (flags & NLS_WEB_FRAME_STREAM) != 0,
            (flags & NLS_WEB_FRAME_LIVE) != 0);
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigureAnimationFrameWithAttachments(int64_t handle,
        void (*sink)(void*, const char*, int), void* ctx,
        void (*attachmentSink)(void*, const char*, const unsigned char*, int), void* attachmentCtx)
    {
        return renderFigureDisplayList(
            handle, sink, ctx, true, false, attachmentSink, attachmentCtx);
    }
    //=============================================================================
    NLSGRAPHICS_IMPEXP void
    nlsWebGuiMarkFigureViewOnlyFrame(int64_t handle)
    {
        Nelson::markWebFigureViewOnlyFrame(handle);
    }
    //=============================================================================
    // Pan the 2D axes by a fraction of their current range. The web client sends the drag delta as
    // a fraction of the panel size (dxFrac, dyFrac). Screen y grows downward, so a downward drag
    // raises YLim. Switches the limit modes to manual, like interactive pan. Returns false if no
    // axes were found.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiPanAxes(int64_t handle, double dxFrac, double dyFrac)
    {
        Nelson::GOFigureHost* win = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (win == nullptr) {
            return false;
        }
        Nelson::GOFigure* fig = win->hostFigure();
        if (fig == nullptr) {
            return false;
        }
        auto* childProp = dynamic_cast<Nelson::GOGObjectsProperty*>(
            fig->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
        if (childProp == nullptr) {
            return false;
        }
        bool done = false;
        for (Nelson::int64 h : childProp->data()) {
            auto* ax = dynamic_cast<Nelson::GOAxis*>(Nelson::findGraphicsObject(h, false));
            if (ax == nullptr) {
                continue;
            }
            std::vector<double> xlim = ax->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR);
            std::vector<double> ylim = ax->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR);
            if (xlim.size() < 2 || ylim.size() < 2) {
                continue;
            }
            const double dx = dxFrac * (xlim[1] - xlim[0]);
            const double dy = dyFrac * (ylim[1] - ylim[0]);
            ax->setRestrictedStringDefault(GO_X_LIM_MODE_PROPERTY_NAME_STR, L"manual");
            ax->setRestrictedStringDefault(GO_Y_LIM_MODE_PROPERTY_NAME_STR, L"manual");
            // Drag right (dxFrac > 0) reveals content to the left --> limits move left.
            ax->setTwoVectorDefault(GO_X_LIM_PROPERTY_NAME_STR, xlim[0] - dx, xlim[1] - dx);
            // Drag down (dyFrac > 0) reveals content above --> limits move up.
            ax->setTwoVectorDefault(GO_Y_LIM_PROPERTY_NAME_STR, ylim[0] + dy, ylim[1] + dy);
            ax->updateState();
            done = true;
        }
        return done;
    }
    //=============================================================================
    // The user moved/resized a separate native figure window: write the new
    // geometry back onto the figure Position (pixels, bottom-origin, drawable
    // area), like the Qt desktop. No-op unless Units are pixels (the default), so
    // a normalized Position is never overwritten with pixel values.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiSetFigurePosition(int64_t handle, int x, int y, int width, int height)
    {
        if (width <= 0 || height <= 0) {
            return false;
        }
        Nelson::GOFigureHost* win = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (win == nullptr) {
            return false;
        }
        Nelson::GOFigure* fig = win->hostFigure();
        if (fig == nullptr) {
            return false;
        }
        if (!fig->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR)) {
            return false;
        }
        // a hidden figure has no window the user could move: its Position stands
        if (fig->stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
            return true;
        }
        return fig->applyWebWindowGeometry(x, y, width, height);
    }
    //=============================================================================
    // Hand the frontend the page state of one uihtml component: its Data as
    // JSON, the revision stamp it must not go back from, and any engine -> page
    // events queued since the last pull, which this call drains.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiUiHtmlPull(int64_t handle, void (*sink)(void*, const char*, int), void* ctx)
    {
        Nelson::GraphicsObject* object
            = Nelson::findGraphicsObject(static_cast<Nelson::int64>(handle), false);
        auto* component = dynamic_cast<Nelson::GOUIHTML*>(object);
        if (component == nullptr || sink == nullptr) {
            return false;
        }
        // This is an extern "C" boundary: an escaping exception would reach the
        // server thread that called it and terminate the process. json::dump
        // throws on invalid UTF-8, and allocation can throw anywhere.
        try {
            nlohmann::json payload;
            payload["source"] = Nelson::wstring_to_utf8(
                component->findStringProperty(GO_HTML_SOURCE_PROPERTY_NAME_STR));
            payload["dataJson"] = component->publishedData();
            payload["revision"] = component->dataRevision();
            nlohmann::json events = nlohmann::json::array();
            for (const auto& queued : component->drainEventsToPage()) {
                events.push_back({ { "name", queued.first }, { "data", queued.second } });
            }
            payload["events"] = events;
            const std::string dump = payload.dump();
            sink(ctx, dump.data(), static_cast<int>(dump.size()));
            return true;
        } catch (...) {
            return false;
        }
    }
    //=============================================================================
    // A web uicontrol was interacted with: write the new state onto the graphics
    // object and run its callback, exactly as the Qt widget signal would.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiUIControlAction(int64_t handle, double value, const char* text)
    {
        Nelson::GraphicsObject* object
            = Nelson::findGraphicsObject(static_cast<Nelson::int64>(handle), false);
        const std::string actionText = text != nullptr ? std::string(text) : std::string();
        // the user scrolls a scrollable container: text is {"scroll":[x,y]}
        if (object != nullptr && actionText.rfind("{\"scroll\"", 0) == 0
            && object->haveProperty(GO_SCROLLABLE_VIEWPORT_LOCATION_PROPERTY_NAME_STR)) {
            nlohmann::json action = nlohmann::json::parse(actionText, nullptr, false);
            if (action.is_object() && action["scroll"].is_array() && action["scroll"].size() == 2
                && action["scroll"][0].is_number() && action["scroll"][1].is_number()) {
                auto* location = dynamic_cast<Nelson::GOVectorProperty*>(
                    object->findProperty(GO_SCROLLABLE_VIEWPORT_LOCATION_PROPERTY_NAME_STR, false));
                if (location != nullptr) {
                    location->data(
                        { action["scroll"][0].get<double>(), action["scroll"][1].get<double>() });
                    if (auto* mode = object->findProperty(
                            GO_SCROLLABLE_VIEWPORT_LOCATION_MODE_PROPERTY_NAME_STR, false)) {
                        mode->set(Nelson::ArrayOf::characterArray(GO_PROPERTY_VALUE_MANUAL_STR));
                    }
                }
            }
            return true;
        }
        // the engine has the last word: an object turned off or inactive since the page drew
        // it takes no action; a press still reaches its ButtonDownFcn
        if (object != nullptr && actionText.rfind("{\"buttonDown\"", 0) != 0
            && !enabledForUser(object)) {
            return false;
        }
        if (auto* control = dynamic_cast<Nelson::GOUIControl*>(object)) {
            // a press on the control: text is {"buttonDown":true}, value the button
            if (actionText.rfind("{\"buttonDown\"", 0) == 0) {
                return control->webButtonDown(static_cast<int>(value));
            }
            control->applyWebAction(value, actionText);
            return true;
        }
        if (auto* component = dynamic_cast<Nelson::GOUIComponent*>(object)) {
            return component->applyWebAction(value, actionText);
        }
        if (auto* tool = dynamic_cast<Nelson::GOUIToolButton*>(object)) {
            tool->onUserClick();
            return true;
        }
        if (auto* button = dynamic_cast<Nelson::GOToolbarButton*>(object)) {
            // the window ran the mode of the button: only the selection of its toolbar
            if (actionText == "{\"selection\":true}") {
                button->onUserSelect();
            } else {
                button->onUserClick();
            }
            return true;
        }
        // the export dropdown opened from the window
        if (dynamic_cast<Nelson::GOToolbarDropdown*>(object) != nullptr) {
            auto* toolbar = dynamic_cast<Nelson::GOAxesToolbar*>(Nelson::findGraphicsObject(
                object->findGoProperty(GO_PARENT_PROPERTY_NAME_STR), false));
            if (toolbar != nullptr) {
                const Nelson::int64 axis = toolbar->findGoProperty(GO_PARENT_PROPERTY_NAME_STR);
                toolbar->onUserSelect(Nelson::findGraphicsObjectHandle(object),
                    Nelson::isDeletedGraphicsObject(axis) ? Nelson::GOGObjectsProperty().get()
                                                          : Nelson::graphicsObjectHandle(axis));
            }
            return true;
        }
        // a uicontextmenu opens: text is the handle of the object it was opened on
        if (auto* contextMenu = dynamic_cast<Nelson::GOContextMenu*>(object)) {
            auto* callback = dynamic_cast<Nelson::GOCallbackProperty*>(
                contextMenu->findProperty(GO_CONTEXT_MENU_OPENING_FCN_PROPERTY_NAME_STR, false));
            if (callback == nullptr || callback->get().isEmpty()) {
                return true;
            }
            Nelson::int64 contextHandle = -1;
            try {
                contextHandle = actionText.empty() ? -1 : std::stoll(actionText);
            } catch (...) {
                contextHandle = -1;
            }
            Nelson::ArrayOf contextObject
                = contextHandle >= 0 && !Nelson::isDeletedGraphicsObject(contextHandle)
                ? Nelson::graphicsObjectHandle(contextHandle)
                : Nelson::GOGObjectsProperty().get();
            Nelson::ArrayOfVector fieldValues;
            fieldValues.push_back(contextObject);
            callback->pushEvent(contextMenu, L"ContextMenuOpeningData", L"ContextMenuOpening",
                { L"ContextObject" }, fieldValues);
            return true;
        }
        // uimenu / uicontextmenu items: enqueue MenuSelectedFcn like the Qt QAction
        // trigger does (executeMenuCallback in GOMenuQt).
        if (auto* menu = dynamic_cast<Nelson::GOMenu*>(object)) {
            auto* callback = dynamic_cast<Nelson::GOCallbackProperty*>(
                menu->findProperty(GO_MENU_SELECTED_FCN_PROPERTY_NAME_STR, false));
            if (callback != nullptr && !callback->get().isEmpty()) {
                Nelson::setCurrentObject(Nelson::findGraphicsObjectHandle(menu));
                callback->pushEvent(menu, L"ActionData", L"Action");
            }
            return true;
        }
        return false;
    }
    //=============================================================================
}
//=============================================================================
// Replaces each long run of consecutive strokes of one look by a single "segments"
// primitive. Returns the list to send: the source itself when nothing was merged.
static const std::vector<Nelson::WebDrawPrimitive>&
batchLineRuns(const std::vector<Nelson::WebDrawPrimitive>& primitives,
    std::vector<Nelson::WebDrawPrimitive>& batched)
{
    if (primitives.size() < WEB_LINE_BATCH_MIN_RUN) {
        return primitives;
    }
    bool merged = false;
    size_t index = 0;
    while (index < primitives.size()) {
        const Nelson::WebDrawPrimitive& head = primitives[index];
        size_t end = index + 1;
        // Strokes that are not opaque darken where they cross: those stay apart.
        if (singleStroke(head) && opaqueColor(head.color)) {
            while (end < primitives.size() && sameStroke(head, primitives[end])) {
                ++end;
            }
        }
        if (end - index < WEB_LINE_BATCH_MIN_RUN) {
            if (merged) {
                batched.insert(batched.end(), primitives.begin() + index, primitives.begin() + end);
            }
            index = end;
            continue;
        }
        if (!merged) {
            merged = true;
            batched.reserve(primitives.size());
            batched.assign(primitives.begin(), primitives.begin() + index);
        }
        Nelson::WebDrawPrimitive run = head;
        run.kind = "segments";
        run.points.clear();
        run.points.reserve(2 * (end - index));
        run.pointDepths.clear();
        for (size_t k = index; k < end; ++k) {
            const Nelson::WebDrawPrimitive& line = primitives[k];
            if (line.kind == "line") {
                run.points.emplace_back(line.x1, line.y1);
                run.points.emplace_back(line.x2, line.y2);
            } else {
                run.points.insert(run.points.end(), line.points.begin(), line.points.end());
            }
            run.pointDepths.insert(
                run.pointDepths.end(), line.pointDepths.begin(), line.pointDepths.end());
        }
        batched.push_back(std::move(run));
        index = end;
    }
    return merged ? batched : primitives;
}
//=============================================================================
// One straight stroke: a line, or a polyline of two points.
static bool
singleStroke(const Nelson::WebDrawPrimitive& primitive)
{
    return primitive.kind == "line"
        || (primitive.kind == "polyline" && primitive.points.size() == 2);
}
//=============================================================================
static bool
sameStroke(const Nelson::WebDrawPrimitive& a, const Nelson::WebDrawPrimitive& b)
{
    return singleStroke(b) && a.color == b.color && a.width == b.width && a.dash == b.dash
        && a.tag.axes == b.tag.axes && a.tag.part == b.tag.part && a.tag.scene == b.tag.scene
        && a.pointDepths.size() == b.pointDepths.size();
}
//=============================================================================
static bool
opaqueColor(const std::string& color)
{
    const size_t comma = color.rfind(',');
    return comma != std::string::npos && std::atof(color.c_str() + comma + 1) >= 1.0;
}
//=============================================================================
bool
enabledForUser(Nelson::GraphicsObject* object)
{
    return !object->haveProperty(GO_ENABLE_PROPERTY_NAME_STR)
        || object->stringCheck(GO_ENABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
// Pointer as its name, or for 'custom' {name, size, data, hotSpot}: data has a character per
// pixel, row by row ('1' black, '2' white, '0' transparent), hotSpot is [row column]
nlohmann::json
figurePointerJson(Nelson::GraphicsObject* figure)
{
    const std::string name
        = Nelson::wstring_to_utf8(figure->findStringProperty(GO_POINTER_PROPERTY_NAME_STR));
    if (name.empty() || name == "arrow") {
        return nullptr;
    }
    if (name != "custom") {
        return name;
    }
    Nelson::ArrayOf cdata = figure->findArrayOfProperty(GO_POINTER_SHAPE_C_DATA_PROPERTY_NAME_STR);
    const size_t size = static_cast<size_t>(cdata.rows());
    if (size == 0 || static_cast<size_t>(cdata.columns()) != size) {
        return name;
    }
    cdata.promoteType(Nelson::NLS_DOUBLE);
    const double* values = static_cast<const double*>(cdata.dataPointer());
    std::string data(size * size, '0');
    for (size_t row = 0; row < size; ++row) {
        for (size_t column = 0; column < size; ++column) {
            const double v = values[row + column * size];
            data[row * size + column] = v == 1 ? '1' : (v == 2 ? '2' : '0');
        }
    }
    std::vector<double> hotSpot
        = figure->findVectorDoubleProperty(GO_POINTER_SHAPE_HOT_SPOT_PROPERTY_NAME_STR);
    if (hotSpot.size() != 2) {
        hotSpot = { 1, 1 };
    }
    return { { "name", name }, { "size", size }, { "data", data }, { "hotSpot", hotSpot } };
}
//=============================================================================
// ValueChangingFcn is set: the page sends the live value while the user drags or types
bool
wantsLiveValue(Nelson::GraphicsObject* object)
{
    auto* changing = dynamic_cast<Nelson::GOCallbackProperty*>(
        object->findProperty(GO_VALUE_CHANGING_FCN_PROPERTY_NAME_STR, false));
    return changing != nullptr && !changing->get().isEmpty();
}
//=============================================================================
// a field shown but not editable
bool
readOnlyField(Nelson::GraphicsObject* object)
{
    const std::wstring type = object->getType();
    return (type == GO_PROPERTY_VALUE_UIEDITFIELD_STR
               || type == GO_PROPERTY_VALUE_UINUMERICEDITFIELD_STR
               || type == GO_PROPERTY_VALUE_UISPINNER_STR
               || type == GO_PROPERTY_VALUE_UITEXTAREA_STR)
        && !object->stringCheck(GO_EDITABLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
// what the bridge adds to each control (live value, read only, context menu)
uint64_t
controlFlagsSignature(const std::vector<Nelson::WebUIControl>& controls)
{
    uint64_t hash = 0;
    for (const Nelson::WebUIControl& control : controls) {
        Nelson::GraphicsObject* object
            = Nelson::findGraphicsObject(static_cast<Nelson::int64>(control.handle), false);
        if (object == nullptr) {
            continue;
        }
        uint64_t flags = (wantsLiveValue(object) ? 1u : 0u) | (readOnlyField(object) ? 2u : 0u);
        auto* contextProperty = dynamic_cast<Nelson::GOGObjectsProperty*>(
            object->findProperty(GO_CONTEXT_MENU_PROPERTY_NAME_STR, false));
        if (contextProperty != nullptr && !contextProperty->data().empty()) {
            flags |= static_cast<uint64_t>(contextProperty->data()[0]) << 2;
        }
        hash = (hash ^ (flags + static_cast<uint64_t>(control.handle))) * 1099511628211ULL;
    }
    return hash;
}
//=============================================================================
static const FigureMenuBar&
figureMenuBar(int64_t handle, Nelson::GOFigure* figure)
{
    static std::unordered_map<int64_t, FigureMenuBar> menuBars;
    const uint64_t revision = Nelson::GOMenu::revision();
    const bool defaultsWanted
        = figure->stringCheck(GO_MENU_BAR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FIGURE_STR);
    auto found = menuBars.find(handle);
    if (found != menuBars.end() && found->second.revision == revision
        && found->second.defaultsWanted == defaultsWanted) {
        return found->second;
    }
    FigureMenuBar& bar = menuBars[handle];
    bar.revision = revision;
    bar.defaultsWanted = defaultsWanted;
    bar.menus = buildMenuChildren(figure);
    bar.defaultMenuTree = defaultsWanted ? buildMenuChildren(figure, true) : nlohmann::json();
    bar.signature = bar.menus.empty() && bar.defaultMenuTree.empty()
        ? 0
        : static_cast<uint64_t>(
              std::hash<std::string> {}(bar.menus.dump() + bar.defaultMenuTree.dump()));
    return bar;
}
//=============================================================================
