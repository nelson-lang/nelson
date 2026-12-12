//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#if _MSC_VER
#pragma warning(disable : 4251 4275)
#endif
//=============================================================================
#include <array>
#include <cstdint>
#include <memory>
#include <string>
#include <vector>
#include "RenderInterface.hpp"
#include "nlsRenderWeb_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Records the figure as a flat list of 2D draw primitives that the web frontend
// replays on a canvas. It uses the same orthographic projection as
// RenderQt/RenderOpenGL. The list is Qt-free and JSON-serializable; text metrics
// come from the font_metrics module.
//=============================================================================
// Axes part being drawn on this thread; every new primitive takes it.
struct WebPrimitiveTag
{
    int64_t axes = 0;
    int part = 0;
    // GPU meshes and grids recorded before the primitive: its place in the drawing order.
    int scene = 0;
};
NLSRENDERWEB_IMPEXP WebPrimitiveTag&
currentWebPrimitiveTag();
//=============================================================================
struct WebDrawPrimitive
{
    std::string kind; // "rect" | "line" | "segments" | "polyline" | "polygon" | "text"
    WebPrimitiveTag tag = currentWebPrimitiveTag();
    // Clip-space depth of each point of a 3-D axes child, so a reader can project the
    // primitive again under another view. Empty when it is not known.
    std::vector<float> pointDepths;
    // A text of a 3-D axes: the pixel and depth of the point it is attached to.
    bool hasAnchor = false;
    double anchorX = 0, anchorY = 0, anchorDepth = 0;
    double x = 0, y = 0, w = 0, h = 0;
    double x1 = 0, y1 = 0, x2 = 0, y2 = 0;
    std::vector<std::pair<double, double>> points;
    std::string color;
    std::string stroke; // polygon outline (surface mesh); empty = no outline
    std::vector<double> dash; // dash pattern in pixels; empty = solid
    double width = 1.0;
    std::string text;
    std::string image; // "data:image/png;base64,..." for kind == "image"
    std::vector<unsigned char> imageRgba; // tightly packed RGBA8 for browser animation frames
    int imageWidth = 0;
    int imageHeight = 0;
    // The web animation transport can send a raster payload once, then reference
    // it by this stable content token. Plain display lists keep imagePayload true.
    std::string imageToken;
    bool imagePayload = true;
    std::string align = "left";
    double rotation = 0.0; // degrees, counter-clockwise (e.g. ylabel)
    double size = 12.0;
    // Text font: CSS generic family + style, so every consumer (browser canvas,
    // SVG, PDF) renders with the font the figure asked for.
    std::string fontFamily = "sans-serif"; // "sans-serif" | "serif" | "monospace"
    bool fontBold = false;
    bool fontItalic = false;
    double depth = 0.0; // mean clip-space z, for painter-ordering polygons
    // A stroke that outlines an opaque 3D solid (a histogram2 bar edge), tagged
    // while drawing inside a surface group. flush3d sorts it by its true depth
    // with no camera-ward bias, so it is hidden by any nearer opaque face.
    bool solidEdge = false;
    // kind == "points": a batch of markers of one shape, in screen pixels.
    // pointColors is the per-point fill and pointEdgeColors the per-point outline
    // (empty = none); a marker may have one, the other, or both. pointShape is a
    // RenderInterface::SymbolType.
    int pointShape = 0;
    std::vector<float> pointCenters; // 2N interleaved: x0,y0,x1,y1,...
    std::vector<float> pointRadii; // N marker half-sizes (outer radius)
    std::vector<uint8_t> pointColors; // 4N packed RGBA fill (empty = no fill)
    std::vector<uint8_t> pointEdgeColors; // 4N packed RGBA outline (empty = no outline)
    double pointEdgeWidth = 1.0; // outline stroke width in pixels
    // kind == "rects": a batch of axis-aligned rectangles (bar / histogram bars)
    // in screen pixels, 4 floats per rect. They share one fill (`color`) and one
    // outline (`stroke`, width `width`).
    std::vector<float> rectXYWH; // 4N: x0,y0,w0,h0,x1,y1,w1,h1,...
};
//=============================================================================
struct WebGlMesh
{
    std::vector<float> positions;
    std::vector<float> vertexColors;
    std::vector<uint32_t> triangleIndices;
    std::vector<uint32_t> lineIndices;
    size_t positionsLength = 0;
    size_t vertexColorsLength = 0;
    size_t triangleIndicesLength = 0;
    size_t lineIndicesLength = 0;
    std::array<double, 16> model {};
    std::array<double, 16> projection {};
    std::array<double, 4> viewport {};
    std::array<float, 4> lineColor { 0, 0, 0, 1 };
    double lineWidth = 1.0;
    bool drawFaces = false;
    // A line-only mesh whose edges carry per-vertex colors (colormap wireframe):
    // vertexColors are filled and the replayer strokes a per-segment gradient
    // instead of the uniform lineColor.
    bool lineVertexColors = false;
    // Dash pattern of the lines in pixels; empty when solid.
    std::vector<double> lineDash;
    // Axes box the mesh is cut to by the GPU, in mapped coordinates.
    bool clipEnabled = false;
    std::array<double, 6> clip {};
    uint64_t revision = 0;
    // positions are relative to this data point, kept in double for float32 precision
    std::array<double, 3> origin {};
};
//=============================================================================
// One array of a surface grid: float32, row-major, relative to `offset`.
struct WebSurfaceChannel
{
    uint64_t revision = 0;
    int width = 0;
    int height = 0;
    double offset = 0.0;
    std::shared_ptr<const std::vector<float>> values;
};
//=============================================================================
// Ticks of one axis direction, with the metrics the labels are placed from.
struct WebAxesRuler
{
    std::vector<double> ticks;
    std::vector<double> minorTicks;
    std::vector<std::string> labels;
    std::vector<double> labelWidths;
    std::vector<double> labelHeights;
    std::string color;
    bool grid = false;
    bool minorGrid = false;
    bool minorTick = false;
    bool hasLabel = false;
    double labelRotation = 0.0;
    // Axis label drawn as one plain line: its height and descent, and its anchoring.
    bool labelPlain = false;
    double labelHeight = 0.0;
    double labelAscent = 0.0;
    double labelDescent = 0.0;
    int labelHorizontalAlignment = 1;
    bool labelHorizontalAuto = true;
};
//=============================================================================
// What an axes draws around its data, in the units the page draws with.
struct WebAxesDecorations
{
    std::string background; // empty = none
    WebAxesRuler rulers[3];
    bool xAxisAtBottom = true;
    bool yAxisAtLeft = true;
    bool box = false;
    bool boxFull = false;
    double lineWidth = 1.0;
    std::string gridColor;
    std::string minorGridColor;
    double gridLineWidth = 1.0;
    double minorGridLineWidth = 1.0;
    std::vector<double> gridDash;
    std::vector<double> minorGridDash;
    std::array<double, 2> tickLength { 0.01, 0.025 };
    int tickDirection = 0;
    std::string fontFamily;
    double fontSize = 12.0;
    bool fontBold = false;
    bool fontItalic = false;
    double fontAscent = 0.0;
    double fontDescent = 0.0;
    std::array<double, 4> outerPosition { 0.0, 0.0, 1.0, 1.0 };
};
//=============================================================================
// The camera of one axes as painted, with the transform it led to.
struct WebAxesCamera
{
    RenderAxesCamera state;
    bool hasDecorations = false;
    WebAxesDecorations decorations;
    double offsetTop = 0.0;
    std::array<double, 16> model {};
    std::array<double, 16> projection {};
    std::array<double, 4> viewport {};
    // Size of the frame the axes was drawn in, and where that frame sits on the surface.
    double frameWidth = 0.0;
    double frameHeight = 0.0;
    double offsetX = 0.0;
    double offsetBottom = 0.0;
    // First mesh and first grid drawn under this camera.
    size_t meshMark = 0;
    size_t gridMark = 0;
};
//=============================================================================
// A surface the page draws from its vertex grid instead of a prebuilt mesh.
struct WebSurfaceGrid
{
    int64_t handle = 0;
    int rows = 0;
    int cols = 0;
    std::array<double, 16> model {};
    std::array<double, 16> projection {};
    std::array<double, 4> viewport {};
    std::array<double, 3> origin {};
    WebSurfaceChannel x;
    WebSurfaceChannel y;
    WebSurfaceChannel z;
    WebSurfaceChannel color;
    bool colorIsZ = false;
    bool directMapping = false;
    bool colorIsFloat = true;
    std::array<double, 2> clim { 0.0, 1.0 };
    uint64_t colormapRevision = 0;
    std::shared_ptr<const std::vector<uint8_t>> colormap;
    // ColorMode and LightingMode values of the faces and of the edges.
    int faceMode = 0;
    int edgeMode = 0;
    std::array<float, 4> faceColor { 1, 1, 1, 1 };
    std::array<float, 4> edgeColor { 0, 0, 0, 1 };
    int meshStyle = 0;
    double lineWidth = 1.0;
    // Dash pattern of the edges in pixels; empty when solid.
    std::vector<double> edgeDash;
    // Image stretched over the faces, as tightly packed RGBA8 rows; null when there is none.
    uint64_t textureRevision = 0;
    int textureWidth = 0;
    int textureHeight = 0;
    std::shared_ptr<const std::vector<uint8_t>> texture;
    int faceLighting = 0;
    int edgeLighting = 0;
    RenderLightingScene lighting;
    RenderLightingMaterial material;
    RenderClipBox clip;
};
//=============================================================================
// Model matrix of a mesh whose positions are relative to origin.
inline void
translateWebGlModel(std::array<double, 16>& model, const std::array<double, 3>& origin)
{
    for (int r = 0; r < 4; ++r) {
        model[12 + r] += model[r] * origin[0] + model[4 + r] * origin[1] + model[8 + r] * origin[2];
    }
}
//=============================================================================
// A tick/axis label anchored in 3D data (mapped) space, captured so the offline
// replayer can reproject it under the shared camera instead of pinning it in 2D.
struct WebAxes3dLabel
{
    std::string text;
    std::array<double, 3> pos {};
    std::string color;
    double size = 11.0;
    std::string align = "center";
    std::string baseline = "middle";
    double rotation = 0.0;
    // set as math: the JSON of the block the scene draws in place of the text, else empty
    std::string math;
};
//=============================================================================
// The 3D decorations of a rotatable axes, captured in mapped data coordinates
// plus the axes base transform, so a self-contained scene can rotate the whole
// box/grid/labels together with the surface (scene v2). Mirrors the replayer's
// axes3d entry.
struct WebAxes3d
{
    long long handle = 0;
    std::array<double, 16> model {};
    std::array<double, 16> projection {};
    std::array<double, 4> viewport {};
    std::array<double, 3> boxCentre {};
    std::vector<double> boxSegments; // flat xyz pairs (6 per segment)
    std::string boxColor;
    std::vector<double> gridSegments;
    std::string gridColor;
    std::vector<WebAxes3dLabel> labels;
};
//=============================================================================
// A uicontrol as the web frontend builds it: a real HTML control, not a snapshot
// of the Qt widget.
struct WebUIControl
{
    long long handle = 0;
    std::string style; // pushbutton, togglebutton, checkbox, radiobutton, edit,
                       // text, slider, popupmenu, listbox
    std::string text;
    std::vector<std::string> items; // popupmenu / listbox entries
    std::string tooltip;
    std::string background;
    std::string foreground;
    std::string units;
    double x = 0, y = 0, w = 0, h = 0; // screen pixels, top-left origin
    double value = 0, minimum = 0, maximum = 1;
    double fontSize = 12.0; // pixels
    std::string fontFamily; // CSS font-family list, empty keeps the page font
    bool bold = false;
    bool italic = false;
    bool enabled = true;
    // Enable == 'inactive': the control renders normally (not greyed) but does
    // not react to user input, while ButtonDownFcn still fires. When true,
    // enabled is also true so the widget keeps its normal appearance.
    bool inactive = false;
    // pushbutton / togglebutton label placement
    std::string horizontalAlignment = "center"; // left, center, right
    std::string verticalAlignment = "center"; // top, center, bottom
    std::string extraJson; // rich payload (uitable/uitree) as a JSON object
    // True-color icon (uibutton Icon given as an RGB(A) matrix): tightly packed RGBA8,
    // row-major, iconWidth * iconHeight pixels. Empty when there is no raster icon.
    std::vector<unsigned char> iconRgba;
    int iconWidth = 0;
    int iconHeight = 0;
    // What the viewport of a scrollable container cuts off the control: top, right,
    // bottom and left, in pixels like w and h. Empty when the control is whole.
    std::vector<double> clipInset;
};
//=============================================================================
class NLSRENDERWEB_IMPEXP RenderWeb : public RenderInterface
{
public:
    // With `encodeImagePngPayloads` off, images stay raw pixels for a page that reads them so.
    RenderWeb(
        double x1, double y1, double width, double height, bool encodeImagePngPayloads = true);
    ~RenderWeb() override;

    // Emits any buffered 3D primitives (depth-sorted). Called automatically
    // before direct draw; call once after painting to flush the tail.
    void
    flush3d();

    // RenderInterface hook: flush the deferred queue so later primitives draw on top.
    void
    flushDeferred() override
    {
        flush3d();
    }

    const std::vector<WebUIControl>&
    controls() const
    {
        return m_controls;
    }
    void
    addControl(const WebUIControl& control)
    {
        m_controls.push_back(control);
    }
    // Area the controls described next are cut to: {x, y, w, h}, bottom-left origin, in
    // figure pixels. A nested area is cut to the enclosing one; pop restores it.
    void
    pushControlClip(const std::vector<double>& area);
    void
    popControlClip();
    // The current area, empty when nothing cuts the controls.
    const std::vector<double>&
    controlClip() const;

    const std::vector<WebDrawPrimitive>&
    primitives() const
    {
        return m_prims;
    }
    const std::vector<WebGlMesh>&
    webglMeshes() const
    {
        return m_webglMeshes;
    }
    const std::vector<WebSurfaceGrid>&
    surfaceGrids() const
    {
        return m_surfaceGrids;
    }
    const std::vector<WebAxesCamera>&
    axesCameras() const
    {
        return m_axesCameras;
    }
    // Scene v2 axes3d capture: turned on for a standalone export so each 3D axes
    // records its base transform and decoration geometry (box/grid/labels) in
    // mapped data coordinates, and those 2D decoration primitives are suppressed.
    void
    beginAxes3dCapture()
    {
        m_axes3dCapture = true;
    }
    bool
    axes3dCaptureActive() const override
    {
        return m_axes3dCapture;
    }
    const std::vector<WebAxes3d>&
    axes3dEntries() const
    {
        return m_axes3d;
    }
    void
    axes3dBeginAxes(long long handle, const double boxCentre[3]) override;
    void
    axes3dSetCategory(int category) override
    {
        m_axes3dCategory = category;
    }
    void
    axes3dAddLabel(const std::wstring& text, double x, double y, double z,
        const std::vector<double>& color, double fontSize, double rotation,
        const std::string& align, const std::string& baseline) override;
    void
    axes3dAddMathLabel(const std::string& mathJson, const std::wstring& text, double x, double y,
        double z, const std::vector<double>& color, double fontSize, double rotation,
        const std::string& align, const std::string& baseline) override;
    bool
    axes3dAddMarkers(const std::vector<double>& xyz, const std::vector<double>& radii,
        const std::vector<double>& rgba) override;
    // Force every raw image primitive to carry its pixel payload, bypassing the
    // cross-render dedup cache. The dedup assumes a client that kept the pixels of
    // an earlier frame, which only holds for the streaming animation path. A
    // stateless display-list fetch (figure.getDisplayList) may come from a fresh
    // page, so it must ship the pixels every time.
    void
    setAlwaysIncludeRawImagePayload(bool enabled)
    {
        m_alwaysIncludeRawImagePayload = enabled;
    }
    // A live page draws the controls as HTML elements over its canvas: a container then
    // leaves the chrome those elements already show (the tab bar) out of the display list.
    // A capture has no such page and gets everything drawn.
    void
    setLiveControls(bool enabled)
    {
        m_liveControls = enabled;
    }
    bool
    hasLiveControls() const
    {
        return m_liveControls;
    }
    // A vector export keeps the patches of flat axes as polygons: only the geometry of
    // axes with depth is left to the GPU scene.
    void
    setFlatPatchesAsPolygons(bool enabled)
    {
        m_flatPatchPolygons = enabled;
    }
    // A screen frame thins dense solid curves to what a pixel column can show.
    // A vector export leaves this off and keeps every point.
    void
    setScreenLineDecimation(bool enabled)
    {
        m_decimateLines = enabled;
    }
    uint64_t
    displaySignature(bool includeImagePayload = true) const;
    uint64_t
    layoutSignature() const;
    void
    currentWebGlTransform(WebGlMesh& mesh) const;
    // GPU projection: near/far pushed out a hair so geometry on a Z limit is kept
    void
    copyWebGlProjection(std::array<double, 16>& projection) const;
    // The viewport GPU geometry draws in: the axes box, or the frame when it may overflow.
    void
    copyWebGlViewport(std::array<double, 4>& viewport) const;
    // Records one mesh; the primitives that follow then know it was drawn before them.
    void
    addWebGlMesh(WebGlMesh&& mesh);
    void
    noteSceneGeometry();
    const double*
    bounds() const
    {
        return m_bounds;
    }
    // True once a 3D surface has been drawn (the figure is rotatable). The surface
    // is already baked into primitives(), so no raw 3D geometry leaves the engine.
    bool
    hasScene3d() const
    {
        return m_has3d;
    }
    double
    canvasWidth() const
    {
        return m_width;
    }
    double
    canvasHeight() const
    {
        return m_height;
    }

    std::wstring
    getRenderName() override
    {
        return L"Web";
    }
    bool
    getGraphicsSmoothing() override
    {
        return m_smoothing;
    }
    void
    setGraphicsSmoothing(bool on) override
    {
        m_smoothing = on;
    }
    void
    debug() override
    {
    }
    double
    width() override
    {
        return m_width;
    }
    double
    height() override
    {
        return m_height;
    }
    void clear(std::vector<double>) override;
    bool
    pushRegion(double x, double y, double width, double height) override;
    bool
    pushOffsetRegion(double x, double y, double width, double height) override;
    void
    popRegion() override;
    bool
    regionInFrame(double& x, double& y, double visible[4]) const override;

    void
    toPixels(double x, double y, double z, int& a, int& b) override;
    void
    toPixels(double x, double y, double z, double& a, double& b) override;
    void
    toPixels(double x, double y, double z, double& a, double& b, bool& clipped) override;
    void
    toPixels(double x, double y, double z, double& a, double& b, double& c, bool& clipped) override;
    void
    lookAt(double px, double py, double pz, double tx, double ty, double tz, double ux, double uy,
        double uz) override;
    void
    scale(double sx, double sy, double sz) override;
    void
    mapPoint(double x, double y, double z, double& a, double& b, double& c) override;
    void
    project(double xmin, double xmax, double ymin, double ymax, double zmin, double zmax) override;
    void
    projectPerspective(
        double left, double right, double bottom, double top, double znear, double zfar) override;
    void
    viewport(double x0, double y0, double width, double height) override;
    double
    screenPixelRatio() const override;
    // Screen pixels per figure pixel of the display the scene is drawn for.
    void
    setScreenPixelRatio(double ratio);
    void
    clipToEntireFrame() override;
    void
    getModelviewMatrix(std::vector<double>& model) override;

    void color(std::vector<double>) override;
    void
    setLineStyle(const std::wstring& style) override;
    void
    lineWidth(double n) override;
    double
    pointsToPixels(double points) override;

    void
    quad(double x1, double y1, double z1, double x2, double y2, double z2, double x3, double y3,
        double z3, double x4, double y4, double z4) override;
    void
    quadline(double x1, double y1, double z1, double x2, double y2, double z2, double x3, double y3,
        double z3, double x4, double y4, double z4) override;
    void
    tri(double x1, double y1, double z1, double x2, double y2, double z2, double x3, double y3,
        double z3) override;
    bool
    polygonFill(const std::vector<std::vector<double>>& points,
        const std::vector<double>& faceColor) override;
    void
    triLine(double x1, double y1, double z1, double x2, double y2, double z2, double x3, double y3,
        double z3) override;
    void
    line(double x1, double y1, double z1, double x2, double y2, double z2) override;
    void
    line(double x1, double y1, double x2, double y2) override;
    void
    lineSegments3D(const std::vector<double>& xyz) override;
    void
    lineSegments2D(const std::vector<double>& xy) override;
    void
    lineSeries(std::vector<double> xs, std::vector<double> ys, std::vector<double> zs) override;
    void
    setupDirectDraw() override;
    void
    releaseDirectDraw() override;
    void
    beginSurfaceGroup() override;
    void
    endSurfaceGroup() override;
    void
    putText(double x, double y, std::wstring txt, std::vector<double> color, AlignmentFlag xflag,
        AlignmentFlag yflag, const FontSpec& fnt, double rotation) override;
    void
    measureText(std::wstring txt, const FontSpec& fnt, AlignmentFlag xflag, AlignmentFlag yflag,
        int& width, int& height, int& xoffset, int& yoffset) override;
    void
    depth(bool) override
    {
    }
    void
    rect(double x1, double y1, double x2, double y2) override;
    void
    rectFill(double x1, double y1, double x2, double y2) override;
    void
    circle(double x1, double y1, double radius) override;
    void
    circleFill(double x1, double y1, double radius) override;
    bool
    pointMarkers(const std::vector<double>& xs, const std::vector<double>& ys,
        const std::vector<double>& markerSizes, const std::vector<double>& rgbaColors) override;
    bool
    markerBatch(int shape, const std::vector<double>& xs, const std::vector<double>& ys,
        const std::vector<double>& markerSizes, const std::vector<double>& faceRgba,
        const std::vector<double>& edgeRgba, double edgeWidth,
        const std::vector<double>& depths = {}) override;
    bool
    rectBatch(const std::vector<double>& corners, const std::vector<double>& faceColor,
        const std::vector<double>& edgeColor, double edgeWidth) override;
    void
    drawPieSlice(double cx, double cy, double outerR, double innerR, double startAngle,
        double spanAngle, const std::vector<double>& faceColor,
        const std::vector<double>& edgeColor, double lineWidth) override;
    void
    drawImage(int x1, int y1, const RGBAImageView& pic) override;
    void
    drawImage(double x1, double y1, double x2, double y2, const RGBAImageView& pic) override;
    void
    drawImage(const std::vector<double>& xp, const std::vector<double>& yp,
        const std::vector<double>& xLim, const std::vector<double>& yLim, bool xFlip, bool yFlip,
        const RGBAImageView& pic) override;
    void
    quadStrips(const std::vector<std::vector<coloredPoint>>& faces, bool flatfaces,
        const std::vector<std::vector<coloredPoint>>& edges, bool flatedges, meshStyle meshstyle,
        double lineWidth, const std::wstring& lineStyle,
        enum LightingMode::LightingMode faceLighting, enum LightingMode::LightingMode edgeLighting,
        uint64_t geometryToken = 0) override;
    bool
    surfaceGrid(const RenderSurfaceGrid& grid) override;
    void
    axesCamera(const RenderAxesCamera& camera) override;
    void
    axesDecorations(const RenderAxesDecorations& decorations) override;
    void
    axesPart(int64_t handle, RenderAxesPart part) override;
    void
    drawPatch(const FaceList& faces, const PatchRenderOptions& options) override;
    void
    setLightingScene(const RenderLightingScene& scene) override;
    void
    setLightingMaterial(const RenderLightingMaterial& material) override;
    void
    setDataClipBox(const RenderClipBox& box) override;
    void
    clearDataClipBox() override;
    double
    flatDataClipMargin() const override
    {
        return m_flatDataClipMargin;
    }
    // A frame for a live page keeps flat data this part of a span past the axes limits.
    void
    setFlatDataClipMargin(double margin)
    {
        m_flatDataClipMargin = margin;
    }
    void
    setClipBox(double x0, double y0, double width, double height) override;
    void
    clearClipBox() override;
    void
    beginTopLayer() override;
    void
    pushModelMatrix(const double* matrix16ColumnMajor) override;
    void
    popModelMatrix() override;

private:
    double model[16];
    double proj[16];
    double viewp[4];
    double save_model[16];
    double save_proj[16];
    double save_viewp[4];
    // Tag of the paint this renderer was made in, given back when it goes.
    WebPrimitiveTag m_enclosingTag;
    double m_x1, m_y1, m_width, m_height;
    // A region paints into the display list as if it were the whole surface;
    // popRegion then shifts everything emitted since the mark onto the
    // sub-rectangle. Innermost region last.
    struct SavedRegion
    {
        size_t primitiveMark, meshMark, gridMark, cameraMark;
        double x1, y1, width, height;
        double offsetX, offsetTop, offsetBottom;
        bool clipped;
    };
    std::vector<SavedRegion> m_regions;
    bool
    beginRegion(double x, double y, double width, double height, bool clipped);
    // Inside offset regions, which do not clip, the frame of the region holding them:
    // {x, y, w, h} in the top-origin pixels of the current frame. False elsewhere.
    bool
    enclosingFrame(std::vector<double>& frame) const;
    // Cuts the clip primitive `clip` to the enclosing frame, or widens it to that frame
    // when `entireFrame`: a clip replaces the one before it, so it must not reach past
    // what the enclosing region shows.
    void
    keepClipInEnclosingFrame(WebDrawPrimitive& clip, bool entireFrame) const;
    // Modelview matrices saved by pushModelMatrix for the hgtransform stack;
    // popModelMatrix restores the top.
    std::vector<std::array<double, 16>> m_modelStack;
    // Data-space clipping is suspended while a transform is active: the clip cuboid
    // is in untransformed data coordinates, so testing the raw coordinates of a
    // transformed child against it would clip in the wrong frame. Each push saves
    // the enabled flag and clears it; each pop restores it.
    std::vector<char> m_dataClipEnabledStack;
    // Depth of screen-space clip rectangles pushed by setClipBox (balanced by
    // clearClipBox), so an unmatched clearClipBox never emits a stray restore.
    int m_clipBoxDepth = 0;
    bool m_smoothing = true;
    std::string m_color = "rgba(0,0,0,1)";
    // Last color as raw components (0..1), kept so a captured 3D line mesh can set
    // its lineColor without re-parsing the CSS string.
    std::vector<double> m_colorVec { 0, 0, 0, 1 };
    std::wstring m_lineStyle = L"-";
    double m_lineWidth = 1.0;
    // Qt's dash patterns for the current style, in pixels; empty when solid.
    std::vector<double>
    dashArray() const;
    // "none" means the line must not be drawn at all.
    bool
    lineHidden() const
    {
        return m_lineStyle == L"none";
    }
    std::vector<WebDrawPrimitive> m_prims;
    std::vector<WebUIControl> m_controls;
    std::vector<std::vector<double>> m_controlClips;
    std::vector<WebGlMesh> m_webglMeshes;
    std::vector<WebSurfaceGrid> m_surfaceGrids;
    std::vector<WebAxesCamera> m_axesCameras;
    // While the children of a 3-D axes are drawn, the depth of every mapped point is
    // traced and handed to the primitive built from them.
    bool m_recordDepths = false;
    std::vector<float> m_depthTrace;
    void
    takeDepths(WebDrawPrimitive& primitive, size_t count);
    // Sends the runs of a 3-D curve (x, y, z triples, mapped) to the GPU as one line mesh.
    void
    pushLineMesh(const std::vector<std::vector<double>>& runs, const std::vector<double>& dash);
    // Gives a mesh the axes box its drawing is cut to.
    void
    setMeshClip(WebGlMesh& mesh) const;
    // Dash pattern in pixels of a line style drawn with this width.
    std::vector<double>
    dashFor(const std::wstring& style, double width) const;
    // Last point projected by toPixels: a text drawn next is attached to it.
    bool m_lastPixelSet = false;
    double m_lastPixelX = 0, m_lastPixelY = 0, m_lastPixelDepth = 0;
    // Scene v2 axes3d capture. While active, lineSegments3D for the current axes
    // category (1=box, 2=grid) is recorded into the current entry instead of being
    // projected to a 2D primitive. 0 = no capture (normal drawing).
    bool m_axes3dCapture = false;
    int m_axes3dCategory = 0;
    std::vector<WebAxes3d> m_axes3d;
    // 3D primitives are buffered with their mean depth and flushed far-to-near, as
    // RenderQt's BSP collection does: the 2D canvas has no depth buffer.
    std::vector<WebDrawPrimitive> m_pending3d;
    // Direct draw paints straight to screen pixels in call order; depth buffering
    // is suspended between setupDirectDraw() and releaseDirectDraw().
    bool m_inDirect = false;
    // Nesting depth of begin/endSurfaceGroup. Edge strokes emitted inside a group
    // are tagged solidEdge so flush3d sorts them by true depth: the camera-ward bias
    // that keeps a surface's coplanar mesh line on top of its fill would let a far
    // bar's edge show through a nearer opaque face (histogram2).
    int m_surfaceGroupDepth = 0;
    // Axes data-limit clip cuboid (mapped coordinates); applied to 3D lines and
    // polygons so plotted geometry does not spill outside the axes box.
    RenderClipBox m_dataClip;
    double m_flatDataClipMargin = 0.0;
    bool m_has3d = false;
    bool m_encodeImagePngPayloads = true;
    bool m_alwaysIncludeRawImagePayload = false;
    double m_bounds[6] = { -1, 1, -1, 1, -1, 1 };
    // Lighting state captured from the axes traversal (GOAxis::drawChildren): baked into
    // the vertex colors of meshes and polygons, and handed to the surface grids.
    RenderLightingScene m_lightingScene;
    RenderLightingMaterial m_lightingMaterial;

    void
    mapXY(double x, double y, double z, double& px, double& py);
    double
    mapXYZ(double x, double y, double z, double& px, double& py);
    std::string
    colorString(const std::vector<double>& col) const;
    void
    pushImage(const RGBAImageView& pic, double left, double top, double right, double bottom);
    bool
    tryPushWebGlPatch(const FaceList& faces, const PatchRenderOptions& options);
    bool
    tryPushWebGlSurface(const std::vector<std::vector<coloredPoint>>& faces, bool flatfaces,
        const std::vector<std::vector<coloredPoint>>& edges, meshStyle meshstyle, double lineWidth,
        const std::wstring& lineStyle, uint64_t geometryToken);
    // Emit a colormap wireframe (varying edge colors) as a de-indexed line mesh
    // carrying the edges' per-vertex colors, for the offline rotatable scene.
    bool
    pushColoredWireframeMesh(const std::vector<std::vector<coloredPoint>>& edges, double lineWidth);
    bool m_liveControls = false;
    bool m_decimateLines = false;
    // Axes with Clipping off: GPU geometry is given the whole frame to draw in.
    bool m_frameOverflow = false;
    double m_screenPixelRatio = 1.0;
    bool m_flatPatchPolygons = false;
};
//=============================================================================
// A display list recorded at the figure's logical size, lifted to a larger
// surface (export DPI, device pixel ratio) by one factor, so the layout is
// never computed on the enlarged canvas.
NLSRENDERWEB_IMPEXP std::vector<WebDrawPrimitive>
scalePrimitivesToSurface(const std::vector<WebDrawPrimitive>& primitives, double scale);
NLSRENDERWEB_IMPEXP std::vector<WebUIControl>
scaleControlsToSurface(const std::vector<WebUIControl>& controls, double scale);
//=============================================================================
// Decodes a picture (PNG, JPEG, BMP) given as base64 text to row-major RGBA8.
NLSRENDERWEB_IMPEXP bool
decodeWebImageBase64(
    const std::string& base64, std::vector<unsigned char>& rgba, int& width, int& height);
//=============================================================================
// Qt-free vector exports from a web display list.
// width/height are the internal (export DPI) resolution used for the viewBox and
// all primitive coordinates; displayScale multiplies them into the logical size
// the SVG declares, so a viewer paints the vector content at its intended
// on-screen size while keeping the higher-resolution detail. Deriving both
// declared dimensions from the same factor keeps the declared aspect ratio equal
// to the viewBox. The default 1.0 declares the internal resolution as-is.
NLSRENDERWEB_IMPEXP bool
webPrimitivesToSvgFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename, double displayScale = 1.0);
NLSRENDERWEB_IMPEXP bool
webPrimitivesToPdfFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename);
// Colors of an EPS file: as drawn, gray levels, or black lines and texts on gray fills.
enum class EpsColorMode
{
    Rgb,
    Gray,
    BlackAndWhite
};
// Encapsulated PostScript (level 3) of a display list; displayScale is the number of internal
// pixels per figure pixel, a figure pixel being 0.75 point.
NLSRENDERWEB_IMPEXP bool
webPrimitivesToEpsFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename, double displayScale, EpsColorMode colorMode);
// Enhanced metafile of a display list, drawn with the graphics device interface of Windows;
// false on the other systems.
NLSRENDERWEB_IMPEXP bool
webPrimitivesToEmfFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename, double displayScale);
//=============================================================================
} // namespace Nelson
//=============================================================================
