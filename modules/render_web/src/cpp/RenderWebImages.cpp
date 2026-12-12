//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "RenderWeb.hpp"
#include "RenderWebInternal.hpp"
#include "RenderLighting.hpp"
#include "PatchTriangulate.hpp"
#include "GOPropertyValues.hpp"
#include <algorithm>
#include <cmath>
#include <cstring>
#include <map>
#include <unordered_map>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    struct CachedWireframeGeometry
    {
        std::vector<float> positions;
        std::vector<float> vertexColors;
        std::vector<uint32_t> triangleIndices;
        std::vector<uint32_t> lineIndices;
        bool drawFaces = false;
    };
    //=============================================================================
    // Ordered by token: geometry tokens are monotonically increasing, so the
    // smallest key is always the oldest entry, which makes eviction trivial.
    using WireframeGeometryCache = std::map<uint64_t, CachedWireframeGeometry>;
    constexpr size_t MAX_WIREFRAME_GEOMETRY_CACHE_SIZE = 128;
    struct WebGlVertexKey
    {
        float x;
        float y;
        float z;
        float r;
        float g;
        float b;
        float a;

        bool
        operator==(const WebGlVertexKey& other) const
        {
            return x == other.x && y == other.y && z == other.z && r == other.r && g == other.g
                && b == other.b && a == other.a;
        }
    };
    //=============================================================================
    uint32_t
    floatBits(float value)
    {
        uint32_t bits = 0;
        std::memcpy(&bits, &value, sizeof(bits));
        return bits;
    }
    //=============================================================================
    struct WebGlVertexKeyHash
    {
        size_t
        operator()(const WebGlVertexKey& key) const
        {
            uint64_t hash = 1469598103934665603ULL;
            auto mix = [&hash](float value) {
                hash ^= static_cast<uint64_t>(floatBits(value));
                hash *= 1099511628211ULL;
            };
            mix(key.x);
            mix(key.y);
            mix(key.z);
            mix(key.r);
            mix(key.g);
            mix(key.b);
            mix(key.a);
            // Fold the high bits down: the buckets only look at the low ones, and whole
            // coordinates leave those untouched.
            hash ^= hash >> 33;
            hash *= 0xff51afd7ed558ccdULL;
            hash ^= hash >> 33;
            return static_cast<size_t>(hash);
        }
    };
    //=============================================================================
    using WebGlVertexMap = std::unordered_map<WebGlVertexKey, uint32_t, WebGlVertexKeyHash>;
    WireframeGeometryCache&
    wireframeGeometryCache()
    {
        static thread_local auto* cache = new WireframeGeometryCache;
        return *cache;
    }
    //=============================================================================
    // Evict the oldest entry on insert: an animation that regenerates its geometry
    // every frame would otherwise fill the cache with dead tokens.
    void
    storeWireframeGeometry(uint64_t geometryToken, CachedWireframeGeometry&& geometry)
    {
        WireframeGeometryCache& cache = wireframeGeometryCache();
        while (cache.size() >= MAX_WIREFRAME_GEOMETRY_CACHE_SIZE
            && cache.find(geometryToken) == cache.end()) {
            cache.erase(cache.begin());
        }
        cache.insert_or_assign(geometryToken, std::move(geometry));
    }
    //=============================================================================
    void
    updateMeshBufferLengths(WebGlMesh& mesh)
    {
        mesh.positionsLength = mesh.positions.size();
        mesh.vertexColorsLength = mesh.vertexColors.size();
        mesh.triangleIndicesLength = mesh.triangleIndices.size();
        mesh.lineIndicesLength = mesh.lineIndices.size();
    }
    //=============================================================================
    void
    updateMeshBufferLengths(WebGlMesh& mesh, const CachedWireframeGeometry& cached)
    {
        mesh.positionsLength = cached.positions.size();
        mesh.vertexColorsLength = cached.vertexColors.size();
        mesh.triangleIndicesLength = cached.triangleIndices.size();
        mesh.lineIndicesLength = cached.lineIndices.size();
    }
    //=============================================================================
    uint32_t
    appendWebGlVertex(WebGlMesh& mesh, WebGlVertexMap& vertices, bool storeColor, float x, float y,
        float z, float r, float g, float b, float a)
    {
        WebGlVertexKey key { x, y, z, r, g, b, a };
        const auto existing = vertices.find(key);
        if (existing != vertices.end()) {
            return existing->second;
        }
        const uint32_t index = static_cast<uint32_t>(mesh.positions.size() / 3);
        mesh.positions.push_back(x);
        mesh.positions.push_back(y);
        mesh.positions.push_back(z);
        if (storeColor) {
            mesh.vertexColors.push_back(r);
            mesh.vertexColors.push_back(g);
            mesh.vertexColors.push_back(b);
            mesh.vertexColors.push_back(a);
        }
        vertices.emplace(key, index);
        return index;
    }
    //=============================================================================
    std::vector<unsigned char>
    cropAndOrientRGBA(const RGBAImageView& src, int sx, int sy, int sw, int sh, bool mirrorX,
        bool mirrorY, int& outW, int& outH)
    {
        const int srcStride = src.bytesPerLine > 0 ? src.bytesPerLine : src.width * 4;
        const int x0 = std::max(0, sx);
        const int y0 = std::max(0, sy);
        const int x1 = std::min(src.width, sx + sw);
        const int y1 = std::min(src.height, sy + sh);
        outW = std::max(0, x1 - x0);
        outH = std::max(0, y1 - y0);
        std::vector<unsigned char> out(
            static_cast<size_t>(std::max(1, outW)) * static_cast<size_t>(std::max(1, outH)) * 4, 0);
        for (int r = 0; r < outH; ++r) {
            const int srcRow = mirrorY ? (outH - 1 - r) : r;
            const unsigned char* srcLine = src.pixels + static_cast<size_t>(y0 + srcRow) * srcStride
                + static_cast<size_t>(x0) * 4;
            unsigned char* dstLine = out.data() + static_cast<size_t>(r) * outW * 4;
            for (int c = 0; c < outW; ++c) {
                const int srcCol = mirrorX ? (outW - 1 - c) : c;
                const unsigned char* p = srcLine + static_cast<size_t>(srcCol) * 4;
                unsigned char* q = dstLine + static_cast<size_t>(c) * 4;
                q[0] = p[0];
                q[1] = p[1];
                q[2] = p[2];
                q[3] = p[3];
            }
        }
        return out;
    }
    //=============================================================================
    void
    setRawBrowserImagePayload(WebDrawPrimitive& primitive, const RGBAImageView& pic, int stride,
        bool contentToken, bool alwaysIncludePayload)
    {
        primitive.imageWidth = pic.width;
        primitive.imageHeight = pic.height;
        renderWebRawRgbaPayload(pic.pixels, pic.width, pic.height, stride, contentToken,
            primitive.imageRgba, primitive.imageToken, primitive.imagePayload,
            alwaysIncludePayload);
    }
    //=============================================================================
    static void
    hashBytes(uint64_t& hash, const void* data, size_t size)
    {
        const auto* bytes = static_cast<const unsigned char*>(data);
        for (size_t i = 0; i < size; ++i) {
            hash ^= bytes[i];
            hash *= 1099511628211ULL;
        }
    }
    //=============================================================================
    template <typename Point>
    bool
    finiteOrigin(const Point& p, double& ox, double& oy, double& oz)
    {
        if (!std::isfinite(p.x) || !std::isfinite(p.y) || !std::isfinite(p.z)) {
            return false;
        }
        ox = p.x;
        oy = p.y;
        oz = p.z;
        return true;
    }
} // namespace
//=============================================================================
void
RenderWeb::pushImage(const RGBAImageView& pic, double left, double top, double right, double bottom)
{
    if (pic.pixels == nullptr || pic.width <= 0 || pic.height <= 0) {
        return;
    }
    const int stride = pic.bytesPerLine > 0 ? pic.bytesPerLine : pic.width * 4;
    WebDrawPrimitive p;
    p.kind = "image";
    p.x = std::min(left, right);
    p.y = std::min(top, bottom);
    p.w = std::fabs(right - left);
    p.h = std::fabs(bottom - top);
    setRawBrowserImagePayload(
        p, pic, stride, m_encodeImagePngPayloads, m_alwaysIncludeRawImagePayload);
    if (!m_encodeImagePngPayloads) {
        m_prims.push_back(std::move(p));
        return;
    }
    std::string pngBase64;
    if (!renderWebCachedRgbaToPngBase64(
            pic.pixels, pic.width, pic.height, stride, pngBase64, p.imageToken, p.imagePayload)) {
        return;
    }
    p.image = "data:image/png;base64," + pngBase64;
    m_prims.push_back(std::move(p));
}
//=============================================================================
void
RenderWeb::drawImage(int x1, int y1, const RGBAImageView& pic)
{
    pushImage(pic, x1, y1, x1 + pic.width, y1 + pic.height);
}
//=============================================================================
void
RenderWeb::drawImage(double x1, double y1, double x2, double y2, const RGBAImageView& pic)
{
    double px1, py1, px2, py2;
    mapXY(x1, y1, 0, px1, py1);
    mapXY(x2, y2, 0, px2, py2);
    pushImage(pic, px1, py1, px2, py2);
}
//=============================================================================
void
RenderWeb::drawImage(const std::vector<double>& xp, const std::vector<double>& yp,
    const std::vector<double>& xLim, const std::vector<double>& yLim, bool xFlip, bool yFlip,
    const RGBAImageView& picView)
{
    // Expand the data range by half a pixel and clip to the axes limits before
    // mapping to screen.
    const int picW = picView.width;
    const int picH = picView.height;
    if (xp.size() < 2 || yp.size() < 2 || xLim.size() < 2 || yLim.size() < 2
        || picView.pixels == nullptr || picW <= 0 || picH <= 0) {
        return;
    }
    const double dx = picW > 1 ? (xp[1] - xp[0]) / (double)(picW - 1) : 1.0;
    const double dy = picH > 1 ? (yp[1] - yp[0]) / (double)(picH - 1) : 1.0;
    const double dataX1 = xp[0] - dx / 2.0;
    const double dataY1 = yp[0] - dy / 2.0;
    const double dataX2 = xp[1] + dx / 2.0;
    const double dataY2 = yp[1] + dy / 2.0;
    if (dataX2 == dataX1 || dataY2 == dataY1) {
        return;
    }

    // Clip against the ORDERED data interval: a descending span (YData = [hi lo],
    // as movie() uses) clamped against its raw endpoints collapses to a point and
    // drops the image. The descending axis is mirrored via mirrorX/mirrorY below.
    const double dataXlo = std::min(dataX1, dataX2);
    const double dataXhi = std::max(dataX1, dataX2);
    const double dataYlo = std::min(dataY1, dataY2);
    const double dataYhi = std::max(dataY1, dataY2);
    double visX1 = std::clamp(xLim[0], dataXlo, dataXhi);
    double visX2 = std::clamp(xLim[1], dataXlo, dataXhi);
    double visY1 = std::clamp(yLim[0], dataYlo, dataYhi);
    double visY2 = std::clamp(yLim[1], dataYlo, dataYhi);

    // Source sub-rectangle inside the axes limits. Squeezing the whole raster into
    // the visible rect is wrong once the axes are zoomed or the limits are set.
    double imgX1 = (visX1 - dataX1) * picW / (dataX2 - dataX1);
    double imgX2 = (visX2 - dataX1) * picW / (dataX2 - dataX1);
    double imgY1 = (visY1 - dataY1) * picH / (dataY2 - dataY1);
    double imgY2 = (visY2 - dataY1) * picH / (dataY2 - dataY1);

    if (yFlip) {
        visY1 = yLim[0] + yLim[1] - visY1;
        visY2 = yLim[0] + yLim[1] - visY2;
    } else {
        const double t = picH - imgY2;
        imgY2 = picH - imgY1;
        imgY1 = t;
    }
    if (xFlip) {
        visX1 = xLim[0] + xLim[1] - visX1;
        visX2 = xLim[0] + xLim[1] - visX2;
        const double t = picW - imgX2;
        imgX2 = picW - imgX1;
        imgX1 = t;
    }

    double px1, py1, px2, py2;
    mapXY(std::min(visX1, visX2), std::max(visY1, visY2), 0, px1, py1);
    mapXY(std::max(visX1, visX2), std::min(visY1, visY2), 0, px2, py2);

    const int sx = static_cast<int>(std::floor(std::min(imgX1, imgX2)));
    const int sy = static_cast<int>(std::floor(std::min(imgY1, imgY2)));
    const int sw = std::max(1, static_cast<int>(std::ceil(std::fabs(imgX2 - imgX1))));
    const int sh = std::max(1, static_cast<int>(std::ceil(std::fabs(imgY2 - imgY1))));
    // A descending span mirrors the picture along that axis (movie() flips YData
    // to put row 1 at the top).
    const bool xDescending = xp[1] < xp[0];
    const bool yDescending = yp[1] < yp[0];
    const bool mirrorX = (xFlip != xDescending);
    const bool mirrorY = ((!yFlip) != yDescending);

    int outW = 0, outH = 0;
    std::vector<unsigned char> buffer
        = cropAndOrientRGBA(picView, sx, sy, sw, sh, mirrorX, mirrorY, outW, outH);
    if (outW <= 0 || outH <= 0) {
        return;
    }
    RGBAImageView oriented;
    oriented.width = outW;
    oriented.height = outH;
    oriented.bytesPerLine = outW * 4;
    oriented.pixels = buffer.data();
    pushImage(oriented, px1, py1, px2, py2);
}
//=============================================================================
bool
RenderWeb::tryPushWebGlPatch(const FaceList& faces, const PatchRenderOptions& options)
{
    if (faces.empty()) {
        return false;
    }
    const Face& first = faces.front();
    const bool drawFaces = first.FaceColorMode != ColorMode::None;
    // Dashed edges go to the line program with the same dash pattern as a line.
    const bool drawEdges = options.lineStyle != GO_PROPERTY_VALUE_NONE_STR
        && options.lineWidth > 0.0 && first.EdgeColorMode != ColorMode::None;
    if (!drawFaces && !drawEdges) {
        return false;
    }
    // The WebGL line program strokes every edge with one uniform color. Edge colors
    // that vary normally go to the polygon path; while capturing a 3D axes a
    // wireframe is instead emitted as a de-indexed line mesh with per-vertex colors,
    // which the replayer shades per segment. The vertex map keys on position AND
    // color, so a corner shared by faces of different colors stays as separate
    // vertices (no merge), which is exactly the per-face de-indexing wanted.
    bool lineVertexColors = false;
    if (drawEdges) {
        bool varies = false;
        // Per-vertex variation inside a face (EdgeColor 'interp').
        if ((first.EdgeColorMode == ColorMode::Flat || first.EdgeColorMode == ColorMode::Interp)
            && first.edgecolors.size() >= 2) {
            const RGBAColorData& c0 = first.edgecolors.front();
            for (size_t i = 1; i < first.edgecolors.size(); ++i) {
                const RGBAColorData& ci = first.edgecolors[i];
                if (std::abs(ci.r - c0.r) > 1e-9 || std::abs(ci.g - c0.g) > 1e-9
                    || std::abs(ci.b - c0.b) > 1e-9 || std::abs(ci.a - c0.a) > 1e-9) {
                    varies = true;
                    break;
                }
            }
        }
        // Per-face variation (each quad carries its own flat edge color). Only a
        // wireframe needs this scan; a filled surface keeps its existing path.
        if (!varies && !drawFaces) {
            const RGBAColorData& e0 = first.EdgeColor;
            for (const Face& f : faces) {
                if (std::abs(f.EdgeColor.r - e0.r) > 1e-9 || std::abs(f.EdgeColor.g - e0.g) > 1e-9
                    || std::abs(f.EdgeColor.b - e0.b) > 1e-9
                    || std::abs(f.EdgeColor.a - e0.a) > 1e-9) {
                    varies = true;
                    break;
                }
            }
        }
        if (varies) {
            if (!drawFaces && m_axes3dCapture && m_axes3dCategory == 3) {
                lineVertexColors = true;
            } else {
                return false;
            }
        }
    }
    const RGBAColorData edge = first.EdgeColor;
    WebGlMesh mesh;
    mesh.drawFaces = drawFaces;
    mesh.lineVertexColors = lineVertexColors;
    mesh.lineColor = { static_cast<float>(edge.r), static_cast<float>(edge.g),
        static_cast<float>(edge.b), static_cast<float>(edge.a) };
    mesh.lineWidth = pointsToPixels(options.lineWidth);
    if (drawEdges) {
        mesh.lineDash = dashFor(options.lineStyle, mesh.lineWidth);
    }
    setMeshClip(mesh);
    std::copy(model, model + 16, mesh.model.begin());
    copyWebGlProjection(mesh.projection);
    copyWebGlViewport(mesh.viewport);
    double ox = 0, oy = 0, oz = 0;
    for (const Face& face : faces) {
        if (std::any_of(face.vertices.begin(), face.vertices.end(),
                [&](const point& v) { return finiteOrigin(v, ox, oy, oz); })) {
            break;
        }
    }
    mesh.origin = { ox, oy, oz };
    translateWebGlModel(mesh.model, mesh.origin);

    // Lit colors are baked per vertex and depend on the view. GOPatch does not
    // re-token on view change, so its geometry cache (which stores colors) is
    // bypassed when lit, or a rotation would replay stale lighting.
    const bool hasLights = m_lightingScene.enabled && !m_lightingScene.lights.empty();
    const bool lightFaces = hasLights && options.faceLighting != LightingMode::None;
    const bool lightEdges = hasLights && options.edgeLighting != LightingMode::None;
    const bool useGeometryCache = !lightFaces && !lineVertexColors;

    // The line program takes one uniform lineColor, so light it once from a
    // representative face normal. Set before the cache lookup and never cached, so
    // it follows view changes even on a cache hit.
    if (lightEdges && !first.normals.empty() && !first.vertices.empty()) {
        RGBAColorData litEdge = RenderLighting::computeLitColor(
            edge, first.normals[0], first.vertices[0], model, m_lightingScene, m_lightingMaterial);
        mesh.lineColor = { static_cast<float>(litEdge.r), static_cast<float>(litEdge.g),
            static_cast<float>(litEdge.b), static_cast<float>(litEdge.a) };
    }

    if (useGeometryCache && options.geometryToken != 0) {
        const auto cached = wireframeGeometryCache().find(options.geometryToken);
        // LineStyle and the colors do not take a new token: an entry built with
        // other edges or faces is rebuilt.
        if (cached != wireframeGeometryCache().end() && cached->second.drawFaces == drawFaces
            && cached->second.lineIndices.empty() != drawEdges) {
            updateMeshBufferLengths(mesh, cached->second);
            mesh.positions = cached->second.positions;
            mesh.vertexColors = cached->second.vertexColors;
            mesh.triangleIndices = cached->second.triangleIndices;
            mesh.lineIndices = cached->second.lineIndices;
            mesh.drawFaces = cached->second.drawFaces;
            mesh.revision = options.geometryToken;
            addWebGlMesh(std::move(mesh));
            m_has3d = true;
            return true;
        }
    }

    size_t vertexCountEstimate = 0;
    for (const Face& face : faces) {
        vertexCountEstimate += face.vertices.size();
    }
    mesh.positions.reserve(vertexCountEstimate * 3);
    if (drawFaces) {
        mesh.vertexColors.reserve(vertexCountEstimate * 4);
    }
    mesh.triangleIndices.reserve(vertexCountEstimate * 3);
    if (drawEdges) {
        mesh.lineIndices.reserve(vertexCountEstimate * 2);
    }
    WebGlVertexMap vertexMap;
    vertexMap.reserve(vertexCountEstimate);
    // run: mesh indices of one finite run; runVertices: their face vertex
    // indices (increasing); runColors: their RGBA, four floats each.
    std::vector<std::array<size_t, 3>> runTriangles;
    std::vector<PatchSplitVertex> runSplits;
    auto flushRun
        = [&](const Face& face, const std::vector<uint32_t>& run,
              const std::vector<size_t>& runVertices, const std::vector<float>& runColors) {
              if (run.size() < 2) {
                  return;
              }
              if (drawEdges) {
                  for (size_t i = 1; i < run.size(); ++i) {
                      mesh.lineIndices.push_back(run[i - 1]);
                      mesh.lineIndices.push_back(run[i]);
                  }
                  mesh.lineIndices.push_back(run.back());
                  mesh.lineIndices.push_back(run.front());
              }
              if (!drawFaces) {
                  // Never drawn; the mesh only needs a triangle list.
                  for (size_t i = 2; i < run.size(); ++i) {
                      mesh.triangleIndices.push_back(run.front());
                      mesh.triangleIndices.push_back(run[i - 1]);
                      mesh.triangleIndices.push_back(run[i]);
                  }
                  return;
              }
              runTriangles.clear();
              runSplits.clear();
              triangulatePatchSubPath(face.vertices, runVertices, runTriangles, runSplits);
              auto position = [&](size_t vertexIndex) {
                  return static_cast<size_t>(
                      std::lower_bound(runVertices.begin(), runVertices.end(), vertexIndex)
                      - runVertices.begin());
              };
              std::vector<uint32_t> splitIndices;
              splitIndices.reserve(runSplits.size());
              for (const PatchSplitVertex& split : runSplits) {
                  const size_t from = position(split.from);
                  const size_t to = position(split.to);
                  const point vertex
                      = lerpPatchPoint(face.vertices[split.from], face.vertices[split.to], split.t);
                  float rgba[4];
                  for (size_t k = 0; k < 4; ++k) {
                      const float c0 = runColors[from * 4 + k];
                      const float c1 = runColors[to * 4 + k];
                      rgba[k] = c0 + static_cast<float>(split.t) * (c1 - c0);
                  }
                  splitIndices.push_back(appendWebGlVertex(mesh, vertexMap, true,
                      static_cast<float>(vertex.x - ox), static_cast<float>(vertex.y - oy),
                      static_cast<float>(vertex.z - oz), rgba[0], rgba[1], rgba[2], rgba[3]));
              }
              const size_t vertexCount = face.vertices.size();
              for (const auto& triangle : runTriangles) {
                  for (size_t corner : triangle) {
                      mesh.triangleIndices.push_back(corner < vertexCount
                              ? run[position(corner)]
                              : splitIndices[corner - vertexCount]);
                  }
              }
          };

    for (const Face& face : faces) {
        if ((face.FaceColorMode != ColorMode::None) != drawFaces
            || (drawEdges && !lineVertexColors
                && (face.EdgeColorMode != first.EdgeColorMode
                    || std::abs(face.EdgeColor.r - edge.r) > 1e-9
                    || std::abs(face.EdgeColor.g - edge.g) > 1e-9
                    || std::abs(face.EdgeColor.b - edge.b) > 1e-9
                    || std::abs(face.EdgeColor.a - edge.a) > 1e-9))) {
            return false;
        }
        std::vector<uint32_t> run;
        std::vector<size_t> runVertices;
        std::vector<float> runColors;
        for (size_t vertexIndex = 0; vertexIndex < face.vertices.size(); ++vertexIndex) {
            const point& vertex = face.vertices[vertexIndex];
            if (!std::isfinite(vertex.x) || !std::isfinite(vertex.y) || !std::isfinite(vertex.z)) {
                flushRun(face, run, runVertices, runColors);
                run.clear();
                runVertices.clear();
                runColors.clear();
                continue;
            }
            float r = 0.0;
            float g = 0.0;
            float b = 0.0;
            float a = 0.0;
            if (drawFaces) {
                RGBAColorData color = face.FaceColor;
                if ((face.FaceColorMode == ColorMode::Flat
                        || face.FaceColorMode == ColorMode::Interp)
                    && !face.vertexcolors.empty()) {
                    const size_t colorIndex = face.FaceColorMode == ColorMode::Flat
                        ? 0
                        : std::min(vertexIndex, face.vertexcolors.size() - 1);
                    color = face.vertexcolors[colorIndex];
                }
                if (lightFaces && vertexIndex < face.normals.size()) {
                    color = RenderLighting::computeLitColor(color, face.normals[vertexIndex],
                        vertex, model, m_lightingScene, m_lightingMaterial);
                }
                r = static_cast<float>(color.r);
                g = static_cast<float>(color.g);
                b = static_cast<float>(color.b);
                a = static_cast<float>(color.a);
            } else if (lineVertexColors) {
                RGBAColorData color = face.EdgeColor;
                if ((face.EdgeColorMode == ColorMode::Flat
                        || face.EdgeColorMode == ColorMode::Interp)
                    && !face.edgecolors.empty()) {
                    const size_t colorIndex = face.EdgeColorMode == ColorMode::Flat
                        ? 0
                        : std::min(vertexIndex, face.edgecolors.size() - 1);
                    color = face.edgecolors[colorIndex];
                }
                r = static_cast<float>(color.r);
                g = static_cast<float>(color.g);
                b = static_cast<float>(color.b);
                a = static_cast<float>(color.a);
            }
            const uint32_t index = appendWebGlVertex(mesh, vertexMap, drawFaces || lineVertexColors,
                static_cast<float>(vertex.x - ox), static_cast<float>(vertex.y - oy),
                static_cast<float>(vertex.z - oz), r, g, b, a);
            run.push_back(index);
            runVertices.push_back(vertexIndex);
            runColors.insert(runColors.end(), { r, g, b, a });
        }
        flushRun(face, run, runVertices, runColors);
    }
    if (mesh.positions.empty() || mesh.triangleIndices.empty()
        || (drawEdges && mesh.lineIndices.empty())) {
        return false;
    }
    if (useGeometryCache && options.geometryToken != 0) {
        storeWireframeGeometry(options.geometryToken,
            CachedWireframeGeometry { mesh.positions, mesh.vertexColors, mesh.triangleIndices,
                mesh.lineIndices, mesh.drawFaces });
        mesh.revision = options.geometryToken;
    } else {
        uint64_t hash = 1469598103934665603ULL;
        hashBytes(hash, mesh.positions.data(), mesh.positions.size() * sizeof(float));
        if (!mesh.vertexColors.empty()) {
            hashBytes(hash, mesh.vertexColors.data(), mesh.vertexColors.size() * sizeof(float));
        }
        hashBytes(
            hash, mesh.triangleIndices.data(), mesh.triangleIndices.size() * sizeof(uint32_t));
        hashBytes(hash, mesh.lineIndices.data(), mesh.lineIndices.size() * sizeof(uint32_t));
        mesh.revision = hash;
    }
    updateMeshBufferLengths(mesh);
    addWebGlMesh(std::move(mesh));
    m_has3d = true;
    return true;
}
//=============================================================================
bool
RenderWeb::pushColoredWireframeMesh(
    const std::vector<std::vector<coloredPoint>>& edges, double lineWidth)
{
    WebGlMesh mesh;
    mesh.drawFaces = false;
    mesh.lineVertexColors = true;
    mesh.lineWidth = pointsToPixels(lineWidth);
    setMeshClip(mesh);
    // Base axes transform and absolute positions (no origin fold), so the mesh
    // projects the same way the box/grid do under the shared offline camera.
    std::copy(model, model + 16, mesh.model.begin());
    copyWebGlProjection(mesh.projection);
    copyWebGlViewport(mesh.viewport);
    // Vertices key on position AND color, so a shared corner with different edge
    // colors stays split (de-indexed); same-color corners merge, which is fine.
    WebGlVertexMap vertexMap;
    for (const auto& strip : edges) {
        int64_t previous = -1;
        for (const coloredPoint& point : strip) {
            if (!std::isfinite(point.x) || !std::isfinite(point.y) || !std::isfinite(point.z)) {
                previous = -1;
                continue;
            }
            const uint32_t index
                = appendWebGlVertex(mesh, vertexMap, true, static_cast<float>(point.x),
                    static_cast<float>(point.y), static_cast<float>(point.z),
                    static_cast<float>(point.r), static_cast<float>(point.g),
                    static_cast<float>(point.b), static_cast<float>(point.a));
            if (previous >= 0) {
                mesh.lineIndices.push_back(static_cast<uint32_t>(previous));
                mesh.lineIndices.push_back(index);
            }
            previous = static_cast<int64_t>(index);
        }
    }
    if (mesh.lineIndices.empty()) {
        return false;
    }
    updateMeshBufferLengths(mesh);
    addWebGlMesh(std::move(mesh));
    m_has3d = true;
    return true;
}
//=============================================================================
bool
RenderWeb::tryPushWebGlSurface(const std::vector<std::vector<coloredPoint>>& faces, bool flatfaces,
    const std::vector<std::vector<coloredPoint>>& edges, meshStyle meshstyle, double lineWidth,
    const std::wstring& lineStyle, uint64_t geometryToken)
{
    if (faces.empty()) {
        return false;
    }
    // Clip, and bypass the geometry cache, only when the surface crosses the axes box.
    const bool clipActive = m_dataClip.enabled && renderClipNeededStrips(m_dataClip, faces);
    const bool drawEdges = !edges.empty() && lineStyle == L"-" && lineWidth > 0.0;
    RGBAColorData edgeColor;
    bool edgeColorsVary = false;
    if (drawEdges) {
        bool found = false;
        for (const auto& strip : edges) {
            for (const coloredPoint& point : strip) {
                if (!std::isfinite(point.x) || !std::isfinite(point.y) || !std::isfinite(point.z)) {
                    continue;
                }
                const RGBAColorData current(point.r, point.g, point.b, point.a);
                if (!found) {
                    edgeColor = current;
                    found = true;
                } else if (std::abs(current.r - edgeColor.r) > 1e-9
                    || std::abs(current.g - edgeColor.g) > 1e-9
                    || std::abs(current.b - edgeColor.b) > 1e-9
                    || std::abs(current.a - edgeColor.a) > 1e-9) {
                    edgeColorsVary = true;
                    break;
                }
            }
            if (edgeColorsVary) {
                break;
            }
        }
        if (!found) {
            return false;
        }
        // A colormap wireframe: the uniform line program cannot shade it, so while
        // capturing a 3D axes emit a de-indexed line mesh carrying the edges' own
        // per-vertex colors; otherwise keep the polygon path.
        if (edgeColorsVary) {
            if (m_axes3dCapture && m_axes3dCategory == 3) {
                return pushColoredWireframeMesh(edges, lineWidth);
            }
            return false;
        }
    }

    WebGlMesh mesh;
    mesh.drawFaces = true;
    mesh.lineWidth = pointsToPixels(lineWidth);
    setMeshClip(mesh);
    mesh.lineColor = { static_cast<float>(edgeColor.r), static_cast<float>(edgeColor.g),
        static_cast<float>(edgeColor.b), static_cast<float>(edgeColor.a) };
    std::copy(model, model + 16, mesh.model.begin());
    copyWebGlProjection(mesh.projection);
    copyWebGlViewport(mesh.viewport);
    double ox = 0, oy = 0, oz = 0;
    for (const auto& strip : faces) {
        if (std::any_of(strip.begin(), strip.end(),
                [&](const coloredPoint& p) { return finiteOrigin(p, ox, oy, oz); })) {
            break;
        }
    }
    mesh.origin = { ox, oy, oz };
    translateWebGlModel(mesh.model, mesh.origin);

    // The cached geometry is unclipped; when an axes clip box is active the mesh
    // depends on the current limits, so bypass the geometry cache entirely.
    if (geometryToken != 0 && !clipActive) {
        const auto cached = wireframeGeometryCache().find(geometryToken);
        if (cached != wireframeGeometryCache().end()) {
            updateMeshBufferLengths(mesh, cached->second);
            mesh.positions = cached->second.positions;
            mesh.vertexColors = cached->second.vertexColors;
            mesh.triangleIndices = cached->second.triangleIndices;
            mesh.lineIndices = cached->second.lineIndices;
            mesh.drawFaces = cached->second.drawFaces;
            mesh.revision = geometryToken;
            addWebGlMesh(std::move(mesh));
            m_has3d = true;
            return true;
        }
    }

    size_t quadCount = 0;
    if (flatfaces && faces.size() == 1 && faces[0].size() > 4 && (faces[0].size() % 4) == 0) {
        quadCount = faces[0].size() / 4;
    } else {
        for (const auto& strip : faces) {
            if (strip.size() >= 4) {
                quadCount += (strip.size() - 2) / 2;
            }
        }
    }
    mesh.positions.reserve(quadCount * 12);
    mesh.vertexColors.reserve(quadCount * 16);
    mesh.triangleIndices.reserve(quadCount * 6);
    WebGlVertexMap vertexMap;
    vertexMap.reserve(quadCount * 4);
    if (drawEdges) {
        size_t edgeIndexCount = 0;
        if (meshstyle == meshStyle::Both || meshstyle == meshStyle::Column) {
            edgeIndexCount += 4;
        }
        if (meshstyle == meshStyle::Both || meshstyle == meshStyle::Row) {
            edgeIndexCount += 4;
        }
        mesh.lineIndices.reserve(quadCount * edgeIndexCount);
    }
    auto addFanVertex = [&](const coloredPoint& point) -> uint32_t {
        return appendWebGlVertex(mesh, vertexMap, true, static_cast<float>(point.x - ox),
            static_cast<float>(point.y - oy), static_cast<float>(point.z - oz),
            static_cast<float>(point.r), static_cast<float>(point.g), static_cast<float>(point.b),
            static_cast<float>(point.a));
    };
    auto addClippedQuad = [&](const coloredPoint& p0, const coloredPoint& p1,
                              const coloredPoint& p2, const coloredPoint& p3) {
        std::vector<coloredPoint> clipped = renderClipPolygon(m_dataClip, { p0, p1, p3, p2 });
        if (clipped.size() < 3) {
            return;
        }
        std::vector<uint32_t> ring;
        ring.reserve(clipped.size());
        for (const coloredPoint& cp : clipped) {
            // Flat faces take the provoking-vertex color (p0) at every vertex.
            coloredPoint vertex = flatfaces
                ? coloredPoint(cp.x, cp.y, cp.z, p0.r, p0.g, p0.b, p0.a, cp.nx, cp.ny, cp.nz)
                : cp;
            ring.push_back(addFanVertex(vertex));
        }
        for (size_t i = 1; i + 1 < ring.size(); ++i) {
            mesh.triangleIndices.push_back(ring[0]);
            mesh.triangleIndices.push_back(ring[i]);
            mesh.triangleIndices.push_back(ring[i + 1]);
        }
        if (drawEdges) {
            for (size_t i = 0; i < ring.size(); ++i) {
                mesh.lineIndices.push_back(ring[i]);
                mesh.lineIndices.push_back(ring[(i + 1) % ring.size()]);
            }
        }
    };
    auto addQuad = [&](const coloredPoint& p0, const coloredPoint& p1, const coloredPoint& p2,
                       const coloredPoint& p3) {
        if (clipActive) {
            addClippedQuad(p0, p1, p2, p3);
            return;
        }
        const coloredPoint points[4] = { p0, p1, p2, p3 };
        for (const coloredPoint& point : points) {
            if (!std::isfinite(point.x) || !std::isfinite(point.y) || !std::isfinite(point.z)) {
                return;
            }
        }
        uint32_t indices[4];
        const coloredPoint& flatColor = points[0];
        for (size_t pointIndex = 0; pointIndex < 4; ++pointIndex) {
            const coloredPoint& point = points[pointIndex];
            const coloredPoint& color = flatfaces ? flatColor : point;
            indices[pointIndex]
                = appendWebGlVertex(mesh, vertexMap, true, static_cast<float>(point.x - ox),
                    static_cast<float>(point.y - oy), static_cast<float>(point.z - oz),
                    static_cast<float>(color.r), static_cast<float>(color.g),
                    static_cast<float>(color.b), static_cast<float>(color.a));
        }
        mesh.triangleIndices.push_back(indices[0]);
        mesh.triangleIndices.push_back(indices[1]);
        mesh.triangleIndices.push_back(indices[3]);
        mesh.triangleIndices.push_back(indices[0]);
        mesh.triangleIndices.push_back(indices[3]);
        mesh.triangleIndices.push_back(indices[2]);
        if (!drawEdges) {
            return;
        }
        if (meshstyle == meshStyle::Both || meshstyle == meshStyle::Column) {
            mesh.lineIndices.push_back(indices[0]);
            mesh.lineIndices.push_back(indices[1]);
            mesh.lineIndices.push_back(indices[2]);
            mesh.lineIndices.push_back(indices[3]);
        }
        if (meshstyle == meshStyle::Both || meshstyle == meshStyle::Row) {
            mesh.lineIndices.push_back(indices[0]);
            mesh.lineIndices.push_back(indices[2]);
            mesh.lineIndices.push_back(indices[1]);
            mesh.lineIndices.push_back(indices[3]);
        }
    };
    if (flatfaces && faces.size() == 1 && faces[0].size() > 4 && (faces[0].size() % 4) == 0) {
        for (size_t index = 0; index + 3 < faces[0].size(); index += 4) {
            addQuad(faces[0][index], faces[0][index + 1], faces[0][index + 2], faces[0][index + 3]);
        }
    } else {
        for (const auto& strip : faces) {
            for (size_t index = 2; index + 1 < strip.size(); index += 2) {
                addQuad(strip[index - 2], strip[index - 1], strip[index], strip[index + 1]);
            }
        }
    }
    if (mesh.positions.empty() || mesh.triangleIndices.empty()) {
        return false;
    }
    if (geometryToken != 0 && !clipActive) {
        storeWireframeGeometry(geometryToken,
            CachedWireframeGeometry { mesh.positions, mesh.vertexColors, mesh.triangleIndices,
                mesh.lineIndices, mesh.drawFaces });
        mesh.revision = geometryToken;
    } else {
        uint64_t hash = 1469598103934665603ULL;
        hashBytes(hash, mesh.positions.data(), mesh.positions.size() * sizeof(float));
        hashBytes(hash, mesh.vertexColors.data(), mesh.vertexColors.size() * sizeof(float));
        hashBytes(
            hash, mesh.triangleIndices.data(), mesh.triangleIndices.size() * sizeof(uint32_t));
        hashBytes(hash, mesh.lineIndices.data(), mesh.lineIndices.size() * sizeof(uint32_t));
        mesh.revision = hash;
    }
    updateMeshBufferLengths(mesh);
    addWebGlMesh(std::move(mesh));
    m_has3d = true;
    return true;
}
//=============================================================================
void
RenderWeb::drawPatch(const FaceList& faces, const PatchRenderOptions& options)
{
    // Each face becomes a filled polygon plus an optional outline; NaN vertices
    // split it into sub-paths, as in RenderQt.
    const bool strokeEdges
        = options.lineStyle != GO_PROPERTY_VALUE_NONE_STR && options.lineWidth > 0.;
    // A vector export draws the patches of a flat axes as the polygons below. A polygon
    // has one colour: faces shaded across their vertices stay with the GPU scene.
    const bool shaded = std::any_of(faces.begin(), faces.end(), [](const Face& face) {
        return face.FaceColorMode == ColorMode::Interp && face.vertexcolors.size() > 1;
    });
    const bool flatPolygons = m_flatPatchPolygons && !shaded && !m_axesCameras.empty()
        && m_axesCameras.back().state.flat;
    if (!flatPolygons && tryPushWebGlPatch(faces, options)) {
        return;
    }
    // The polygon path fills each face with one flat color (a 2D canvas polygon
    // cannot gradient-fill a face), so lighting is baked per face from a
    // representative normal.
    const bool hasLights = m_lightingScene.enabled && !m_lightingScene.lights.empty();
    const bool lightFaces = hasLights && options.faceLighting != LightingMode::None;
    const bool lightEdges = hasLights && options.edgeLighting != LightingMode::None;
    for (const Face& face : faces) {
        if (face.vertices.size() < 3) {
            continue;
        }
        RGBAColorData fill = face.FaceColor;
        if ((face.FaceColorMode == ColorMode::Flat || face.FaceColorMode == ColorMode::Interp)
            && !face.vertexcolors.empty()) {
            fill = face.vertexcolors[0];
        }
        RGBAColorData edge = face.EdgeColor;
        if (face.EdgeColorMode == ColorMode::Flat && !face.edgecolors.empty()) {
            edge = face.edgecolors[0];
        }
        if ((lightFaces || lightEdges) && !face.normals.empty()) {
            const point& nrm = face.normals[0];
            const point& vtx = face.vertices[0];
            if (lightFaces) {
                fill = RenderLighting::computeLitColor(
                    fill, nrm, vtx, model, m_lightingScene, m_lightingMaterial);
            }
            if (lightEdges) {
                edge = RenderLighting::computeLitColor(
                    edge, nrm, vtx, model, m_lightingScene, m_lightingMaterial);
            }
        }
        const bool wantFill = face.FaceColorMode != ColorMode::None;
        const bool wantEdge = strokeEdges && face.EdgeColorMode != ColorMode::None;
        if (!wantFill && !wantEdge) {
            continue;
        }
        // EdgeColor 'flat'/'interp' (waterfall row line): a single 2D stroke cannot
        // gradient, so when the per-vertex edge colors differ each edge segment is
        // emitted as its own colored line and the fill loses its outline.
        std::vector<RGBAColorData> edgeVertexColors;
        bool gradientEdge = false;
        if (wantEdge
            && (face.EdgeColorMode == ColorMode::Flat || face.EdgeColorMode == ColorMode::Interp)
            && face.edgecolors.size() == face.vertices.size() && face.edgecolors.size() >= 2) {
            edgeVertexColors.reserve(face.edgecolors.size());
            const point& nrm = face.normals.empty() ? point() : face.normals[0];
            const point& vtx = face.vertices[0];
            for (const RGBAColorData& ec : face.edgecolors) {
                RGBAColorData lit = ec;
                if (lightEdges && !face.normals.empty()) {
                    lit = RenderLighting::computeLitColor(
                        lit, nrm, vtx, model, m_lightingScene, m_lightingMaterial);
                }
                edgeVertexColors.push_back(lit);
            }
            const RGBAColorData& c0 = edgeVertexColors.front();
            for (size_t i = 1; i < edgeVertexColors.size(); ++i) {
                const RGBAColorData& ci = edgeVertexColors[i];
                if (std::abs(ci.r - c0.r) > 1e-9 || std::abs(ci.g - c0.g) > 1e-9
                    || std::abs(ci.b - c0.b) > 1e-9 || std::abs(ci.a - c0.a) > 1e-9) {
                    gradientEdge = true;
                    break;
                }
            }
        }
        const bool interpEdge = face.EdgeColorMode == ColorMode::Interp;
        std::vector<std::pair<double, double>> pts;
        std::vector<size_t> ptVertexIndex; // maps each pt back to its source vertex
        double depthSum = 0;
        size_t depthCount = 0;
        // NB: cannot be named `emit`; that is a Qt keyword macro.
        auto emitSubPath = [&]() {
            if (pts.size() < 3) {
                pts.clear();
                ptVertexIndex.clear();
                return;
            }
            const double depth = depthCount ? depthSum / (double)depthCount : 0.0;
            // No baked-in outline when the edge is color-graded: the per-segment
            // lines below carry it.
            if (wantFill) {
                WebDrawPrimitive p;
                p.kind = "polygon";
                p.points = pts;
                p.color = colorString({ fill.r, fill.g, fill.b, fill.a });
                if (wantEdge && !gradientEdge) {
                    p.stroke = colorString({ edge.r, edge.g, edge.b, edge.a });
                    p.width = options.lineWidth;
                }
                p.depth = depth;
                (m_inDirect ? m_prims : m_pending3d).push_back(std::move(p));
            }
            if (wantEdge && gradientEdge) {
                auto segmentColor = [&](size_t a, size_t b) -> RGBAColorData {
                    const RGBAColorData& ca = edgeVertexColors[a];
                    if (!interpEdge) {
                        return ca; // flat: segment takes its start vertex color
                    }
                    const RGBAColorData& cb = edgeVertexColors[b];
                    return RGBAColorData(0.5 * (ca.r + cb.r), 0.5 * (ca.g + cb.g),
                        0.5 * (ca.b + cb.b), 0.5 * (ca.a + cb.a));
                };
                const size_t count = pts.size();
                // an interpolated edge goes from one vertex color to the next in pieces
                const int pieces = interpEdge ? 8 : 1;
                for (size_t i = 0; i < count; ++i) {
                    const size_t j = (i + 1) % count;
                    const RGBAColorData& ca = edgeVertexColors[ptVertexIndex[i]];
                    const RGBAColorData& cb = edgeVertexColors[ptVertexIndex[j]];
                    for (int piece = 0; piece < pieces; ++piece) {
                        const double t0 = static_cast<double>(piece) / pieces;
                        const double t1 = static_cast<double>(piece + 1) / pieces;
                        const double tm = (t0 + t1) / 2.;
                        const RGBAColorData c = interpEdge
                            ? RGBAColorData(ca.r + tm * (cb.r - ca.r), ca.g + tm * (cb.g - ca.g),
                                  ca.b + tm * (cb.b - ca.b), ca.a + tm * (cb.a - ca.a))
                            : segmentColor(ptVertexIndex[i], ptVertexIndex[j]);
                        WebDrawPrimitive seg;
                        seg.kind = "line";
                        seg.x1 = pts[i].first + t0 * (pts[j].first - pts[i].first);
                        seg.y1 = pts[i].second + t0 * (pts[j].second - pts[i].second);
                        seg.x2 = pts[i].first + t1 * (pts[j].first - pts[i].first);
                        seg.y2 = pts[i].second + t1 * (pts[j].second - pts[i].second);
                        seg.color = colorString({ c.r, c.g, c.b, c.a });
                        seg.width = options.lineWidth;
                        seg.depth = depth;
                        (m_inDirect ? m_prims : m_pending3d).push_back(std::move(seg));
                    }
                }
            } else if (wantEdge && !wantFill) {
                WebDrawPrimitive p;
                p.kind = "polyline";
                p.points = pts;
                p.points.push_back(pts.front());
                p.color = colorString({ edge.r, edge.g, edge.b, edge.a });
                p.width = options.lineWidth;
                p.depth = depth;
                (m_inDirect ? m_prims : m_pending3d).push_back(std::move(p));
            }
            pts.clear();
            ptVertexIndex.clear();
        };
        bool faceHasNaN = false;
        for (const point& v : face.vertices) {
            if (std::isnan(v.x) || std::isnan(v.y) || std::isnan(v.z)) {
                faceHasNaN = true;
                break;
            }
        }
        // Clipping 'on': the flat fill clips the face to the axes data box here, as the
        // surface path already does. A color-graded edge (its per-vertex
        // mapping) and a face split by NaN sub-paths keep the unclipped path.
        if (m_dataClip.enabled && !gradientEdge && !faceHasNaN) {
            std::vector<coloredPoint> polygon;
            polygon.reserve(face.vertices.size());
            for (const point& v : face.vertices) {
                polygon.emplace_back(v.x, v.y, v.z, fill.r, fill.g, fill.b, fill.a);
            }
            for (const coloredPoint& cp : renderClipPolygon(m_dataClip, polygon)) {
                double px, py;
                depthSum += mapXYZ(cp.x, cp.y, cp.z, px, py);
                depthCount++;
                pts.emplace_back(px, py);
                ptVertexIndex.push_back(0);
            }
            emitSubPath();
        } else {
            for (size_t vi = 0; vi < face.vertices.size(); ++vi) {
                const point& v = face.vertices[vi];
                if (std::isnan(v.x) || std::isnan(v.y) || std::isnan(v.z)) {
                    emitSubPath();
                    depthSum = 0;
                    depthCount = 0;
                    continue;
                }
                double px, py;
                depthSum += mapXYZ(v.x, v.y, v.z, px, py);
                depthCount++;
                pts.emplace_back(px, py);
                ptVertexIndex.push_back(vi);
            }
            emitSubPath();
        }
    }
}
//=============================================================================
void
RenderWeb::flush3d()
{
    if (m_pending3d.empty()) {
        return;
    }
    // Painter's algorithm, farthest first. stable_sort keeps call order for equal
    // depths, so flat 2D plots (everything at z=0) come out in drawing order.
    //
    // Depth is the mean clip-space z of the vertices. Coplanar primitives with
    // different vertex counts differ by ~1e-16 rounding noise, which ordered them by
    // noise instead of call order (the polar-axes background sorted over the grid).
    // The key is quantized to a grain coarser than the noise and finer than any real
    // 3D layer separation.
    auto depthKey = [](double d) -> long long { return std::llround(d * 1.0e9); };
    // A data stroke lying exactly on a filled surface shares the surface's mean
    // depth, and a neighbouring fill polygon can paint over it and fragment a mesh
    // line into dashes. Bias such strokes a hair toward the camera, far below the
    // depth gap across a surface so occluded back strokes stay hidden. Grid and box
    // "segments" are excluded: they sit behind the data.
    constexpr double strokeDepthBias = 3.0e-3;
    auto sortDepth = [&](const WebDrawPrimitive& p) -> double {
        // A solidEdge stroke outlines an opaque 3D solid (histogram2 bar) and must be
        // occluded by nearer faces: a bias would let a far bar's edge show through a
        // nearer bar's front face.
        if (!p.solidEdge && (p.kind == "polyline" || p.kind == "line")) {
            return p.depth - strokeDepthBias;
        }
        return p.depth;
    };
    std::stable_sort(m_pending3d.begin(), m_pending3d.end(), [&](const auto& a, const auto& b) {
        return depthKey(sortDepth(a)) > depthKey(sortDepth(b));
    });
    for (auto& p : m_pending3d) {
        m_prims.push_back(std::move(p));
    }
    m_pending3d.clear();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
