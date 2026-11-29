//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <unordered_map>
#include <cstring>
#include "RenderWeb.hpp"
#include <algorithm>
#include <cmath>
#include <map>
#include <mutex>
//=============================================================================
namespace Nelson {
//=============================================================================
// Value stored for a non-finite sample; the page treats it as a hole in the grid.
static constexpr float SURFACE_GRID_HOLE = 3.0e38f;
static constexpr size_t SURFACE_CHANNEL_CACHE_ENTRIES = 256;
enum SurfaceChannelId
{
    CHANNEL_X = 0,
    CHANNEL_Y = 1,
    CHANNEL_Z = 2,
    CHANNEL_COLOR = 3
};
//=============================================================================
struct CachedSurfaceChannel
{
    WebSurfaceChannel channel;
    uint64_t lastUse = 0;
};
//=============================================================================
static WebSurfaceChannel
surfaceChannel(int64_t handle, int channelId, uint64_t revision, const double* values, size_t rows,
    size_t cols, bool relative);
static void
surfaceColormap(const std::vector<double>& colormap, WebSurfaceGrid& entry);
static void
surfaceTexture(int64_t handle, const RGBAImageView& view, WebSurfaceGrid& entry);
//=============================================================================
bool
RenderWeb::surfaceGrid(const RenderSurfaceGrid& grid)
{
    // A standalone scene keeps the quad strips: its reader draws no grid.
    if (m_axes3dCapture) {
        return false;
    }
    if (grid.rows < 2 || grid.cols < 2 || grid.x == nullptr || grid.y == nullptr
        || grid.z == nullptr) {
        return false;
    }
    const bool indexedFace = grid.faceMode == ColorMode::Flat || grid.faceMode == ColorMode::Interp;
    const bool indexedEdge = grid.edgeMode == ColorMode::Flat || grid.edgeMode == ColorMode::Interp;
    const bool indexed = indexedFace || indexedEdge;
    if (indexed && (grid.color == nullptr || grid.colormap == nullptr)) {
        return false;
    }
    m_has3d = true;
    WebSurfaceGrid entry;
    entry.handle = grid.handle;
    entry.rows = static_cast<int>(grid.rows);
    entry.cols = static_cast<int>(grid.cols);
    entry.x = surfaceChannel(
        grid.handle, CHANNEL_X, grid.xRevision, grid.x, grid.rows, grid.cols, true);
    entry.y = surfaceChannel(
        grid.handle, CHANNEL_Y, grid.yRevision, grid.y, grid.rows, grid.cols, true);
    entry.z = surfaceChannel(
        grid.handle, CHANNEL_Z, grid.zRevision, grid.z, grid.rows, grid.cols, true);
    if (indexed) {
        entry.colorIsZ = grid.colorIsZ;
        if (grid.colorIsZ) {
            entry.color = entry.z;
        } else {
            entry.color = surfaceChannel(grid.handle, CHANNEL_COLOR, grid.colorRevision, grid.color,
                grid.colorRows, grid.colorCols, false);
        }
        entry.directMapping = grid.directMapping;
        entry.colorIsFloat = grid.colorIsFloat;
        entry.clim = { grid.clim[0], grid.clim[1] };
        surfaceColormap(*grid.colormap, entry);
    }
    if (grid.texture.pixels != nullptr && grid.texture.width > 0 && grid.texture.height > 0) {
        surfaceTexture(grid.handle, grid.texture, entry);
    }
    entry.faceMode = static_cast<int>(grid.faceMode);
    entry.edgeMode = static_cast<int>(grid.edgeMode);
    for (int k = 0; k < 4; ++k) {
        entry.faceColor[k] = static_cast<float>(grid.faceColor[k]);
        entry.edgeColor[k] = static_cast<float>(grid.edgeColor[k]);
    }
    entry.meshStyle = static_cast<int>(grid.meshstyle);
    // Edge widths are in points, like every other line.
    entry.lineWidth = pointsToPixels(grid.lineWidth);
    entry.edgeDash = dashFor(grid.lineStyle, entry.lineWidth);
    entry.faceLighting = static_cast<int>(grid.faceLighting);
    entry.edgeLighting = static_cast<int>(grid.edgeLighting);
    entry.lighting = m_lightingScene;
    entry.material = m_lightingMaterial;
    entry.clip = m_dataClip;
    entry.origin = { entry.x.offset, entry.y.offset, entry.z.offset };
    std::copy(model, model + 16, entry.model.begin());
    translateWebGlModel(entry.model, entry.origin);
    copyWebGlProjection(entry.projection);
    copyWebGlViewport(entry.viewport);
    m_surfaceGrids.push_back(std::move(entry));
    noteSceneGeometry();
    return true;
}
//=============================================================================
// Converts one grid array to float32 in row-major order, reusing the copy of an
// unchanged revision so a static surface costs nothing per frame.
static WebSurfaceChannel
surfaceChannel(int64_t handle, int channelId, uint64_t revision, const double* values, size_t rows,
    size_t cols, bool relative)
{
    static std::mutex cacheMutex;
    static std::map<std::pair<int64_t, int>, CachedSurfaceChannel> cache;
    static uint64_t clock = 0;
    const std::lock_guard<std::mutex> lock(cacheMutex);
    const std::pair<int64_t, int> key(handle, channelId);
    auto found = cache.find(key);
    if (found != cache.end() && found->second.channel.revision == revision
        && found->second.channel.width == static_cast<int>(cols)
        && found->second.channel.height == static_cast<int>(rows)) {
        found->second.lastUse = ++clock;
        return found->second.channel;
    }
    const size_t count = rows * cols;
    double offset = 0.0;
    if (relative) {
        for (size_t k = 0; k < count; ++k) {
            if (std::isfinite(values[k])) {
                offset = values[k];
                break;
            }
        }
    }
    auto converted = std::make_shared<std::vector<float>>(count);
    float* out = converted->data();
    for (size_t col = 0; col < cols; ++col) {
        const double* column = values + col * rows;
        for (size_t row = 0; row < rows; ++row) {
            const double value = column[row];
            out[row * cols + col]
                = std::isfinite(value) ? static_cast<float>(value - offset) : SURFACE_GRID_HOLE;
        }
    }
    CachedSurfaceChannel entry;
    entry.channel.revision = revision;
    entry.channel.width = static_cast<int>(cols);
    entry.channel.height = static_cast<int>(rows);
    entry.channel.offset = offset;
    entry.channel.values = std::move(converted);
    entry.lastUse = ++clock;
    if (cache.size() >= SURFACE_CHANNEL_CACHE_ENTRIES && found == cache.end()) {
        auto oldest = cache.begin();
        for (auto it = cache.begin(); it != cache.end(); ++it) {
            if (it->second.lastUse < oldest->second.lastUse) {
                oldest = it;
            }
        }
        cache.erase(oldest);
    }
    cache[key] = entry;
    return entry.channel;
}
//=============================================================================
// Packs the colormap as RGBA8, one texel per row; its revision is a content hash.
static void
surfaceColormap(const std::vector<double>& colormap, WebSurfaceGrid& entry)
{
    const size_t count = colormap.size() / 3;
    auto packed = std::make_shared<std::vector<uint8_t>>(count * 4);
    uint64_t hash = 1469598103934665603ull;
    for (size_t k = 0; k < count; ++k) {
        for (size_t c = 0; c < 3; ++c) {
            const double unit = std::min(1.0, std::max(0.0, colormap[3 * k + c]));
            const uint8_t byte = static_cast<uint8_t>(std::lround(unit * 255.0));
            (*packed)[4 * k + c] = byte;
            hash = (hash ^ byte) * 1099511628211ull;
        }
        (*packed)[4 * k + 3] = 255;
    }
    entry.colormap = std::move(packed);
    entry.colormapRevision = hash == 0 ? 1 : hash;
}
//=============================================================================
// Keeps the image of a textured surface as packed RGBA8, copied once per content revision.
static void
surfaceTexture(int64_t handle, const RGBAImageView& view, WebSurfaceGrid& entry)
{
    struct CachedTexture
    {
        uint64_t revision = 0;
        int width = 0;
        int height = 0;
        std::shared_ptr<const std::vector<uint8_t>> pixels;
    };
    static std::mutex cacheMutex;
    static std::unordered_map<int64_t, CachedTexture> cache;
    const std::lock_guard<std::mutex> lock(cacheMutex);
    CachedTexture& cached = cache[handle];
    const bool known = cached.pixels && view.contentRevision != 0
        && cached.revision == view.contentRevision && cached.width == view.width
        && cached.height == view.height;
    if (!known) {
        const size_t rowBytes = static_cast<size_t>(view.width) * 4;
        const size_t stride
            = view.bytesPerLine > 0 ? static_cast<size_t>(view.bytesPerLine) : rowBytes;
        auto packed = std::make_shared<std::vector<uint8_t>>(rowBytes * view.height);
        uint64_t hash = 1469598103934665603ull;
        for (int row = 0; row < view.height; ++row) {
            const unsigned char* from = view.pixels + stride * row;
            std::memcpy(packed->data() + rowBytes * row, from, rowBytes);
            for (size_t k = 0; k < rowBytes; ++k) {
                hash = (hash ^ from[k]) * 1099511628211ull;
            }
        }
        cached.pixels = std::move(packed);
        cached.width = view.width;
        cached.height = view.height;
        // An image without a revision is told apart by its content.
        cached.revision = view.contentRevision != 0 ? view.contentRevision : (hash == 0 ? 1 : hash);
    }
    entry.texture = cached.pixels;
    entry.textureWidth = cached.width;
    entry.textureHeight = cached.height;
    entry.textureRevision = cached.revision;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
