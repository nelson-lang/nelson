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
#include "VideoYuv.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    // 0 to 255 for any sum of the tables below, kept within -1024 to 1279
    struct ClampTable
    {
        uint8_t values[2304];
        ClampTable()
        {
            for (int k = 0; k < 2304; k++) {
                values[k] = static_cast<uint8_t>(std::clamp(k - 1024, 0, 255));
            }
        }
        uint8_t
        operator()(int value) const
        {
            return values[value + 1024];
        }
    };
    //=============================================================================
    struct YuvTables
    {
        int y[256];
        int rv[256];
        int gu[256];
        int gv[256];
        int bu[256];
        YuvTables(bool bt709, bool fullRange)
        {
            // coefficients times 65536
            const int yScale = fullRange ? 65536 : 76309;
            const int yOffset = fullRange ? 0 : 16;
            const int rvc = fullRange ? (bt709 ? 103206 : 91881) : (bt709 ? 117489 : 104597);
            const int guc = fullRange ? (bt709 ? 12276 : 22553) : (bt709 ? 13975 : 25675);
            const int gvc = fullRange ? (bt709 ? 30679 : 46802) : (bt709 ? 34925 : 53279);
            const int buc = fullRange ? (bt709 ? 121609 : 116130) : (bt709 ? 138438 : 132201);
            for (int k = 0; k < 256; k++) {
                y[k] = ((k - yOffset) * yScale + 32768) >> 16;
                rv[k] = ((k - 128) * rvc) >> 16;
                gu[k] = ((k - 128) * guc) >> 16;
                gv[k] = ((k - 128) * gvc) >> 16;
                bu[k] = ((k - 128) * buc) >> 16;
            }
        }
    };
    //=============================================================================
    const ClampTable clampByte;
} // namespace
//=============================================================================
static constexpr int TILE = 32;
//=============================================================================
void
planarRgbToYuv420(const uint8_t* planes, int width, int height, uint8_t* luma, ptrdiff_t lumaStride,
    uint8_t* blueDifference, uint8_t* redDifference, ptrdiff_t chromaStride, int chromaStep,
    bool bt709)
{
    // coefficients times 256, limited range
    const int yr = bt709 ? 47 : 66;
    const int yg = bt709 ? 157 : 129;
    const int yb = bt709 ? 16 : 25;
    const int ur = bt709 ? -26 : -38;
    const int ug = bt709 ? -87 : -74;
    const int vg = bt709 ? -102 : -94;
    const int vb = bt709 ? -10 : -18;
    const size_t plane = static_cast<size_t>(width) * height;
    const uint8_t* reds = planes;
    const uint8_t* greens = planes + plane;
    const uint8_t* blues = planes + 2 * plane;
    // 2x2 blocks: the luma of each pixel, the chroma of their mean; tiles keep both sides in
    // cache
    for (int rowStart = 0; rowStart < height; rowStart += TILE) {
        const int rowEnd = std::min(height, rowStart + TILE);
        for (int columnStart = 0; columnStart < width; columnStart += TILE) {
            const int columnEnd = std::min(width, columnStart + TILE);
            for (int column = columnStart; column < columnEnd; column += 2) {
                const size_t left = static_cast<size_t>(column) * height;
                const size_t right = left + height;
                for (int row = rowStart; row < rowEnd; row += 2) {
                    const size_t at = left + row;
                    const size_t next = right + row;
                    const int r0 = reds[at], g0 = greens[at], b0 = blues[at];
                    const int r1 = reds[next], g1 = greens[next], b1 = blues[next];
                    const int r2 = reds[at + 1], g2 = greens[at + 1], b2 = blues[at + 1];
                    const int r3 = reds[next + 1], g3 = greens[next + 1], b3 = blues[next + 1];
                    uint8_t* top = luma + row * lumaStride + column;
                    top[0] = static_cast<uint8_t>(((yr * r0 + yg * g0 + yb * b0 + 128) >> 8) + 16);
                    top[1] = static_cast<uint8_t>(((yr * r1 + yg * g1 + yb * b1 + 128) >> 8) + 16);
                    top[lumaStride]
                        = static_cast<uint8_t>(((yr * r2 + yg * g2 + yb * b2 + 128) >> 8) + 16);
                    top[lumaStride + 1]
                        = static_cast<uint8_t>(((yr * r3 + yg * g3 + yb * b3 + 128) >> 8) + 16);
                    const int r = (r0 + r1 + r2 + r3 + 2) >> 2;
                    const int g = (g0 + g1 + g2 + g3 + 2) >> 2;
                    const int b = (b0 + b1 + b2 + b3 + 2) >> 2;
                    const ptrdiff_t chromaAt = (row / 2) * chromaStride + (column / 2) * chromaStep;
                    blueDifference[chromaAt]
                        = clampByte(((ur * r + ug * g + 112 * b + 128) >> 8) + 128);
                    redDifference[chromaAt]
                        = clampByte(((112 * r + vg * g + vb * b + 128) >> 8) + 128);
                }
            }
        }
    }
}
//=============================================================================
void
yuv420ToPlanarRgb(const uint8_t* luma, ptrdiff_t lumaStride, const uint8_t* blueDifference,
    const uint8_t* redDifference, ptrdiff_t chromaStride, int chromaStep, int width, int height,
    bool bt709, bool fullRange, uint8_t* planes)
{
    static const YuvTables tables[4] = { YuvTables(false, false), YuvTables(false, true),
        YuvTables(true, false), YuvTables(true, true) };
    const YuvTables& table = tables[(bt709 ? 2 : 0) + (fullRange ? 1 : 0)];
    const size_t plane = static_cast<size_t>(width) * height;
    uint8_t* reds = planes;
    uint8_t* greens = planes + plane;
    uint8_t* blues = planes + 2 * plane;
    for (int rowStart = 0; rowStart < height; rowStart += TILE) {
        const int rowEnd = std::min(height, rowStart + TILE);
        for (int columnStart = 0; columnStart < width; columnStart += TILE) {
            const int columnEnd = std::min(width, columnStart + TILE);
            for (int column = columnStart; column < columnEnd; column += 2) {
                const size_t left = static_cast<size_t>(column) * height;
                const size_t right = left + height;
                const bool pair = column + 1 < width;
                for (int row = rowStart; row < rowEnd; row++) {
                    const ptrdiff_t at = (row / 2) * chromaStride + (column / 2) * chromaStep;
                    const int u = blueDifference[at];
                    const int v = redDifference[at];
                    const int red = table.rv[v];
                    const int green = -table.gu[u] - table.gv[v];
                    const int blue = table.bu[u];
                    const uint8_t* y = luma + row * lumaStride + column;
                    const int first = table.y[y[0]];
                    reds[left + row] = clampByte(first + red);
                    greens[left + row] = clampByte(first + green);
                    blues[left + row] = clampByte(first + blue);
                    if (pair) {
                        const int second = table.y[y[1]];
                        reds[right + row] = clampByte(second + red);
                        greens[right + row] = clampByte(second + green);
                        blues[right + row] = clampByte(second + blue);
                    }
                }
            }
        }
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
