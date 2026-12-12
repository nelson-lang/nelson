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
#include "VideoFramePixels.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// tiles keep both sides of the transposition in cache
static constexpr size_t TILE = 32;
//=============================================================================
void
planesToRows(const uint8_t* planes, size_t height, size_t width, size_t channels, uint8_t* rows)
{
    const size_t plane = height * width;
    for (size_t rowStart = 0; rowStart < height; rowStart += TILE) {
        const size_t rowEnd = std::min(height, rowStart + TILE);
        for (size_t columnStart = 0; columnStart < width; columnStart += TILE) {
            const size_t columnEnd = std::min(width, columnStart + TILE);
            for (size_t channel = 0; channel < channels; channel++) {
                const uint8_t* source = planes + channel * plane;
                for (size_t column = columnStart; column < columnEnd; column++) {
                    const uint8_t* from = source + column * height;
                    uint8_t* to = rows + column * channels + channel;
                    for (size_t row = rowStart; row < rowEnd; row++) {
                        to[row * width * channels] = from[row];
                    }
                }
            }
        }
    }
}
//=============================================================================
void
rowsToPlanes(const uint8_t* rows, size_t height, size_t width, size_t channels, uint8_t* planes)
{
    const size_t plane = height * width;
    for (size_t rowStart = 0; rowStart < height; rowStart += TILE) {
        const size_t rowEnd = std::min(height, rowStart + TILE);
        for (size_t columnStart = 0; columnStart < width; columnStart += TILE) {
            const size_t columnEnd = std::min(width, columnStart + TILE);
            for (size_t channel = 0; channel < channels; channel++) {
                uint8_t* target = planes + channel * plane;
                for (size_t column = columnStart; column < columnEnd; column++) {
                    uint8_t* to = target + column * height;
                    const uint8_t* from = rows + column * channels + channel;
                    for (size_t row = rowStart; row < rowEnd; row++) {
                        to[row] = from[row * width * channels];
                    }
                }
            }
        }
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
