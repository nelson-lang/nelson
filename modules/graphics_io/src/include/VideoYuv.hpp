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
#include <cstddef>
#include <cstdint>
#include "nlsGraphics_io_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// An HxWx3 frame stored by columns (one plane per channel) to YUV 4:2:0, BT.709 or BT.601 of
// limited range: chroma samples are chromaStep bytes apart (2 for NV12, U and V interleaved; 1
// for I420); width and height are even.
NLSGRAPHICS_IO_IMPEXP void
planarRgbToYuv420(const uint8_t* planes, int width, int height, uint8_t* luma, ptrdiff_t lumaStride,
    uint8_t* blueDifference, uint8_t* redDifference, ptrdiff_t chromaStride, int chromaStep,
    bool bt709);
//=============================================================================
// the matrix decoders assume when a stream does not say it: BT.709 from 720 rows
inline bool
defaultBt709(int height)
{
    return height >= 720;
}
//=============================================================================
// YUV 4:2:0 to an HxWx3 frame stored by columns: BT.709 or BT.601, of limited or full range.
NLSGRAPHICS_IO_IMPEXP void
yuv420ToPlanarRgb(const uint8_t* luma, ptrdiff_t lumaStride, const uint8_t* blueDifference,
    const uint8_t* redDifference, ptrdiff_t chromaStride, int chromaStep, int width, int height,
    bool bt709, bool fullRange, uint8_t* planes);
//=============================================================================
} // namespace Nelson
//=============================================================================
