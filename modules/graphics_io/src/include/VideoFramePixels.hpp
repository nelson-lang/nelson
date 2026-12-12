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
// A frame stored by columns, one plane per channel (an HxWxC array), to rows from the
// top with the channels of a pixel side by side; and back.
NLSGRAPHICS_IO_IMPEXP void
planesToRows(const uint8_t* planes, size_t height, size_t width, size_t channels, uint8_t* rows);
NLSGRAPHICS_IO_IMPEXP void
rowsToPlanes(const uint8_t* rows, size_t height, size_t width, size_t channels, uint8_t* planes);
//=============================================================================
} // namespace Nelson
//=============================================================================
