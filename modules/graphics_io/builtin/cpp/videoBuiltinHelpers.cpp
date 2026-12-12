//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "videoBuiltinHelpers.hpp"
//=============================================================================
namespace Nelson::GraphicsIoGateway {
//=============================================================================
std::vector<uint8_t>
colormapPalette(const ArrayOf& colormap)
{
    std::vector<uint8_t> palette;
    if (colormap.isEmpty()) {
        return palette;
    }
    ArrayOf values = colormap;
    values.promoteType(NLS_DOUBLE);
    const auto* data = static_cast<const double*>(values.dataPointer());
    const indexType rows = values.rows();
    for (indexType row = 0; row < rows; row++) {
        for (indexType column = 0; column < 3; column++) {
            palette.push_back(static_cast<uint8_t>(std::lround(data[row + column * rows] * 255.0)));
        }
    }
    return palette;
}
//=============================================================================
} // namespace Nelson::GraphicsIoGateway
//=============================================================================
