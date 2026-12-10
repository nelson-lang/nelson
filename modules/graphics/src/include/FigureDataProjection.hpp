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
#include <vector>
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
class GOAxis;
// The figure pixels, from the bottom left in the units of a pick, of data points of an
// axes as the page draws them; NaN for a point outside the view. False when the axes
// is not in a figure.
NLSGRAPHICS_IMPEXP bool
dataPointsToFigurePixels(GOAxis* axis, const std::vector<double>& xs, const std::vector<double>& ys,
    const std::vector<double>& zs, std::vector<double>& px, std::vector<double>& py);
//=============================================================================
} // namespace Nelson
//=============================================================================
