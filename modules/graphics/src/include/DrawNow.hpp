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
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
enum class DrawNowMode
{
    Immediate,
    LimitRate
};
//=============================================================================
NLSGRAPHICS_IMPEXP void
drawNow(DrawNowMode mode = DrawNowMode::Immediate);
// Computes the flagged axes of every figure, so the events they raise run with the
// pending callbacks.
NLSGRAPHICS_IMPEXP void
settleDirtyAxesOfFigures();
//=============================================================================
} // namespace Nelson
//=============================================================================
