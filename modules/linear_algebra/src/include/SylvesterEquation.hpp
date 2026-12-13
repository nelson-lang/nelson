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
#include "ArrayOf.hpp"
#include "nlsLinear_algebra_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
/**
 * Solves the Sylvester equation A * X + X * B = C for X.
 * A is m-by-m, B is n-by-n, C and X are m-by-n.
 */
NLSLINEAR_ALGEBRA_IMPEXP ArrayOf
SylvesterEquation(const ArrayOf& A, const ArrayOf& B, const ArrayOf& C);
//=============================================================================
} // namespace Nelson
//=============================================================================
