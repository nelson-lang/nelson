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
// Returns { X, L, OK }: stabilizing solution and closed loop eigenvalues of a
// Riccati equation. S and E may be empty.
NLSLINEAR_ALGEBRA_IMPEXP ArrayOfVector
SolveRiccati(const ArrayOf& A, const ArrayOf& B, const ArrayOf& Q, const ArrayOf& R,
    const ArrayOf& S, const ArrayOf& E, bool isDiscrete);
//=============================================================================
// Returns { X, D, BLKS } with D = X \ A * X block diagonal and Schur.
NLSLINEAR_ALGEBRA_IMPEXP ArrayOfVector
BlockDiagonalSchur(ArrayOf A, double condMax);
//=============================================================================
} // namespace Nelson
//=============================================================================
