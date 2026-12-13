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
 * Generalized Schur (QZ) decomposition of a pair of square matrices:
 * Q * A * Z = AA and Q * B * Z = BB.
 * Returns AA, BB, Q, Z and, when nLhs is greater than 4, the right and left
 * generalized eigenvectors V and W.
 * realMode keeps a real quasitriangular form for real inputs.
 */
NLSLINEAR_ALGEBRA_IMPEXP ArrayOfVector
GeneralizedSchurDecomposition(const ArrayOf& A, const ArrayOf& B, bool realMode, int nLhs);
//=============================================================================
} // namespace Nelson
//=============================================================================
