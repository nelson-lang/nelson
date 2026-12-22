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
// Returns { AA, BB, Q, Z, V, W } limited to nLhs values, with Q * A * Z = AA and Q * B * Z = BB.
NLSLINEAR_ALGEBRA_IMPEXP ArrayOfVector
GeneralizedSchurDecomposition(ArrayOf A, ArrayOf B, bool asComplex, int nLhs);
//=============================================================================
} // namespace Nelson
//=============================================================================
