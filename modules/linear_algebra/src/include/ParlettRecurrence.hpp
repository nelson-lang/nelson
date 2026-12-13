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
 * Block Parlett recurrence for a function of an upper triangular matrix.
 * T is upper triangular, F holds the function of each diagonal block and
 * blockSizes the size of the consecutive diagonal blocks. Returns F with
 * the blocks above the diagonal filled in.
 */
NLSLINEAR_ALGEBRA_IMPEXP ArrayOf
ParlettRecurrence(const ArrayOf& T, const ArrayOf& F, const ArrayOf& blockSizes);
//=============================================================================
} // namespace Nelson
//=============================================================================
