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
#include <string>
#include <vector>
#include "ArrayOf.hpp"
#include "nlsLinear_algebra_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Eigenvalues of a (quasi) triangular matrix, in the order of its diagonal.
NLSLINEAR_ALGEBRA_IMPEXP ArrayOf
SchurEigenvalues(const ArrayOf& T);
//=============================================================================
// Eigenvalues of a (quasi) triangular pair, in the order of its diagonal.
NLSLINEAR_ALGEBRA_IMPEXP ArrayOf
SchurEigenvalues(const ArrayOf& AA, const ArrayOf& BB);
//=============================================================================
NLSLINEAR_ALGEBRA_IMPEXP void
ReorderSchur(ArrayOf& U, ArrayOf& T, const ArrayOf& selection);
//=============================================================================
NLSLINEAR_ALGEBRA_IMPEXP void
ReorderGeneralizedSchur(ArrayOf& AA, ArrayOf& BB, ArrayOf& Q, ArrayOf& Z, const ArrayOf& selection);
//=============================================================================
} // namespace Nelson
//=============================================================================
