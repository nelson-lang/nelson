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
#include "nlsSpecial_functions_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Complete elliptic integrals of the first (K) and second (E) kind of the
// parameter M. E is computed only when computeE is true.
NLSSPECIAL_FUNCTIONS_IMPEXP void
CompleteEllipticIntegrals(const ArrayOf& M, bool hasTolerance, double tolerance, bool computeE,
    ArrayOf& K, ArrayOf& E, bool& needToOverload);
//=============================================================================
// Jacobi elliptic functions sn, cn and dn of the argument U and parameter M.
NLSSPECIAL_FUNCTIONS_IMPEXP void
JacobiEllipticFunctions(const ArrayOf& U, const ArrayOf& M, bool hasTolerance, double tolerance,
    ArrayOf& SN, ArrayOf& CN, ArrayOf& DN, bool& needToOverload);
//=============================================================================
} // namespace Nelson
//=============================================================================
