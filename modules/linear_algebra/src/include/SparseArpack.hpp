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
NLSLINEAR_ALGEBRA_IMPEXP ArrayOfVector
EigsSparseDouble(int nLhs, const ArrayOfVector& argIn, bool singlePrecision = false);
//=============================================================================
NLSLINEAR_ALGEBRA_IMPEXP ArrayOfVector
SvdsSparseDouble(int nLhs, const ArrayOfVector& argIn, bool singlePrecision = false);
//=============================================================================
// validates the 'MaxIterations', 'SubspaceDimension' and 'Tolerance' name-value options of
// eigs/svds (functionName: L"eigs" or L"svds") and returns the positional arguments (A, k, sigma)
NLSLINEAR_ALGEBRA_IMPEXP ArrayOfVector
SparseArpackPositionalArguments(const ArrayOfVector& argIn, const std::wstring& functionName);
//=============================================================================
} // namespace Nelson
//=============================================================================
