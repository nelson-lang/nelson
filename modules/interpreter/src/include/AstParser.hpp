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
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
class Evaluator;
// Public AST parsing implementation shared by the interpreter gateway and
// Nelson analysis tools. The gateway remains responsible only for registration.
NLSINTERPRETER_IMPEXP ArrayOfVector
astparseSource(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
} // namespace Nelson
//=============================================================================
