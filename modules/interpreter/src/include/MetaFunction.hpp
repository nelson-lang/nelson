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
#include <string>
#include <utility>
#include <vector>
//=============================================================================
namespace Nelson {
class Evaluator;
NLSINTERPRETER_IMPEXP std::pair<std::string, std::string>
getFunctionDescriptionsFromLines(const std::vector<std::string>& utf8Lines, size_t sourceStartLine);
NLSINTERPRETER_IMPEXP ArrayOfVector
metaFunction(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
} // namespace Nelson
//=============================================================================
