//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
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
#include "Evaluator.hpp"
#include "FunctionDef.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Finds a function of the private folder of the graphics functions, which the engine
// calls (chart refresh, function line sampling) while keeping it out of the public API.
NLSGRAPHICS_IMPEXP bool
lookupGraphicsPrivateFunction(
    Evaluator* eval, const std::string& functionName, FunctionDefPtr& funcDef);
//=============================================================================
} // namespace Nelson
//=============================================================================
