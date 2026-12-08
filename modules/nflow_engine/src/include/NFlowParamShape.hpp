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
#include <nlohmann/json.hpp>
#include <string>
#include <unordered_map>
#include "nlsNflow_engine_exports.h"
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// Whether a block parameter is a numeric expression: the kind the library
// manifest declares in paramSpecs, else (no paramSpecs for the block) a
// parameter whose default value is a number. Unknown block types: false.
NLSNFLOW_ENGINE_IMPEXP bool
isExpressionParam(const std::string& type, const std::string& name);
//=============================================================================
// Whether an expression text evaluates, over the given variables, to an
// array (a scalar included) of finite numbers: "[1 2; 3 4]", "K * [1 2]", an
// array variable "N". The block readers evaluate the text the same way.
NLSNFLOW_ENGINE_IMPEXP bool
expressionResolves(
    const std::string& text, const std::unordered_map<std::string, double>& variables);
//=============================================================================
// Whether an expression text means "automatic" rather than a value: blank, or
// the empty matrix "[]" (an Outport InitialOutput, Scope limits, Reshape
// dimensions). The block reads it as its own default, by design.
NLSNFLOW_ENGINE_IMPEXP bool
isAutomaticParamText(const std::string& text);
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
