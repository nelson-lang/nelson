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
#include "nlsNflow_engine_exports.h"
#include "NFlowFormatMigration.hpp"
#include <nlohmann/json.hpp>
#include <string>
#include <unordered_map>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// Structural blocks resolved before the run, at every subsystem level:
//
//   variantSubsystem : params.Variants lists the choices, each
//                      { "name", "condition", "subsystem" }. The active choice is
//                      params.LabelModeActiveChoice when set (label mode), else
//                      the first whose condition holds (expression mode, over
//                      the model variables and enclosing mask parameters); a
//                      choice with the condition "(default)" is taken when no
//                      other holds. The block becomes a subsystem holding the
//                      active choice (params.ActiveVariant names it).
//   modelReference   : params.ModelName names an .nflow file (relative to the
//                      referencing model's folder, diagram "baseDir"). The block
//                      becomes a subsystem holding the referenced model; the
//                      numeric variables of that model, overridden by
//                      params.ParameterArguments, are its own scope
//                      (maskParameters). References may nest; a cycle is an error.
//
// Returns an empty string on success, else the error message.
NLSNFLOW_ENGINE_IMPEXP std::string
applyStructuralBlocks(nlohmann::json& diagram);
//=============================================================================
// Evaluates a variant control condition: arithmetic operands (the engine
// expression language) combined with == ~= != < <= > >= && || ! and
// parentheses; true and false are 1 and 0. Throws std::runtime_error.
NLSNFLOW_ENGINE_IMPEXP bool
evalVariantCondition(
    const std::string& condition, const std::unordered_map<std::string, double>& variables);
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
