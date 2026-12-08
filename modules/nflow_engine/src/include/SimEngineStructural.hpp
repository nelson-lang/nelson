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
//   ModelReference   : params.ModelName names an .nflow file (relative to the
//                      referencing model's folder, diagram "baseDir"). The block
//                      becomes a subsystem holding the referenced model; the
//                      numeric variables of that model, overridden by
//                      params.ParameterArguments, are its own scope
//                      (params.mask). References may nest; a cycle is an error.
//
// Returns an empty string on success, else the error message.
NLSNFLOW_ENGINE_IMPEXP std::string
applyStructuralBlocks(nlohmann::json& diagram);
//=============================================================================
// Params.Commented of a block: "on" removes the block and every connection
// touching it; "through" bypasses it (the source of its input port 0 feeds what
// its output port 0 drove), then removes it. Recurses into subsystems.
NLSNFLOW_ENGINE_IMPEXP void
applyCommentedBlocks(nlohmann::json& diagram);
//=============================================================================
// The structure a run or a code generation works on: the document brought to
// the current format (migrateDiagram; a refused format is an error), commented
// blocks applied, then variants and model references resolved
// (applyStructuralBlocks), then commented blocks applied again inside the
// resolved content; the Port numbers and the masks checked; every SampleTime resolved to a number
// (-1 inherited, 0 continuous, inf constant, a positive period; a text evaluated on the model
// variables; sampleTimeUnresolved, sampleTimeOffsetUnsupported and
// invalidSampleTime otherwise). Returns an empty string on success, else the
// error message.
NLSNFLOW_ENGINE_IMPEXP std::string
resolveDiagramStructure(nlohmann::json& diagram);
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
