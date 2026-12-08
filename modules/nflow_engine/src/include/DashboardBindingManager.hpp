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
#include "SimEngineTypes.hpp"
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
struct DashboardBindingDiagnostic
{
    std::string blockId;
    std::string message;
};
//=============================================================================
std::vector<DashboardBindingDiagnostic>
validateDashboardBindings(
    std::vector<Block>& blocks, std::vector<BlockState>& states, const ValMap& variables);
//=============================================================================
bool
applyDashboardBindingValue(std::vector<Block>& blocks, std::vector<BlockState>& states,
    ValMap& variables, const json& event, DashboardBindingDiagnostic& diagnostic);
//=============================================================================
// Stores a diagram variable in the variable map: a number under its name, an
// array element by element under "name(i)" (a row vector) or "name(i,j)" (a
// matrix). This is the storage the ExprEngine reads back: in an expression,
// the bare name gives the whole array with its shape, and name(i) / name(i,j)
// index it. A dashboard binding writes one element through the same keys.
void
flattenDashboardVariable(
    const std::string& name, const json& value, ValMap& variables, std::vector<size_t> path = {});
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
