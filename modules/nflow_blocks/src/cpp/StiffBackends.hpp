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
#include <memory>
#include <string>
#include "SolverBackend.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // Native variable-step implicit one-step backends: "ode23s" (Rosenbrock
    // 2(3)), "ode23tb" (TR-BDF2) and "ode23t" (trapezoidal rule with its free
    // interpolant). nullptr for any other name. Internal to nflow_blocks.
    std::unique_ptr<ISolverBackend>
    makeStiffBackend(const std::string& name);
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
