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
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
ArrayOfVector
save_systemBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
// nelson.nflow.internal.modelJson(model) -> JSON text of a loaded model, without saving it
ArrayOfVector
nflow_modelJsonBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
