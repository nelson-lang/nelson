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
#include "NelsonGateway.hpp"
//=============================================================================
namespace Nelson::NFlowSspGateway {
//=============================================================================
ArrayOfVector
nflow_ssp_xmlreadBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
ArrayOfVector
nflow_ssp_xmlparseBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
ArrayOfVector
nflow_ssp_xmlwriteBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
ArrayOfVector
nflow_ssp_xsdvalidateBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson::NFlowSspGateway
//=============================================================================
