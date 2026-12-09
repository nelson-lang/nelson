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
ArrayOfVector
nflow_validateBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
ArrayOfVector
nflow_validateLibraryBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
// The block registry checks every external library manifest against the
// nflow-3 library schema before loading it (installed by the module gateway,
// removed when the module is unloaded).
void
installLibraryManifestCheck();
void
removeLibraryManifestCheck();
} // namespace Nelson::NFlowGateway
//=============================================================================
