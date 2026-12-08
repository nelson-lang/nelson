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
// __nflow_registerImporter__(extension, handlerName, description, module)
ArrayOfVector
nflow_registerImporterBuiltin(int nLhs, const ArrayOfVector& argIn);
// tf = __nflow_unregisterImporter__(extension)
ArrayOfVector
nflow_unregisterImporterBuiltin(int nLhs, const ArrayOfVector& argIn);
// c = __nflow_importers__() or __nflow_importers__(extension): an N x 4 cell
// {extension, handlerName, description, module}
ArrayOfVector
nflow_importersBuiltin(int nLhs, const ArrayOfVector& argIn);
} // namespace Nelson::NFlowGateway
//=============================================================================
