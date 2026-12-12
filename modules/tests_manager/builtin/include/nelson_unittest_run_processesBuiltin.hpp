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
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson::TestsManagerGateway {
//=============================================================================
ArrayOfVector
nelson_unittest_run_processesBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
ArrayOfVector
nelson_unittest_process_supervisor_startBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
ArrayOfVector
nelson_unittest_process_supervisor_pollBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
ArrayOfVector
nelson_unittest_process_supervisor_stopBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson::TestsManagerGateway
//=============================================================================
