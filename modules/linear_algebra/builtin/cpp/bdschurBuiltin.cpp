//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "bdschurBuiltin.hpp"
#include "InvariantSubspaces.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// Internal helper of the control_system module
ArrayOfVector
Nelson::LinearAlgebraGateway::bdschurBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 3);
    ArrayOf A = argIn[0];
    ArrayOf condMax = argIn[1];
    condMax.promoteType(NLS_DOUBLE);
    return BlockDiagonalSchur(A, *static_cast<const double*>(condMax.dataPointer()));
}
//=============================================================================
