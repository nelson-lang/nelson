//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "riccatiBuiltin.hpp"
#include "InvariantSubspaces.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// Internal helper of the control_system module
ArrayOfVector
Nelson::LinearAlgebraGateway::riccatiBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 7, 7);
    nargoutcheck(nLhs, 0, 3);
    ArrayOf discrete = argIn[6];
    discrete.promoteType(NLS_DOUBLE);
    return SolveRiccati(argIn[0], argIn[1], argIn[2], argIn[3], argIn[4], argIn[5],
        *static_cast<const double*>(discrete.dataPointer()) != 0);
}
//=============================================================================
