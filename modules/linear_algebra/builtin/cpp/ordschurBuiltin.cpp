//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ordschurBuiltin.hpp"
#include "SchurReordering.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::ordschurBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 3);
    nargoutcheck(nLhs, 0, 2);
    ArrayOf U = argIn[0];
    ArrayOf T = argIn[1];
    ReorderSchur(U, T, argIn[2]);
    ArrayOfVector retval;
    retval << U;
    if (nLhs > 1) {
        retval << T;
    }
    return retval;
}
//=============================================================================
