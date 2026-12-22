//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ordqzBuiltin.hpp"
#include "SchurReordering.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::ordqzBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5, 5);
    nargoutcheck(nLhs, 0, 4);
    ArrayOf AA = argIn[0];
    ArrayOf BB = argIn[1];
    ArrayOf Q = argIn[2];
    ArrayOf Z = argIn[3];
    ReorderGeneralizedSchur(AA, BB, Q, Z, argIn[4]);
    ArrayOfVector retval;
    retval << AA;
    if (nLhs > 1) {
        retval << BB;
    }
    if (nLhs > 2) {
        retval << Q;
    }
    if (nLhs > 3) {
        retval << Z;
    }
    return retval;
}
//=============================================================================
