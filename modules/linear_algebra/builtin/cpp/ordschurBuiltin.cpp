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
#include "OverloadRequired.hpp"
#include "SchurOrderingArgument.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// [US, TS] = ordschur(U, T, select)
// [US, TS] = ordschur(U, T, keyword)
// [US, TS] = ordschur(U, T, clusters)
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::ordschurBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 3);
    nargoutcheck(nLhs, 0, 2);
    if (schurFactorNeedsOverload(argIn[0]) || schurFactorNeedsOverload(argIn[1])) {
        OverloadRequired("ordschur");
    }
    SchurOrdering ordering = schurOrderingFromArgument(argIn[2]);
    ArrayOf US;
    ArrayOf TS;
    SchurReordering(argIn[0], argIn[1], ordering, argIn[2], US, TS);
    ArrayOfVector retval;
    retval << US;
    if (nLhs > 1) {
        retval << TS;
    }
    return retval;
}
//=============================================================================
