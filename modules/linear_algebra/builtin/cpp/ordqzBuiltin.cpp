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
#include "OverloadRequired.hpp"
#include "SchurOrderingArgument.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// [AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, select)
// [AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, keyword)
// [AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, clusters)
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::ordqzBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5, 5);
    nargoutcheck(nLhs, 0, 4);
    for (size_t k = 0; k < 4; ++k) {
        if (schurFactorNeedsOverload(argIn[k])) {
            OverloadRequired("ordqz");
        }
    }
    SchurOrdering ordering = schurOrderingFromArgument(argIn[4]);
    ArrayOf AAS;
    ArrayOf BBS;
    ArrayOf QS;
    ArrayOf ZS;
    GeneralizedSchurReordering(
        argIn[0], argIn[1], argIn[2], argIn[3], ordering, argIn[4], AAS, BBS, QS, ZS);
    ArrayOfVector retval;
    retval << AAS;
    if (nLhs > 1) {
        retval << BBS;
    }
    if (nLhs > 2) {
        retval << QS;
    }
    if (nLhs > 3) {
        retval << ZS;
    }
    return retval;
}
//=============================================================================
