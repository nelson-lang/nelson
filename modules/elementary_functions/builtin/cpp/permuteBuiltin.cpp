//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <array>
#include "Dimensions.hpp"
#include "permuteBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "Permute.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "OverloadRequired.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::ElementaryFunctionsGateway::permuteBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 1);
    ArrayOf param2 = argIn[1];
    std::vector<indexType> permutationVector = param2.asIndexVector();

    const auto axisCount = permutationVector.size();
    if (axisCount < static_cast<size_t>(argIn[0].dimensions().length())) {
        Error(L"Nelson:elementary_functions:ORDERLeastNElementsN",
            L"ORDER must have at least N elements for an N-D array.");
    }
    if (axisCount > maxDims) {
        Error(L"Nelson:elementary_functions:tooManyDimensions", L"Too many dimensions!");
    }
    std::array<bool, maxDims> seen {};
    for (indexType axis : permutationVector) {
        if (axis < 1 || static_cast<size_t>(axis) > axisCount || seen[axis - 1]) {
            Error(L"Nelson:elementary_functions:secondArgumentValidPermutation",
                L"Second argument is not a valid permutation.");
        }
        seen[axis - 1] = true;
    }
    bool needToOverload = false;
    ArrayOf res = Permute(argIn[0], permutationVector, needToOverload);
    if (needToOverload) {
        OverloadRequired("permute");
    } else {
        retval << res;
    }
    return retval;
}
//=============================================================================
