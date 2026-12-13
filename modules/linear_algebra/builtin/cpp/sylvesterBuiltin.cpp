//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "sylvesterBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "OverloadRequired.hpp"
#include "SylvesterEquation.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// X = sylvester(A, B, C)
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::sylvesterBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 3);
    nargoutcheck(nLhs, 0, 1);
    for (size_t k = 0; k < argIn.size(); ++k) {
        if (argIn[k].isReferenceType() || argIn[k].isLogical() || argIn[k].isCharacterArray()
            || argIn[k].isIntegerType()) {
            OverloadRequired("sylvester");
        }
        if (argIn[k].isSparse()) {
            Error(L"Nelson:sylvester:sparseNotSupported", L"Sparse inputs are not supported.");
        }
    }
    ArrayOfVector retval;
    retval << SylvesterEquation(argIn[0], argIn[1], argIn[2]);
    return retval;
}
//=============================================================================
