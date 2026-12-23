//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "isComputedEmptyBuiltin.hpp"
#include "LiteralEmptyValue.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// true for the empty value of a statement such as A(...) = e, false in a direct call of subsasgn.
ArrayOfVector
Nelson::InterpreterGateway::isComputedEmptyBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 1);
    nargincheck(argIn, 1, 1);
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(emptyValueOrigin(argIn[0]) == EmptyValueOrigin::Computed);
    return retval;
}
//=============================================================================
