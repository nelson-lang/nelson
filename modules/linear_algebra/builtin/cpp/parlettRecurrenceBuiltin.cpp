//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "parlettRecurrenceBuiltin.hpp"
#include "ParlettRecurrence.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// F = nelson.math.internal.parlett(T, F, blockSizes)
// Internal primitive of funm.
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::parlettRecurrenceBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 3);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    retval << ParlettRecurrence(argIn[0], argIn[1], argIn[2]);
    return retval;
}
//=============================================================================
