//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ordeigBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "OverloadRequired.hpp"
#include "SchurReordering.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// E = ordeig(T)
// E = ordeig(AA, BB)
//=============================================================================
static bool
needsOverload(const ArrayOf& value)
{
    return value.isReferenceType() || value.isSparse() || value.isLogical()
        || value.isCharacterArray() || value.isIntegerType();
}
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::ordeigBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    for (size_t k = 0; k < argIn.size(); ++k) {
        if (needsOverload(argIn[k])) {
            OverloadRequired("ordeig");
        }
    }
    ArrayOfVector retval;
    if (argIn.size() == 1) {
        retval << OrderedEigenvalues(argIn[0]);
    } else {
        retval << OrderedEigenvalues(argIn[0], argIn[1]);
    }
    return retval;
}
//=============================================================================
