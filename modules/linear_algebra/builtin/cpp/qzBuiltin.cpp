//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "qzBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "OverloadRequired.hpp"
#include "GeneralizedSchurDecomposition.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// [AA, BB, Q, Z] = qz(A, B)
// [AA, BB, Q, Z, V, W] = qz(A, B)
// [...] = qz(A, B, mode)
//=============================================================================
static bool
needsOverload(const ArrayOf& value)
{
    return value.isReferenceType() || value.isSparse() || value.isLogical()
        || value.isCharacterArray() || value.isIntegerType();
}
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::qzBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 3);
    nargoutcheck(nLhs, 0, 6);
    if (needsOverload(argIn[0]) || needsOverload(argIn[1])) {
        OverloadRequired("qz");
    }
    bool realMode = false;
    if (argIn.size() == 3) {
        const ArrayOf& mode = argIn[2];
        std::wstring text;
        if (mode.isRowVectorCharacterArray() || mode.isScalarStringArray()) {
            text = mode.asWideString();
        }
        if (text == L"real") {
            realMode = true;
        } else if (text != L"complex") {
            Error(L"Nelson:qz:invalidOption", L"Third input argument must be 'real' or 'complex'.");
        }
    }
    ArrayOfVector results = GeneralizedSchurDecomposition(argIn[0], argIn[1], realMode, nLhs);
    ArrayOfVector retval;
    size_t count = static_cast<size_t>(std::max(nLhs, 1));
    for (size_t k = 0; k < count && k < results.size(); ++k) {
        retval << results[k];
    }
    return retval;
}
//=============================================================================
