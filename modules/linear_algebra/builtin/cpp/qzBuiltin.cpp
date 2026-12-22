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
#include "GeneralizedSchurDecomposition.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include <algorithm>
#include <cwctype>
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::LinearAlgebraGateway::qzBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 3);
    nargoutcheck(nLhs, 0, 6);
    bool asComplex = true;
    if (argIn.size() == 3) {
        std::wstring option = argIn[2].asWideString();
        std::transform(option.begin(), option.end(), option.begin(),
            [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
        if (option != L"real" && option != L"complex") {
            Error("Nelson:qz:invalidOption", "Third input argument must be 'real' or 'complex'.");
        }
        asComplex = option == L"complex";
    }
    return GeneralizedSchurDecomposition(argIn[0], argIn[1], asComplex, nLhs);
}
//=============================================================================
