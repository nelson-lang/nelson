//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "moreBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "OutputPaging.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::ConsoleGateway::moreBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 1);
    nargoutcheck(nLhs, 0, 0);
    if (argIn.empty()) {
        setOutputPaging(!isOutputPagingEnabled());
        return {};
    }
    const ArrayOf& param = argIn[0];
    if (param.isRowVectorCharacterArray() || (param.isScalarStringArray())) {
        std::wstring state = param.asWideString();
        if (state == L"on" || state == L"off") {
            setOutputPaging(state == L"on");
            return {};
        }
    } else if (param.isNumeric() && param.isScalar() && !param.isComplex()) {
        double lines = param.asDoubleScalar();
        if (std::isfinite(lines) && lines >= 1 && lines == std::floor(lines)) {
            setOutputPaging(true, static_cast<size_t>(lines));
            return {};
        }
    }
    Error(L"Nelson:console:invalidPagingState",
        L"Argument must be 'on', 'off' or a positive integer number of lines.");
    return {};
}
//=============================================================================
