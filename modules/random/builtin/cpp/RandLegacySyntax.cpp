//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "RandLegacySyntax.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
namespace Nelson::RandomGateway {
//=============================================================================
bool
evaluateLegacySyntax(
    RngLegacyStream stream, int nLhs, const ArrayOfVector& argIn, ArrayOfVector& retval)
{
    if (argIn.empty() || argIn.size() > 2
        || !(argIn[0].isRowVectorCharacterArray() || argIn[0].isScalarStringArray())) {
        return false;
    }
    const std::wstring option = argIn[0].asWideString();
    RngLegacyMethod method;
    if (option == L"state") {
        method = RngLegacyMethod::State;
    } else if (option == L"seed") {
        method = RngLegacyMethod::Seed;
    } else if (option == L"twister" && stream == RngLegacyStream::Uniform) {
        method = RngLegacyMethod::Twister;
    } else {
        return false;
    }
    if (argIn.size() == 1) {
        retval << RngGetLegacyState(stream, method);
        return true;
    }
    nargoutcheck(nLhs, 0, 0);
    if (!RngSetLegacyState(stream, method, argIn[1])) {
        Error(L"Nelson:random:invalidLegacyState",
            L"A scalar seed or a state returned by the same syntax expected.");
    }
    return true;
}
//=============================================================================
} // namespace Nelson::RandomGateway
//=============================================================================
