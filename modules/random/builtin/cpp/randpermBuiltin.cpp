//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "randpermBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "RandPerm.hpp"
#include <cmath>
//=============================================================================
using namespace Nelson;
//=============================================================================
// Values from 2^53 on are no longer all exact in double precision.
static const double maximumN = 9007199254740992.0;
//=============================================================================
static bool
realScalarValue(const ArrayOf& arg, double& value);
//=============================================================================
// p = randperm(n)
// p = randperm(n, k)
ArrayOfVector
Nelson::RandomGateway::randpermBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    double n = 0;
    if (!argIn[0].isEmpty()) {
        if (!realScalarValue(argIn[0], n) || !std::isfinite(n) || std::floor(n) != n) {
            Error(L"Nelson:randperm:invalidN", L"N must be a real finite integer scalar.");
        }
    }
    if (n >= maximumN) {
        Error(L"Nelson:randperm:nTooLarge", L"N must be below 2^53.");
    }
    if (n < 0) {
        n = 0;
    }
    ArrayOfVector retval;
    if (argIn.size() == 1) {
        retval << RandPerm(static_cast<int64_t>(n));
        return retval;
    }
    double k = 0;
    if (!realScalarValue(argIn[1], k) || !std::isfinite(k) || k < 0 || std::floor(k) != k) {
        Error(L"Nelson:randperm:invalidK", L"K must be a nonnegative integer scalar.");
    }
    if (k > n) {
        Error(L"Nelson:randperm:kTooLarge", L"K cannot exceed N.");
    }
    retval << RandPerm(static_cast<int64_t>(n), static_cast<int64_t>(k));
    return retval;
}
//=============================================================================
// Value of a real numeric, logical or character scalar (sparse included).
bool
realScalarValue(const ArrayOf& arg, double& value)
{
    if (!(arg.isNumeric() || arg.isLogical() || arg.isCharacterArray()) || !arg.isScalar()
        || arg.isComplex()) {
        return false;
    }
    ArrayOf converted(arg);
    if (converted.isSparse()) {
        converted.makeDense();
    }
    converted.promoteType(NLS_DOUBLE);
    value = static_cast<const double*>(converted.dataPointer())[0];
    return true;
}
//=============================================================================
