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
#include "ellipjBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "EllipticFunctions.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "OverloadRequired.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::SpecialFunctionsGateway::ellipjBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 2, 3);
    nargoutcheck(nLhs, 0, 3);
    bool hasTolerance = false;
    double tolerance = 0.;
    if (argIn.size() == 3) {
        ArrayOf param3 = argIn[2];
        if (!param3.isScalar() || !param3.isNumeric() || param3.isComplex() || param3.isSparse()) {
            Error("Nelson:ellipj:invalidTolerance", "TOL must be a real nonnegative scalar.");
        }
        tolerance = param3.asDoubleScalar();
        if (std::isnan(tolerance) || tolerance < 0.) {
            Error("Nelson:ellipj:invalidTolerance", "TOL must be a real nonnegative scalar.");
        }
        hasTolerance = true;
    }
    bool needToOverload = false;
    ArrayOf SN;
    ArrayOf CN;
    ArrayOf DN;
    JacobiEllipticFunctions(
        argIn[0], argIn[1], hasTolerance, tolerance, SN, CN, DN, needToOverload);
    if (needToOverload) {
        OverloadRequired("ellipj");
    }
    retval << SN;
    if (nLhs > 1) {
        retval << CN;
    }
    if (nLhs > 2) {
        retval << DN;
    }
    return retval;
}
//=============================================================================
