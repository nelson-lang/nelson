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
#include "ellipkeBuiltin.hpp"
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
Nelson::SpecialFunctionsGateway::ellipkeBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 2);
    bool hasTolerance = false;
    double tolerance = 0.;
    if (argIn.size() == 2) {
        ArrayOf param2 = argIn[1];
        if (!param2.isScalar() || !param2.isNumeric() || param2.isComplex() || param2.isSparse()) {
            Error("Nelson:ellipke:invalidTolerance", "TOL must be a real nonnegative scalar.");
        }
        tolerance = param2.asDoubleScalar();
        if (std::isnan(tolerance) || tolerance < 0.) {
            Error("Nelson:ellipke:invalidTolerance", "TOL must be a real nonnegative scalar.");
        }
        hasTolerance = true;
    }
    bool needToOverload = false;
    bool computeE = (nLhs > 1);
    ArrayOf K;
    ArrayOf E;
    CompleteEllipticIntegrals(argIn[0], hasTolerance, tolerance, computeE, K, E, needToOverload);
    if (needToOverload) {
        OverloadRequired("ellipke");
    }
    retval << K;
    if (computeE) {
        retval << E;
    }
    return retval;
}
//=============================================================================
