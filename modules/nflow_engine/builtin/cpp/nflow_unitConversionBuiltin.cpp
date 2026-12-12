//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nflow_unitConversionBuiltin.hpp"
#include "NFlowUnits.hpp"
#include "Error.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include <string>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
// [gain, bias, ok, message] = nelson.nflow.internal.unitConversion(fromUnit, toUnit)
//   Factors of the Unit Conversion block: to = gain * from + bias. ok is false
//   (with a message) when a unit is unknown or the units are not compatible.
ArrayOfVector
nflow_unitConversionBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 4);
    const std::string from = argIn[0].asUtf8String();
    const std::string to = argIn[1].asUtf8String();
    double gain = 1.0;
    double bias = 0.0;
    std::string message;
    const bool ok = NFlow::unitConversionFactors(from, to, gain, bias, message);
    ArrayOfVector retval;
    retval << ArrayOf::doubleScalar(gain);
    retval << ArrayOf::doubleScalar(bias);
    retval << ArrayOf::logicalScalar(ok);
    retval << ArrayOf::characterArray(message);
    return retval;
}
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
