//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "resolvefunctionBuiltin.hpp"
#include "FunctionResolution.hpp"
//=============================================================================
Nelson::ArrayOfVector
Nelson::InterpreterGateway::resolvefunctionBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    return resolveFunction(eval, nLhs, argIn);
}
//=============================================================================
