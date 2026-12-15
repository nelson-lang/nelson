//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "AstVersion.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace {
// The public AST schema version is independent from the Nelson release number.
constexpr const char* AST_SCHEMA_VERSION = "1.4.0";
}
//=============================================================================
ArrayOfVector
Nelson::astVersion(Evaluator* /*eval*/, int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 1);
    nargincheck(argIn, 0, 0);
    return ArrayOfVector { ArrayOf::characterArray(AST_SCHEMA_VERSION) };
}
//=============================================================================
