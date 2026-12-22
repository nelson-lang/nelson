//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include "ArrayOf.hpp"
#include "Rng.hpp"
//=============================================================================
namespace Nelson::RandomGateway {
//=============================================================================
// rand('state'), rand('state', value) and the same forms with 'seed' or 'twister',
// and those of randn with 'state' or 'seed'. The two functions have separate states.
// Returns false when the arguments use another syntax.
bool
evaluateLegacySyntax(
    RngLegacyStream stream, int nLhs, const ArrayOfVector& argIn, ArrayOfVector& retval);
//=============================================================================
} // namespace Nelson::RandomGateway
//=============================================================================
