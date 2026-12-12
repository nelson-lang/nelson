//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NelsonGateway.hpp"
#include "Rng.hpp"
#include "randBuiltin.hpp"
#include "randiBuiltin.hpp"
#include "randnBuiltin.hpp"
#include "randpermBuiltin.hpp"
#include "rngBuiltin.hpp"
#include "rng_evalBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"random";
//=============================================================================
static const nlsGateway gateway[] = {
    { "rand", (ptrBuiltin)Nelson::RandomGateway::randBuiltin, 1, -1,
        CPP_BUILTIN_WITH_EVALUATOR_NO_CALLER_WORKSPACE },
    { "randi", (ptrBuiltin)Nelson::RandomGateway::randiBuiltin, 1, -1,
        CPP_BUILTIN_WITH_EVALUATOR_NO_CALLER_WORKSPACE },
    { "randn", (ptrBuiltin)Nelson::RandomGateway::randnBuiltin, 1, -1,
        CPP_BUILTIN_WITH_EVALUATOR_NO_CALLER_WORKSPACE },
    { "randperm", (ptrBuiltin)Nelson::RandomGateway::randpermBuiltin, 1, 2, CPP_BUILTIN },
    { "rng", (ptrBuiltin)Nelson::RandomGateway::rngBuiltin, 2, 1, CPP_BUILTIN },
    { "nelson.math.internal.rngEval", (ptrBuiltin)Nelson::RandomGateway::rng_evalBuiltin, -1, -1,
        CPP_BUILTIN_WITH_EVALUATOR },
};
//=============================================================================
static bool
initializeRandModule(Nelson::Evaluator* eval)
{
    RngRegisterThreadEngines();
    RngSetDefault();
    return true;
}
//=============================================================================
static bool
finishRandModule(Nelson::Evaluator* eval)
{
    RngUnregisterThreadEngines();
    RngDelete();
    return true;
}
//=============================================================================
NLS_GATEWAY_FUNC_EXTENDED_LAZY(gateway, (void*)initializeRandModule)
//=============================================================================
NLS_GATEWAY_REMOVE_EXTENDED(gateway, (void*)finishRandModule)
//=============================================================================
