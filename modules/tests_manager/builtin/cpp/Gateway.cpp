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
#if !defined(NELSON_TESTS_MANAGER_INLINE_ONLY)
#include "nelson_unittest_cleanup_processesBuiltin.hpp"
#include "nelson_unittest_run_processesBuiltin.hpp"
#include "nelson_unittest_worker_emitBuiltin.hpp"
#include "nelson_unittest_worker_receiveBuiltin.hpp"
#include "TestProcessSupervisor.hpp"
#endif
#include "nelson_unittest_parsetagsBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"tests_manager";
//=============================================================================
static const nlsGateway gateway[] = {
#if !defined(NELSON_TESTS_MANAGER_INLINE_ONLY)
    { "nelson.unittest.internal.cleanupProcesses",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_cleanup_processesBuiltin, 1, 1 },
#endif
    { "nelson.unittest.internal.parsetags",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_parsetagsBuiltin, -1, -1 },
#if !defined(NELSON_TESTS_MANAGER_INLINE_ONLY)
    { "nelson.unittest.internal.runProcesses",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_run_processesBuiltin, 1, 2 },
    { "nelson.unittest.internal.processSupervisorStart",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_process_supervisor_startBuiltin, 1,
        2 },
    { "nelson.unittest.internal.processSupervisorPoll",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_process_supervisor_pollBuiltin, 1,
        2 },
    { "nelson.unittest.internal.processSupervisorStop",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_process_supervisor_stopBuiltin, 1,
        1 },
    { "nelson.unittest.internal.workerReceive",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_worker_receiveBuiltin, 1, 0 },
    { "nelson.unittest.internal.workerEmit",
        (ptrBuiltin)Nelson::TestsManagerGateway::nelson_unittest_worker_emitBuiltin, 1, 1 },
#endif
};
//=============================================================================
NLS_GATEWAY_FUNC(gateway)
//=============================================================================
static bool
finishTestsManagerModule(Nelson::Evaluator*)
{
#if !defined(NELSON_TESTS_MANAGER_INLINE_ONLY)
    Nelson::TestsManager::stopAllTestProcessSupervisors();
#endif
    return true;
}
//=============================================================================
NLS_GATEWAY_REMOVE_EXTENDED(gateway, (void*)finishTestsManagerModule)
//=============================================================================
