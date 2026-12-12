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
#include "nflow_codeGenerateBuiltin.hpp"
#include "nflowBuiltin.hpp"
#include "nflow_exportFmuBuiltin.hpp"
#include "nflow_simulateBuiltin.hpp"
#include "nflow_linearizeBuiltin.hpp"
#include "nflow_expandVectorBuiltin.hpp"
#include "new_systemBuiltin.hpp"
#include "load_systemBuiltin.hpp"
#include "save_systemBuiltin.hpp"
#include "close_systemBuiltin.hpp"
#include "bdcloseBuiltin.hpp"
#include "bdIsLoadedBuiltin.hpp"
#include "bdIsDirtyBuiltin.hpp"
#include "add_blockBuiltin.hpp"
#include "delete_blockBuiltin.hpp"
#include "add_lineBuiltin.hpp"
#include "delete_lineBuiltin.hpp"
#include "nflow_connectBlocksBuiltin.hpp"
#include "set_paramBuiltin.hpp"
#include "get_paramBuiltin.hpp"
#include "find_systemBuiltin.hpp"
#include "bdrootBuiltin.hpp"
#include "gcsBuiltin.hpp"
#include "gcbBuiltin.hpp"
#include "gcbhBuiltin.hpp"
#include "getNFlowBlockHandleBuiltin.hpp"
#include "getfullnameBuiltin.hpp"
#include "nflow_layoutBuiltin.hpp"
#include "nflow_lineNameBuiltin.hpp"
#include "nflow_unitConversionBuiltin.hpp"
#include "nflow_variantConditionBuiltin.hpp"
#include "nflow_rerouteBuiltin.hpp"
#include "nflow_validateBuiltin.hpp"
#include "nflow_migrateFormatBuiltin.hpp"
#include "nflow_importersBuiltin.hpp"
#include "nflow_addlibrarypathBuiltin.hpp"
#include "nflow_librarypathsBuiltin.hpp"
#include "nflow_rmlibrarypathBuiltin.hpp"
#include "NFlowNelsonBridge.hpp"
#include "SolverBackend.hpp"
#include "SundialsSolverBackend.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"nflow_engine";
//=============================================================================
static const nlsGateway gateway[] = {
    { "nflow", (ptrBuiltin)Nelson::NFlowGateway::nflowBuiltin, 0, 1, CPP_BUILTIN_WITH_EVALUATOR },
    { "nelson.nflow.internal.exportFmuSources",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_exportFmuSourcesBuiltin, 1, 2,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "nflow_codegenerate", (ptrBuiltin)Nelson::NFlowGateway::nflow_codeGenerateBuiltin, 1, 5,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "nelson.nflow.internal.codegenSupport",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_codegenSupportBuiltin, 2, 1, CPP_BUILTIN },
    { "nelson.nflow.internal.codegenAsymmetries",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_codegenAsymmetriesBuiltin, 1, 0, CPP_BUILTIN },
    { "nelson.nflow.internal.codegenToolchain",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_codegenToolchainBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.nflow.internal.simulate", (ptrBuiltin)Nelson::NFlowGateway::nflow_simulateBuiltin, 1,
        2, CPP_BUILTIN_WITH_EVALUATOR },
    // Documented name kept for the help pages and examples.
    { "__nflow_simulate__", (ptrBuiltin)Nelson::NFlowGateway::nflow_simulateBuiltin, 1, 2,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "nelson.nflow.internal.linearize", (ptrBuiltin)Nelson::NFlowGateway::nflow_linearizeBuiltin,
        1, 3, CPP_BUILTIN },
    { "nelson.nflow.internal.expandVector",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_expandVectorBuiltin, 1, 1, CPP_BUILTIN },
    { "new_system", (ptrBuiltin)Nelson::NFlowGateway::new_systemBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.nflow.internal.loadSystem", (ptrBuiltin)Nelson::NFlowGateway::load_systemBuiltin, 1,
        1, CPP_BUILTIN },
    { "nelson.nflow.internal.registerImporter",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_registerImporterBuiltin, 1, 4, CPP_BUILTIN },
    { "nelson.nflow.internal.unregisterImporter",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_unregisterImporterBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.nflow.internal.importers", (ptrBuiltin)Nelson::NFlowGateway::nflow_importersBuiltin,
        1, 1, CPP_BUILTIN },
    { "save_system", (ptrBuiltin)Nelson::NFlowGateway::save_systemBuiltin, 1, 2, CPP_BUILTIN },
    { "nelson.nflow.internal.modelJson", (ptrBuiltin)Nelson::NFlowGateway::nflow_modelJsonBuiltin,
        1, 1, CPP_BUILTIN },
    { "nelson.nflow.internal.unitConversion",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_unitConversionBuiltin, 4, 2, CPP_BUILTIN },
    { "nelson.nflow.internal.variantCondition",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_variantConditionBuiltin, 2, 2, CPP_BUILTIN },
    { "close_system", (ptrBuiltin)Nelson::NFlowGateway::close_systemBuiltin, 0, 2, CPP_BUILTIN },
    { "bdclose", (ptrBuiltin)Nelson::NFlowGateway::bdcloseBuiltin, 0, 1, CPP_BUILTIN },
    { "bdIsLoaded", (ptrBuiltin)Nelson::NFlowGateway::bdIsLoadedBuiltin, 1, 1, CPP_BUILTIN },
    { "bdIsDirty", (ptrBuiltin)Nelson::NFlowGateway::bdIsDirtyBuiltin, 1, 1, CPP_BUILTIN },
    { "add_block", (ptrBuiltin)Nelson::NFlowGateway::add_blockBuiltin, 1, -1, CPP_BUILTIN },
    { "delete_block", (ptrBuiltin)Nelson::NFlowGateway::delete_blockBuiltin, 0, 1, CPP_BUILTIN },
    { "add_line", (ptrBuiltin)Nelson::NFlowGateway::add_lineBuiltin, 1, -1, CPP_BUILTIN },
    { "delete_line", (ptrBuiltin)Nelson::NFlowGateway::delete_lineBuiltin, 0, 3, CPP_BUILTIN },
    { "nelson.nflow.internal.connectBlocks",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_connectBlocksBuiltin, 1, -1, CPP_BUILTIN },
    { "set_param", (ptrBuiltin)Nelson::NFlowGateway::set_paramBuiltin, 0, -1, CPP_BUILTIN },
    { "get_param", (ptrBuiltin)Nelson::NFlowGateway::get_paramBuiltin, 1, 2, CPP_BUILTIN },
    { "find_system", (ptrBuiltin)Nelson::NFlowGateway::find_systemBuiltin, 1, -1, CPP_BUILTIN },
    { "bdroot", (ptrBuiltin)Nelson::NFlowGateway::bdrootBuiltin, 1, 1, CPP_BUILTIN },
    { "gcs", (ptrBuiltin)Nelson::NFlowGateway::gcsBuiltin, 1, 0, CPP_BUILTIN },
    { "gcb", (ptrBuiltin)Nelson::NFlowGateway::gcbBuiltin, 1, 0, CPP_BUILTIN },
    { "gcbh", (ptrBuiltin)Nelson::NFlowGateway::gcbhBuiltin, 1, 0, CPP_BUILTIN },
    { "getNFlowBlockHandle", (ptrBuiltin)Nelson::NFlowGateway::getNFlowBlockHandleBuiltin, 1, 2,
        CPP_BUILTIN },
    { "getfullname", (ptrBuiltin)Nelson::NFlowGateway::getfullnameBuiltin, 1, 1, CPP_BUILTIN },
    { "nflow_layout", (ptrBuiltin)Nelson::NFlowGateway::nflow_layoutBuiltin, 0, 1, CPP_BUILTIN },
    { "nflow_lineName", (ptrBuiltin)Nelson::NFlowGateway::nflow_lineNameBuiltin, 1, 4,
        CPP_BUILTIN },
    { "nflow_reroute", (ptrBuiltin)Nelson::NFlowGateway::nflow_rerouteBuiltin, 0, 3, CPP_BUILTIN },
    { "nelson.nflow.internal.migrateFormat",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_migrateFormatBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.nflow.internal.validate", (ptrBuiltin)Nelson::NFlowGateway::nflow_validateBuiltin, 1,
        2, CPP_BUILTIN },
    { "nelson.nflow.internal.validateLibrary",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_validateLibraryBuiltin, 1, 2, CPP_BUILTIN },
    { "nelson.nflow.internal.addlibrarypath",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_addlibrarypathBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.nflow.internal.librarypaths",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_librarypathsBuiltin, 1, 0, CPP_BUILTIN },
    { "nelson.nflow.internal.rmlibrarypath",
        (ptrBuiltin)Nelson::NFlowGateway::nflow_rmlibrarypathBuiltin, 1, 1, CPP_BUILTIN },
};
//=============================================================================
static bool
initializeNFlowEngineModule(Nelson::Evaluator*)
{
    // Registers the SUNDIALS backends of ode_solvers (CVODES variable-step, IDAS 'dae')
    // in the engine's solver-backend registry. The dependency points NFlow -> ode_solvers,
    // so ode_solvers never links nflow_blocks and loads in a math-only install. This
    // runs from the gateway initializer, not a file-static, so the registration
    // survives dead-code elimination in a static build (WebAssembly).
    Nelson::NFlow::registerSundialsSolverBackends(&Nelson::NFlow::registerSolverBackend);
    // External block libraries are checked against the nflow-3 library schema
    // before they load.
    Nelson::NFlowGateway::installLibraryManifestCheck();
    return true;
}
//=============================================================================
NLS_GATEWAY_FUNC_EXTENDED(gateway, (void*)initializeNFlowEngineModule)
//=============================================================================
static bool
finishNFlowEngineModule(Nelson::Evaluator*)
{
    Nelson::NFlowGateway::clearNelsonWorkspaceBridge();
    Nelson::NFlowGateway::removeLibraryManifestCheck();
    return true;
}
//=============================================================================
NLS_GATEWAY_REMOVE_EXTENDED(gateway, (void*)finishNFlowEngineModule)
//=============================================================================
