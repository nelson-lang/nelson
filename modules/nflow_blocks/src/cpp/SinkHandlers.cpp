//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "sink/sink_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    void
    registerSinkHandlers(BlockRegistry& reg)
    {
        reg.registerHandler(
            "Scope", handleScope, { Phase::INIT, Phase::AFTER_STEP }, "builtin.sink");
        reg.registerHandler(
            "xyScope", handleXyScope, { Phase::INIT, Phase::AFTER_STEP }, "builtin.sink");
        reg.registerHandler(
            "xyzScope", handleXyzScope, { Phase::INIT, Phase::AFTER_STEP }, "builtin.sink");
        reg.registerHandler(nflow::kLabelSink, handleLabelSink, {}, "builtin.sink");
        reg.registerHandler(nflow::kOutport, handleLabelSink, {}, "builtin.sink");
        reg.registerHandler("Terminator", handleTerminator, {}, "builtin.sink");
        reg.registerHandler(
            "Display", handleDisplay, { Phase::INIT, Phase::AFTER_STEP }, "builtin.sink");
        reg.registerHandler(
            "ToWorkspace", handleToWorkspace, { Phase::INIT, Phase::AFTER_STEP }, "builtin.sink");
        reg.registerHandler("Stop", handleStopSimulation, { Phase::AFTER_STEP }, "builtin.sink");
        // Assertion: checks its input at the end of each step (INIT validates the
        // parameters).
        {
            BlockMetadata assertionMeta;
            assertionMeta.acceptsVectorInputs = true;
            assertionMeta.allowMixedInputTypes = true;
            reg.registerHandler("Assertion", handleAssertion, { Phase::INIT, Phase::AFTER_STEP },
                "builtin.sink", assertionMeta);
        }
        reg.registerHandler(
            "ToFile", handleFileSink, { Phase::INIT, Phase::AFTER_STEP }, "builtin.sink");

        // Code-generation templates (other blocks keep native emission paths).
        reg.registerCodegen("Scope", "c", getCodeGenCScope());
        reg.registerCodegen("Scope", "rust", getCodeGenRustScope());
        reg.registerCodegen("xyScope", "c", getCodeGenCXyScope());
        reg.registerCodegen("xyScope", "rust", getCodeGenRustXyScope());
        reg.registerCodegen("xyzScope", "c", getCodeGenCXyzScope());
        reg.registerCodegen("xyzScope", "rust", getCodeGenRustXyzScope());
        reg.registerCodegen("Display", "c", getCodeGenCDisplay());
        reg.registerCodegen("Display", "rust", getCodeGenRustDisplay());
        reg.registerCodegen("ToWorkspace", "c", getCodeGenCToWorkspace());
        reg.registerCodegen("ToWorkspace", "rust", getCodeGenRustToWorkspace());
        // ToFile has no template: the codegen pipeline rewrites it into an Outport
        // (a CSV column of the runner).

        for (const char* t : { nflow::kLabelSink, nflow::kOutport }) {
            reg.registerCodegen(t, "c", getCodeGenCLabelSink());
            reg.registerCodegen(t, "rust", getCodeGenRustLabelSink());
        }
        reg.registerCodegen("Terminator", "c", getCodeGenCTerminator());
        reg.registerCodegen("Terminator", "rust", getCodeGenRustTerminator());
        reg.registerCodegen("Assertion",
            BlockRegistry::BlockCodegenPair { getCodeGenCAssertion(), getCodeGenRustAssertion() });
        reg.registerCodegen("Stop",
            BlockRegistry::BlockCodegenPair {
                getCodeGenCStopSimulation(), getCodeGenRustStopSimulation() });
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
