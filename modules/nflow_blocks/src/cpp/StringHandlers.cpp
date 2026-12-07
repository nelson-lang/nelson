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
#include "NFlowBlockDescriptor.hpp"
#include "string/string_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace {
        BlockMetadata
        scalarMeta(SigType outType, bool stringInputs)
        {
            BlockMetadata meta;
            meta.directFeedthrough = true;
            meta.supportsString = stringInputs;
            meta.allowMixedInputTypes = true;
            meta.resolveDims = [outType](const Block&, const ValMap&, const std::vector<PortSig>&,
                                   std::vector<PortSig>& outSigs, std::string&) -> bool {
                for (auto& o : outSigs) {
                    o.setVector(1);
                    o.type = outType;
                }
                return true;
            };
            return meta;
        }
    } // namespace
    //=============================================================================
    void
    registerStringHandlers(BlockRegistry& reg)
    {
        BlockMetadata constMeta = scalarMeta(SigType::String, false);
        constMeta.directFeedthrough = false;
        reg.registerHandler(
            "stringConstant", handleStringConstant, { Phase::OUTPUT }, "builtin.string", constMeta);
        reg.registerHandler("stringCompare", handleStringCompare,
            { Phase::INIT, Phase::ALGEBRAIC }, "builtin.string",
            scalarMeta(SigType::Boolean, true));
        reg.registerHandler("stringConcatenate", handleStringConcatenate,
            { Phase::INIT, Phase::ALGEBRAIC }, "builtin.string",
            scalarMeta(SigType::String, true));
        reg.registerHandler("stringLength", handleStringLength, { Phase::INIT, Phase::ALGEBRAIC },
            "builtin.string", scalarMeta(SigType::Int32, true));
        reg.registerHandler("toString", handleToString, { Phase::INIT, Phase::ALGEBRAIC },
            "builtin.string", scalarMeta(SigType::String, false));
        reg.registerHandler("stringToDouble", handleStringToDouble,
            { Phase::INIT, Phase::ALGEBRAIC }, "builtin.string",
            scalarMeta(SigType::Double, true));
        // Text-aware built-ins: lane-preserving routing (labels, subsystem
        // ports), the FMU block and the sinks that log or show text.
        for (const char* t : { "labelSource", "labelSink", "subsystem", "display", "toWorkspace",
                 "terminator" }) {
            reg.setStringSupport(t);
        }
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
