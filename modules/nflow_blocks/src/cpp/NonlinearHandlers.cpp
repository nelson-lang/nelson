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
#include "nonlinear/nonlinear_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    void
    registerNonlinearHandlers(BlockRegistry& reg)
    {
        {
            BlockMetadata satMeta;
            satMeta.numZeroCrossings = 2; // clamp-engage surfaces: u-lower, u-upper
            satMeta.directFeedthrough = true;
            satMeta.zeroCrossingCount
                = [](const Block& blk, const ValMap&) { return 2 * std::max(1, blk.outWidth(0)); };
            reg.registerHandler("Saturate", handleSaturation,
                { Phase::ALGEBRAIC, Phase::ZERO_CROSSING }, "builtin.nonlinear", satMeta);
        }
        {
            BlockMetadata dzMeta;
            dzMeta.numZeroCrossings = 2; // dead-band edges: u-lower, u-upper
            dzMeta.directFeedthrough = true;
            dzMeta.zeroCrossingCount
                = [](const Block& blk, const ValMap&) { return 2 * std::max(1, blk.outWidth(0)); };
            reg.registerHandler("DeadZone", handleDeadZone,
                { Phase::ALGEBRAIC, Phase::ZERO_CROSSING }, "builtin.nonlinear", dzMeta);
        }
        reg.registerHandler(
            "Quantizer", handleQuantizer, { Phase::ALGEBRAIC }, "builtin.nonlinear");
        {
            BlockMetadata swMeta;
            swMeta.numZeroCrossings = 1; // control crossing the threshold
            swMeta.directFeedthrough = true;
            swMeta.zeroCrossingCount
                = [](const Block& blk, const ValMap&) { return std::max(1, blk.outWidth(0)); };
            reg.registerHandler("Switch", handleSwitch, { Phase::ALGEBRAIC, Phase::ZERO_CROSSING },
                "builtin.nonlinear", swMeta);
        }
        {
            // rate/backlash answer the CURRENT input (ALGEBRAIC) and commit their
            // state in UPDATE, as the emitted C/Rust step does.
            BlockMetadata rbMeta;
            rbMeta.acceptsVectorInputs = true;
            rbMeta.directFeedthrough = true;
            reg.registerHandler("RateLimiter", handleRate,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.nonlinear", rbMeta);
            reg.registerHandler("Backlash", handleBacklash,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.nonlinear", rbMeta);
        }
        {
            BlockMetadata hyMeta;
            hyMeta.directFeedthrough = true;
            reg.registerHandler("Relay", handleRelay,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.nonlinear", hyMeta);
        }
        reg.registerHandler("HitCross", handleHitCrossing,
            { Phase::INIT, Phase::OUTPUT, Phase::UPDATE }, "builtin.nonlinear");
        reg.registerHandler("CoulombicandViscousFriction", handleCoulombViscousFriction,
            { Phase::ALGEBRAIC }, "builtin.nonlinear");

        // Code-generation templates (other blocks keep native emission paths).
        reg.registerCodegen("Quantizer", "c", getCodeGenCQuantizer());
        reg.registerCodegen("Quantizer", "rust", getCodeGenRustQuantizer());
        reg.registerCodegen("Switch", "c", getCodeGenCSwitch());
        reg.registerCodegen("Switch", "rust", getCodeGenRustSwitch());
        reg.registerCodegen("Saturate", "c", getCodeGenCSaturation());
        reg.registerCodegen("Saturate", "rust", getCodeGenRustSaturation());
        reg.registerCodegen("DeadZone", "c", getCodeGenCDeadZone());
        reg.registerCodegen("DeadZone", "rust", getCodeGenRustDeadZone());

        reg.registerCodegen("RateLimiter", "c", getCodeGenCRate());
        reg.registerCodegen("RateLimiter", "rust", getCodeGenRustRate());
        reg.registerCodegen("Backlash", "c", getCodeGenCBacklash());
        reg.registerCodegen("Backlash", "rust", getCodeGenRustBacklash());
        reg.registerCodegen("Relay", "c", getCodeGenCRelay());
        reg.registerCodegen("Relay", "rust", getCodeGenRustRelay());
        reg.registerCodegen("HitCross", "c", getCodeGenCHitCrossing());
        reg.registerCodegen("HitCross", "rust", getCodeGenRustHitCrossing());
        reg.registerCodegen(
            "CoulombicandViscousFriction", "c", getCodeGenCCoulombViscousFriction());
        reg.registerCodegen(
            "CoulombicandViscousFriction", "rust", getCodeGenRustCoulombViscousFriction());
        // SaturationDynamic (new_block.m)
        reg.registerHandler("SaturationDynamic", handleSaturationDynamic, { Phase::ALGEBRAIC },
            "builtin.nonlinear");
        reg.setDimsMetadata("SaturationDynamic", true);
        reg.registerCodegen("SaturationDynamic", "c", getCodeGenCSaturationDynamic());
        reg.registerCodegen("SaturationDynamic", "rust", getCodeGenRustSaturationDynamic());
        // RateLimiterDynamic: answers the current input (ALGEBRAIC) from the
        // state committed in UPDATE, as the generated step does.
        {
            BlockMetadata rldMeta;
            rldMeta.acceptsVectorInputs = true;
            rldMeta.directFeedthrough = true;
            rldMeta.requiresDoubleInputs = true;
            reg.registerHandler("RateLimiterDynamic", handleRateLimiterDynamic,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.nonlinear", rldMeta);
        }
        reg.registerCodegen("RateLimiterDynamic", "c", getCodeGenCRateLimiterDynamic());
        reg.registerCodegen("RateLimiterDynamic", "rust", getCodeGenRustRateLimiterDynamic());
        // DeadZoneDynamic (new_block.m)
        reg.registerHandler(
            "DeadZoneDynamic", handleDeadZoneDynamic, { Phase::ALGEBRAIC }, "builtin.nonlinear");
        reg.setDimsMetadata("DeadZoneDynamic", true);
        reg.registerCodegen("DeadZoneDynamic", "c", getCodeGenCDeadZoneDynamic());
        reg.registerCodegen("DeadZoneDynamic", "rust", getCodeGenRustDeadZoneDynamic());
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
