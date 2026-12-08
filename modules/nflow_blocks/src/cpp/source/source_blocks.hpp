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
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "NFlowBlockDescriptor.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    bool
    handleConstant(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleEnumeratedConstant(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleStep(SimCtx& ctx, const Block& b, Phase phase);
    // The instant a Step switches from Before to After: Time, or the first
    // sample hit at or after it (inf: never, the step is sampled once).
    double
    stepSwitchInstant(const nflow::BlockDescriptor& bd, double tStart);
    bool
    handleRamp(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleImpulse(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleSine(SimCtx& ctx, const Block& b, Phase phase);
    // DiscretePulseGenerator (periodic.cpp): its parameters and its output at
    // time t (tStart: the start of the run, dt: the model step).
    struct PulseParams
    {
        double amp = 1.0;
        double period = 1.0;
        double width = 50.0; // percent of the period (time based) or samples
        double start = 0.0;
        double offset = 0.0;
        double phaseDelay = 0.0; // seconds (time based) or samples
        double ts = 0.0; // SampleTime as written
        bool sampleBased = false;
    };
    PulseParams
    readPulse(const nflow::BlockDescriptor& bd, std::string& error);
    double
    pulseValue(const PulseParams& p, double t, double tStart, double dt);
    bool
    handleChirp(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleNoise(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleClock(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleFileSource(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleFromWorkspace(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleLabelSource(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleToggleSwitch(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handlePulse(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleSawTooth(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleExpSine(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleTrapezoid(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleExponentials(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleCounterFreeRunning(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleCounterLimited(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleRepeatingSequenceStair(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleRepeatingSequenceInterpolated(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleSignalGenerator(SimCtx& ctx, const Block& b, Phase phase);
    // Signal Generator frequency in Hz, from Frequency and Units ("rad/sec",
    // the default, or "Hertz").
    double
    signalGeneratorHertz(const nflow::BlockDescriptor& bd);
    BlockCodegenTemplate
    getCodeGenCPulse();
    BlockCodegenTemplate
    getCodeGenRustPulse();
    BlockCodegenTemplate
    getCodeGenCSawTooth();
    BlockCodegenTemplate
    getCodeGenRustSawTooth();
    BlockCodegenTemplate
    getCodeGenCExpSine();
    BlockCodegenTemplate
    getCodeGenRustExpSine();
    BlockCodegenTemplate
    getCodeGenCTrapezoid();
    BlockCodegenTemplate
    getCodeGenRustTrapezoid();
    BlockCodegenTemplate
    getCodeGenCExponentials();
    BlockCodegenTemplate
    getCodeGenRustExponentials();
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenCChirp();
    BlockCodegenTemplate
    getCodeGenRustChirp();
    BlockCodegenTemplate
    getCodeGenCEnumeratedConstant();
    BlockCodegenTemplate
    getCodeGenRustEnumeratedConstant();
    BlockCodegenTemplate
    getCodeGenCConstant();
    BlockCodegenTemplate
    getCodeGenRustConstant();
    BlockCodegenTemplate
    getCodeGenCClock();
    BlockCodegenTemplate
    getCodeGenRustClock();
    BlockCodegenTemplate
    getCodeGenCStep();
    BlockCodegenTemplate
    getCodeGenRustStep();
    BlockCodegenTemplate
    getCodeGenCRamp();
    BlockCodegenTemplate
    getCodeGenRustRamp();
    BlockCodegenTemplate
    getCodeGenCImpulse();
    BlockCodegenTemplate
    getCodeGenRustImpulse();
    BlockCodegenTemplate
    getCodeGenCSine();
    BlockCodegenTemplate
    getCodeGenRustSine();
    BlockCodegenTemplate
    getCodeGenCToggleSwitch();
    BlockCodegenTemplate
    getCodeGenRustToggleSwitch();
    BlockCodegenTemplate
    getCodeGenCFileSource();
    BlockCodegenTemplate
    getCodeGenRustFileSource();
    BlockCodegenTemplate
    getCodeGenCFromWorkspace();
    BlockCodegenTemplate
    getCodeGenRustFromWorkspace();
    BlockCodegenTemplate
    getCodeGenCNoise();
    BlockCodegenTemplate
    getCodeGenRustNoise();
    BlockCodegenTemplate
    getCodeGenCLabelSource();
    BlockCodegenTemplate
    getCodeGenRustLabelSource();
    BlockCodegenTemplate
    getCodeGenCCounterFreeRunning();
    BlockCodegenTemplate
    getCodeGenRustCounterFreeRunning();
    BlockCodegenTemplate
    getCodeGenCCounterLimited();
    BlockCodegenTemplate
    getCodeGenRustCounterLimited();
    BlockCodegenTemplate
    getCodeGenCRepeatingSequenceStair();
    BlockCodegenTemplate
    getCodeGenRustRepeatingSequenceStair();
    BlockCodegenTemplate
    getCodeGenCRepeatingSequenceInterpolated();
    BlockCodegenTemplate
    getCodeGenRustRepeatingSequenceInterpolated();
    BlockCodegenTemplate
    getCodeGenCSignalGenerator();
    BlockCodegenTemplate
    getCodeGenRustSignalGenerator();
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
