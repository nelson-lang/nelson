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
#include "source/source_blocks.hpp"
#include <algorithm>
#include <cmath>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    void
    registerSourceHandlers(BlockRegistry& reg)
    {
        reg.registerHandler("Constant", handleConstant, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler(
            "EnumeratedConstant", handleEnumeratedConstant, { Phase::OUTPUT }, "builtin.source");
        {
            BlockMetadata stepMeta;
            stepMeta.numZeroCrossings = 1; // step discontinuity surface (t - switching instant)
            stepMeta.directFeedthrough = true;
            stepMeta.discontinuityInstants = [](const Block& b, const ValMap& vars, double t0,
                                                 double t1, std::vector<double>& out) {
                nflow::BlockDescriptor bd(b, vars);
                // A discrete step switches at a sample hit. This callback does not
                // know the start time, so the hits are counted from t = 0 (the
                // zero-crossing surface, which knows it, still locates the jump).
                const double td = stepSwitchInstant(bd, 0.0);
                if (td > t0 + 1e-12 && td <= t1 + 1e-12) {
                    out.push_back(td);
                }
            };
            reg.registerHandler("Step", handleStep, { Phase::OUTPUT, Phase::ZERO_CROSSING },
                "builtin.source", stepMeta);
        }
        reg.registerHandler("Ramp", handleRamp, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler("impulse", handleImpulse, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler("Sin", handleSine, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler("chirp", handleChirp, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler(
            "UniformRandomNumber", handleNoise, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler("Clock", handleClock, { Phase::OUTPUT }, "builtin.source");
        {
            // A pulse jumps up at each period start (t = start + k*period) and
            // back down after its duty window (+ width%*period). List those hard
            // edges so the DAE solver stops just before each and restarts there.
            // A sampled pulse (SampleTime > 0, or sample based) changes only on
            // its sample hits (k*Ts from t = 0): the hits where it changes.
            BlockMetadata pulseMeta;
            pulseMeta.directFeedthrough = true;
            pulseMeta.discontinuityInstants = [](const Block& b, const ValMap& vars, double t0,
                                                  double t1, std::vector<double>& out) {
                nflow::BlockDescriptor bd(b, vars);
                std::string error;
                const PulseParams p = readPulse(bd, error);
                if (!error.empty()) {
                    return;
                }
                if (p.sampleBased || p.ts > 0.0) {
                    const double ts = p.ts;
                    if (!(ts > 0.0) || std::isinf(ts)) {
                        return;
                    }
                    long k = std::max(0L, static_cast<long>(std::floor(t0 / ts)));
                    for (;; ++k) {
                        const double hit = k * ts;
                        if (hit > t1 + 1e-12) {
                            break;
                        }
                        if (hit > t0 + 1e-12 && k > 0
                            && pulseValue(p, hit, 0.0, ts) != pulseValue(p, hit - ts, 0.0, ts)) {
                            out.push_back(hit);
                        }
                    }
                    return;
                }
                const double period = p.period;
                const double width = p.width;
                const double start = p.start + p.phaseDelay;
                if (period <= 0.0) {
                    return;
                }
                const double dutyDur = (width * period) / 100.0;
                long k = static_cast<long>(std::floor((t0 - start) / period));
                if (k < 0) {
                    k = 0;
                }
                for (;; ++k) {
                    const double rise = start + k * period;
                    if (rise > t1 + 1e-12) {
                        break;
                    }
                    if (rise > t0 + 1e-12) {
                        out.push_back(rise);
                    }
                    if (dutyDur > 0.0 && dutyDur < period) {
                        const double fall = rise + dutyDur;
                        if (fall > t0 + 1e-12 && fall <= t1 + 1e-12) {
                            out.push_back(fall);
                        }
                    }
                }
            };
            reg.registerHandler("DiscretePulseGenerator", handlePulse, { Phase::OUTPUT },
                "builtin.source", pulseMeta);
        }
        {
            // A sawtooth ramps up then jumps back to its offset at every period
            // reset (t = start + k*period, k >= 1). List those jumps.
            BlockMetadata sawMeta;
            sawMeta.directFeedthrough = true;
            sawMeta.discontinuityInstants = [](const Block& b, const ValMap& vars, double t0,
                                                double t1, std::vector<double>& out) {
                nflow::BlockDescriptor bd(b, vars);
                const double period = bd.paramDouble("Period", 1.0);
                const double start = bd.paramDouble("StartTime", 0.0);
                if (period <= 0.0) {
                    return;
                }
                long k = static_cast<long>(std::floor((t0 - start) / period));
                if (k < 1) {
                    k = 1;
                }
                for (;; ++k) {
                    const double td = start + k * period;
                    if (td > t1 + 1e-12) {
                        break;
                    }
                    if (td > t0 + 1e-12) {
                        out.push_back(td);
                    }
                }
            };
            reg.registerHandler(
                "sawTooth", handleSawTooth, { Phase::OUTPUT }, "builtin.source", sawMeta);
        }
        reg.registerHandler("expSine", handleExpSine, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler("trapezoid", handleTrapezoid, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler(
            "exponentials", handleExponentials, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler("CounterFree-Running", handleCounterFreeRunning,
            { Phase::INIT, Phase::OUTPUT, Phase::UPDATE }, "builtin.source");
        reg.registerHandler("CounterLimited", handleCounterLimited,
            { Phase::INIT, Phase::OUTPUT, Phase::UPDATE }, "builtin.source");
        reg.registerHandler("RepeatingSequenceStair", handleRepeatingSequenceStair,
            { Phase::INIT, Phase::OUTPUT, Phase::UPDATE }, "builtin.source");
        {
            // The (TimeValues, OutValues) table wraps from its last entry back to
            // its first at each period boundary (t = k*period); if those values
            // differ the source jumps there (a sawtooth / trailing-edge carrier).
            // List those hard edges so the DAE solver stops just before each and
            // cold-restarts past it, as pulse / sawTooth already do.
            BlockMetadata rsiMeta;
            rsiMeta.directFeedthrough = true;
            rsiMeta.discontinuityInstants = [](const Block& b, const ValMap& vars, double t0,
                                                double t1, std::vector<double>& out) {
                nflow::BlockDescriptor bd(b, vars);
                const std::vector<double> tv = bd.paramList("TimeValues");
                const std::vector<double> ov = bd.paramList("OutValues");
                const int n = static_cast<int>(std::min(tv.size(), ov.size()));
                if (n < 2) {
                    return;
                }
                const double period = tv[n - 1];
                if (period <= 0.0 || ov[n - 1] == ov[0]) {
                    return;
                }
                long k = static_cast<long>(std::floor(t0 / period));
                if (k < 1) {
                    k = 1;
                }
                for (;; ++k) {
                    const double td = k * period;
                    if (td > t1 + 1e-12) {
                        break;
                    }
                    if (td > t0 + 1e-12) {
                        out.push_back(td);
                    }
                }
            };
            reg.registerHandler("RepeatingSequenceInterpolated",
                handleRepeatingSequenceInterpolated, { Phase::OUTPUT }, "builtin.source", rsiMeta);
        }
        {
            BlockMetadata sigGenMeta;
            sigGenMeta.directFeedthrough = true;
            // A square wave flips sign at every half-period (t = k/(2f)); a
            // sawtooth jumps from +A to -A at every period (t = k/f). A sine wave
            // is smooth: no scheduled discontinuity.
            sigGenMeta.discontinuityInstants = [](const Block& b, const ValMap& vars, double t0,
                                                   double t1, std::vector<double>& out) {
                nflow::BlockDescriptor bd(b, vars);
                const std::string wave = bd.paramStr("Waveform", "sine");
                const double freq = signalGeneratorHertz(bd);
                if (freq <= 0.0) {
                    return;
                }
                double period = 0.0;
                if (wave == "square") {
                    period = 0.5 / freq; // half-period between sign flips
                } else if (wave == "sawtooth") {
                    period = 1.0 / freq; // full period between resets
                } else {
                    return;
                }
                const long kStart = static_cast<long>(std::floor(t0 / period)) + 1;
                for (long k = kStart; k > 0; ++k) {
                    const double td = k * period;
                    if (td > t1 + 1e-12) {
                        break;
                    }
                    if (td > t0 + 1e-12) {
                        out.push_back(td);
                    }
                }
            };
            reg.registerHandler("SignalGenerator", handleSignalGenerator, { Phase::OUTPUT },
                "builtin.source", sigGenMeta);
        }
        reg.registerHandler(
            "FromFile", handleFileSource, { Phase::INIT, Phase::OUTPUT }, "builtin.source");
        reg.registerHandler(
            "FromWorkspace", handleFromWorkspace, { Phase::INIT, Phase::OUTPUT }, "builtin.source");
        reg.registerHandler(
            nflow::kLabelSource, handleLabelSource, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler(nflow::kInport, handleLabelSource, { Phase::OUTPUT }, "builtin.source");
        reg.registerHandler(
            "ManualSwitch", handleToggleSwitch, { Phase::OUTPUT }, "builtin.utility");

        reg.registerCodegen("chirp", "c", getCodeGenCChirp());
        reg.registerCodegen("chirp", "rust", getCodeGenRustChirp());
        reg.registerCodegen("Constant", "c", getCodeGenCConstant());
        reg.registerCodegen("Constant", "rust", getCodeGenRustConstant());
        reg.registerCodegen("EnumeratedConstant", "c", getCodeGenCEnumeratedConstant());
        reg.registerCodegen("EnumeratedConstant", "rust", getCodeGenRustEnumeratedConstant());
        reg.registerCodegen("Clock", "c", getCodeGenCClock());
        reg.registerCodegen("Clock", "rust", getCodeGenRustClock());
        reg.registerCodegen("Step", "c", getCodeGenCStep());
        reg.registerCodegen("Step", "rust", getCodeGenRustStep());
        reg.registerCodegen("Ramp", "c", getCodeGenCRamp());
        reg.registerCodegen("Ramp", "rust", getCodeGenRustRamp());
        reg.registerCodegen("impulse", "c", getCodeGenCImpulse());
        reg.registerCodegen("impulse", "rust", getCodeGenRustImpulse());
        reg.registerCodegen("Sin", "c", getCodeGenCSine());
        reg.registerCodegen("Sin", "rust", getCodeGenRustSine());
        reg.registerCodegen("DiscretePulseGenerator", "c", getCodeGenCPulse());
        reg.registerCodegen("DiscretePulseGenerator", "rust", getCodeGenRustPulse());
        reg.registerCodegen("sawTooth", "c", getCodeGenCSawTooth());
        reg.registerCodegen("sawTooth", "rust", getCodeGenRustSawTooth());
        reg.registerCodegen("expSine", "c", getCodeGenCExpSine());
        reg.registerCodegen("expSine", "rust", getCodeGenRustExpSine());
        reg.registerCodegen("trapezoid", "c", getCodeGenCTrapezoid());
        reg.registerCodegen("trapezoid", "rust", getCodeGenRustTrapezoid());
        reg.registerCodegen("exponentials", "c", getCodeGenCExponentials());
        reg.registerCodegen("exponentials", "rust", getCodeGenRustExponentials());
        reg.registerCodegen("ManualSwitch", "c", getCodeGenCToggleSwitch());
        reg.registerCodegen("ManualSwitch", "rust", getCodeGenRustToggleSwitch());
        reg.registerCodegen("FromFile", "c", getCodeGenCFileSource());
        reg.registerCodegen("FromFile", "rust", getCodeGenRustFileSource());
        reg.registerCodegen("FromWorkspace", "c", getCodeGenCFromWorkspace());
        reg.registerCodegen("FromWorkspace", "rust", getCodeGenRustFromWorkspace());

        reg.registerCodegen("UniformRandomNumber", "c", getCodeGenCNoise());
        reg.registerCodegen("UniformRandomNumber", "rust", getCodeGenRustNoise());
        // Counters gate their state advance through codegenSampleRate, so a
        // slower per-block SampleTime is honored in generated code.
        auto multirate = [](BlockCodegenTemplate t) {
            t.multirateCapable = true;
            return t;
        };
        reg.registerCodegen("CounterFree-Running", "c", multirate(getCodeGenCCounterFreeRunning()));
        reg.registerCodegen(
            "CounterFree-Running", "rust", multirate(getCodeGenRustCounterFreeRunning()));
        reg.registerCodegen("CounterLimited", "c", multirate(getCodeGenCCounterLimited()));
        reg.registerCodegen("CounterLimited", "rust", multirate(getCodeGenRustCounterLimited()));
        reg.registerCodegen("RepeatingSequenceStair", "c", getCodeGenCRepeatingSequenceStair());
        reg.registerCodegen(
            "RepeatingSequenceStair", "rust", getCodeGenRustRepeatingSequenceStair());
        reg.registerCodegen(
            "RepeatingSequenceInterpolated", "c", getCodeGenCRepeatingSequenceInterpolated());
        reg.registerCodegen(
            "RepeatingSequenceInterpolated", "rust", getCodeGenRustRepeatingSequenceInterpolated());
        reg.registerCodegen("SignalGenerator", "c", getCodeGenCSignalGenerator());
        reg.registerCodegen("SignalGenerator", "rust", getCodeGenRustSignalGenerator());
        for (const char* t : { nflow::kLabelSource, nflow::kInport }) {
            reg.registerCodegen(t, "c", getCodeGenCLabelSource());
            reg.registerCodegen(t, "rust", getCodeGenRustLabelSource());
        }
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
