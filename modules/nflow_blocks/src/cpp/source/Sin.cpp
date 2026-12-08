//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Sine wave, as the de facto standard block.
//   SineType 'Time based' (default):
//     y = Amplitude * sin(Frequency * t + Phase) + Bias,
//     Frequency in rad/s and Phase in rad. SampleTime <= 0 (0 continuous,
//     -1 inherited): t is the time; SampleTime > 0: t is the last sample hit
//     tStart + k*Ts (held between the hits); inf: sampled once at the start.
//   SineType 'Sample based':
//     y = Amplitude * sin(2*pi*(k + Offset) / Samples) + Bias,
//     k the index of the sample hit (Ts = SampleTime, or the model step when
//     SampleTime <= 0; inf: k = 0), the phase taken modulo Samples.
// The block has no state: the sample clock is computed from the time, so it is
// self-scheduled (blockSelfSchedulesRate) and keeps its rate in a subsystem.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include <cmath>
#include <algorithm>
#include "source_blocks.hpp"
#include "../discrete/discrete_blocks.hpp" // choiceParam, failBlock
//=============================================================================
namespace {
//=============================================================================
// Tolerance of the sample-hit arithmetic (shared with the generated code).
constexpr double kHitTol = 1e-9;
//=============================================================================
struct SineParams
{
    double amp = 0.0;
    double freq = 0.0;
    double phase = 0.0;
    double bias = 0.0;
    bool sampleBased = false;
    double samples = 10.0;
    double offset = 0.0;
    double ts = 0.0; // SampleTime as written
};
//=============================================================================
SineParams
readSine(const nflow::BlockDescriptor& bd, std::string& error)
{
    SineParams p;
    p.amp = bd.paramDouble(nflow::kAmp, 0.0);
    p.freq = bd.paramDouble(nflow::kFreq, 0.0);
    p.phase = bd.paramDouble(nflow::kPhase, 0.0);
    p.bias = bd.paramDouble("Bias", 0.0);
    p.sampleBased = Nelson::NFlow::choiceParam(
                        bd, "SineType", "Time based", { "Time based", "Sample based" }, error)
        == "Sample based";
    p.samples = bd.paramDouble("Samples", 10.0);
    p.offset = bd.paramDouble("Offset", 0.0);
    p.ts = bd.paramDouble(nflow::kTs, 0.0);
    if (error.empty() && p.sampleBased && !(p.samples > 0.0 && std::isfinite(p.samples))) {
        error = "Samples must be a positive number of samples per period";
    }
    return p;
}
//=============================================================================
double
sineValue(const SineParams& p, double t, double tStart, double dt)
{
    double y = 0.0;
    if (p.sampleBased) {
        const double ts = p.ts > 0.0 ? p.ts : dt;
        const double k = std::isinf(ts) ? 0.0 : std::floor((t - tStart) / ts + kHitTol);
        y = p.amp * std::sin(2.0 * M_PI * std::fmod(k + p.offset, p.samples) / p.samples);
    } else {
        double tk = t;
        if (p.ts > 0.0) {
            tk = std::isinf(p.ts) ? tStart
                                  : tStart + std::floor((t - tStart) / p.ts + kHitTol) * p.ts;
        }
        y = p.amp * std::sin(p.freq * tk + p.phase);
    }
    // A zero Bias adds nothing (the output keeps the sign of a zero sine).
    return p.bias != 0.0 ? y + p.bias : y;
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::handleSine(SimCtx& ctx, const Block& b, Phase phase)
{
    if (phase != Phase::OUTPUT) {
        return false;
    }
    nflow::BlockDescriptor bd(b, ctx.variables);
    std::string error;
    const SineParams p = readSine(bd, error);
    if (!error.empty()) {
        failBlock(ctx, b, "invalid_parameter", error);
        setOutput(ctx, b.nid, 0.0);
        return false;
    }
    setOutput(ctx, b.nid, sineValue(p, ctx.t, ctx.tStart, ctx.dt));
    return false;
}
//=============================================================================
namespace {
//=============================================================================
// The generated code (it starts at t = 0) computes the same expression. The
// default sine (time based, continuous, no Bias) keeps its historical text.
Nelson::NFlow::BlockCodegenTemplate
sineTemplate(bool rust)
{
    using namespace Nelson::NFlow;
    BlockCodegenTemplate t;
    t.emitStep = [rust](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const SineParams p = readSine(bd, error);
        if (!error.empty()) {
            codegenError(a, rust, error);
            return;
        }
        const std::string sinFn = rust ? "libm::sin" : "sin";
        const std::string floorFn = rust ? "libm::floor" : "floor";
        const std::string amp = codegenParam(a, nflow::kAmp, p.amp, 0.0);
        const std::string bias = codegenParam(a, "Bias", p.bias, 0.0);
        const std::string biasTerm = (p.bias != 0.0 || bias != a.fmt(p.bias)) ? " + " + bias : "";
        std::string body;
        if (p.sampleBased) {
            const double ts = p.ts > 0.0 ? p.ts : a.dt;
            const std::string k = std::isinf(ts) ? std::string(rust ? "0.0_f64" : "0.0")
                                                 : floorFn + "(t / " + a.fmt(ts) + " + 1e-9)";
            const std::string samples = codegenParam(a, "Samples", p.samples, 10.0);
            const std::string offset = codegenParam(a, "Offset", p.offset, 0.0);
            const std::string twoPi
                = rust ? "2.0_f64 * core::f64::consts::PI" : std::string("2.0 * M_PI");
            body = amp + " * " + sinFn + "(" + twoPi + " * " + (rust ? "libm::fmod" : "fmod") + "("
                + k + " + " + offset + ", " + samples + ") / " + samples + ")";
        } else {
            std::string tk = "t";
            if (p.ts > 0.0) {
                tk = std::isinf(p.ts)
                    ? std::string(rust ? "0.0_f64" : "0.0")
                    : "(" + floorFn + "(t / " + a.fmt(p.ts) + " + 1e-9) * " + a.fmt(p.ts) + ")";
            }
            body = amp + " * " + sinFn + "(" + codegenParam(a, nflow::kFreq, p.freq, 0.0) + " * "
                + tk + " + " + codegenParam(a, nflow::kPhase, p.phase, 0.0) + ")";
        }
        a.line("out_" + a.id + " = " + body + biasTerm + ";");
    };
    // Read at run time, so a dashboard may tune them.
    t.tunableParams = { nflow::kAmp, nflow::kFreq, nflow::kPhase, "Bias", "Samples", "Offset" };
    return t;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCSine()
{
    return sineTemplate(false);
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustSine()
{
    return sineTemplate(true);
}
//=============================================================================
