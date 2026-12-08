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
#include "FieldNames.hpp"
#include "NFlowCodegenHelpers.hpp"
#include "EdgeDetect.hpp"
#include "SimDiagnostic.hpp"
#include <cmath>
#include <functional>
#include <limits>
#include <string>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // Multi-rate sample rate for the code generators: round(SampleTime / base
    // step), >= 1 (1 = every step / single-rate). Shared by state-holding block
    // emitters that gate their state advance on the generated nf_tick index.
    // Kept in sync with runSimulation's per-block rate.
    inline int
    codegenSampleRate(const nlohmann::json* params, double dt)
    {
        if (params == nullptr || dt <= 0.0 || !params->contains("SampleTime")
            || !(*params)["SampleTime"].is_number()) {
            return 1;
        }
        const double ts = (*params)["SampleTime"].get<double>();
        if (ts <= dt * (1.0 + 1e-9)) {
            return 1;
        }
        // inf: a constant sample time, the block is sampled once (at the
        // first step) and holds.
        if (!std::isfinite(ts) || ts / dt >= static_cast<double>(nflow::kConstantSampleRate)) {
            return nflow::kConstantSampleRate;
        }
        const int rate = static_cast<int>(ts / dt + 0.5);
        return (rate < 1) ? 1 : rate;
    }
    //=============================================================================
    // The sample period of a self-clocked discrete block (ZeroOrderHold, Delay,
    // foh, DiscreteTransferFcn, DiscreteStateSpace): its SampleTime when
    // positive (inf: sampled once, then held), else the base step dt (-1:
    // inherited, 0: continuous; with no propagation of sample times, both run
    // at the base step).
    inline double
    selfClockPeriod(const nflow::BlockDescriptor& bd, double dt)
    {
        const double ts = bd.paramDouble(nflow::kTs, -1.0);
        return ts > 0.0 ? ts : dt;
    }
    //=============================================================================
    // A period as a literal of the generated code (C or Rust).
    inline std::string
    clockPeriodLiteral(double ts, const std::function<std::string(double)>& fmt, bool rust)
    {
        if (std::isinf(ts)) {
            return rust ? "f64::INFINITY" : "INFINITY";
        }
        return fmt(ts);
    }
    //=============================================================================
    // A checkbox parameter: true / false, 1 / 0 or the text 'on' / 'off'. Any
    // other value sets `error` (an unsupported value is never read as 'off').
    inline bool
    checkboxParam(
        const nflow::BlockDescriptor& bd, const char* key, bool fallback, std::string& error)
    {
        const nflow::json& params = bd.raw()[nflow::kParams];
        if (!params.is_object() || !params.contains(key) || params[key].is_null()) {
            return fallback;
        }
        const nflow::json& v = params[key];
        if (v.is_boolean()) {
            return v.get<bool>();
        }
        if (v.is_number() && (v.get<double>() == 0.0 || v.get<double>() == 1.0)) {
            return v.get<double>() != 0.0;
        }
        if (v.is_string()) {
            const std::string s = v.get<std::string>();
            if (s == "on" || s == "true") {
                return true;
            }
            if (s == "off" || s == "false") {
                return false;
            }
        }
        if (error.empty()) {
            error = std::string("parameter '") + key + "' is " + v.dump()
                + "; expected 'on' or 'off'";
        }
        return fallback;
    }
    //=============================================================================
    // A text parameter that must be one of `allowed` (the values of the de
    // facto standard). Any other value sets `error`.
    inline std::string
    choiceParam(const nflow::BlockDescriptor& bd, const char* key, const std::string& fallback,
        const std::vector<std::string>& allowed, std::string& error)
    {
        const nflow::json& params = bd.raw()[nflow::kParams];
        if (!params.is_object() || !params.contains(key) || params[key].is_null()) {
            return fallback;
        }
        const nflow::json& v = params[key];
        if (v.is_string()) {
            const std::string s = v.get<std::string>();
            for (const auto& a : allowed) {
                if (s == a) {
                    return s;
                }
            }
        }
        if (error.empty()) {
            std::string list;
            for (const auto& a : allowed) {
                list += (list.empty() ? "'" : ", '") + a + "'";
            }
            error = std::string("parameter '") + key + "' is " + v.dump() + "; expected one of "
                + list;
        }
        return fallback;
    }
    //=============================================================================
    // A fatal diagnostic naming the block (the run stops with this message).
    inline void
    failBlock(SimCtx& ctx, const Block& b, const std::string& code, const std::string& message)
    {
        if (ctx.diag == nullptr) {
            return;
        }
        SimDiagnostic d;
        d.code = code;
        d.blockId = b.id;
        d.message = "block '" + b.id + "' (" + b.type + "): " + message;
        d.time = ctx.t;
        ctx.diag->fail(d);
    }
    //=============================================================================
    // Generated code that does not compile, naming the cause (a parameter value
    // the generators cannot honor is never emitted as something else).
    inline void
    codegenError(const BlockCodegenArgs& a, bool rust, const std::string& message)
    {
        std::string text = "block '" + a.id + "': " + message;
        std::string escaped;
        for (char c : text) {
            if (c == '"' || c == '\\') {
                escaped += '\\';
            }
            escaped += c;
        }
        a.line(rust ? "compile_error!(\"" + escaped + "\");" : "#error \"" + escaped + "\"");
    }
    //=============================================================================
    // External reset of a discrete block, evaluated at its sample hits.
    //   Rising / Falling / Either: an edge of the reset line, under the rule of
    //     EdgeDetect.hpp (never on the first hit);
    //   NonZero: while the line is nonzero (DiscreteIntegrator 'level' and
    //     'sampled level', Delay 'Level hold');
    //   NonZeroOrRelease: while the line is nonzero, and on the hit where it goes
    //     back to zero (Delay 'Level').
    enum class ResetKind
    {
        None,
        Rising,
        Falling,
        Either,
        NonZero,
        NonZeroOrRelease
    };
    //=============================================================================
    // The memory of one reset line: the edge latch (EdgeDetect.hpp) and the raw
    // value of the previous hit.
    inline bool
    resetFires(ResetKind kind, bool primed, double latch, double previous, double r)
    {
        switch (kind) {
        case ResetKind::Rising:
            return primed && edgeFired(latch, r, 0);
        case ResetKind::Falling:
            return primed && edgeFired(latch, r, 1);
        case ResetKind::Either:
            return primed && edgeFired(latch, r, 2);
        case ResetKind::NonZero:
            return r != 0.0;
        case ResetKind::NonZeroOrRelease:
            return r != 0.0 || (primed && previous != 0.0);
        case ResetKind::None:
        default:
            return false;
        }
    }
    //=============================================================================
    // Generated reset decision: declares `nf_fire` (1 / true when the reset fires)
    // from the reset expression `r` and the state fields <prefix>_rl_<id> (edge
    // latch), <prefix>_rw_<id> (previous raw value) and <prefix>_rp_<id> (primed).
    // resetCodegenCommit() then advances the memory.
    inline void
    resetCodegenStates(const BlockCodegenStateArgs& a, const std::string& prefix)
    {
        a.addState(prefix + "_rl_" + a.id, a.fmt(0.0), "");
        a.addState(prefix + "_rw_" + a.id, a.fmt(0.0), "");
        a.addState(prefix + "_rp_" + a.id, a.fmt(0.0), "");
    }
    //=============================================================================
    inline void
    resetCodegenDecide(const BlockCodegenArgs& a, bool rust, ResetKind kind,
        const std::string& prefix, const std::string& r)
    {
        const std::string s = rust ? "s." : "s->";
        const std::string rl = s + prefix + "_rl_" + a.id;
        const std::string rw = s + prefix + "_rw_" + a.id;
        const std::string rp = s + prefix + "_rp_" + a.id;
        const std::string z = rust ? "f64::MIN_POSITIVE" : "2.2250738585072014e-308";
        const std::string dbl = rust ? "let nf_r: f64 = " : "const double nf_r = ";
        a.line(dbl + r + ";");
        if (kind == ResetKind::NonZero) {
            a.line(
                rust ? "let nf_fire: bool = nf_r != 0.0;" : "const int nf_fire = (nf_r != 0.0);");
            return;
        }
        if (kind == ResetKind::NonZeroOrRelease) {
            a.line(rust
                    ? "let nf_fire: bool = nf_r != 0.0 || (" + rp + " != 0.0 && " + rw + " != 0.0);"
                    : "const int nf_fire = (nf_r != 0.0) || (" + rp + " != 0.0 && " + rw
                        + " != 0.0);");
            return;
        }
        // Edge kinds: EdgeDetect.hpp edgeFired(latch, r, type).
        a.line(std::string(rust ? "let nf_p: f64 = " : "const double nf_p = ") + rl + ";");
        a.line(std::string(rust ? "let nf_pz: bool = " : "const int nf_pz = ") + "(nf_p == " + z
            + " || nf_p == -" + z + ");");
        const std::string up = "((nf_pz && nf_p < 0.0 && nf_r > 0.0) || (!nf_pz && ((nf_p < 0.0 "
                               "&& nf_r >= 0.0) || (nf_p == 0.0 && nf_r > 0.0))))";
        const std::string dn = "((nf_pz && nf_p > 0.0 && nf_r < 0.0) || (!nf_pz && ((nf_p > 0.0 "
                               "&& nf_r <= 0.0) || (nf_p == 0.0 && nf_r < 0.0))))";
        std::string edge;
        if (kind == ResetKind::Rising) {
            edge = up;
        } else if (kind == ResetKind::Falling) {
            edge = dn;
        } else {
            edge = "(" + up + " || " + dn + ")";
        }
        a.line(std::string(rust ? "let nf_fire: bool = " : "const int nf_fire = ") + "(" + rp
            + " != 0.0) && " + edge + ";");
    }
    //=============================================================================
    // Advance the reset memory after a hit (EdgeDetect.hpp edgeZeroSideLatch).
    inline void
    resetCodegenCommit(
        const BlockCodegenArgs& a, bool rust, ResetKind kind, const std::string& prefix)
    {
        const std::string s = rust ? "s." : "s->";
        const std::string rl = s + prefix + "_rl_" + a.id;
        const std::string rw = s + prefix + "_rw_" + a.id;
        const std::string rp = s + prefix + "_rp_" + a.id;
        const std::string z = rust ? "f64::MIN_POSITIVE" : "2.2250738585072014e-308";
        if (kind == ResetKind::Rising || kind == ResetKind::Falling || kind == ResetKind::Either) {
            if (rust) {
                a.line("if nf_r != 0.0 || " + rp + " == 0.0 { " + rl
                    + " = nf_r; } else if !nf_pz { " + rl + " = if nf_p > 0.0 { -" + z
                    + " } else if nf_p < 0.0 { " + z + " } else { 0.0 }; }");
            } else {
                a.line("if (nf_r != 0.0 || " + rp + " == 0.0) { " + rl
                    + " = nf_r; } else if (!nf_pz) { " + rl + " = (nf_p > 0.0) ? -" + z
                    + " : ((nf_p < 0.0) ? " + z + " : 0.0); }");
            }
        }
        a.line(rw + " = nf_r;");
        a.line(rp + " = 1.0;");
    }
    //=============================================================================
    bool
    handleZoh(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleFoh(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleDtf(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleDdelay(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleDstateSpace(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleUnitDelay(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleRateTransition(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleDifference(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleDetectChange(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleRisingEdge(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleFallingEdge(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleDetectIncrease(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleDetectDecrease(SimCtx& ctx, const Block& b, Phase phase);
    //=============================================================================
    // Code-generation templates (see BlockCodegenTemplate).
    BlockCodegenTemplate
    getCodeGenCRateTransition();
    BlockCodegenTemplate
    getCodeGenRustRateTransition();
    BlockCodegenTemplate
    getCodeGenCZoh();
    BlockCodegenTemplate
    getCodeGenRustZoh();
    BlockCodegenTemplate
    getCodeGenCFoh();
    BlockCodegenTemplate
    getCodeGenRustFoh();
    BlockCodegenTemplate
    getCodeGenCDtf();
    BlockCodegenTemplate
    getCodeGenRustDtf();
    BlockCodegenTemplate
    getCodeGenCDdelay();
    BlockCodegenTemplate
    getCodeGenRustDdelay();
    BlockCodegenTemplate
    getCodeGenCDstateSpace();
    BlockCodegenTemplate
    getCodeGenRustDstateSpace();
    BlockCodegenTemplate
    getCodeGenCUnitDelay();
    BlockCodegenTemplate
    getCodeGenRustUnitDelay();
    BlockCodegenTemplate
    getCodeGenCDifference();
    BlockCodegenTemplate
    getCodeGenRustDifference();
    BlockCodegenTemplate
    getCodeGenCDetectChange();
    BlockCodegenTemplate
    getCodeGenRustDetectChange();
    BlockCodegenTemplate
    getCodeGenCRisingEdge();
    BlockCodegenTemplate
    getCodeGenRustRisingEdge();
    BlockCodegenTemplate
    getCodeGenCFallingEdge();
    BlockCodegenTemplate
    getCodeGenRustFallingEdge();
    BlockCodegenTemplate
    getCodeGenCDetectIncrease();
    BlockCodegenTemplate
    getCodeGenRustDetectIncrease();
    BlockCodegenTemplate
    getCodeGenCDetectDecrease();
    BlockCodegenTemplate
    getCodeGenRustDetectDecrease();
    //=============================================================================
    // Memory (new_block.m)
    bool
    handleMemory(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCMemory();
    BlockCodegenTemplate
    getCodeGenRustMemory();
    //=============================================================================
    // DiscreteIntegrator
    bool
    handleDiscreteIntegrator(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCDiscreteIntegrator();
    BlockCodegenTemplate
    getCodeGenRustDiscreteIntegrator();
    //=============================================================================
    // DiscreteDerivative (new_block.m)
    bool
    handleDiscreteDerivative(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCDiscreteDerivative();
    BlockCodegenTemplate
    getCodeGenRustDiscreteDerivative();
    //=============================================================================
    // DiscreteFilter, DiscreteFir and DiscreteZeroPole (new_block.m)
    // run the kernel of DiscreteTransferFcn (handleDtf, getCodeGenCDtf,
    // getCodeGenRustDtf): their parameters become the polynomials in z of a
    // discrete transfer function.
    //   DiscreteTransferFcn: Numerator, Denominator in descending powers of z;
    //   DiscreteFilter: Numerator, Denominator in ascending powers of z^-1;
    //   DiscreteFir: Coefficients in ascending powers of z^-1 (denominator 1);
    //   DiscreteZeroPole: Gain * prod(z - Zeros) / prod(z - Poles).
    // DiscreteFilter and DiscreteFir also take InitialStates, the states of the
    // direct form II realization, x(i) = w(k-i) for i = 1..n (w = u / den),
    // a scalar (every state) or n values: for an FIR, the previous inputs.
    // The kernel runs the direct form I recurrence; the initial states become
    // its input and output histories (xHist0, yHist0), so both realizations
    // give the same output.
    struct DtfKernelModel
    {
        nflow::DiscreteTf tf; // as buildDiscreteTf() returns it
        std::vector<double> xHist0; // u(k-1), u(k-2), ... (tf.num.size() values)
        std::vector<double> yHist0; // y(k-1), y(k-2), ... (tf.den.size() - 1 values)
        std::string error; // an invalid parameter
    };
    DtfKernelModel
    dtfKernelModel(const nflow::BlockDescriptor& bd, const nflow::VarMap& vars);
    //=============================================================================
    // TappedDelayLine
    bool
    handleTappedDelayLine(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCTappedDelayLine();
    BlockCodegenTemplate
    getCodeGenRustTappedDelayLine();
    // Output width: NumDelays, plus one with includeCurrent; the input must be a
    // scalar.
    bool
    resolveTappedDelayLineDims(const Block& b, const ValMap& vars,
        const std::vector<PortSig>& inSigs, std::vector<PortSig>& outSigs, std::string& err);
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
