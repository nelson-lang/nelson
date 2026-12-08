//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// DiscreteIntegrator: discrete-time integration or accumulation of a signal,
// self-clocked on its SampleTime (default 1; -1 and 0 take the base step).
//
// With K = gainval, T = the sample period (Integration methods) or 1
// (Accumulation methods), x the state, u the input, at each sample hit n:
//   Forward Euler:  y(n) = x(n)               x(n+1) = x(n) + K*T*u(n)
//   Backward Euler: y(n) = x(n) + K*T*u(n)    x(n+1) = y(n)
//   Trapezoidal:    y(n) = x(n) + K*T/2*u(n)  x(n+1) = y(n) + K*T/2*u(n)
// x(0) = InitialCondition, or the x0 input at the first hit when
// InitialConditionSource is 'external'. Between hits the outputs are held.
//
// LimitOutput 'on' clamps y and the next state to [Lower, Upper]
// (anti-windup); the saturation port gives 1 at the upper limit, -1 at the
// lower limit, 0 otherwise. The state port gives x(n), before a reset.
//
// ExternalReset sets the state to the initial condition at a hit:
//   rising / falling / either: on an edge of the reset line (EdgeDetect.hpp);
//   sampled level: while the line is nonzero, the output following the method;
//   level: while the line is nonzero, the output held at the initial condition.
//
// Ports: u, [reset], [x0] in; y, [saturation], [state] out.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "discrete_blocks.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <string>
#include <vector>
//=============================================================================
namespace {
//=============================================================================
using Nelson::NFlow::ResetKind;
//=============================================================================
enum class Method
{
    ForwardEuler,
    BackwardEuler,
    Trapezoidal
};
//=============================================================================
struct DtiConfig
{
    Method method = Method::ForwardEuler;
    bool accumulation = false;
    double gain = 1.0;
    double period = 1.0; // sample period
    double kt = 1.0; // K*T (T = 1 for the accumulation methods)
    double kt2 = 0.5; // K*T/2
    bool externalIC = false;
    ResetKind reset = ResetKind::None;
    bool holdLevel = false; // 'level': the output is held at the initial condition
    bool limit = false;
    double upper = std::numeric_limits<double>::infinity();
    double lower = -std::numeric_limits<double>::infinity();
    int resetPort = -1;
    int icPort = -1;
    int satPort = -1;
    int statePort = -1;
    int inputs = 1;
    int outputs = 1;
};
//=============================================================================
// Reads and checks the parameters; `error` names the first invalid one.
DtiConfig
readConfig(const nflow::BlockDescriptor& bd, double dt, std::string& error)
{
    using namespace Nelson::NFlow;
    DtiConfig c;
    const std::string method = choiceParam(bd, "IntegratorMethod", "Integration: Forward Euler",
        { "Integration: Forward Euler", "Integration: Backward Euler", "Integration: Trapezoidal",
            "Accumulation: Forward Euler", "Accumulation: Backward Euler",
            "Accumulation: Trapezoidal" },
        error);
    c.accumulation = method.rfind("Accumulation", 0) == 0;
    if (method.find("Backward Euler") != std::string::npos) {
        c.method = Method::BackwardEuler;
    } else if (method.find("Trapezoidal") != std::string::npos) {
        c.method = Method::Trapezoidal;
    }
    c.gain = bd.paramDouble("gainval", 1.0);
    const double ts = bd.paramDouble(nflow::kTs, 1.0);
    c.period = ts > 0.0 ? ts : dt;
    if (!c.accumulation && std::isinf(c.period) && error.empty()) {
        error = "an infinite SampleTime has no integration step; use an Accumulation method";
    }
    const double t = c.accumulation ? 1.0 : c.period;
    c.kt = c.gain * t;
    c.kt2 = c.kt * 0.5;
    c.externalIC
        = choiceParam(bd, "InitialConditionSource", "internal", { "internal", "external" }, error)
        == "external";
    const std::string reset = choiceParam(bd, "ExternalReset", "none",
        { "none", "rising", "falling", "either", "level", "sampled level" }, error);
    if (reset == "rising") {
        c.reset = ResetKind::Rising;
    } else if (reset == "falling") {
        c.reset = ResetKind::Falling;
    } else if (reset == "either") {
        c.reset = ResetKind::Either;
    } else if (reset == "level" || reset == "sampled level") {
        c.reset = ResetKind::NonZero;
        c.holdLevel = (reset == "level");
    }
    c.limit = checkboxParam(bd, "LimitOutput", false, error);
    if (c.limit) {
        c.upper = bd.paramDouble(nflow::kMax, std::numeric_limits<double>::infinity());
        c.lower = bd.paramDouble(nflow::kMin, -std::numeric_limits<double>::infinity());
        if (c.lower > c.upper && error.empty()) {
            error = "LowerSaturationLimit is above UpperSaturationLimit";
        }
    }
    const bool showSat = checkboxParam(bd, "ShowSaturationPort", false, error);
    const bool showState = checkboxParam(bd, "ShowStatePort", false, error);
    int in = 1;
    if (c.reset != ResetKind::None) {
        c.resetPort = in++;
    }
    if (c.externalIC) {
        c.icPort = in++;
    }
    int out = 1;
    if (showSat) {
        c.satPort = out++;
    }
    if (showState) {
        c.statePort = out++;
    }
    c.inputs = in;
    c.outputs = out;
    return c;
}
//=============================================================================
// The outputs of one element at a hit, and the state that follows.
struct DtiStep
{
    double state = 0.0; // state port: x(n) before a reset
    double y = 0.0;
    double sat = 0.0;
    double next = 0.0;
    bool fire = false;
};
//=============================================================================
DtiStep
evaluate(const DtiConfig& c, double x, double u, double ic, bool fire)
{
    DtiStep s;
    s.state = x;
    s.fire = fire;
    if (fire) {
        x = ic;
    }
    if (fire && c.holdLevel) {
        s.y = x;
    } else if (c.method == Method::BackwardEuler) {
        s.y = x + c.kt * u;
    } else if (c.method == Method::Trapezoidal) {
        s.y = x + c.kt2 * u;
    } else {
        s.y = x;
    }
    if (c.limit) {
        if (s.y >= c.upper) {
            s.y = c.upper;
            s.sat = 1.0;
        } else if (s.y <= c.lower) {
            s.y = c.lower;
            s.sat = -1.0;
        }
    }
    if (fire && c.holdLevel) {
        s.next = x;
    } else if (c.method == Method::BackwardEuler) {
        s.next = s.y;
    } else if (c.method == Method::Trapezoidal) {
        s.next = s.y + c.kt2 * u;
    } else {
        s.next = x + c.kt * u;
    }
    if (c.limit) {
        s.next = std::min(c.upper, std::max(c.lower, s.next));
    }
    return s;
}
//=============================================================================
// Per-element memory of the block (BlockState fields):
//   vec      state x
//   vec2     held y          xHist   held saturation    yHist   held state port
//   tfNum    reset edge latch (EdgeDetect.hpp)          tfDen   previous reset value
//   resetPrimed  a hit has run; mode  the external initial condition is loaded
std::vector<double>
internalIC(const nflow::BlockDescriptor& bd, int w, std::string& error)
{
    std::vector<double> list = bd.paramList(nflow::kInitial);
    if (list.empty()) {
        list.push_back(bd.paramDouble(nflow::kInitial, 0.0));
    }
    if (list.size() != 1 && (int)list.size() != w) {
        error = "InitialCondition has " + std::to_string(list.size())
            + " values; expected 1 or the signal width " + std::to_string(w);
        return std::vector<double>(w, 0.0);
    }
    std::vector<double> out(w);
    for (int i = 0; i < w; ++i) {
        out[i] = list.size() == 1 ? list[0] : list[i];
    }
    return out;
}
//=============================================================================
DtiStep
evaluateElement(Nelson::NFlow::SimCtx& ctx, const Nelson::NFlow::Block& b, const DtiConfig& c,
    const std::vector<double>& ic, int i)
{
    using namespace Nelson::NFlow;
    auto& st = getState(ctx, b.nid);
    const double u = sigAt(getInputSig(ctx, b.nid, 0), i);
    const double x0 = c.icPort >= 0 ? sigAt(getInputSig(ctx, b.nid, c.icPort), i) : 0.0;
    const double init = c.externalIC ? x0 : (i < (int)ic.size() ? ic[i] : 0.0);
    double x = (i < (int)st.vec.size()) ? st.vec[i] : 0.0;
    if (c.externalIC && st.mode == 0) {
        x = x0;
    }
    bool fire = false;
    if (c.resetPort >= 0) {
        const double r = sigAt(getInputSig(ctx, b.nid, c.resetPort), i);
        const double latch = (i < (int)st.tfNum.size()) ? st.tfNum[i] : 0.0;
        const double previous = (i < (int)st.tfDen.size()) ? st.tfDen[i] : 0.0;
        fire = resetFires(c.reset, st.resetPrimed, latch, previous, r);
    }
    return evaluate(c, x, u, init, fire);
}
//=============================================================================
void
writeOutputs(Nelson::NFlow::SimCtx& ctx, const Nelson::NFlow::Block& b, const DtiConfig& c,
    const std::vector<double>& ic, int w)
{
    using namespace Nelson::NFlow;
    auto& st = getState(ctx, b.nid);
    const bool hit = (ctx.t + 1e-6 >= st.dNextTime);
    double* y = outputSlice(ctx, b.nid, 0);
    double* sat = c.satPort >= 0 ? outputSlice(ctx, b.nid, c.satPort) : nullptr;
    double* xs = c.statePort >= 0 ? outputSlice(ctx, b.nid, c.statePort) : nullptr;
    for (int i = 0; i < w; ++i) {
        DtiStep s;
        if (hit) {
            s = evaluateElement(ctx, b, c, ic, i);
        } else {
            s.y = (i < (int)st.vec2.size()) ? st.vec2[i] : 0.0;
            s.sat = (i < (int)st.xHist.size()) ? st.xHist[i] : 0.0;
            s.state = (i < (int)st.yHist.size()) ? st.yHist[i] : 0.0;
        }
        y[i] = s.y;
        if (sat) {
            sat[i] = s.sat;
        }
        if (xs) {
            xs[i] = s.state;
        }
    }
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::handleDiscreteIntegrator(SimCtx& ctx, const Block& b, Phase phase)
{
    auto& st = getState(ctx, b.nid);
    const int w = std::max(1, outputWidth(ctx, b.nid, 0));
    nflow::BlockDescriptor bd(b, ctx.variables);
    std::string error;
    const DtiConfig c = readConfig(bd, ctx.dt, error);
    const std::vector<double> ic = internalIC(bd, w, error);
    if (phase == Phase::INIT) {
        if (error.empty() && (b.inputs < c.inputs || b.outputs < c.outputs)) {
            error = "the parameters ask for " + std::to_string(c.inputs) + " input(s) and "
                + std::to_string(c.outputs) + " output(s); the block has "
                + std::to_string(b.inputs) + " and " + std::to_string(b.outputs);
        }
        if (!error.empty()) {
            failBlock(ctx, b, "invalid_parameter", error);
            return false;
        }
        st.vec = c.externalIC ? std::vector<double>(w, 0.0) : ic;
        st.vec2.assign(w, 0.0);
        st.xHist.assign(w, 0.0);
        st.yHist.assign(w, 0.0);
        st.tfNum.assign(w, 0.0);
        st.tfDen.assign(w, 0.0);
        st.resetPrimed = false;
        st.mode = 0;
        st.dTs = c.period;
        st.dNextTime = ctx.tStart;
        return false;
    }
    if (!error.empty()) {
        return false;
    }
    if (phase == Phase::OUTPUT || phase == Phase::ALGEBRAIC) {
        writeOutputs(ctx, b, c, ic, w);
        return false;
    }
    if (phase == Phase::UPDATE) {
        if (ctx.t + 1e-6 < st.dNextTime) {
            return false;
        }
        std::vector<DtiStep> steps(w);
        for (int i = 0; i < w; ++i) {
            steps[i] = evaluateElement(ctx, b, c, ic, i);
        }
        for (int i = 0; i < w; ++i) {
            st.vec[i] = steps[i].next;
            st.vec2[i] = steps[i].y;
            st.xHist[i] = steps[i].sat;
            st.yHist[i] = steps[i].state;
            if (c.resetPort >= 0) {
                const double r = sigAt(getInputSig(ctx, b.nid, c.resetPort), i);
                st.tfNum[i] = edgeZeroSideLatch(st.tfNum[i], r, st.resetPrimed);
                st.tfDen[i] = r;
            }
        }
        st.resetPrimed = true;
        st.mode = 1;
        st.dNextTime = ctx.t + c.period;
        return false;
    }
    return false;
}
//=============================================================================
namespace {
//=============================================================================
std::string
clampText(const DtiConfig& c, const std::string& v, const std::string& upper,
    const std::string& lower, bool rust)
{
    std::string e = v;
    if (std::isfinite(c.lower)) {
        e = rust ? "(if " + v + " <= " + lower + " { " + lower + " } else { " + e + " })"
                 : "(" + v + " <= " + lower + " ? " + lower + " : " + e + ")";
    }
    if (std::isfinite(c.upper)) {
        e = rust ? "(if " + v + " >= " + upper + " { " + upper + " } else { " + e + " })"
                 : "(" + v + " >= " + upper + " ? " + upper + " : " + e + ")";
    }
    return e;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
dtiTemplate(bool rust)
{
    using namespace Nelson::NFlow;
    BlockCodegenTemplate t;
    const std::string s = rust ? "s." : "s->";
    t.emitState = [](const BlockCodegenStateArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const DtiConfig c = readConfig(bd, a.dt, error);
        a.addState(
            "dti_x_" + a.id, a.fmt(c.externalIC ? 0.0 : bd.paramDouble(nflow::kInitial, 0.0)), "");
        a.addState("dti_next_" + a.id, a.fmt(0.0), "");
        a.addState("dti_y_" + a.id, a.fmt(0.0), "");
        a.addState("dti_sat_" + a.id, a.fmt(0.0), "");
        a.addState("dti_st_" + a.id, a.fmt(0.0), "");
        if (c.externalIC) {
            a.addState("dti_init_" + a.id, a.fmt(0.0), "");
        }
        if (c.reset != ResetKind::None) {
            resetCodegenStates(a, "dti");
        }
    };
    // The output read from the state, for a block that breaks a loop (forward
    // Euler, no reset, internal initial condition: see
    // discreteIntegratorHasFeedthrough).
    t.emitOutput = [s, rust](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const DtiConfig c = readConfig(bd, a.dt, error);
        const std::string x = s + "dti_x_" + a.id;
        const std::string atHit
            = c.limit ? clampText(c, x, a.fmt(c.upper), a.fmt(c.lower), rust) : x;
        const std::string hit = "t + 1e-6 >= " + s + "dti_next_" + a.id;
        a.line("out_" + a.id + " = "
            + (rust ? "if " + hit + " { " + atHit + " } else { " + s + "dti_y_" + a.id + " }"
                    : "(" + hit + ") ? " + atHit + " : " + s + "dti_y_" + a.id)
            + ";");
    };
    t.emitStep = [s, rust](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const DtiConfig c = readConfig(bd, a.dt, error);
        if (!error.empty()) {
            codegenError(a, rust, error);
            return;
        }
        const std::string id = a.id;
        auto let = [rust](const std::string& name, bool mut) {
            return rust ? std::string("let ") + (mut ? "mut " : "") + name + ": f64 = "
                        : std::string(mut ? "double " : "const double ") + name + " = ";
        };
        const bool hasReset = c.reset != ResetKind::None;
        a.line("{");
        a.line(rust ? "if t + 1e-6 >= " + s + "dti_next_" + id + " {"
                    : "if (t + 1e-6 >= " + s + "dti_next_" + id + ") {");
        a.line(let("nf_x", c.externalIC || hasReset) + s + "dti_x_" + id + ";");
        if (c.externalIC) {
            a.line(rust
                    ? "if " + s + "dti_init_" + id + " == 0.0 { nf_x = " + a.in[c.icPort] + "; }"
                    : "if (" + s + "dti_init_" + id + " == 0.0) { nf_x = " + a.in[c.icPort]
                        + "; }");
        }
        a.line(let("nf_st", false) + "nf_x;");
        a.line(let("nf_u", false) + a.in[0] + ";");
        const std::string ic
            = c.externalIC ? a.in[c.icPort] : a.fmt(bd.paramDouble(nflow::kInitial, 0.0));
        if (hasReset) {
            resetCodegenDecide(a, rust, c.reset, "dti", a.in[c.resetPort]);
            a.line(
                rust ? "if nf_fire { nf_x = " + ic + "; }" : "if (nf_fire) { nf_x = " + ic + "; }");
        }
        std::string y = "nf_x";
        if (c.method == Method::BackwardEuler) {
            y = "nf_x + " + a.fmt(c.kt) + " * nf_u";
        } else if (c.method == Method::Trapezoidal) {
            y = "nf_x + " + a.fmt(c.kt2) + " * nf_u";
        }
        const bool hold = hasReset && c.holdLevel;
        if (hold) {
            y = rust ? "if nf_fire { nf_x } else { " + y + " }" : "nf_fire ? nf_x : (" + y + ")";
        }
        a.line(let("nf_y", c.limit) + y + ";");
        a.line(let("nf_sat", c.limit) + a.fmt(0.0) + ";");
        if (c.limit) {
            std::string branch;
            if (std::isfinite(c.upper)) {
                const std::string up = a.fmt(c.upper);
                branch = rust ? "if nf_y >= " + up + " { nf_y = " + up + "; nf_sat = 1.0; }"
                              : "if (nf_y >= " + up + ") { nf_y = " + up + "; nf_sat = 1.0; }";
            }
            if (std::isfinite(c.lower)) {
                const std::string lo = a.fmt(c.lower);
                const std::string low = rust
                    ? "if nf_y <= " + lo + " { nf_y = " + lo + "; nf_sat = -1.0; }"
                    : "if (nf_y <= " + lo + ") { nf_y = " + lo + "; nf_sat = -1.0; }";
                branch = branch.empty() ? low : branch + " else " + low;
            }
            if (!branch.empty()) {
                a.line(branch);
            }
        }
        std::string next = "nf_x + " + a.fmt(c.kt) + " * nf_u";
        if (c.method == Method::BackwardEuler) {
            next = "nf_y";
        } else if (c.method == Method::Trapezoidal) {
            next = "nf_y + " + a.fmt(c.kt2) + " * nf_u";
        }
        if (hold) {
            next = rust ? "if nf_fire { nf_x } else { " + next + " }"
                        : "nf_fire ? nf_x : (" + next + ")";
        }
        if (c.limit) {
            next = clampText(c, "(" + next + ")", a.fmt(c.upper), a.fmt(c.lower), rust);
        }
        a.line(s + "dti_x_" + id + " = " + next + ";");
        a.line(s + "dti_y_" + id + " = nf_y;");
        a.line(s + "dti_sat_" + id + " = nf_sat;");
        a.line(s + "dti_st_" + id + " = nf_st;");
        if (hasReset) {
            resetCodegenCommit(a, rust, c.reset, "dti");
        }
        if (c.externalIC) {
            a.line(s + "dti_init_" + id + " = 1.0;");
        }
        a.line(s + "dti_next_" + id + " = t + " + clockPeriodLiteral(c.period, a.fmt, rust) + ";");
        a.line("}");
        a.line("}");
        a.line("out_" + id + " = " + s + "dti_y_" + id + ";");
        if (c.satPort >= 0) {
            a.line(
                "out_" + id + "_p" + std::to_string(c.satPort) + " = " + s + "dti_sat_" + id + ";");
        }
        if (c.statePort >= 0) {
            a.line("out_" + id + "_p" + std::to_string(c.statePort) + " = " + s + "dti_st_" + id
                + ";");
        }
    };
    return t;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCDiscreteIntegrator()
{
    return dtiTemplate(false);
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustDiscreteIntegrator()
{
    return dtiTemplate(true);
}
//=============================================================================
