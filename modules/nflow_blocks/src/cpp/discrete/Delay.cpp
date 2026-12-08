//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Delay: y(n) = u(n - D), self-clocked on its SampleTime.
//
// Parameters of the de facto standard:
//   DelayLength (D, at least 1), DelayLengthSource 'Dialog' | 'Input port'
//     (then d is read from an input port, rounded and clipped to
//     DelayLengthUpperLimit; below 1 it is an error);
//   InitialCondition (scalar, or one value per element: the output of the first
//     D hits), InitialConditionSource 'Dialog' | 'Input port' (x0, read at the
//     first hit);
//   ExternalReset 'None' | 'Rising' | 'Falling' | 'Either' | 'Level' |
//     'Level hold': at a reset hit the buffer is refilled with the initial
//     condition and the output is the initial condition ('Level': while the
//     line is nonzero and on its return to zero; 'Level hold': while nonzero);
//   ShowEnablePort 'off' | 'on': while the enable line is not positive the
//     block does not run and holds its output.
// Ports in: u, [d], [enable], [reset], [x0]; one output.
//
// Without any port beyond u the block answers from its buffer (no direct
// feedthrough, it breaks a loop); the ports make it read its current inputs
// (see delayHasFeedthrough).
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include <cmath>
#include <algorithm>
#include <string>
#include <vector>
#include "discrete_blocks.hpp"
//=============================================================================
namespace {
//=============================================================================
using Nelson::NFlow::ResetKind;
//=============================================================================
struct DelayConfig
{
    int length = 1; // D, or the buffer size (upper limit) with an input-port length
    bool lengthPort = false;
    bool icPort = false;
    bool enable = false;
    ResetKind reset = ResetKind::None;
    int dPort = -1;
    int enablePort = -1;
    int resetPort = -1;
    int x0Port = -1;
    int inputs = 1;
    // Any port beyond u: the general path (the buffer is read at the hit).
    bool
    general() const
    {
        return lengthPort || icPort || enable || reset != ResetKind::None;
    }
};
//=============================================================================
DelayConfig
readConfig(const nflow::BlockDescriptor& bd, std::string& error)
{
    using namespace Nelson::NFlow;
    DelayConfig c;
    c.lengthPort = choiceParam(bd, "DelayLengthSource", "Dialog", { "Dialog", "Input port" }, error)
        == "Input port";
    c.icPort
        = choiceParam(bd, "InitialConditionSource", "Dialog", { "Dialog", "Input port" }, error)
        == "Input port";
    const std::string reset = choiceParam(bd, "ExternalReset", "None",
        { "None", "Rising", "Falling", "Either", "Level", "Level hold" }, error);
    if (reset == "Rising") {
        c.reset = ResetKind::Rising;
    } else if (reset == "Falling") {
        c.reset = ResetKind::Falling;
    } else if (reset == "Either") {
        c.reset = ResetKind::Either;
    } else if (reset == "Level") {
        c.reset = ResetKind::NonZeroOrRelease;
    } else if (reset == "Level hold") {
        c.reset = ResetKind::NonZero;
    }
    c.enable = checkboxParam(bd, "ShowEnablePort", false, error);
    if (c.lengthPort) {
        const double upper = bd.paramDouble("DelayLengthUpperLimit", 100.0);
        if (!(upper >= 1.0) || std::isinf(upper)) {
            if (error.empty()) {
                error = "DelayLengthUpperLimit must be a finite length of at least 1";
            }
            c.length = 1;
        } else {
            c.length = static_cast<int>(std::floor(upper));
        }
    } else {
        c.length = std::max(1, (int)std::round(bd.paramDouble(nflow::kSteps, 1.0)));
    }
    int in = 1;
    if (c.lengthPort) {
        c.dPort = in++;
    }
    if (c.enable) {
        c.enablePort = in++;
    }
    if (c.reset != ResetKind::None) {
        c.resetPort = in++;
    }
    if (c.icPort) {
        c.x0Port = in++;
    }
    c.inputs = in;
    return c;
}
//=============================================================================
// The dialog initial condition: a scalar (broadcast) or one value per element.
std::vector<double>
dialogIC(const nflow::BlockDescriptor& bd, int w, std::string& error)
{
    std::vector<double> list = bd.paramList(nflow::kInitial);
    if (list.empty()) {
        list.push_back(bd.paramDouble(nflow::kInitial, 0.0));
    }
    if (list.size() != 1 && (int)list.size() != w) {
        if (error.empty()) {
            error = "InitialCondition has " + std::to_string(list.size())
                + " values; expected 1 or the signal width " + std::to_string(w);
        }
        return std::vector<double>(w, 0.0);
    }
    std::vector<double> out(w);
    for (int i = 0; i < w; ++i) {
        out[i] = list.size() == 1 ? list[0] : list[i];
    }
    return out;
}
//=============================================================================
// General path, one element at a hit. BlockState fields:
//   queue     [w * N] buffers, element e at [e*N, e*N + N), index 0 the oldest
//   outLatch  the output of the last hit (held between hits and while disabled)
//   vec / vec2  reset edge latch / previous reset value; resetPrimed  a hit ran
//   mode      the x0 input has been loaded
struct DelayHit
{
    bool load = false; // the x0 input is loaded now
    double x0 = 0.0;
    bool enabled = true;
    bool fire = false;
    double ic = 0.0;
    int d = 1;
    double dRaw = 1.0;
    double r = 0.0;
    double y = 0.0;
};
//=============================================================================
DelayHit
evaluateHit(Nelson::NFlow::SimCtx& ctx, const Nelson::NFlow::Block& b, const DelayConfig& c,
    const std::vector<double>& ic, int e)
{
    using namespace Nelson::NFlow;
    auto& st = getState(ctx, b.nid);
    const int n = c.length;
    DelayHit h;
    h.load = c.icPort && st.mode == 0;
    h.x0 = c.x0Port >= 0 ? sigAt(getInputSig(ctx, b.nid, c.x0Port), e) : 0.0;
    h.ic = c.icPort ? h.x0 : (e < (int)ic.size() ? ic[e] : 0.0);
    const double last = (e < (int)st.outLatch.size()) ? st.outLatch[e] : 0.0;
    h.enabled = c.enablePort < 0 || sigAt(getInputSig(ctx, b.nid, c.enablePort), e) > 0.0;
    if (!h.enabled) {
        h.y = h.load ? h.x0 : last;
        return h;
    }
    if (c.resetPort >= 0) {
        h.r = sigAt(getInputSig(ctx, b.nid, c.resetPort), e);
        const double latch = (e < (int)st.vec.size()) ? st.vec[e] : 0.0;
        const double previous = (e < (int)st.vec2.size()) ? st.vec2[e] : 0.0;
        h.fire = resetFires(c.reset, st.resetPrimed, latch, previous, h.r);
    }
    h.d = n;
    if (c.dPort >= 0) {
        h.dRaw = std::floor(sigAt(getInputSig(ctx, b.nid, c.dPort), e) + 0.5);
        h.d = (int)std::min((double)n, std::max(1.0, h.dRaw));
    }
    if (h.fire) {
        h.y = h.ic;
    } else if (h.load) {
        h.y = h.x0;
    } else {
        const size_t base = (size_t)e * n;
        h.y = (base + n - h.d < st.queue.size()) ? st.queue[base + n - h.d] : 0.0;
    }
    return h;
}
//=============================================================================
bool
handleGeneral(Nelson::NFlow::SimCtx& ctx, const Nelson::NFlow::Block& b, const DelayConfig& c,
    const std::vector<double>& ic, int w, Nelson::NFlow::Phase phase)
{
    using namespace Nelson::NFlow;
    auto& st = getState(ctx, b.nid);
    const int n = c.length;
    if (phase == Phase::INIT) {
        st.queue.assign((size_t)n * w, 0.0);
        st.outLatch.assign(w, 0.0);
        if (!c.icPort) {
            for (int e = 0; e < w; ++e) {
                std::fill(
                    st.queue.begin() + (size_t)e * n, st.queue.begin() + (size_t)e * n + n, ic[e]);
                st.outLatch[e] = ic[e];
            }
        }
        st.vec.assign(w, 0.0);
        st.vec2.assign(w, 0.0);
        st.resetPrimed = false;
        st.mode = 0;
        return false;
    }
    const bool hit = ctx.t + 1e-6 >= st.dNextTime;
    if (phase == Phase::OUTPUT || phase == Phase::ALGEBRAIC) {
        double* y = outputSlice(ctx, b.nid, 0);
        for (int e = 0; e < w; ++e) {
            y[e] = hit ? evaluateHit(ctx, b, c, ic, e).y
                       : ((e < (int)st.outLatch.size()) ? st.outLatch[e] : 0.0);
        }
        return false;
    }
    if (phase != Phase::UPDATE || !hit) {
        return false;
    }
    std::vector<DelayHit> hits(w);
    for (int e = 0; e < w; ++e) {
        hits[e] = evaluateHit(ctx, b, c, ic, e);
        if (hits[e].enabled && c.dPort >= 0 && hits[e].dRaw < 1.0) {
            failBlock(ctx, b, "delay_length",
                "the delay length read from the input port is " + std::to_string(hits[e].dRaw)
                    + "; it must be at least 1");
            return false;
        }
    }
    bool ran = false;
    for (int e = 0; e < w; ++e) {
        const DelayHit& h = hits[e];
        double* buf = st.queue.data() + (size_t)e * n;
        if (h.load) {
            std::fill(buf, buf + n, h.x0);
            st.outLatch[e] = h.x0;
        }
        if (!h.enabled) {
            continue;
        }
        ran = true;
        if (h.fire) {
            std::fill(buf, buf + n, h.ic);
        }
        std::copy(buf + 1, buf + n, buf);
        buf[n - 1] = sigAt(getInputSig(ctx, b.nid, 0), e);
        st.outLatch[e] = h.y;
        if (c.resetPort >= 0) {
            st.vec[e] = edgeZeroSideLatch(st.vec[e], h.r, st.resetPrimed);
            st.vec2[e] = h.r;
        }
    }
    if (ran) {
        st.resetPrimed = true;
    }
    st.mode = 1;
    st.dNextTime = ctx.t + st.dTs;
    st.output = st.outLatch.empty() ? 0.0 : st.outLatch[0];
    return false;
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::handleDdelay(SimCtx& ctx, const Block& b, Phase phase)
{
    auto& st = getState(ctx, b.nid);
    nflow::BlockDescriptor bdCfg(b, ctx.variables);
    std::string error;
    const DelayConfig cfg = readConfig(bdCfg, error);
    const int wCfg = std::max(1, outputWidth(ctx, b.nid, 0));
    const std::vector<double> ic = dialogIC(bdCfg, wCfg, error);
    if (phase == Phase::INIT && error.empty() && b.inputs < cfg.inputs) {
        error = "the parameters ask for " + std::to_string(cfg.inputs) + " input(s); the block has "
            + std::to_string(b.inputs);
    }
    if (!error.empty()) {
        if (phase == Phase::INIT) {
            failBlock(ctx, b, "invalid_parameter", error);
        }
        return false;
    }
    if (cfg.general()) {
        if (phase == Phase::INIT) {
            st.dTs = selfClockPeriod(bdCfg, ctx.dt);
            st.dNextTime = 0.0;
            st.dLastOut = 0.0;
            st.output = 0.0;
        }
        return handleGeneral(ctx, b, cfg, ic, wCfg, phase);
    }
    // Per-element FIFO ring: st.queue is a flat [width * steps] buffer,
    // element e occupying [e*steps, e*steps+steps); delayIndex is the shared
    // head. st.outLatch holds the per-element delayed output.
    if (phase == Phase::INIT) {
        nflow::BlockDescriptor bd(b, ctx.variables);
        int steps = std::max(1, (int)std::round(bd.paramDouble(nflow::kSteps, 1.0)));
        double ts_v = selfClockPeriod(bd, ctx.dt);
        const int w = std::max(1, outputWidth(ctx, b.nid, 0));
        st.queue.assign((size_t)steps * w, 0.0);
        for (int e = 0; e < w; ++e) {
            std::fill(st.queue.begin() + (size_t)e * steps,
                st.queue.begin() + (size_t)e * steps + steps, ic[e]);
        }
        st.delayIndex = 0;
        st.outLatch = ic;
        st.dTs = ts_v;
        st.dNextTime = 0.0;
        st.dLastOut = ic[0];
        st.output = ic[0];
        return false;
    }
    if (phase == Phase::OUTPUT) {
        const int w = std::max(1, outputWidth(ctx, b.nid, 0));
        if (w <= 1) {
            setOutput(ctx, b.nid, st.outLatch.empty() ? st.output : st.outLatch[0]);
        } else {
            double* y = outputSlice(ctx, b.nid, 0);
            for (int e = 0; e < w; ++e) {
                y[e] = (e < (int)st.outLatch.size()) ? st.outLatch[e] : 0.0;
            }
        }
        return false;
    }
    if (phase == Phase::UPDATE) {
        nflow::BlockDescriptor bd(b, ctx.variables);
        double ts_v = selfClockPeriod(bd, ctx.dt);
        st.dTs = ts_v;
        int steps = std::max(1, (int)std::round(bd.paramDouble(nflow::kSteps, 1.0)));
        const int w = std::max(1, outputWidth(ctx, b.nid, 0));
        if (ctx.t + 1e-6 >= st.dNextTime) {
            // Keep the buffer sized to steps*width (Steps may be tunable).
            if ((int)st.queue.size() != steps * w) {
                st.queue.assign((size_t)steps * w, 0.0);
                st.delayIndex = 0;
            }
            if ((int)st.outLatch.size() != w) {
                st.outLatch.assign(w, 0.0);
            }
            SigView u = getInputSig(ctx, b.nid, 0);
            const int head = st.delayIndex % steps;
            const int oldest = (head + 1) % steps;
            for (int e = 0; e < w; ++e) {
                double* ring = st.queue.data() + (size_t)e * steps;
                ring[head] = sigAt(u, e);
                st.outLatch[e] = ring[oldest];
            }
            st.delayIndex = oldest;
            st.dLastOut = st.outLatch.empty() ? 0.0 : st.outLatch[0];
            st.dNextTime = ctx.t + ts_v;
        }
        st.output = st.outLatch.empty() ? st.dLastOut : st.outLatch[0];
        return false;
    }
    return false;
}
//=============================================================================
namespace {
//=============================================================================
// General path of the generated code (one scalar element): the buffer is a
// shift register, index 0 the oldest.
void
emitGeneralStep(
    const Nelson::NFlow::BlockCodegenArgs& a, const DelayConfig& c, double ic, bool rust)
{
    using namespace Nelson::NFlow;
    nflow::BlockDescriptor bd(*a.block, *a.variables);
    const std::string s = rust ? "s." : "s->";
    const std::string buf = s + "ddelay_buf_" + a.id;
    const std::string n = std::to_string(c.length);
    const double ts = selfClockPeriod(bd, a.dt);
    auto open = [&](const std::string& cond) {
        a.line(rust ? "if " + cond + " {" : "if (" + cond + ") {");
    };
    auto fill = [&](const std::string& v) {
        a.line(rust
                ? "for nf_i in 0.." + n + " { " + buf + "[nf_i] = " + v + "; }"
                : "for (int nf_i = 0; nf_i < " + n + "; nf_i++) " + buf + "[nf_i] = " + v + ";");
    };
    a.line("{");
    open("t + 1e-6 >= " + s + "ddelay_next_" + a.id);
    if (c.icPort) {
        const std::string x0 = a.in[c.x0Port];
        open(s + "ddelay_init_" + a.id + " == 0.0");
        fill(x0);
        a.line(s + "ddelay_last_" + a.id + " = " + x0 + ";");
        a.line(s + "ddelay_init_" + a.id + " = 1.0;");
        a.line("}");
    }
    if (c.enable) {
        open(a.in[c.enablePort] + " > 0.0");
    }
    if (c.reset != ResetKind::None) {
        resetCodegenDecide(a, rust, c.reset, "ddelay", a.in[c.resetPort]);
        open("nf_fire");
        fill(c.icPort ? a.in[c.x0Port] : a.fmt(ic));
        a.line("}");
    }
    if (c.lengthPort) {
        const std::string d = a.in[c.dPort];
        if (rust) {
            a.line("let mut nf_d: i64 = libm::floor(" + d + " + 0.5) as i64;");
            a.line("if nf_d < 1 { nf_d = 1; }");
            a.line("if nf_d > " + n + " { nf_d = " + n + "; }");
            a.line(s + "ddelay_last_" + a.id + " = " + buf + "[(" + n + " - nf_d) as usize];");
        } else {
            a.line("int nf_d = (int)floor(" + d + " + 0.5);");
            a.line("if (nf_d < 1) nf_d = 1;");
            a.line("if (nf_d > " + n + ") nf_d = " + n + ";");
            a.line(s + "ddelay_last_" + a.id + " = " + buf + "[" + n + " - nf_d];");
        }
    } else {
        a.line(s + "ddelay_last_" + a.id + " = " + buf + "[0];");
    }
    const std::string n1 = std::to_string(c.length - 1);
    a.line(rust ? "for nf_i in 0.." + n1 + " { " + buf + "[nf_i] = " + buf + "[nf_i + 1]; }"
                : "for (int nf_i = 0; nf_i < " + n1 + "; nf_i++) " + buf + "[nf_i] = " + buf
                + "[nf_i + 1];");
    a.line(buf + "[" + n1 + "] = " + a.in[0] + ";");
    if (c.reset != ResetKind::None) {
        resetCodegenCommit(a, rust, c.reset, "ddelay");
    }
    if (c.enable) {
        a.line("}");
    }
    a.line(s + "ddelay_next_" + a.id + " = t + " + clockPeriodLiteral(ts, a.fmt, rust) + ";");
    a.line("}");
    a.line("}");
    a.line("out_" + a.id + " = " + s + "ddelay_last_" + a.id + ";");
}
//=============================================================================
// Shared checks of the two code generators: the configuration, or an error
// line in the generated code.
bool
codegenConfig(const Nelson::NFlow::BlockCodegenArgs& a, bool rust, DelayConfig& c, double& ic)
{
    nflow::BlockDescriptor bd(*a.block, *a.variables);
    std::string error;
    c = readConfig(bd, error);
    ic = bd.paramDouble(nflow::kInitial, 0.0);
    if (!error.empty()) {
        Nelson::NFlow::codegenError(a, rust, error);
        return false;
    }
    return true;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCDdelay()
{
    BlockCodegenTemplate t;
    t.emitState = [](const BlockCodegenStateArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const DelayConfig c = readConfig(bd, error);
        const double ic = c.icPort ? 0.0 : bd.paramDouble(nflow::kInitial, 0.0);
        // An initial condition of 0 keeps the historical text.
        const std::string icText = (ic == 0.0) ? std::string("0.0") : a.fmt(ic);
        int steps = c.length;
        if (steps < 1) {
            steps = 1;
        }
        a.declState("double ddelay_buf_" + a.id + "[" + std::to_string(steps) + "];");
        a.addState("ddelay_next_" + a.id, "0.0", "");
        a.addState("ddelay_last_" + a.id, icText, "");
        a.addInit("  for (int i = 0; i < " + std::to_string(steps) + "; i++) s->ddelay_buf_" + a.id
            + "[i] = " + icText + ";");
        if (c.icPort) {
            a.addState("ddelay_init_" + a.id, "0.0", "");
        }
        if (c.reset != ResetKind::None) {
            resetCodegenStates(a, "ddelay");
        }
    };
    t.emitOutput = [](const BlockCodegenArgs& a) {
        a.line("out_" + a.id + " = s->ddelay_last_" + a.id + ";");
    };
    t.emitStep = [](const BlockCodegenArgs& a) {
        DelayConfig c;
        double ic = 0.0;
        if (!codegenConfig(a, false, c, ic)) {
            return;
        }
        if (c.general()) {
            emitGeneralStep(a, c, ic, false);
            return;
        }
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        int steps = std::max(1, static_cast<int>(std::round(bd.paramDouble(nflow::kSteps, 0.0))));
        if (steps < 1) {
            steps = 1;
        }
        double ts = selfClockPeriod(bd, a.dt);
        a.line("out_" + a.id + " = s->ddelay_last_" + a.id + ";");
        a.line("if (t + 1e-6 >= s->ddelay_next_" + a.id + ") {");
        a.line("  for (int i = 0; i < " + std::to_string(steps - 1) + "; i++) s->ddelay_buf_" + a.id
            + "[i] = s->ddelay_buf_" + a.id + "[i + 1];");
        a.line(
            "  s->ddelay_buf_" + a.id + "[" + std::to_string(steps - 1) + "] = " + a.in[0] + ";");
        a.line("  s->ddelay_last_" + a.id + " = s->ddelay_buf_" + a.id + "[0];");
        a.line("  s->ddelay_next_" + a.id + " = t + " + clockPeriodLiteral(ts, a.fmt, false) + ";");
        a.line("}");
    };
    return t;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustDdelay()
{
    BlockCodegenTemplate t;
    t.emitState = [](const BlockCodegenStateArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const DelayConfig c = readConfig(bd, error);
        const double ic = c.icPort ? 0.0 : bd.paramDouble(nflow::kInitial, 0.0);
        int steps = c.length;
        if (steps < 1) {
            steps = 1;
        }
        a.declState("    pub ddelay_buf_" + a.id + ": [f64; " + std::to_string(steps) + "],");
        a.declState("    pub ddelay_next_" + a.id + ": f64,");
        a.declState("    pub ddelay_last_" + a.id + ": f64,");
        a.addInit(
            "    s.ddelay_buf_" + a.id + " = [" + a.fmt(ic) + "; " + std::to_string(steps) + "]; ");
        a.addInit("    s.ddelay_next_" + a.id + " = 0.0_f64;");
        // An initial condition of 0 keeps the historical text.
        a.addInit("    s.ddelay_last_" + a.id + " = "
            + (ic == 0.0 ? std::string("0.0_f64") : a.fmt(ic)) + ";");
        if (c.icPort) {
            a.addState("ddelay_init_" + a.id, a.fmt(0.0), "");
        }
        if (c.reset != ResetKind::None) {
            resetCodegenStates(a, "ddelay");
        }
    };
    t.emitOutput = [](const BlockCodegenArgs& a) {
        a.line("out_" + a.id + " = s.ddelay_last_" + a.id + ";");
    };
    t.emitStep = [](const BlockCodegenArgs& a) {
        DelayConfig c;
        double ic = 0.0;
        if (!codegenConfig(a, true, c, ic)) {
            return;
        }
        if (c.general()) {
            emitGeneralStep(a, c, ic, true);
            return;
        }
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        int steps = std::max(1, static_cast<int>(std::round(bd.paramDouble(nflow::kSteps, 0.0))));
        if (steps < 1) {
            steps = 1;
        }
        double ts = selfClockPeriod(bd, a.dt);
        a.line("out_" + a.id + " = s.ddelay_last_" + a.id + ";");
        a.line("if (t + 1e-6 >= s.ddelay_next_" + a.id + ") {");
        a.line("    for i in 0.." + std::to_string(steps > 0 ? steps - 1 : 0) + " { s.ddelay_buf_"
            + a.id + "[i] = s.ddelay_buf_" + a.id + "[i + 1]; }");
        a.line("    s.ddelay_buf_" + a.id + "[" + std::to_string(std::max(1, steps) - 1)
            + "] = " + a.in[0] + ";");
        a.line("    s.ddelay_last_" + a.id + " = s.ddelay_buf_" + a.id + "[0];");
        a.line("    s.ddelay_next_" + a.id + " = t + " + clockPeriodLiteral(ts, a.fmt, true) + ";");
        a.line("}");
    };
    return t;
}
//=============================================================================
