//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// TappedDelayLine (the Tapped Delay block of the de facto standard, whose mask
// type is "Tapped Delay Line"): a scalar input delayed by 1 to NumDelays
// samples, all the delayed values on one vector output.
//
//   NumDelays       N >= 1 (-1, inherited by back-propagation, is not
//                   supported);
//   vinit           the delayed values before the input has filled them;
//   DelayOrder      'Oldest': [u(k-N) ... u(k-1)]; 'Newest': [u(k-1) ... u(k-N)];
//   includeCurrent  'on' adds u(k): last with 'Oldest', first with 'Newest'
//                   (the output then has N + 1 elements and the block reads its
//                   current input: direct feedthrough);
//   samptime        the sample period (-1: the base step).
//
// Self-scheduled (blockSelfSchedulesRate): the history advances at its own
// sample hits and the output holds between hits. hist = [u(k) ... u(k-N)] is
// the history after the hit k; at a hit the delayed values are hist[0..N-1]
// and the current value is the input, between hits they are hist[1..N] and
// hist[0].
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "NFlowCodegenHelpers.hpp"
#include "discrete_blocks.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <string>
#include <vector>
//=============================================================================
namespace {
//=============================================================================
struct TdlConfig
{
    int delays = 4;
    double initial = 0.0;
    bool newest = false;
    bool current = false;
    double period = 0.0; // 0: the base step
    int
    width() const
    {
        return delays + (current ? 1 : 0);
    }
};
//=============================================================================
TdlConfig
readTdlConfig(const nflow::BlockDescriptor& bd, std::string& error)
{
    using namespace Nelson::NFlow;
    TdlConfig c;
    const nflow::json& params = bd.raw()[nflow::kParams];
    auto present = [&params](const char* key) {
        return params.is_object() && params.contains(key) && !params[key].is_null();
    };
    const double nan = std::numeric_limits<double>::quiet_NaN();
    if (present("NumDelays")) {
        const double n = bd.paramDouble("NumDelays", nan);
        if (n == -1.0) {
            error = "NumDelays -1 (inherited by back-propagation) is not supported; give the "
                    "number of delays";
        } else if (std::isnan(n) || n < 1.0 || n != std::floor(n) || n > 100000.0) {
            error = "parameter 'NumDelays' is " + params["NumDelays"].dump()
                + "; expected a positive integer";
        } else {
            c.delays = static_cast<int>(n);
        }
    }
    if (error.empty() && present("vinit")) {
        const double v = bd.paramDouble("vinit", nan);
        if (bd.paramList("vinit").size() > 1 || !std::isfinite(v)) {
            error = "parameter 'vinit' is " + params["vinit"].dump() + "; expected a finite scalar";
        } else {
            c.initial = v;
        }
    }
    if (error.empty()) {
        c.newest
            = choiceParam(bd, "DelayOrder", "Oldest", { "Oldest", "Newest" }, error) == "Newest";
    }
    if (error.empty()) {
        c.current = checkboxParam(bd, "includeCurrent", false, error);
    }
    if (error.empty() && present("samptime")) {
        const double ts = bd.paramDouble("samptime", nan);
        if (ts == -1.0) {
            c.period = 0.0;
        } else if (std::isnan(ts) || !std::isfinite(ts) || ts <= 0.0) {
            error = "parameter 'samptime' is " + params["samptime"].dump()
                + "; expected -1 (the base step) or a positive period";
        } else {
            c.period = ts;
        }
    }
    return c;
}
//=============================================================================
// Output element i from the delayed values (delayed(j) = u(k-1-j), j < N) and
// the current value.
template <typename Delayed>
double
tdlElement(const TdlConfig& c, int i, Delayed delayed, double current)
{
    const int n = c.delays;
    if (c.newest) {
        if (c.current) {
            return i == 0 ? current : delayed(i - 1);
        }
        return delayed(i);
    }
    if (c.current && i == n) {
        return current;
    }
    return delayed(n - 1 - i);
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::resolveTappedDelayLineDims(const Block& b, const ValMap& vars,
    const std::vector<PortSig>& inSigs, std::vector<PortSig>& outSigs, std::string& err)
{
    nflow::BlockDescriptor bd(b, vars);
    const TdlConfig c = readTdlConfig(bd, err);
    if (!err.empty()) {
        return false;
    }
    if (!inSigs.empty() && inSigs[0].width() > 1) {
        err = "the input must be a scalar (width " + std::to_string(inSigs[0].width()) + ")";
        return false;
    }
    outSigs[0].setVector(c.width());
    outSigs[0].type = SigType::Double;
    return true;
}
//=============================================================================
bool
Nelson::NFlow::handleTappedDelayLine(SimCtx& ctx, const Block& b, Phase phase)
{
    auto& st = getState(ctx, b.nid);
    nflow::BlockDescriptor bd(b, ctx.variables);
    std::string error;
    const TdlConfig c = readTdlConfig(bd, error);
    const int n = c.delays;
    if (phase == Phase::INIT) {
        if (!error.empty()) {
            failBlock(ctx, b, "invalid_parameter", error);
            return false;
        }
        st.delayBuffer.assign(n + 1, c.initial);
        st.dTs = c.period > 0.0 ? c.period : ctx.dt;
        st.dNextTime = ctx.tStart;
        return false;
    }
    if (!error.empty() || (int)st.delayBuffer.size() != n + 1) {
        return false;
    }
    const bool hit = ctx.t + 1e-6 >= st.dNextTime;
    if (phase == Phase::OUTPUT || phase == Phase::ALGEBRAIC) {
        const std::vector<double>& h = st.delayBuffer;
        double current = h[0];
        if (c.current && hit) {
            current = hasInput(ctx, b.nid, 0) ? sigAt(getInputSig(ctx, b.nid, 0), 0) : 0.0;
        }
        const int first = hit ? 0 : 1;
        double* y = outputSlice(ctx, b.nid, 0);
        const int w = std::min(c.width(), std::max(1, outputWidth(ctx, b.nid, 0)));
        bool changed = false;
        for (int i = 0; i < w; ++i) {
            const double v
                = tdlElement(c, i, [&](int j) { return h[(size_t)(first + j)]; }, current);
            changed = changed || y[i] != v;
            y[i] = v;
        }
        return changed;
    }
    if (phase == Phase::UPDATE) {
        if (!hit) {
            return false;
        }
        const double u = hasInput(ctx, b.nid, 0) ? sigAt(getInputSig(ctx, b.nid, 0), 0) : 0.0;
        for (int j = n; j > 0; --j) {
            st.delayBuffer[(size_t)j] = st.delayBuffer[(size_t)j - 1];
        }
        st.delayBuffer[0] = u;
        st.dNextTime = ctx.t + st.dTs;
        return false;
    }
    return false;
}
//=============================================================================
namespace {
//=============================================================================
// Generated code: tdl_h<j>_<id> holds hist[j] (j = 0..N), tdl_next_<id> the
// next sample hit. The expanded diagram keeps the block as one block whose
// output element i is its output port i (NFlowVectorExpand).
Nelson::NFlow::BlockCodegenTemplate
tdlTemplate(bool rust)
{
    using namespace Nelson::NFlow;
    BlockCodegenTemplate t;
    const std::string s = rust ? "s." : "s->";
    t.emitState = [](const BlockCodegenStateArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const TdlConfig c = readTdlConfig(bd, error);
        if (!error.empty()) {
            return;
        }
        for (int j = 0; j <= c.delays; ++j) {
            a.addState("tdl_h" + std::to_string(j) + "_" + a.id, a.fmt(c.initial), "");
        }
        a.addState("tdl_next_" + a.id, a.fmt(0.0), "");
    };
    // The output of the samples: from the history at a hit (the current value
    // comes with the step of a block with includeCurrent).
    auto outputs = [s, rust](const BlockCodegenArgs& a, const TdlConfig& c, const std::string& hit,
                       const std::string& current) {
        for (int i = 0; i < c.width(); ++i) {
            const std::string out
                = i == 0 ? "out_" + a.id : "out_" + a.id + "_p" + std::to_string(i);
            const bool isCurrent
                = c.current && ((c.newest && i == 0) || (!c.newest && i == c.delays));
            if (isCurrent) {
                const std::string held = s + "tdl_h0_" + a.id;
                a.line(out + " = "
                    + (rust ? "if " + hit + " { " + current + " } else { " + held + " };"
                            : "(" + hit + ") ? " + current + " : " + held + ";"));
                continue;
            }
            const int j = c.newest ? (c.current ? i - 1 : i) : c.delays - 1 - i;
            const std::string atHit = s + "tdl_h" + std::to_string(j) + "_" + a.id;
            const std::string between = s + "tdl_h" + std::to_string(j + 1) + "_" + a.id;
            a.line(out + " = "
                + (rust ? "if " + hit + " { " + atHit + " } else { " + between + " };"
                        : "(" + hit + ") ? " + atHit + " : " + between + ";"));
        }
    };
    t.emitOutput = [s, outputs](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const TdlConfig c = readTdlConfig(bd, error);
        if (!error.empty() || c.current) {
            return;
        }
        outputs(a, c, "t + 1e-6 >= " + s + "tdl_next_" + a.id, std::string());
    };
    t.emitStep = [s, rust, outputs](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const TdlConfig c = readTdlConfig(bd, error);
        if (!error.empty()) {
            codegenError(a, rust, error);
            return;
        }
        const std::string next = s + "tdl_next_" + a.id;
        a.line("{");
        a.line(rust ? "let nf_hit: bool = t + 1e-6 >= " + next + ";"
                    : "const int nf_hit = (t + 1e-6 >= " + next + ");");
        a.line((rust ? "let nf_u: f64 = " : "const double nf_u = ") + a.in[0] + ";");
        outputs(a, c, "nf_hit", "nf_u");
        a.line(rust ? "if nf_hit {" : "if (nf_hit) {");
        for (int j = c.delays; j > 0; --j) {
            a.line("    " + s + "tdl_h" + std::to_string(j) + "_" + a.id + " = " + s + "tdl_h"
                + std::to_string(j - 1) + "_" + a.id + ";");
        }
        a.line("    " + s + "tdl_h0_" + a.id + " = nf_u;");
        a.line("    " + next + " = t + "
            + clockPeriodLiteral(c.period > 0.0 ? c.period : a.dt, a.fmt, rust) + ";");
        a.line("}");
        a.line("}");
    };
    return t;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCTappedDelayLine()
{
    return tdlTemplate(false);
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustTappedDelayLine()
{
    return tdlTemplate(true);
}
//=============================================================================
