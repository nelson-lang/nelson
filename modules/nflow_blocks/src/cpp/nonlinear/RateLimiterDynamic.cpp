//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// RateLimiterDynamic: the rising and falling rates of u are limited by the
// signals up (port 0, rising limit) and lo (port 2, falling limit, usually
// negative); u is port 1, as in the de facto standard. At each step of length
// T (the base step):
//   y(0) = u(0)
//   y(k) = Saturation Dynamic of u(k) between y(k-1) + lo(k) T (lower) and
//          y(k-1) + up(k) T (upper), the upper limit tested first.
// The first output is the first input (the initial-condition rule of the de
// facto standard since its 2023 revision). Direct feedthrough: ALGEBRAIC
// answers from the state committed at the previous step and is pure; UPDATE
// commits the new state, as the generated step does. Element-wise; a scalar
// limit applies to every element of u.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "nonlinear_blocks.hpp"
#include <algorithm>
#include <string>
//=============================================================================
namespace {
//=============================================================================
double
rateLimited(bool primed, double previous, double up, double u, double lo, double dt)
{
    if (!primed) {
        return u;
    }
    const double upper = previous + up * dt;
    const double lower = previous + lo * dt;
    return (u > upper) ? upper : ((u < lower) ? lower : u);
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::handleRateLimiterDynamic(SimCtx& ctx, const Block& b, Phase phase)
{
    auto& st = getState(ctx, b.nid);
    const int w = std::max(1, outputWidth(ctx, b.nid, 0));
    if (phase == Phase::INIT) {
        st.vec.assign(w, 0.0);
        st.resetPrimed = false;
        return false;
    }
    if (phase != Phase::ALGEBRAIC && phase != Phase::UPDATE) {
        return false;
    }
    if (!hasInput(ctx, b.nid, 0) || !hasInput(ctx, b.nid, 1) || !hasInput(ctx, b.nid, 2)) {
        return false;
    }
    if ((int)st.vec.size() != w) {
        st.vec.assign(w, 0.0);
    }
    SigView up = getInputSig(ctx, b.nid, 0);
    SigView u = getInputSig(ctx, b.nid, 1);
    SigView lo = getInputSig(ctx, b.nid, 2);
    auto element = [&](int i) {
        return rateLimited(
            st.resetPrimed, st.vec[i], sigAt(up, i), sigAt(u, i), sigAt(lo, i), ctx.dt);
    };
    if (phase == Phase::ALGEBRAIC) {
        return emitElementwise(ctx, b.nid, element);
    }
    std::vector<double> next(w);
    for (int i = 0; i < w; ++i) {
        next[i] = element(i);
    }
    st.vec = next;
    st.resetPrimed = true;
    return false;
}
//=============================================================================
namespace {
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
rateLimiterDynamicTemplate(bool rust)
{
    using namespace Nelson::NFlow;
    BlockCodegenTemplate t;
    const std::string s = rust ? "s." : "s->";
    t.emitState = [](const BlockCodegenStateArgs& a) {
        a.addState("rld_y_" + a.id, a.fmt(0.0), "");
        a.addState("rld_primed_" + a.id, a.fmt(0.0), "");
    };
    t.emitStep = [s, rust](const BlockCodegenArgs& a) {
        const std::string y = s + "rld_y_" + a.id;
        const std::string primed = s + "rld_primed_" + a.id;
        a.line("{");
        if (rust) {
            a.line("    let nf_up: f64 = " + a.in[0] + ";");
            a.line("    let nf_u: f64 = " + a.in[1] + ";");
            a.line("    let nf_lo: f64 = " + a.in[2] + ";");
            a.line("    let mut nf_y: f64 = nf_u;");
            a.line("    if " + primed + " != 0.0 {");
            a.line("        let nf_hi: f64 = " + y + " + nf_up * dt;");
            a.line("        let nf_lw: f64 = " + y + " + nf_lo * dt;");
            a.line("        nf_y = if nf_u > nf_hi { nf_hi } else if nf_u < nf_lw { nf_lw } else "
                   "{ nf_u };");
            a.line("    }");
        } else {
            a.line("    const double nf_up = " + a.in[0] + ";");
            a.line("    const double nf_u = " + a.in[1] + ";");
            a.line("    const double nf_lo = " + a.in[2] + ";");
            a.line("    double nf_y = nf_u;");
            a.line("    if (" + primed + " != 0.0) {");
            a.line("        const double nf_hi = " + y + " + nf_up * dt;");
            a.line("        const double nf_lw = " + y + " + nf_lo * dt;");
            a.line("        nf_y = (nf_u > nf_hi) ? nf_hi : ((nf_u < nf_lw) ? nf_lw : nf_u);");
            a.line("    }");
        }
        a.line("    " + y + " = nf_y;");
        a.line("    " + primed + " = 1.0;");
        a.line("    out_" + a.id + " = nf_y;");
        a.line("}");
    };
    return t;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCRateLimiterDynamic()
{
    return rateLimiterDynamicTemplate(false);
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustRateLimiterDynamic()
{
    return rateLimiterDynamicTemplate(true);
}
//=============================================================================
