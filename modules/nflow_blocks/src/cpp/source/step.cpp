//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Step: Before for t < Time, After for t >= Time.
//   SampleTime <= 0 (0 continuous, -1 inherited): the step switches at Time.
//   SampleTime > 0: the output is held between the sample hits tStart + k*Ts,
//   so the step switches at the first hit at or after Time.
//   SampleTime inf: sampled once at the start time, then held.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include <cmath>
#include <algorithm>
#include <limits>
#include "source_blocks.hpp"
//=============================================================================
namespace {
//=============================================================================
// Tolerance of the sample-hit arithmetic (shared with the generated code).
constexpr double kHitTol = 1e-9;
//=============================================================================
struct StepParams
{
    double time = 0.0;
    double before = 0.0;
    double after = 1.0;
    double ts = 0.0;
};
//=============================================================================
StepParams
readStep(const nflow::BlockDescriptor& bd)
{
    StepParams p;
    p.time = bd.paramDouble(nflow::kStepTime, 0.0);
    p.before = bd.paramDouble("Before", 0.0);
    p.after = bd.paramDouble("After", 1.0);
    p.ts = bd.paramDouble(nflow::kTs, 0.0);
    return p;
}
//=============================================================================
double
stepValue(const StepParams& p, double t, double tStart)
{
    if (!(p.ts > 0.0)) {
        return (t >= p.time) ? p.after : p.before;
    }
    if (std::isinf(p.ts)) {
        return (tStart >= p.time - kHitTol) ? p.after : p.before;
    }
    const double lastHit = tStart + std::floor((t - tStart) / p.ts + kHitTol) * p.ts;
    return (lastHit >= p.time - kHitTol) ? p.after : p.before;
}
//=============================================================================
} // namespace
//=============================================================================
double
Nelson::NFlow::stepSwitchInstant(const nflow::BlockDescriptor& bd, double tStart)
{
    const StepParams p = readStep(bd);
    if (!(p.ts > 0.0)) {
        return p.time;
    }
    if (std::isinf(p.ts)) {
        return std::numeric_limits<double>::infinity();
    }
    const double k = std::ceil((p.time - kHitTol - tStart) / p.ts - kHitTol);
    return tStart + std::max(0.0, k) * p.ts;
}
//=============================================================================
bool
Nelson::NFlow::handleStep(SimCtx& ctx, const Block& b, Phase phase)
{
    nflow::BlockDescriptor bd(b, ctx.variables);
    if (phase == Phase::OUTPUT) {
        setOutput(ctx, b.nid, stepValue(readStep(bd), ctx.t, ctx.tStart));
        return false;
    }
    if (phase == Phase::ZERO_CROSSING) {
        // Surface for the step discontinuity: a variable-step solver locates
        // the switching instant exactly and cold-restarts there instead of
        // stepping over the jump. Inactive on the fixed-step path (no g vector).
        double* g = blockG(ctx, b.nid);
        if (g) {
            const double ts = stepSwitchInstant(bd, ctx.tStart);
            g[0] = std::isinf(ts) ? 1.0 : ctx.t - ts;
        }
        return false;
    }
    return false;
}
//=============================================================================
namespace {
//=============================================================================
// The output expression of the generated code (generated code starts at
// t = 0). The default step (Before 0, After 1, continuous) keeps its historical
// text.
std::string
stepExpression(const Nelson::NFlow::BlockCodegenArgs& a, bool rust)
{
    nflow::BlockDescriptor bd(*a.block, *a.variables);
    const StepParams p = readStep(bd);
    const std::string time = Nelson::NFlow::codegenParam(a, nflow::kStepTime, p.time, 0.0);
    std::string before = Nelson::NFlow::codegenParam(a, "Before", p.before, 0.0);
    std::string after = Nelson::NFlow::codegenParam(a, "After", p.after, 1.0);
    if (p.before == 0.0 && before == a.fmt(0.0)) {
        before = rust ? "0.0_f64" : "0.0";
    }
    if (p.after == 1.0 && after == a.fmt(1.0)) {
        after = rust ? "1.0_f64" : "1.0";
    }
    std::string condition;
    if (!(p.ts > 0.0)) {
        condition = "t >= " + time;
    } else if (std::isinf(p.ts)) {
        condition = rust ? "0.0_f64 >= " + time + " - 1e-9" : "0.0 >= " + time + " - 1e-9";
    } else {
        const std::string ts = a.fmt(p.ts);
        condition = std::string(rust ? "libm::floor" : "floor") + "(t / " + ts + " + 1e-9) * " + ts
            + " >= " + time + " - 1e-9";
    }
    if (rust) {
        return "if " + condition + " { " + after + " } else { " + before + " }";
    }
    return "(" + condition + " ? " + after + " : " + before + ")";
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
stepTemplate(bool rust)
{
    Nelson::NFlow::BlockCodegenTemplate t;
    t.emitStep = [rust](const Nelson::NFlow::BlockCodegenArgs& a) {
        a.line("out_" + a.id + " = " + stepExpression(a, rust) + ";");
    };
    // Time, Before and After are read at run time, so a dashboard may tune them.
    t.tunableParams = { nflow::kStepTime, "Before", "After" };
    // Zero-crossing seam: one surface (t - switching instant), as in the
    // simulator, so the variable-step solvers stop exactly at the discontinuity.
    t.emitRk4 = [](const Nelson::NFlow::BlockCodegenArgs& a) {
        if (a.rk4Op != Nelson::NFlow::Rk4Crossing) {
            return;
        }
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const double ts = Nelson::NFlow::stepSwitchInstant(bd, 0.0);
        a.line(a.rk4Arr + "[" + std::to_string(a.crossingOffset)
            + "] = " + (std::isinf(ts) ? a.fmt(1.0) : "t - " + a.fmt(ts)) + ";");
    };
    t.crossingCount = [](const Nelson::NFlow::BlockCodegenArgs&) -> int { return 1; };
    return t;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCStep()
{
    return stepTemplate(false);
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustStep()
{
    return stepTemplate(true);
}
//=============================================================================
