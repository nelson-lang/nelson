//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// PID1dof: the PID of the de facto standard, continuous-time (fixed-step form)
// and discrete-time, its anti-windup modes, its feedthrough and its errors.
//=============================================================================
#include "test_helpers.hpp"
#include "BlockRegistry.hpp"
#include "NFlowCodegenHelpers.hpp"
#include "continuous/continuous_blocks.hpp"
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::Phase;
//=============================================================================
namespace {
//=============================================================================
struct PidRun
{
    Harness h;
    BlockId b = -1;
    BlockId u = -1;
};
//=============================================================================
PidRun
makePid(const std::string& params, double input)
{
    PidRun r;
    r.b = r.h.addBlock("b", "PID1dof", 1, 1, json::parse(params));
    r.u = r.h.addInput(input);
    r.h.connect(r.u, r.b, 0);
    r.h.run(r.b, Phase::INIT);
    return r;
}
//=============================================================================
// One major step: the output answered at t, then the update.
double
step(PidRun& r, double input)
{
    r.h.setOutputValue(r.u, input);
    r.h.run(r.b, Phase::OUTPUT);
    r.h.run(r.b, Phase::ALGEBRAIC);
    const double y = r.h.output(r.b);
    r.h.run(r.b, Phase::UPDATE);
    r.h.t += r.h.dt;
    return y;
}
//=============================================================================
} // namespace
//=============================================================================
TEST_CASE("PID1dof continuous-time without solver: P e plus a Backward Euler integral")
{
    ensureHandlersRegistered();
    // P = 2, I = 3, no derivative, dt = 0.1, constant input 1:
    // y(k) = 2 + 3 * 0.1 * (k + 1).
    auto r = makePid(R"({"P":2,"I":3,"D":0})", 1.0);
    for (int k = 0; k < 5; ++k) {
        checkClose(step(r, 1.0), 2.0 + 0.3 * (k + 1), 1e-12);
    }
}
//=============================================================================
TEST_CASE("PID1dof discrete-time: forward Euler integral, held between hits")
{
    ensureHandlersRegistered();
    // Discrete PI, Ts = 0.3 on a 0.1 base step, input 1: at the hits 0, 0.3,
    // 0.6, y = 1 + 2 * 0.3 * n (forward Euler: the integral of the previous
    // hits); held in between.
    auto r = makePid(R"({"TimeDomain":"Discrete-time","SampleTime":0.3,"P":1,"I":2,"D":0})", 1.0);
    const double expected[] = { 1.0, 1.0, 1.0, 1.6, 1.6, 1.6, 2.2 };
    for (double e : expected) {
        checkClose(step(r, 1.0), e, 1e-12);
    }
}
//=============================================================================
TEST_CASE("PID1dof parallel and ideal forms agree when the gains are converted")
{
    ensureHandlersRegistered();
    // Ideal P (1 + I/s + D N/(1 + N/s)) with P = 2, I = 1.5, D = 0.25 is the
    // parallel form with P = 2, I = 3, D = 0.5.
    auto par = makePid(
        R"({"TimeDomain":"Discrete-time","P":2,"I":3,"D":0.5,"N":20,"IntegratorMethod":"Trapezoidal","FilterMethod":"Backward Euler"})",
        0.0);
    auto ide = makePid(
        R"({"TimeDomain":"Discrete-time","Form":"Ideal","P":2,"I":1.5,"D":0.25,"N":20,"IntegratorMethod":"Trapezoidal","FilterMethod":"Backward Euler"})",
        0.0);
    for (int k = 0; k < 20; ++k) {
        const double e = std::sin(0.7 * k);
        checkClose(step(ide, e), step(par, e), 1e-12);
    }
}
//=============================================================================
TEST_CASE("PID1dof clamping stops the integration while the output saturates")
{
    ensureHandlersRegistered();
    // Discrete I controller, I = 1, Ts = dt = 0.1, output limited to 0.25,
    // input 1: the integral (forward Euler) rises by 0.1 per hit and stops
    // once the output saturates. When the input turns negative the output
    // leaves the limit at once (no wound-up integral).
    auto r = makePid(
        R"({"Controller":"I","TimeDomain":"Discrete-time","I":1,"LimitOutput":true,"UpperSaturationLimit":0.25,"AntiWindupMode":"clamping"})",
        1.0);
    const double up[] = { 0.0, 0.1, 0.2, 0.25, 0.25, 0.25 };
    for (double e : up) {
        checkClose(step(r, 1.0), e, 1e-12);
    }
    // The state stopped at 0.3, the value that first saturated the output (the
    // next increments were refused: y > 0.25 with an input of the same sign).
    checkClose(step(r, -1.0), 0.25, 1e-12);
    checkClose(step(r, -1.0), 0.2, 1e-12);
    // Without anti-windup the integral keeps growing behind the limit.
    auto w = makePid(
        R"({"Controller":"I","TimeDomain":"Discrete-time","I":1,"LimitOutput":true,"UpperSaturationLimit":0.25})",
        1.0);
    for (int k = 0; k < 10; ++k) {
        step(w, 1.0);
    }
    checkClose(step(w, -1.0), 0.25, 1e-12);
    checkClose(step(w, -1.0), 0.25, 1e-12);
}
//=============================================================================
TEST_CASE("PID1dof back-calculation feeds Kb (ysat - y) to the integrator")
{
    ensureHandlersRegistered();
    // Discrete I controller, forward Euler, Ts = 0.1, I = 1, Kb = 2, limit 0.25,
    // input 1. x(n+1) = x(n) + 0.1 (1 + 2 (sat(x) - x)).
    auto r = makePid(
        R"({"Controller":"I","TimeDomain":"Discrete-time","I":1,"Kb":2,"LimitOutput":true,"UpperSaturationLimit":0.25,"AntiWindupMode":"back-calculation"})",
        1.0);
    double x = 0.0;
    for (int k = 0; k < 15; ++k) {
        const double ys = std::min(x, 0.25);
        checkClose(step(r, 1.0), ys, 1e-12);
        x = x + 0.1 * (1.0 + 2.0 * (ys - x));
    }
    // Backward Euler: the loop through the integrator output is solved:
    // y = (y0 + Ts Kb U) / (1 + Ts Kb), y0 = x + Ts e.
    auto be = makePid(
        R"({"Controller":"I","TimeDomain":"Discrete-time","I":1,"Kb":2,"IntegratorMethod":"Backward Euler","LimitOutput":true,"UpperSaturationLimit":0.25,"AntiWindupMode":"back-calculation"})",
        1.0);
    x = 0.0;
    for (int k = 0; k < 15; ++k) {
        double y = x + 0.1;
        double v = 1.0;
        if (y > 0.25) {
            y = (y + 0.1 * 2.0 * 0.25) / (1.0 + 0.1 * 2.0);
            v = 1.0 + 2.0 * (0.25 - y);
        }
        checkClose(step(be, 1.0), std::min(y, 0.25), 1e-12);
        x = x + 0.1 * v;
    }
}
//=============================================================================
TEST_CASE("PID1dof filtered derivative, discrete forward Euler")
{
    ensureHandlersRegistered();
    // D = 1, N = 5, Ts = 0.1, unit step: d(n) = N (1 - x(n)), x(n+1) = x(n) + Ts d(n).
    auto r = makePid(R"({"Controller":"PD","TimeDomain":"Discrete-time","P":0,"D":1,"N":5})", 1.0);
    double x = 0.0;
    for (int k = 0; k < 8; ++k) {
        const double d = 5.0 * (1.0 - x);
        checkClose(step(r, 1.0), d, 1e-12);
        x += 0.1 * d;
    }
}
//=============================================================================
TEST_CASE("PID1dof initial conditions and output limits")
{
    ensureHandlersRegistered();
    auto r = makePid(
        R"({"TimeDomain":"Discrete-time","P":0,"I":1,"InitialConditionForIntegrator":0.7,"LimitOutput":true,"LowerSaturationLimit":-0.5,"UpperSaturationLimit":0.5})",
        0.0);
    checkClose(step(r, 0.0), 0.5, 1e-12);
    auto c = makePid(R"({"P":0,"I":2,"InitialConditionForIntegrator":0.7})", 0.0);
    checkClose(step(c, 0.0), 0.7, 1e-12);
}
//=============================================================================
TEST_CASE("PID1dof refuses invalid parameters")
{
    ensureHandlersRegistered();
    const char* bad[] = { R"({"Controller":"PIDF"})", R"({"Form":"Series"})",
        R"({"TimeDomain":"Hybrid"})", R"({"N":-1})", R"({"IntegratorMethod":"Runge"})",
        R"({"AntiWindupMode":"Clamping"})", R"({"LimitOutput":"maybe"})",
        R"({"LimitOutput":true,"UpperSaturationLimit":-1,"LowerSaturationLimit":1})",
        R"({"TimeDomain":"Discrete-time","SampleTime":0})",
        R"({"TimeDomain":"Discrete-time","SampleTime":-2})",
        R"({"InitialConditionForIntegrator":[1,2,3]})" };
    for (const char* p : bad) {
        auto r = makePid(p, 1.0);
        CHECK(r.h.diagnostics.aborted());
    }
}
//=============================================================================
TEST_CASE("PID1dof continuous states and feedthrough")
{
    ensureHandlersRegistered();
    using Nelson::NFlow::Block;
    auto count = [](const std::string& params) {
        Block blk;
        blk.id = "b";
        blk.type = "PID1dof";
        asJson(blk.params) = json::parse(params);
        return Nelson::NFlow::pidContinuousStateCount(blk, {});
    };
    CHECK(count(R"({"D":0})") == 1);
    CHECK(count(R"({"D":1})") == 2);
    CHECK(count(R"({"D":1,"N":0})") == 1);
    CHECK(count(R"({"Controller":"PI","D":1})") == 1);
    CHECK(count(R"({"TimeDomain":"Discrete-time","D":1})") == 0);

    auto ft = [](const std::string& params) {
        const json p = json::parse(params);
        return nflow::pidHasFeedthrough(p, nflow::literalNonZero(p));
    };
    CHECK(ft(R"({})"));
    CHECK_FALSE(ft(R"({"P":0,"D":0})"));
    CHECK(ft(R"({"P":0,"D":1})"));
    CHECK(ft(R"({"P":"Kp"})"));
    CHECK_FALSE(ft(R"({"Controller":"I"})"));
    CHECK_FALSE(ft(R"({"Controller":"I","TimeDomain":"Discrete-time"})"));
    CHECK(
        ft(R"({"Controller":"I","TimeDomain":"Discrete-time","IntegratorMethod":"Trapezoidal"})"));
    CHECK(Nelson::NFlow::BlockRegistry::instance().hasPhase("PID1dof", Phase::OUTPUT));
    CHECK(nflow::blockSelfSchedulesRate("PID1dof"));
}
//=============================================================================
TEST_CASE("PID1dof C codegen: a discrete PID gates on its hits, an invalid one does not compile")
{
    ensureHandlersRegistered();
    Nelson::NFlow::BlockCodegenTemplate tpl;
    REQUIRE(Nelson::NFlow::BlockRegistry::instance().getCodegen("PID1dof", "c", tpl));
    REQUIRE(tpl.emitStep);
    auto emit = [&](const std::string& params) {
        json block = { { nflow::kId, "b" }, { nflow::kType, "PID1dof" },
            { nflow::kParams, json::parse(params) } };
        std::unordered_map<std::string, double> vars;
        std::vector<std::string> lines;
        Nelson::NFlow::BlockCodegenArgs a;
        a.id = "b";
        a.in = { "in_u" };
        a.block = &block;
        a.params = &block[nflow::kParams];
        a.variables = &vars;
        a.dt = 0.01;
        a.fmt = [](double v) { return nflow::formatNumber(v); };
        a.line = [&](const std::string& l) { lines.push_back(l); };
        tpl.emitStep(a);
        std::string all;
        for (const auto& l : lines) {
            all += l + "\n";
        }
        return all;
    };
    const std::string d = emit(R"({"TimeDomain":"Discrete-time","SampleTime":0.1})");
    CHECK(d.find("t + 1e-6 >= s->pid_next_b") != std::string::npos);
    CHECK(d.find("s->pid_next_b = t + 0.1;") != std::string::npos);
    CHECK(d.find("#error") == std::string::npos);
    const std::string bad = emit(R"({"AntiWindupMode":"windup"})");
    CHECK(bad.find("#error") != std::string::npos);
}
//=============================================================================
