//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// DiscreteIntegrator, Delay (ports and parameters) and Step (Before, After,
// SampleTime) handlers against their analytic outputs.
//=============================================================================
#include "test_helpers.hpp"
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::Phase;
//=============================================================================
namespace {
//=============================================================================
// One major step of a block: outputs, then the state advance.
double
majorStep(Harness& h, BlockId b, int port = 0)
{
    h.run(b, Phase::OUTPUT);
    h.run(b, Phase::ALGEBRAIC);
    const double y = h.output(b, port);
    h.run(b, Phase::UPDATE);
    h.t += h.dt;
    return y;
}
//=============================================================================
} // namespace
//=============================================================================
TEST_CASE("DiscreteIntegrator methods on a constant input")
{
    ensureHandlersRegistered();
    struct Case
    {
        const char* method;
        double h;
        double offset; // y(n) = h * (n + offset)
    };
    const Case cases[] = { { "Integration: Forward Euler", 0.2, 0.0 },
        { "Integration: Backward Euler", 0.2, 1.0 }, { "Integration: Trapezoidal", 0.2, 0.5 },
        { "Accumulation: Forward Euler", 2.0, 0.0 }, { "Accumulation: Backward Euler", 2.0, 1.0 },
        { "Accumulation: Trapezoidal", 2.0, 0.5 } };
    for (const auto& c : cases) {
        Harness h;
        json params = { { "IntegratorMethod", c.method }, { "SampleTime", 0.1 } };
        auto b = h.addBlock("b", "DiscreteIntegrator", 1, 1, params);
        h.connect(h.addInput(2.0), b, 0);
        h.run(b, Phase::INIT);
        REQUIRE_FALSE(h.diagnostics.aborted());
        for (int n = 0; n < 10; ++n) {
            checkClose(majorStep(h, b), c.h * (n + c.offset), 1e-9);
        }
    }
}
//=============================================================================
TEST_CASE("DiscreteIntegrator limits, saturation and state ports")
{
    ensureHandlersRegistered();
    Harness h;
    json params = json::parse(R"({"LimitOutput":true,"UpperSaturationLimit":0.5,
        "ShowSaturationPort":true,"ShowStatePort":true,"SampleTime":0.1})");
    auto b = h.addBlock("b", "DiscreteIntegrator", 1, 3, params);
    h.connect(h.addInput(2.0), b, 0);
    h.run(b, Phase::INIT);
    REQUIRE_FALSE(h.diagnostics.aborted());
    for (int n = 0; n < 6; ++n) {
        h.run(b, Phase::OUTPUT);
        const double y = std::min(0.2 * n, 0.5);
        checkClose(h.output(b, 0), y, 1e-9);
        checkClose(h.output(b, 1), n >= 3 ? 1.0 : 0.0, 1e-12);
        checkClose(h.output(b, 2), y, 1e-9);
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
}
//=============================================================================
TEST_CASE("DiscreteIntegrator rising reset and external initial condition")
{
    ensureHandlersRegistered();
    Harness h;
    json params = json::parse(
        R"({"ExternalReset":"rising","InitialConditionSource":"external","SampleTime":0.1})");
    auto b = h.addBlock("b", "DiscreteIntegrator", 3, 1, params);
    auto r = h.addInput(0.0);
    h.connect(h.addInput(2.0), b, 0);
    h.connect(r, b, 1);
    h.connect(h.addInput(5.0), b, 2);
    h.run(b, Phase::INIT);
    REQUIRE_FALSE(h.diagnostics.aborted());
    for (int n = 0; n < 10; ++n) {
        h.setOutputValue(r, (n >= 5 && n <= 7) ? 1.0 : 0.0);
        checkClose(majorStep(h, b), n < 5 ? 5.0 + 0.2 * n : 5.0 + 0.2 * (n - 5), 1e-9);
    }
}
//=============================================================================
TEST_CASE("DiscreteIntegrator rejects invalid parameters")
{
    ensureHandlersRegistered();
    const char* bad[]
        = { R"({"IntegratorMethod":"Integration: Runge"})", R"({"ExternalReset":"Rising"})",
              R"({"LimitOutput":true,"UpperSaturationLimit":-1,"LowerSaturationLimit":1})" };
    for (const char* p : bad) {
        Harness h;
        auto b = h.addBlock("b", "DiscreteIntegrator", 1, 1, json::parse(p));
        h.connect(h.addInput(1.0), b, 0);
        h.run(b, Phase::INIT);
        CHECK(h.diagnostics.aborted());
    }
}
//=============================================================================
TEST_CASE("Delay keeps its default behaviour and honours the initial condition")
{
    ensureHandlersRegistered();
    for (double ic : { 0.0, 7.0 }) {
        Harness h;
        json params = { { "DelayLength", 3 }, { "SampleTime", 0.1 }, { "InitialCondition", ic } };
        auto b = h.addBlock("b", "Delay", 1, 1, params);
        auto u = h.addInput(0.0);
        h.connect(u, b, 0);
        h.run(b, Phase::INIT);
        for (int n = 0; n < 10; ++n) {
            h.setOutputValue(u, 0.1 * n);
            checkClose(majorStep(h, b), n < 3 ? ic : 0.1 * (n - 3), 1e-12);
        }
    }
}
//=============================================================================
TEST_CASE("Delay external reset modes")
{
    ensureHandlersRegistered();
    // DelayLength 2, initial condition -1, reset line 1 on the samples 5..7.
    struct Case
    {
        const char* mode;
        std::vector<double> tail; // expected outputs of the samples 5..9
    };
    const double u5 = 0.5, u6 = 0.6, u7 = 0.7;
    const Case cases[] = { { "Rising", { -1, -1, u5, u6, u7 } },
        { "Falling", { 0.3, 0.4, 0.5, -1, -1 } }, { "Either", { -1, -1, u5, -1, -1 } },
        { "Level", { -1, -1, -1, -1, -1 } }, { "Level hold", { -1, -1, -1, -1, u7 } } };
    for (const auto& c : cases) {
        Harness h;
        json params = { { "DelayLength", 2 }, { "InitialCondition", -1 },
            { "ExternalReset", c.mode }, { "SampleTime", 0.1 } };
        auto b = h.addBlock("b", "Delay", 2, 1, params);
        auto u = h.addInput(0.0);
        auto r = h.addInput(0.0);
        h.connect(u, b, 0);
        h.connect(r, b, 1);
        h.run(b, Phase::INIT);
        REQUIRE_FALSE(h.diagnostics.aborted());
        for (int n = 0; n < 10; ++n) {
            h.setOutputValue(u, 0.1 * n);
            h.setOutputValue(r, (n >= 5 && n <= 7) ? 1.0 : 0.0);
            const double y = majorStep(h, b);
            const double expected = n < 2 ? -1.0 : (n < 5 ? 0.1 * (n - 2) : c.tail[n - 5]);
            checkClose(y, expected, 1e-12);
        }
    }
}
//=============================================================================
TEST_CASE("Delay enable port holds the output and the buffer")
{
    ensureHandlersRegistered();
    Harness h;
    json params = json::parse(R"({"DelayLength":2,"ShowEnablePort":true,"SampleTime":0.1})");
    auto b = h.addBlock("b", "Delay", 2, 1, params);
    auto u = h.addInput(0.0);
    auto en = h.addInput(1.0);
    h.connect(u, b, 0);
    h.connect(en, b, 1);
    h.run(b, Phase::INIT);
    const double expected[] = { 0, 0, 0.0, 0.1, 0.2, 0.2, 0.2, 0.2, 0.3, 0.4 };
    for (int n = 0; n < 10; ++n) {
        h.setOutputValue(u, 0.1 * n);
        h.setOutputValue(en, (n >= 5 && n <= 7) ? 0.0 : 1.0);
        checkClose(majorStep(h, b), expected[n], 1e-12);
    }
}
//=============================================================================
TEST_CASE("Delay length and initial condition input ports")
{
    ensureHandlersRegistered();
    Harness h;
    json params = json::parse(R"({"DelayLengthSource":"Input port","DelayLengthUpperLimit":5,
        "InitialConditionSource":"Input port","SampleTime":0.1})");
    auto b = h.addBlock("b", "Delay", 3, 1, params);
    auto u = h.addInput(0.0);
    auto d = h.addInput(2.0);
    h.connect(u, b, 0);
    h.connect(d, b, 1);
    h.connect(h.addInput(9.0), b, 2);
    h.run(b, Phase::INIT);
    REQUIRE_FALSE(h.diagnostics.aborted());
    for (int n = 0; n < 10; ++n) {
        h.setOutputValue(u, 0.1 * n);
        checkClose(majorStep(h, b), n < 2 ? 9.0 : 0.1 * (n - 2), 1e-12);
    }
    // A length below 1 is an error.
    h.setOutputValue(d, 0.0);
    majorStep(h, b);
    CHECK(h.diagnostics.aborted());
}
//=============================================================================
TEST_CASE("Delay rejects invalid parameters")
{
    ensureHandlersRegistered();
    const char* bad[] = { R"({"ExternalReset":"rising"})", R"({"DelayLengthSource":"Port"})",
        R"({"ShowEnablePort":"maybe"})", R"({"ExternalReset":"Rising"})" };
    for (const char* p : bad) {
        Harness h;
        // One input only: the last case asks for a reset port it does not have.
        auto b = h.addBlock("b", "Delay", 1, 1, json::parse(p));
        h.connect(h.addInput(1.0), b, 0);
        h.run(b, Phase::INIT);
        CHECK(h.diagnostics.aborted());
    }
}
//=============================================================================
TEST_CASE("Step Before, After and SampleTime")
{
    ensureHandlersRegistered();
    {
        auto h = oneBlock("Step", json::parse(R"({"Time":0.35,"Before":-2,"After":5})"));
        for (int n = 0; n < 10; ++n) {
            h.t = 0.1 * n;
            h.run(0, Phase::OUTPUT);
            checkClose(h.output(0), h.t >= 0.35 ? 5.0 : -2.0, 1e-12);
        }
    }
    {
        auto h = oneBlock(
            "Step", json::parse(R"({"Time":0.3,"Before":1,"After":4,"SampleTime":0.25})"));
        for (int n = 0; n < 10; ++n) {
            h.t = 0.1 * n;
            h.run(0, Phase::OUTPUT);
            checkClose(h.output(0), h.t >= 0.5 - 1e-9 ? 4.0 : 1.0, 1e-12);
        }
    }
}
//=============================================================================
