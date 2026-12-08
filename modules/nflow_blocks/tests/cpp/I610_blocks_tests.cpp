//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Rate Limiter Dynamic, Tapped Delay, polar/Cartesian conversions,
// Assertion and the vector data store, on scalar signals (the harness carries
// one value per port).
//=============================================================================
#include "test_helpers.hpp"
#include <cmath>
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::Phase;
//=============================================================================
namespace {
// One major step of a block with state: ALGEBRAIC, then UPDATE, then the clock.
void
stepBlock(Harness& h, Nelson::NFlow::BlockId b)
{
    h.run(b, Phase::ALGEBRAIC);
    h.run(b, Phase::UPDATE);
    h.t += h.dt;
}
} // namespace
//=============================================================================
TEST_CASE("RateLimiterDynamic follows the slopes given by up and lo")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "RateLimiterDynamic", 3, 1, json::object());
    auto up = h.addInput(2.0);
    auto u = h.addInput(0.0);
    auto lo = h.addInput(-1.0);
    h.connect(up, b, 0);
    h.connect(u, b, 1);
    h.connect(lo, b, 2);
    h.run(b, Phase::INIT);
    // y(0) = u(0).
    h.setOutputValue(u, 0.5);
    h.run(b, Phase::ALGEBRAIC);
    checkClose(h.output(b), 0.5, 1e-12);
    h.run(b, Phase::UPDATE);
    h.t += h.dt;
    // Rising: at most up*dt = 0.2 per step.
    h.setOutputValue(u, 10.0);
    double expected = 0.5;
    for (int k = 0; k < 5; ++k) {
        expected += 0.2;
        h.run(b, Phase::ALGEBRAIC);
        checkClose(h.output(b), expected, 1e-12);
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
    // Falling: at most |lo|*dt = 0.1 per step.
    h.setOutputValue(u, -10.0);
    for (int k = 0; k < 3; ++k) {
        expected -= 0.1;
        h.run(b, Phase::ALGEBRAIC);
        checkClose(h.output(b), expected, 1e-12);
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
    // Inside the band: y = u.
    h.setOutputValue(u, expected + 0.05);
    h.run(b, Phase::ALGEBRAIC);
    checkClose(h.output(b), expected + 0.05, 1e-12);
}
//=============================================================================
TEST_CASE("TappedDelayLine delays its scalar input by one sample")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "TappedDelayLine", 1, 1,
        json::parse(
            R"({"NumDelays":1,"vinit":7,"DelayOrder":"Oldest","includeCurrent":false,"samptime":-1})"));
    auto u = h.addInput(0.0);
    h.connect(u, b, 0);
    h.run(b, Phase::INIT);
    CHECK_FALSE(h.diagnostics.aborted());
    for (int k = 0; k < 6; ++k) {
        h.setOutputValue(u, 1.0 + k);
        h.run(b, Phase::OUTPUT);
        h.run(b, Phase::ALGEBRAIC);
        checkClose(h.output(b), k == 0 ? 7.0 : (double)k, 1e-12);
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
}
//=============================================================================
TEST_CASE("TappedDelayLine with the current input first (Newest)")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "TappedDelayLine", 1, 1,
        json::parse(R"({"NumDelays":1,"vinit":0,"DelayOrder":"Newest","includeCurrent":true})"));
    auto u = h.addInput(0.0);
    h.connect(u, b, 0);
    h.run(b, Phase::INIT);
    for (int k = 0; k < 4; ++k) {
        h.setOutputValue(u, 3.0 * k);
        h.run(b, Phase::ALGEBRAIC);
        checkClose(h.output(b), 3.0 * k, 1e-12);
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
}
//=============================================================================
TEST_CASE("TappedDelayLine holds between the hits of its own sample time")
{
    ensureHandlersRegistered();
    Harness h;
    h.dt = 0.1;
    auto b = h.addBlock(
        "b", "TappedDelayLine", 1, 1, json::parse(R"({"NumDelays":1,"vinit":0,"samptime":0.3})"));
    auto u = h.addInput(0.0);
    h.connect(u, b, 0);
    h.run(b, Phase::INIT);
    // Hits at t = 0, 0.3, 0.6: the output is the input of the previous hit.
    const double expected[] = { 0, 0, 0, 0, 0, 0, 3, 3, 3 };
    for (int k = 0; k < 9; ++k) {
        h.setOutputValue(u, (double)k);
        h.run(b, Phase::OUTPUT);
        h.run(b, Phase::ALGEBRAIC);
        checkClose(h.output(b), expected[k], 1e-12);
        h.run(b, Phase::UPDATE);
        h.t = 0.1 * (k + 1);
    }
}
//=============================================================================
TEST_CASE("TappedDelayLine rejects an unsupported number of delays")
{
    ensureHandlersRegistered();
    for (const char* params :
        { R"({"NumDelays":-1})", R"({"NumDelays":2.5})", R"({"DelayOrder":"Middle"})",
            R"({"samptime":0})", R"({"includeCurrent":"sometimes"})" }) {
        Harness h;
        auto b = h.addBlock("b", "TappedDelayLine", 1, 1, json::parse(params));
        h.connect(h.addInput(1.0), b, 0);
        h.run(b, Phase::INIT);
        CHECK(h.diagnostics.aborted());
    }
}
//=============================================================================
TEST_CASE("Polar2Cart and Cart2Polar")
{
    ensureHandlersRegistered();
    Harness h;
    auto p = h.addBlock("p", "Polar2Cart", 2, 2, json::object());
    h.connect(h.addInput(2.0), p, 0);
    h.connect(h.addInput(M_PI / 3.0), p, 1);
    h.run(p, Phase::ALGEBRAIC);
    checkClose(h.output(p, 0), 1.0, 1e-12);
    checkClose(h.output(p, 1), std::sqrt(3.0), 1e-12);
    auto c = h.addBlock("c", "Cart2Polar", 2, 2, json::object());
    h.connect(h.addInput(-1.0), c, 0);
    h.connect(h.addInput(1.0), c, 1);
    h.run(c, Phase::ALGEBRAIC);
    checkClose(h.output(c, 0), std::sqrt(2.0), 1e-12);
    checkClose(h.output(c, 1), 3.0 * M_PI / 4.0, 1e-12);
}
//=============================================================================
TEST_CASE("Assertion stops the run on a zero input by default")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "Assertion", 1, 0, json::object());
    auto u = h.addInput(1.0);
    h.connect(u, b, 0);
    h.run(b, Phase::INIT);
    h.run(b, Phase::AFTER_STEP);
    CHECK(h.diagnostics.empty());
    h.t = 0.5;
    h.setOutputValue(u, 0.0);
    h.run(b, Phase::AFTER_STEP);
    CHECK(h.diagnostics.aborted());
    CHECK(h.stopRequested);
    REQUIRE_FALSE(h.diagnostics.all().empty());
    CHECK(h.diagnostics.all().back().code == "assertionFailed");
    CHECK(h.diagnostics.all().back().message.find("'b'") != std::string::npos);
}
//=============================================================================
TEST_CASE("Assertion warns without stopping when StopWhenAssertionFail is off")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "Assertion", 1, 0, json::parse(R"({"StopWhenAssertionFail":"off"})"));
    h.connect(h.addInput(0.0), b, 0);
    h.run(b, Phase::INIT);
    h.run(b, Phase::AFTER_STEP);
    CHECK_FALSE(h.diagnostics.aborted());
    CHECK_FALSE(h.stopRequested);
    CHECK(h.diagnostics.all().size() == 1);
}
//=============================================================================
TEST_CASE("a disabled Assertion checks nothing")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "Assertion", 1, 0, json::parse(R"({"Enabled":false})"));
    h.connect(h.addInput(0.0), b, 0);
    h.run(b, Phase::INIT);
    h.run(b, Phase::AFTER_STEP);
    CHECK(h.diagnostics.empty());
}
//=============================================================================
TEST_CASE("Assertion rejects a callback it cannot run")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "Assertion", 1, 0, json::parse(R"({"AssertionFailFcn":"beep"})"));
    h.connect(h.addInput(1.0), b, 0);
    h.run(b, Phase::INIT);
    CHECK(h.diagnostics.aborted());
}
//=============================================================================
TEST_CASE("data store: a write is read back, the memory seeds the value")
{
    ensureHandlersRegistered();
    Harness h;
    auto m = h.addBlock("m", "DataStoreMemory", 0, 0,
        json::parse(R"({"DataStoreName":"S","InitialValue":4,"__dsKey":"S@unit","__dsInit":[4]})"));
    auto w = h.addBlock("w", "DataStoreWrite", 1, 0,
        json::parse(R"({"DataStoreName":"S","__dsKey":"S@unit","__dsInit":[4]})"));
    auto r = h.addBlock("r", "DataStoreRead", 0, 1,
        json::parse(R"({"DataStoreName":"S","__dsKey":"S@unit","__dsInit":[4]})"));
    auto u = h.addInput(9.0);
    h.connect(u, w, 0);
    h.run(m, Phase::INIT);
    h.run(w, Phase::INIT);
    h.run(r, Phase::ALGEBRAIC);
    checkClose(h.output(r), 4.0, 0);
    h.run(w, Phase::ALGEBRAIC);
    h.run(r, Phase::ALGEBRAIC);
    checkClose(h.output(r), 9.0, 0);
}
//=============================================================================
