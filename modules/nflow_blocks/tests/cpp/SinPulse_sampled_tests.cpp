//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Sin and DiscretePulseGenerator: Bias, the sample-based modes and the
// sampled time-based modes.
//=============================================================================
#include "test_helpers.hpp"
#include <cmath>
#include <string>
#include <vector>
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::Phase;
//=============================================================================
namespace {
//=============================================================================
std::vector<double>
runSource(const std::string& type, const json& params, int steps, bool* aborted = nullptr,
    double dt = 0.1)
{
    Harness h;
    h.dt = dt;
    auto b = h.addBlock("b", type, 0, 1, params);
    std::vector<double> y;
    for (int k = 0; k < steps && !h.diagnostics.aborted(); ++k) {
        h.t = k * h.dt;
        h.run(b, Phase::OUTPUT);
        y.push_back(h.output(b));
    }
    if (aborted != nullptr) {
        *aborted = h.diagnostics.aborted();
    }
    return y;
}
//=============================================================================
} // namespace
//=============================================================================
TEST_CASE("Sin keeps its time-based output and adds its Bias")
{
    ensureHandlersRegistered();
    const auto y = runSource(
        "Sin", json::parse(R"({"Amplitude":2,"Frequency":3,"Phase":0.5,"Bias":-1})"), 12);
    for (size_t k = 0; k < y.size(); ++k) {
        checkClose(y[k], 2.0 * std::sin(3.0 * 0.1 * k + 0.5) - 1.0, 1e-12);
    }
    // Time based with SampleTime 0.3: the value of the last hit, held.
    const auto ys = runSource(
        "Sin", json::parse(R"({"Amplitude":1,"Frequency":2,"Phase":0,"SampleTime":0.3})"), 12);
    for (size_t k = 0; k < ys.size(); ++k) {
        const double hit = 0.3 * std::floor(k / 3.0 + 1e-9);
        checkClose(ys[k], std::sin(2.0 * hit), 1e-12);
    }
}
//=============================================================================
TEST_CASE("Sin sample based is A sin(2 pi (k + Offset) / Samples) + Bias")
{
    ensureHandlersRegistered();
    const auto y = runSource("Sin",
        json::parse(
            R"({"Amplitude":3,"SineType":"Sample based","Samples":8,"Offset":2,"Bias":0.5,"SampleTime":-1})"),
        20);
    for (size_t k = 0; k < y.size(); ++k) {
        checkClose(y[k], 3.0 * std::sin(2.0 * M_PI * (k + 2.0) / 8.0) + 0.5, 1e-12);
    }
    // One sample every 0.2 s (two base steps): each value held for two steps.
    const auto y2 = runSource("Sin",
        json::parse(R"({"Amplitude":1,"SineType":"Sample based","Samples":4,"SampleTime":0.2})"),
        8);
    const std::vector<double> e = { 0.0, 0.0, 1.0, 1.0, 0.0, 0.0, -1.0, -1.0 };
    for (size_t k = 0; k < e.size(); ++k) {
        checkClose(y2[k], e[k], 1e-12);
    }
    bool aborted = false;
    runSource("Sin", json::parse(R"({"SineType":"Sample based","Samples":0})"), 2, &aborted);
    CHECK(aborted);
    aborted = false;
    runSource("Sin", json::parse(R"({"SineType":"sample"})"), 2, &aborted);
    CHECK(aborted);
}
//=============================================================================
TEST_CASE("DiscretePulseGenerator sample based counts samples")
{
    ensureHandlersRegistered();
    // Period 5 samples, width 2 samples, delay 3 samples, amplitude 4.
    const auto y = runSource("DiscretePulseGenerator",
        json::parse(
            R"({"PulseType":"Sample based","Amplitude":4,"Period":5,"Width":2,"PhaseDelay":3,"SampleTime":-1})"),
        16);
    const std::vector<double> e = { 0, 0, 0, 4, 4, 0, 0, 0, 4, 4, 0, 0, 0, 4, 4, 0 };
    for (size_t k = 0; k < e.size(); ++k) {
        checkClose(y[k], e[k], 1e-12);
    }
    bool aborted = false;
    runSource("DiscretePulseGenerator",
        json::parse(R"({"PulseType":"Sample based","StartTime":1})"), 2, &aborted);
    CHECK(aborted);
}
//=============================================================================
TEST_CASE("DiscretePulseGenerator time based adds PhaseDelay to StartTime")
{
    ensureHandlersRegistered();
    // Period 1 s, 50 %, starting at 0.25 + 0.5 s, sampled every 0.25 s.
    const auto y = runSource("DiscretePulseGenerator",
        json::parse(R"({"Amplitude":1,"Period":1,"Width":50,"StartTime":0.25,"PhaseDelay":0.5})"),
        12, nullptr, 0.25);
    const std::vector<double> e = { 0, 0, 0, 1, 1, 0, 0, 1, 1, 0, 0, 1 };
    for (size_t k = 0; k < e.size(); ++k) {
        checkClose(y[k], e[k], 1e-12);
    }
}
//=============================================================================
