//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// DiscreteDerivative: y(k) = K*u(k)/Ts - K*u(k-1)/Ts, x(0) = ICPrevScaledInput.
//=============================================================================
#include "test_helpers.hpp"
#include <string>
#include <vector>
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::Phase;
//=============================================================================
namespace {
//=============================================================================
// The outputs of a one-input block for the input sequence u, one sample per
// base step (SampleTime -1).
std::vector<double>
runSequence(const std::string& type, const json& params, const std::vector<double>& u,
    bool* aborted = nullptr)
{
    Harness h;
    auto b = h.addBlock("b", type, 1, 1, params);
    auto in = h.addInput(u.empty() ? 0.0 : u[0]);
    h.connect(in, b, 0);
    h.run(b, Phase::INIT);
    std::vector<double> y;
    for (size_t k = 0; k < u.size() && !h.diagnostics.aborted(); ++k) {
        h.setOutputValue(in, u[k]);
        h.run(b, Phase::ALGEBRAIC);
        y.push_back(h.output(b));
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
    if (aborted != nullptr) {
        *aborted = h.diagnostics.aborted();
    }
    return y;
}
//=============================================================================
const std::vector<double> kInput = { 1.0, -2.0, 0.5, 3.0, 0.0, -1.0, 2.5, 4.0, -0.5, 1.5 };
//=============================================================================
} // namespace
//=============================================================================
TEST_CASE("DiscreteDerivative matches the hand computation")
{
    ensureHandlersRegistered();
    // Ts = 0.1 (the base step of the harness), K = 2, K*u(-1)/Ts = 3.
    const auto y = runSequence("DiscreteDerivative",
        json::parse(R"({"gainval":2,"ICPrevScaledInput":3,"SampleTime":-1})"), kInput);
    REQUIRE(y.size() == kInput.size());
    double prev = 3.0;
    for (size_t k = 0; k < kInput.size(); ++k) {
        const double scaled = 2.0 * kInput[k] / 0.1;
        checkClose(y[k], scaled - prev, 1e-9);
        prev = scaled;
    }
}
//=============================================================================
TEST_CASE("DiscreteDerivative holds its output between its sample hits")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "DiscreteDerivative", 1, 1,
        json::parse(R"({"gainval":1,"ICPrevScaledInput":0,"SampleTime":0.3})"));
    auto in = h.addInput(0.0);
    h.connect(in, b, 0);
    h.run(b, Phase::INIT);
    std::vector<double> y;
    for (int k = 0; k < 7; ++k) {
        h.setOutputValue(in, 0.1 * k); // a ramp of slope 1
        h.run(b, Phase::ALGEBRAIC);
        y.push_back(h.output(b));
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
    // Hits at 0, 0.3, 0.6: u = 0, 0.3, 0.6, so y = 0, 1, 1 (held between).
    const std::vector<double> e = { 0.0, 0.0, 0.0, 1.0, 1.0, 1.0, 1.0 };
    for (size_t k = 0; k < e.size(); ++k) {
        checkClose(y[k], e[k], 1e-9);
    }
    bool aborted = false;
    runSequence("DiscreteDerivative", json::parse(R"({"SampleTime":"inf"})"), kInput, &aborted);
    CHECK(aborted);
    aborted = false;
    runSequence(
        "DiscreteDerivative", json::parse(R"({"ICPrevScaledInput":[1,2,3]})"), kInput, &aborted);
    CHECK(aborted);
}
//=============================================================================
