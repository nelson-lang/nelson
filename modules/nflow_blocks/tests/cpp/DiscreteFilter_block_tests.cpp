//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// DiscreteFilter: coefficients in ascending powers of z^-1, run by the kernel
// of DiscreteTransferFcn; initial states of the direct form II realization.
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
TEST_CASE("DiscreteFilter is the z^-1 reading of its coefficients")
{
    ensureHandlersRegistered();
    // (1 + 0.4 z^-1) / (1 - 0.5 z^-1 + 0.06 z^-2) is (z^2 + 0.4 z) / (z^2 - 0.5 z + 0.06).
    const auto y = runSequence("DiscreteFilter",
        json::parse(R"({"Numerator":[1,0.4],"Denominator":[1,-0.5,0.06],"SampleTime":-1})"),
        kInput);
    const auto ref = runSequence("DiscreteTransferFcn",
        json::parse(R"({"Numerator":[1,0.4,0],"Denominator":[1,-0.5,0.06],"SampleTime":-1})"),
        kInput);
    REQUIRE(y.size() == kInput.size());
    // And against the recurrence y(k) = u(k) + 0.4 u(k-1) + 0.5 y(k-1) - 0.06 y(k-2).
    double u1 = 0.0, y1 = 0.0, y2 = 0.0;
    for (size_t k = 0; k < kInput.size(); ++k) {
        const double e = kInput[k] + 0.4 * u1 + 0.5 * y1 - 0.06 * y2;
        checkClose(y[k], e, 1e-12);
        checkClose(ref[k], e, 1e-12);
        u1 = kInput[k];
        y2 = y1;
        y1 = e;
    }
}
//=============================================================================
TEST_CASE("DiscreteFilter normalizes by the first denominator coefficient")
{
    ensureHandlersRegistered();
    // A longer numerator: (2 + z^-2) / 2 = 1 + 0.5 z^-2 (an FIR).
    const auto y = runSequence("DiscreteFilter",
        json::parse(R"({"Numerator":[2,0,1],"Denominator":[2],"SampleTime":-1})"), kInput);
    for (size_t k = 0; k < kInput.size(); ++k) {
        checkClose(y[k], kInput[k] + (k >= 2 ? 0.5 * kInput[k - 2] : 0.0), 1e-12);
    }
}
//=============================================================================
TEST_CASE("DiscreteFilter starts from its direct form II states")
{
    ensureHandlersRegistered();
    // w(k) = u(k) + 0.5 w(k-1) - 0.06 w(k-2), y(k) = w(k) + 0.4 w(k-1),
    // w(-1) = 2, w(-2) = -1.
    const auto y = runSequence("DiscreteFilter",
        json::parse(
            R"({"Numerator":[1,0.4],"Denominator":[1,-0.5,0.06],"InitialStates":[2,-1],"SampleTime":-1})"),
        kInput);
    double w1 = 2.0, w2 = -1.0;
    for (size_t k = 0; k < kInput.size(); ++k) {
        const double w = kInput[k] + 0.5 * w1 - 0.06 * w2;
        checkClose(y[k], w + 0.4 * w1, 1e-12);
        w2 = w1;
        w1 = w;
    }
    // A scalar sets every state.
    const auto ys = runSequence("DiscreteFilter",
        json::parse(
            R"({"Numerator":[1,0.4],"Denominator":[1,-0.5,0.06],"InitialStates":3,"SampleTime":-1})"),
        kInput);
    const auto yv = runSequence("DiscreteFilter",
        json::parse(
            R"({"Numerator":[1,0.4],"Denominator":[1,-0.5,0.06],"InitialStates":[3,3],"SampleTime":-1})"),
        kInput);
    for (size_t k = 0; k < kInput.size(); ++k) {
        checkClose(ys[k], yv[k], 1e-12);
    }
}
//=============================================================================
TEST_CASE("DiscreteFilter rejects invalid parameters")
{
    ensureHandlersRegistered();
    bool aborted = false;
    runSequence("DiscreteFilter", json::parse(R"({"Numerator":[1],"Denominator":[0,1]})"), kInput,
        &aborted);
    CHECK(aborted);
    aborted = false;
    runSequence("DiscreteFilter",
        json::parse(R"({"Numerator":[1],"Denominator":[1,0.5],"InitialStates":[1,2,3]})"), kInput,
        &aborted);
    CHECK(aborted);
}
//=============================================================================
