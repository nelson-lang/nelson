//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// DiscreteZeroPole: Gain * prod(z - Zeros) / prod(z - Poles), run by the
// kernel of DiscreteTransferFcn.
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
TEST_CASE("DiscreteZeroPole is the transfer function of its expanded polynomials")
{
    ensureHandlersRegistered();
    // 2 (z - 0.5) / ((z - 0.3 - 0.4i)(z - 0.3 + 0.4i)) = (2z - 1) / (z^2 - 0.6z + 0.25).
    const auto y = runSequence("DiscreteZeroPole",
        json::parse(R"({"Zeros":0.5,"Poles":"[0.3+0.4i, 0.3-0.4i]","Gain":2,"SampleTime":-1})"),
        kInput);
    const auto ref = runSequence("DiscreteTransferFcn",
        json::parse(R"({"Numerator":[2,-1],"Denominator":[1,-0.6,0.25],"SampleTime":-1})"), kInput);
    REQUIRE(y.size() == kInput.size());
    double u1 = 0.0, u2 = 0.0, y1 = 0.0, y2 = 0.0;
    for (size_t k = 0; k < kInput.size(); ++k) {
        const double e = 2.0 * u1 - u2 + 0.6 * y1 - 0.25 * y2;
        checkClose(y[k], e, 1e-12);
        checkClose(ref[k], e, 1e-12);
        u2 = u1;
        u1 = kInput[k];
        y2 = y1;
        y1 = e;
    }
}
//=============================================================================
TEST_CASE("DiscreteZeroPole rejects invalid zeros and poles")
{
    ensureHandlersRegistered();
    bool aborted = false;
    runSequence(
        "DiscreteZeroPole", json::parse(R"({"Zeros":[1,2],"Poles":[0.5]})"), kInput, &aborted);
    CHECK(aborted);
    aborted = false;
    runSequence("DiscreteZeroPole", json::parse(R"({"Zeros":[],"Poles":"[0.5+0.1i 0.2]"})"), kInput,
        &aborted);
    CHECK(aborted);
}
//=============================================================================
