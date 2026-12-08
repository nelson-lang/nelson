//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// DiscreteFir: y(k) = sum h(i) u(k-i), run by the kernel of DiscreteTransferFcn.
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
TEST_CASE("DiscreteFir is the explicit sum of its weighted past inputs")
{
    ensureHandlersRegistered();
    const std::vector<double> h = { 0.5, -0.25, 0.125, 2.0 };
    const auto y = runSequence("DiscreteFir",
        json::parse(R"({"Coefficients":[0.5,-0.25,0.125,2],"SampleTime":-1})"), kInput);
    REQUIRE(y.size() == kInput.size());
    for (size_t k = 0; k < kInput.size(); ++k) {
        double e = 0.0;
        for (size_t i = 0; i < h.size() && i <= k; ++i) {
            e += h[i] * kInput[k - i];
        }
        checkClose(y[k], e, 1e-12);
    }
}
//=============================================================================
TEST_CASE("DiscreteFir starts from its previous inputs")
{
    ensureHandlersRegistered();
    // InitialStates = [u(-1), u(-2)].
    const auto y = runSequence("DiscreteFir",
        json::parse(R"({"Coefficients":[1,2,3],"InitialStates":[4,5],"SampleTime":-1})"), kInput);
    std::vector<double> u = { 5.0, 4.0 };
    u.insert(u.end(), kInput.begin(), kInput.end());
    for (size_t k = 0; k < kInput.size(); ++k) {
        checkClose(y[k], u[k + 2] + 2.0 * u[k + 1] + 3.0 * u[k], 1e-12);
    }
    bool aborted = false;
    runSequence("DiscreteFir", json::parse(R"({"Coefficients":[]})"), kInput, &aborted);
    CHECK(aborted);
}
//=============================================================================
