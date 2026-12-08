//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Memory: the input of the previous major step.
//=============================================================================
#include "test_helpers.hpp"
//=============================================================================
using namespace nflow_tests;
using Nelson::NFlow::Phase;
//=============================================================================
TEST_CASE("Memory outputs the input of the previous major step")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "Memory", 1, 1, json::parse(R"({"InitialCondition":5})"));
    auto u = h.addInput(0.0);
    h.connect(u, b, 0);
    h.run(b, Phase::INIT);
    for (int k = 0; k < 10; ++k) {
        h.setOutputValue(u, 10.0 * k);
        h.run(b, Phase::OUTPUT);
        checkClose(h.output(b), k == 0 ? 5.0 : 10.0 * (k - 1), 1e-12);
        h.run(b, Phase::UPDATE);
        h.t += h.dt;
    }
}
//=============================================================================
TEST_CASE("Memory rejects an invalid parameter")
{
    ensureHandlersRegistered();
    Harness h;
    auto b = h.addBlock("b", "Memory", 1, 1, json::parse(R"({"InheritSampleTime":"sometimes"})"));
    h.connect(h.addInput(1.0), b, 0);
    h.run(b, Phase::INIT);
    CHECK(h.diagnostics.aborted());
}
//=============================================================================
