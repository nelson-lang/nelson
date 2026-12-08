//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// ZeroPole: the zero-pole-gain expansion (the engine turns the block into the
// TransferFcn of these polynomials).
//=============================================================================
#include "test_helpers.hpp"
#include "NFlowCodegenHelpers.hpp"
#include <string>
#include <vector>
//=============================================================================
using namespace nflow_tests;
//=============================================================================
namespace {
//=============================================================================
void
checkPoly(const std::vector<double>& actual, const std::vector<double>& expected)
{
    REQUIRE(actual.size() == expected.size());
    for (size_t k = 0; k < expected.size(); ++k) {
        checkClose(actual[k], expected[k], 1e-12);
    }
}
//=============================================================================
} // namespace
//=============================================================================
TEST_CASE("ZeroPole expands its zeros, poles and gain into polynomials")
{
    std::vector<double> num, den;
    std::string error;
    // 3 (s + 1) / ((s + 2)(s + 1 - 2i)(s + 1 + 2i)) = (3s + 3) / (s^3 + 4s^2 + 9s + 10).
    REQUIRE(nflow::zeroPolePolynomials(
        json::parse(R"({"Zeros":[-1],"Poles":"[-2, -1+2i, -1-2i]","Gain":3})"), {}, false, num, den,
        error));
    checkPoly(num, { 3.0, 3.0 });
    checkPoly(den, { 1.0, 4.0, 9.0, 10.0 });
    // Texts: the imaginary unit alone or after a literal, j, variables, exponents.
    REQUIRE(nflow::zeroPolePolynomials(
        json::parse(R"({"Zeros":"[]","Poles":["-a + w*i", "-a-w*1j"],"Gain":"k"})"),
        { { "a", 1.0 }, { "w", 2.0 }, { "k", 5.0 } }, false, num, den, error));
    checkPoly(num, { 5.0 });
    checkPoly(den, { 1.0, 2.0, 5.0 });
    REQUIRE(nflow::zeroPolePolynomials(
        json::parse(R"({"Zeros":"-1e-1","Poles":"[-1.5e1i 1.5e1i]","Gain":1})"), {}, false, num,
        den, error));
    checkPoly(num, { 1.0, 0.1 });
    checkPoly(den, { 1.0, 0.0, 225.0 });
    // The defaults of the blocks.
    REQUIRE(nflow::zeroPolePolynomials(json::object(), {}, false, num, den, error));
    checkPoly(num, { 1.0, -1.0 });
    checkPoly(den, { 1.0, 1.0, 0.0 });
    REQUIRE(nflow::zeroPolePolynomials(json::object(), {}, true, num, den, error));
    checkPoly(den, { 1.0, -0.5, 0.0 });
}
//=============================================================================
TEST_CASE("ZeroPole rejects the values it cannot expand")
{
    std::vector<double> num = { 7.0 }, den = { 7.0 };
    std::string error;
    CHECK_FALSE(nflow::zeroPolePolynomials(
        json::parse(R"({"Zeros":[1,2],"Poles":[3]})"), {}, false, num, den, error));
    CHECK(error.find("improper") != std::string::npos);
    error.clear();
    CHECK_FALSE(nflow::zeroPolePolynomials(
        json::parse(R"({"Zeros":[],"Poles":"[-1+2i]"})"), {}, false, num, den, error));
    CHECK(error.find("conjugate") != std::string::npos);
    error.clear();
    CHECK_FALSE(nflow::zeroPolePolynomials(
        json::parse(R"({"Zeros":[],"Poles":[-1],"Gain":[1,2]})"), {}, false, num, den, error));
    error.clear();
    CHECK_FALSE(nflow::zeroPolePolynomials(
        json::parse(R"({"Zeros":[],"Poles":"[1i*1i]"})"), {}, false, num, den, error));
    // Never filled with something else.
    checkPoly(num, { 7.0 });
    checkPoly(den, { 7.0 });
}
//=============================================================================
