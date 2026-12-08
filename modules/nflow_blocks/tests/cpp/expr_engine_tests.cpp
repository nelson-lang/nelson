//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "test_helpers.hpp"
#include "ExprEngine.hpp"
#include <cmath>
#include <nlohmann/json.hpp>
#include <stdexcept>
//=============================================================================
using Nelson::NFlow::emitMathExpressionCodegen;
using Nelson::NFlow::evalExpressionArray;
using Nelson::NFlow::evalExpressionJson;
using Nelson::NFlow::evalExpressionValue;
using Nelson::NFlow::ExprArray;
using Vars = std::unordered_map<std::string, double>;
//=============================================================================
static double
ev(const std::string& expr, const Vars& vars = {})
{
    return evalExpressionValue(expr, vars);
}
//=============================================================================
static std::string
errorOf(const std::string& expr, const Vars& vars = {})
{
    try {
        (void)evalExpressionArray(expr, vars);
    } catch (const std::exception& e) {
        return e.what();
    }
    return std::string();
}
//=============================================================================
static bool
contains(const std::string& text, const std::string& part)
{
    return text.find(part) != std::string::npos;
}
//=============================================================================
TEST_CASE("expression engine: scalar arithmetic and precedence")
{
    CHECK(ev("1 + 2 * 3") == 7.0);
    CHECK(ev("(1 + 2) * 3") == 9.0);
    CHECK(ev("2^3^2") == 64.0); // left to right, as in the standard language
    CHECK(ev("-2^2") == -4.0); // power binds tighter than unary minus
    CHECK(ev("2^-1") == 0.5);
    CHECK(ev("2*-3") == -6.0);
    CHECK(ev("6 / 4") == 1.5);
    CHECK(ev("4 \\ 6") == 1.5);
    CHECK(ev("1e3 + .5 + 2.") == 1002.5);
    CHECK(ev("1.*2") == 2.0);
    CHECK(ev("x * 2 + y", { { "x", 3.0 }, { "y", 1.0 } }) == 7.0);
    CHECK(std::fabs(ev("2*pi") - 2.0 * M_PI) < 1e-15);
    CHECK(std::isinf(ev("inf")));
    CHECK(std::isnan(ev("nan")));
    CHECK(ev("true + false") == 1.0);
    // A variable shadows a constant.
    CHECK(ev("e", { { "e", 5.0 } }) == 5.0);
}
//=============================================================================
TEST_CASE("expression engine: comparisons and logical operators")
{
    CHECK(ev("3 > 2") == 1.0);
    CHECK(ev("3 <= 2") == 0.0);
    CHECK(ev("2 == 2") == 1.0);
    CHECK(ev("2 ~= 2") == 0.0);
    CHECK(ev("~0") == 1.0);
    CHECK(ev("1 & 0") == 0.0);
    CHECK(ev("1 | 0") == 1.0);
    CHECK(ev("1 && 2") == 1.0);
    CHECK(ev("0 || 0") == 0.0);
    // && does not evaluate its right operand when the left one is false.
    CHECK(ev("0 && undefinedName") == 0.0);
    CHECK(ev("1 + 1 == 2") == 1.0);
    CHECK(ev("1 < 2 & 3 < 4") == 1.0);
}
//=============================================================================
TEST_CASE("expression engine: matrices, ranges and transpose")
{
    ExprArray m = evalExpressionArray("[1 2; 3 4]", {});
    CHECK(m.rows == 2);
    CHECK(m.cols == 2);
    CHECK((m.data == std::vector<double> { 1, 3, 2, 4 })); // column-major
    ExprArray r = evalExpressionArray("[1 -2]", {});
    CHECK(r.cols == 2);
    CHECK((r.data == std::vector<double> { 1, -2 }));
    CHECK((evalExpressionArray("[1 - 2]", {}).data == std::vector<double> { -1 }));
    CHECK(evalExpressionArray("[1, 2\n 3, 4]", {}).rows == 2);
    ExprArray t = evalExpressionArray("[1 2 3]'", {});
    CHECK(t.rows == 3);
    CHECK(t.cols == 1);
    ExprArray range = evalExpressionArray("0:0.5:2", {});
    CHECK(range.cols == 5);
    CHECK(range.data.back() == 2.0);
    CHECK(evalExpressionArray("3:1", {}).cols == 0);
    CHECK(evalExpressionArray("[]", {}).rows == 0);
    ExprArray product = evalExpressionArray("[1 2; 3 4] * [1; 1]", {});
    CHECK((product.data == std::vector<double> { 3, 7 }));
    CHECK((evalExpressionArray("[1 2] .* [3 4]", {}).data == std::vector<double> { 3, 8 }));
    CHECK((evalExpressionArray("[1 2] + 1", {}).data == std::vector<double> { 2, 3 }));
    CHECK((evalExpressionArray("[1 2 3] > 1", {}).data == std::vector<double> { 0, 1, 1 }));
    CHECK((evalExpressionArray("abs([-1 2])", {}).data == std::vector<double> { 1, 2 }));
    CHECK((evalExpressionArray("max([1 5], 3)", {}).data == std::vector<double> { 3, 5 }));
}
//=============================================================================
TEST_CASE("expression engine: array variables keep their shape and are indexed")
{
    // A matrix variable is stored element by element under "K(i,j)".
    Vars vars { { "K(1,1)", 1.0 }, { "K(1,2)", 2.0 }, { "K(2,1)", 3.0 }, { "K(2,2)", 4.0 },
        { "v(1)", 10.0 }, { "v(2)", 20.0 }, { "v(3)", 30.0 }, { "s", 7.0 } };
    ExprArray k = evalExpressionArray("K", vars);
    CHECK(k.rows == 2);
    CHECK(k.cols == 2);
    CHECK((k.data == std::vector<double> { 1, 3, 2, 4 }));
    ExprArray v = evalExpressionArray("v", vars);
    CHECK(v.rows == 1);
    CHECK(v.cols == 3);
    CHECK(ev("K(2,1)", vars) == 3.0);
    CHECK(ev("K(3)", vars) == 2.0); // linear, column-major
    CHECK(ev("v(end)", vars) == 30.0);
    CHECK(ev("K(end, 1)", vars) == 3.0);
    CHECK(ev("s(1)", vars) == 7.0);
    CHECK((evalExpressionArray("K(:, 2)", vars).data == std::vector<double> { 2, 4 }));
    CHECK((evalExpressionArray("K(2, :)", vars).data == std::vector<double> { 3, 4 }));
    CHECK((evalExpressionArray("v([1 3])", vars).data == std::vector<double> { 10, 30 }));
    CHECK(evalExpressionArray("v(2:end)", vars).cols == 2);
    CHECK(evalExpressionArray("K(:)", vars).rows == 4);
    CHECK(ev("sum_of_v", { { "sum_of_v", 1.0 } }) == 1.0);
    CHECK(contains(errorOf("v(4)", vars), "index 4 exceeds the 3 elements"));
    CHECK(contains(errorOf("v(0)", vars), "an index must be a positive integer"));
    CHECK(contains(errorOf("v(1.5)", vars), "an index must be a positive integer"));
}
//=============================================================================
TEST_CASE("expression engine: functions")
{
    CHECK(ev("sqrt(16)") == 4.0);
    CHECK(ev("mod(-1, 3)") == 2.0);
    CHECK(ev("rem(-1, 3)") == -1.0);
    CHECK(ev("mod(5, 0)") == 5.0);
    CHECK(ev("fix(-2.5)") == -2.0);
    CHECK(ev("round(2.5)") == 3.0);
    CHECK(ev("clamp(5, 0, 3)") == 3.0);
    CHECK(ev("hypot(3, 4)") == 5.0);
    CHECK(ev("sign(-3)") == -1.0);
    CHECK(ev("min(2, 1)") == 1.0);
    CHECK(contains(errorOf("sin(1, 2)"), "'sin' takes 1 argument, not 2"));
    CHECK(contains(errorOf("foo(1)"), "undefined function or variable 'foo'"));
    CHECK(contains(errorOf("sin"), "function 'sin' needs arguments"));
}
//=============================================================================
TEST_CASE("expression engine: strict errors give the position")
{
    CHECK(contains(errorOf("1 + #"), "unexpected character '#' at position 5"));
    CHECK(contains(errorOf("1 $ 2"), "unexpected character '$'"));
    CHECK(contains(errorOf("a = 1"), "'=' is not an operator"));
    CHECK(contains(errorOf("1 != 2"), "use ~ for not and ~= for not equal"));
    CHECK(contains(errorOf("'abc'"), "strings are not supported"));
    CHECK(contains(errorOf("\"abc\""), "strings are not supported"));
    CHECK(contains(errorOf("1e"), "malformed number"));
    CHECK(contains(errorOf("2x"), "after a number"));
    CHECK(contains(errorOf("(1 + 2"), "missing ')'"));
    CHECK(contains(errorOf("1 + 2)"), "unbalanced ')'"));
    CHECK(contains(errorOf("1 +"), "unexpected end of expression"));
    CHECK(contains(errorOf("u, sin(u)", { { "u", 1.0 } }), "unexpected ','"));
    CHECK(contains(errorOf("1; 2"), "';' is only allowed inside [ ]"));
    CHECK(contains(errorOf("x"), "undefined variable 'x'"));
    CHECK(contains(errorOf(""), "empty expression"));
    CHECK(contains(errorOf("end"), "'end' is only allowed inside an index"));
    CHECK(contains(errorOf("[1 2] * [3 4]"), "inner dimensions"));
    CHECK(contains(errorOf("[1 2] + [1 2 3]"), "do not agree"));
    CHECK(contains(errorOf("[1 2; 3]"), "vertical concatenation"));
    CHECK(contains(errorOf("[1 2] ^ 2"), "matrix power is not supported"));
    std::string scalarError;
    try {
        (void)ev("[1 2]");
    } catch (const std::runtime_error& e) {
        scalarError = e.what();
    }
    CHECK(contains(scalarError, "where a scalar is expected"));
    // '%' starts a comment and '...' continues a line.
    CHECK(ev("1 + 2 % three") == 3.0);
    CHECK(ev("1 + ...\n 2") == 3.0);
}
//=============================================================================
TEST_CASE("expression engine: JSON entry point with array variables")
{
    nlohmann::json out = nlohmann::json::parse(evalExpressionJson(
        R"J({"expr":"K(2,1) + v(2)","variables":{"K":[[1,2],[3,4]],"v":[5,6]}})J"));
    CHECK(out["ok"] == true);
    CHECK(out["value"] == 9.0);
    out = nlohmann::json::parse(
        evalExpressionJson(R"J({"expr":"K'","variables":{"K":[[1,2],[3,4]]}})J"));
    CHECK(out["value"] == nlohmann::json::parse("[[1,3],[2,4]]"));
    out = nlohmann::json::parse(evalExpressionJson(R"J({"expr":"1:3"})J"));
    CHECK(out["value"] == nlohmann::json::parse("[1,2,3]"));
    out = nlohmann::json::parse(evalExpressionJson(R"J({"expr":"1 @ 2"})J"));
    CHECK(out["ok"] == false);
}
//=============================================================================
TEST_CASE("expression engine: C and Rust emission of the scalar subset")
{
    CHECK(emitMathExpressionCodegen("u^2", "c", "x") == "pow(x, 2)");
    CHECK(emitMathExpressionCodegen("u^2", "rust", "x") == "libm::pow(x, 2.0_f64)");
    CHECK(emitMathExpressionCodegen("-u + .5", "c", "x") == "((-x) + 0.5)");
    CHECK(emitMathExpressionCodegen("u > 1", "c", "x") == "((x > 1) ? 1.0 : 0.0)");
    CHECK(emitMathExpressionCodegen("u > 1", "rust", "x")
        == "(if x > 1.0_f64 { 1.0_f64 } else { 0.0_f64 })");
    CHECK(emitMathExpressionCodegen("abs(u)", "c", "x") == "fabs(x)");
    CHECK(emitMathExpressionCodegen("mod(u, 2)", "c", "x")
        == "((2) == 0.0 ? (x) : (x) - floor((x) / (2)) * (2))");
    // Arrays, ranges, transposes and unknown functions are not emitted.
    CHECK(emitMathExpressionCodegen("[u 1]", "c", "x").empty());
    CHECK(emitMathExpressionCodegen("u'", "c", "x").empty());
    CHECK(emitMathExpressionCodegen("1:3", "c", "x").empty());
    CHECK(emitMathExpressionCodegen("foo(u)", "c", "x").empty());
    CHECK(emitMathExpressionCodegen("u #", "c", "x").empty());
}
//=============================================================================
