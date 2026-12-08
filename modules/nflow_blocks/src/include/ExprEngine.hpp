//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <cstddef>
#include <string>
#include <unordered_map>
#include <vector>
#include "nlsNflow_blocks_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // The expression language is the scalar and matrix subset of the standard
    // language used by block parameters:
    //   numbers (1, 2.5, 1e-3, .5), variables, pi, e, inf, nan, eps, true, false;
    //   matrix literals [1 2; 3 4], [a, -b], ranges a:b and a:s:b;
    //   indexing K(i), K(i,j), K(:,j), K(end), linear indexing column-major;
    //   + - * / \ ^ and their element-wise forms .* ./ .\ .^, transpose ' .';
    //   comparisons == ~= < <= > >= (1 or 0) and logical ~ & | && ||;
    //   element-wise functions abs, sign, sqrt, exp, log, log10, log2, sin, cos,
    //   tan, asin, acos, atan, sinh, cosh, tanh, sinc, floor, ceil, round, fix,
    //   and atan2, pow, min, max, mod, rem, hypot (two arguments), clamp(x,lo,hi).
    // '%' starts a comment and '...' continues a line, as in the standard
    // language. Any other character is an error that gives its position.
    //
    // A diagram array variable is stored element by element under the keys
    // "K(i)" (a row vector) or "K(i,j)" (a matrix); the bare name K gives the
    // whole array with its shape.
    //=============================================================================
    /**
     * A real array (column-major storage) produced by the evaluator.
     */
    struct ExprArray
    {
        std::size_t rows = 1;
        std::size_t cols = 1;
        std::vector<double> data { 0.0 };
    };
    //=============================================================================
    /**
     * Evaluate a mathematical expression.
     *
     * Input JSON: { "expr": "2 + x", "variables": { "x": 3.0, "K": [[1, 2], [3, 4]] } }
     * Returns JSON:
     *   { "ok": true,  "value": 5.0 }            (a scalar)
     *   { "ok": true,  "value": [[1, 2], [3, 4]] } (an array, one inner array per row)
     *   { "ok": false, "error": "reason" }
     */
    NLSNFLOW_BLOCKS_IMPEXP std::string
    evalExpressionJson(const std::string& json);
    //=============================================================================
    /**
     * Direct C++ entry point of the same evaluator (single expression engine
     * for the whole module: UI binding, simulation parameters and codegen).
     * The result must be a scalar. Throws std::runtime_error on invalid
     * expressions.
     */
    NLSNFLOW_BLOCKS_IMPEXP double
    evalExpressionValue(
        const std::string& expr, const std::unordered_map<std::string, double>& variables);
    //=============================================================================
    /**
     * Same evaluator, for an expression whose value may be an array. Throws
     * std::runtime_error on invalid expressions.
     */
    NLSNFLOW_BLOCKS_IMPEXP ExprArray
    evalExpressionArray(
        const std::string& expr, const std::unordered_map<std::string, double>& variables);
    //=============================================================================
    /**
     * Emit a (validated) math expression as an equivalent scalar C or Rust
     * expression, reconstructed from the parsed form so it matches the
     * interpreter's semantics - notably "^" becomes pow() (it is XOR in C/Rust),
     * comparisons and logical operators give 1.0 or 0.0, and functions/constants
     * map to their C/Rust forms. `lang` is "c" or "rust"; every occurrence of the
     * identifier "u" is replaced by `uReplacement`. Returns "" when the
     * expression cannot be emitted safely (unknown function, wrong arity, matrix
     * literal, range, indexing or transpose), so callers fall back to a safe
     * default.
     */
    NLSNFLOW_BLOCKS_IMPEXP std::string
    emitMathExpressionCodegen(
        const std::string& expr, const std::string& lang, const std::string& uReplacement);
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
