//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "math/math_blocks.hpp"
#include <utility>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    void
    registerMathHandlers(BlockRegistry& reg)
    {
        reg.registerHandler("Gain", handleGain, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("Sum", handleSum, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("Product", handleMult, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("Abs", handleAbs, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("UnaryMinus", handleNegate, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("Bias", handleBias, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("UnitConversion", handleUnitConversion,
            { Phase::INIT, Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("WrapToZero", handleWrapToZero, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("Polyval", handlePolynomial, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("MinMax", handleMinMax, { Phase::ALGEBRAIC }, "builtin.math");
        // INIT validates the Function name. An unknown name must fail here, not turn
        // the block into a wire.
        reg.registerHandler(
            "Math", handleMathFunction, { Phase::INIT, Phase::ALGEBRAIC }, "builtin.math");
        // conj reads the imaginary part; the other functions refuse a complex
        // signal at INIT. Complexity passes through.
        reg.setComplexSupport("Math", true, -1);
        reg.registerHandler(
            "Rounding", handleRoundingFunction, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("Signum", handleSign, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler("Sqrt", handleSqrt, { Phase::ALGEBRAIC }, "builtin.math");
        reg.registerHandler(
            "Trigonometry", handleTrigFunction, { Phase::INIT, Phase::ALGEBRAIC }, "builtin.math");

        // Code-generation templates (sum uses a native emitter, see Sum.cpp).
        reg.registerCodegen("Sum", "c", getCodeGenCSum());
        reg.registerCodegen("Sum", "rust", getCodeGenRustSum());
        reg.registerCodegen("Product", "c", getCodeGenCMult());
        reg.registerCodegen("Product", "rust", getCodeGenRustMult());
        reg.registerCodegen("Gain", "c", getCodeGenCGain());
        reg.registerCodegen("Gain", "rust", getCodeGenRustGain());
        reg.registerCodegen("Abs", "c", getCodeGenCAbs());
        reg.registerCodegen("Abs", "rust", getCodeGenRustAbs());
        reg.registerCodegen("UnaryMinus", "c", getCodeGenCNegate());
        reg.registerCodegen("UnaryMinus", "rust", getCodeGenRustNegate());
        reg.registerCodegen("Bias", "c", getCodeGenCBias());
        reg.registerCodegen("Bias", "rust", getCodeGenRustBias());
        reg.registerCodegen("WrapToZero", "c", getCodeGenCWrapToZero());
        reg.registerCodegen("WrapToZero", "rust", getCodeGenRustWrapToZero());
        reg.registerCodegen("Polyval", "c", getCodeGenCPolynomial());
        reg.registerCodegen("Polyval", "rust", getCodeGenRustPolynomial());
        reg.registerCodegen("MinMax", "c", getCodeGenCMinMax());
        reg.registerCodegen("MinMax", "rust", getCodeGenRustMinMax());
        reg.registerCodegen("Math", "c", getCodeGenCMathFunction());
        reg.registerCodegen("Math", "rust", getCodeGenRustMathFunction());
        reg.registerCodegen("Rounding", "c", getCodeGenCRoundingFunction());
        reg.registerCodegen("Rounding", "rust", getCodeGenRustRoundingFunction());
        reg.registerCodegen("Signum", "c", getCodeGenCSign());
        reg.registerCodegen("Signum", "rust", getCodeGenRustSign());
        reg.registerCodegen("Sqrt", "c", getCodeGenCSqrt());
        reg.registerCodegen("Sqrt", "rust", getCodeGenRustSqrt());
        reg.registerCodegen("Trigonometry", "c", getCodeGenCTrigFunction());
        reg.registerCodegen("Trigonometry", "rust", getCodeGenRustTrigFunction());
        // Polar2Cart and Cart2Polar: two inputs, two outputs, element-wise.
        for (const auto& entry : { std::make_pair("Polar2Cart", &handlePolar2Cart),
                 std::make_pair("Cart2Polar", &handleCart2Polar) }) {
            BlockMetadata coordMeta;
            coordMeta.acceptsVectorInputs = true;
            coordMeta.directFeedthrough = true;
            coordMeta.requiresDoubleInputs = true;
            reg.registerHandler(
                entry.first, entry.second, { Phase::ALGEBRAIC }, "builtin.math", coordMeta);
        }
        reg.registerCodegen("Polar2Cart", "c", getCodeGenCPolar2Cart());
        reg.registerCodegen("Polar2Cart", "rust", getCodeGenRustPolar2Cart());
        reg.registerCodegen("Cart2Polar", "c", getCodeGenCCart2Polar());
        reg.registerCodegen("Cart2Polar", "rust", getCodeGenRustCart2Polar());
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
