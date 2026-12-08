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
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    bool
    handleGain(SimCtx& ctx, const Block& b, Phase phase);
    // Gain parameter as the element-wise K of K.*u: one value for a scalar
    // (unity when absent), the elements of a vector (JSON list or expression
    // text). A matrix gain is refused (false, err set).
    bool
    gainParameterValues(
        const Block& b, const ValMap& vars, std::vector<double>& k, std::string& err);
    // Output shape of a Gain: the input shape for a scalar gain, the gain
    // length for a scalar input, the input shape when both lengths match;
    // any other combination is refused (false, err names both sizes).
    bool
    gainOutputDims(
        const Block& b, const ValMap& vars, const PortSig& in, PortSig& out, std::string& err);
    bool
    handleSum(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleMult(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleAbs(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleNegate(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleBias(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleUnitConversion(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleWrapToZero(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handlePolynomial(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleMinMax(SimCtx& ctx, const Block& b, Phase phase);
    // Math: elementwise sin/cos/.../sqrt/sign via a Function param.
    bool
    handleMathFunction(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCMathFunction();
    BlockCodegenTemplate
    getCodeGenRustMathFunction();
    // Rounding: elementwise floor/ceil/round/fix via an Operator param.
    bool
    handleRoundingFunction(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCRoundingFunction();
    BlockCodegenTemplate
    getCodeGenRustRoundingFunction();
    // sign: elementwise signum (-1/0/+1). No params.
    bool
    handleSign(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCSign();
    BlockCodegenTemplate
    getCodeGenRustSign();
    // sqrt: elementwise sqrt/signedSqrt/rSqrt via a Function param.
    bool
    handleSqrt(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCSqrt();
    BlockCodegenTemplate
    getCodeGenRustSqrt();
    // Trigonometry: elementwise sin/cos/.../atanh via a Function param.
    bool
    handleTrigFunction(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCTrigFunction();
    BlockCodegenTemplate
    getCodeGenRustTrigFunction();
    //=============================================================================
    // Code-generation templates (C / Rust); sum uses a native emitStep callback
    // (variable-arity emission with per-input signs).
    BlockCodegenTemplate
    getCodeGenCSum();
    BlockCodegenTemplate
    getCodeGenRustSum();
    BlockCodegenTemplate
    getCodeGenCMult();
    BlockCodegenTemplate
    getCodeGenRustMult();
    BlockCodegenTemplate
    getCodeGenCGain();
    BlockCodegenTemplate
    getCodeGenRustGain();
    BlockCodegenTemplate
    getCodeGenCAbs();
    BlockCodegenTemplate
    getCodeGenRustAbs();
    BlockCodegenTemplate
    getCodeGenCDivide();
    BlockCodegenTemplate
    getCodeGenRustDivide();
    BlockCodegenTemplate
    getCodeGenCNegate();
    BlockCodegenTemplate
    getCodeGenRustNegate();
    BlockCodegenTemplate
    getCodeGenCBias();
    BlockCodegenTemplate
    getCodeGenCWrapToZero();
    BlockCodegenTemplate
    getCodeGenRustWrapToZero();
    BlockCodegenTemplate
    getCodeGenCPolynomial();
    BlockCodegenTemplate
    getCodeGenRustPolynomial();
    BlockCodegenTemplate
    getCodeGenRustBias();
    BlockCodegenTemplate
    getCodeGenCMinMax();
    BlockCodegenTemplate
    getCodeGenRustMinMax();
    //=============================================================================
    // Polar2Cart
    bool
    handlePolar2Cart(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCPolar2Cart();
    BlockCodegenTemplate
    getCodeGenRustPolar2Cart();
    //=============================================================================
    // Cart2Polar
    bool
    handleCart2Polar(SimCtx& ctx, const Block& b, Phase phase);
    BlockCodegenTemplate
    getCodeGenCCart2Polar();
    BlockCodegenTemplate
    getCodeGenRustCart2Polar();
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
