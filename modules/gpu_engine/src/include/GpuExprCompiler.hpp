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
#include <string>
#include <vector>
#include "Types.hpp"
#include "nlsGpu_engine_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class AnonymousMacroFunctionDef;
class MacroFunctionDef;
//=============================================================================
/**
 * Result of translating an anonymous function body into a WGSL expression.
 * Each parameter is referenced in `wgslExpr` as p0, p1, ... following the
 * order of the function's argument list.
 */
struct GpuExprCompileResult
{
    bool ok = false;
    std::string wgslExpr; // e.g. "((p0 * p1) + sin(p0))"
    size_t parameterCount = 0; // number of @(...) parameters referenced by the kernel
    bool logicalResult = false; // true when the top-level op yields a logical (0/1)
    // captured scalars, read by the kernel as params.c0, params.c1, ... so that a new value does
    // not need a new kernel (empty in the integer mode, which inlines them)
    std::vector<float> constants;
    std::string failureReason; // populated when !ok (for diagnostics / fallback)
};
//=============================================================================
/**
 * Translate the body of a capture-simple anonymous function into a scalar WGSL
 * expression suitable for an elementwise kernel. Returns ok=false (with a
 * reason) for any unsupported construct so the caller can fall back to CPU.
 */
NLSGPU_ENGINE_IMPEXP GpuExprCompileResult
GpuCompileAnonymousBody(AnonymousMacroFunctionDef* def);
//=============================================================================
/**
 * Translate the body into an i32 WGSL expression that saturates every step to
 * [lo, hi] (the range of a small integer class: int8/uint8/int16/uint16). Only
 * a safe subset is accepted - +, -, .*, unary minus, relational, logical, min,
 * max, abs - so the running values always fit i32; any other construct (or a
 * non-integer literal) returns ok=false for a host fallback. wgslExpr is i32.
 */
NLSGPU_ENGINE_IMPEXP GpuExprCompileResult
GpuCompileAnonymousBodyInteger(AnonymousMacroFunctionDef* def, long lo, long hi);
//=============================================================================
/**
 * Result of translating a whole function (several statements, local variables, if / while / for,
 * break / continue / return, several outputs) into a WGSL function `nlsBody`. Every variable is a
 * scalar f32; the inputs are the arguments in order, the outputs the returned values in order.
 */
struct GpuFunctionCompileResult
{
    bool ok = false;
    std::wstring failureReason; // names the construct that cannot run on the device
    std::string wgslFunction; // struct NlsOut and fn nlsBody(a0, a1, ...) -> NlsOut
    size_t inputCount = 0;
    size_t outputCount = 0;
    std::vector<bool> logicalOutputs; // true when every assignment of the output is logical
    bool usesRandom = false; // rand / randn are called in the body
};
NLSGPU_ENGINE_IMPEXP GpuFunctionCompileResult
GpuCompileFunction(MacroFunctionDef* def);
} // namespace Nelson
//=============================================================================
