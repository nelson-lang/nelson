//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "ExprEngine.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "NFlowCodegenTyped.hpp"
#include "math_blocks.hpp"
#include <cmath>
#include <algorithm>
#include <string>
#include <vector>
//=============================================================================
namespace {
//=============================================================================
// True when a Gain value denotes a matrix (more than one row and more than one
// column): a nested JSON literal or an expression text such as "[1 2; 3 4]".
bool
isMatrixGain(const Nelson::NFlow::json& v, const Nelson::NFlow::ValMap& vars)
{
    if (v.is_array()) {
        size_t rows = 0;
        size_t cols = 0;
        for (const auto& r : v) {
            if (r.is_array()) {
                ++rows;
                cols = std::max(cols, r.size());
            }
        }
        return rows > 1 && cols > 1;
    }
    if (v.is_string()) {
        try {
            const Nelson::NFlow::ExprArray a
                = Nelson::NFlow::evalExpressionArray(v.get<std::string>(), vars);
            return a.rows > 1 && a.cols > 1;
        } catch (const std::exception&) {
            return false;
        }
    }
    return false;
}
//=============================================================================
std::string
dimsText(const Nelson::NFlow::PortSig& s)
{
    std::string t;
    for (size_t i = 0; i < s.dims.size(); ++i) {
        if (i > 0) {
            t += "x";
        }
        t += std::to_string(s.dims[i]);
    }
    return t.empty() ? std::string("1") : t;
}
//=============================================================================
void
failGain(Nelson::NFlow::SimCtx& ctx, const Nelson::NFlow::Block& b, const std::string& message)
{
    if (!ctx.diag) {
        return;
    }
    Nelson::NFlow::SimDiagnostic d;
    d.code = "gain_dimension_mismatch";
    d.blockId = b.id;
    d.message = std::string("block '") + b.id + "' (Gain): " + message;
    d.time = ctx.t;
    ctx.diag->fail(d);
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::gainParameterValues(
    const Block& b, const ValMap& vars, std::vector<double>& k, std::string& err)
{
    nflow::BlockDescriptor bd(b, vars);
    const json& params = asJson(b.params);
    const auto it = params.is_object() ? params.find(nflow::kGain) : params.end();
    if (it == params.end() || (!it->is_array() && !it->is_string())) {
        // Absent or a plain number: the scalar reading, unity by default.
        k.assign(1, bd.paramDouble(nflow::kGain, 1.0));
        return true;
    }
    std::vector<double> values = bd.paramList(nflow::kGain);
    if (values.size() <= 1) {
        k.assign(1, bd.paramDouble(nflow::kGain, 1.0));
        return true;
    }
    if (isMatrixGain(*it, vars)) {
        err = "the gain is a matrix; give a scalar or a vector (element-wise K.*u)";
        return false;
    }
    k = std::move(values);
    return true;
}
//=============================================================================
bool
Nelson::NFlow::gainOutputDims(
    const Block& b, const ValMap& vars, const PortSig& in, PortSig& out, std::string& err)
{
    std::vector<double> k;
    if (!gainParameterValues(b, vars, k, err)) {
        return false;
    }
    const int nK = (int)k.size();
    if (nK <= 1) {
        out.copyShape(in);
        return true;
    }
    const int wu = in.width();
    if (wu <= 1) {
        // Scalar input expanded to the gain vector.
        out.setVector(nK);
        return true;
    }
    int nonSingleton = 0;
    for (int d : in.dims) {
        if (d > 1) {
            ++nonSingleton;
        }
    }
    if (wu == nK && nonSingleton <= 1) {
        out.copyShape(in);
        return true;
    }
    if (wu == nK) {
        err = "a gain vector of " + std::to_string(nK)
            + " elements cannot multiply the matrix input [" + dimsText(in)
            + "] element-wise; use a scalar gain";
        return false;
    }
    err = "the gain has " + std::to_string(nK) + " elements and the input signal has "
        + std::to_string(wu) + " elements ([" + dimsText(in)
        + "]); element-wise K.*u needs equal sizes or a scalar on one side";
    return false;
}
//=============================================================================
bool
Nelson::NFlow::handleGain(SimCtx& ctx, const Block& b, Phase phase)
{
    if (phase != Phase::ALGEBRAIC) {
        return false;
    }
    if (!hasInput(ctx, b.nid, 0)) {
        // Disconnected: hold previous output
        setOutput(ctx, b.nid, ctx.blockState[b.nid].output);
        return false;
    }
    std::vector<double> k;
    std::string err;
    if (!gainParameterValues(b, ctx.variables, k, err)) {
        failGain(ctx, b, err);
        return false;
    }
    SigView u = getInputSig(ctx, b.nid, 0);
    const int nK = (int)k.size();
    if (nK > 1) {
        // The layout sized the output from the gain (gainOutputDims); a
        // mismatch reaching here is refused rather than read as K(1).
        const PortSig* ps = portSigOf(ctx, b.nid, 0);
        const int w = ps ? ps->width() : 1;
        if (w != nK || (u.width > 1 && u.width != nK)) {
            failGain(ctx, b,
                "the gain has " + std::to_string(nK) + " elements and the input signal has "
                    + std::to_string(std::max(1, u.width))
                    + " elements; element-wise K.*u needs equal sizes or a scalar on one side");
            return false;
        }
    }
    auto gainAt = [&](int i) { return (nK == 1) ? k[0] : k[(size_t)i]; };
    if (const PortSig* ps = exact64OutPort(ctx, b.nid)) {
        const SigType ty = ps->type;
        const bool sat = blockSaturates(ctx, b.nid);
        std::vector<long long> kq(k.size());
        for (size_t i = 0; i < k.size(); ++i) {
            kq[i] = quantizeDoubleToI64(k[i], ty);
        }
        return emitElementwiseI64(ctx, b.nid, [&](int i) {
            return i64ApplyMul(sigAtI64(u, i, ty), (nK == 1) ? kq[0] : kq[(size_t)i], ty, sat);
        });
    }
    if (complexOutPort(ctx, b.nid)) {
        return emitElementwiseComplex(ctx, b.nid, [&](int i) { return sigAtC(u, i) * gainAt(i); });
    }
    return emitElementwise(ctx, b.nid, [&](int i) { return sigAt(u, i) * gainAt(i); });
}
//=============================================================================
namespace {
Nelson::NFlow::BlockCodegenEmitFn
gainTypedEmitter(bool cLang, double dflt)
{
    using namespace Nelson::NFlow;
    return [cLang, dflt](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const bool uns = codegenIsU64(a.outType);
        const bool sat = codegenSaturates(a);
        const long long k = quantizeDoubleToI64(
            bd.paramDouble(nflow::kGain, dflt), uns ? SigType::UInt64 : SigType::Int64);
        a.line("out_" + a.id + " = "
            + codegenI64BinOp("mul", a.in[0], codegenI64Literal(k, uns, cLang), uns, sat, cLang)
            + ";");
    };
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCGain()
{
    BlockCodegenTemplate t;
    // Absent Gain defaults to 1.0 (unity passthrough), as in the interpreter
    // (handleGain) and the Rust backend. A vector gain reaches the template
    // already sliced: the vector expansion gives each scalar copy its own
    // element (expandVectorDiagram), and a width mismatch fails the layout.
    t.step = "out_{id} = {in0} * {param:Gain:1.0};";
    t.emitStepTyped = gainTypedEmitter(true, 1.0);
    return t;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustGain()
{
    BlockCodegenTemplate t;
    t.step = "out_{id} = {param:Gain:1.0} * {in0};";
    t.emitStepTyped = gainTypedEmitter(false, 1.0);
    return t;
}
//=============================================================================
