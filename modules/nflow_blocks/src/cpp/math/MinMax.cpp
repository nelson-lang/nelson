//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// MinMax: the smallest (Function = 'min') or largest (Function = 'max') value.
// With two or more inputs, element-wise across the inputs; with one input
// (Inputs = '1'), across the elements of that input, giving a scalar
// (NFlowElementReduction.hpp).
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "NFlowCodegenTyped.hpp"
#include "math_blocks.hpp"
#include "NFlowElementReduction.hpp"
#include <cmath>
#include <algorithm>
#include <string>
#include <vector>
//=============================================================================
namespace {
//=============================================================================
bool
isMaxFunction(const nflow::BlockDescriptor& bd)
{
    return bd.paramStr("Function", "min") == "max";
}
//=============================================================================
// The wired inputs: the generator pads a.in to three entries.
std::vector<std::string>
wiredInputs(const Nelson::NFlow::BlockCodegenArgs& a)
{
    if (a.inputIds.empty()) {
        return std::vector<std::string>(
            a.in.begin(), a.in.begin() + std::min<size_t>(2, a.in.size()));
    }
    size_t n = 1;
    for (size_t i = 0; i < a.inputIds.size(); ++i) {
        if (!a.inputIds[i].empty()) {
            n = i + 1;
        }
    }
    n = std::min(n, a.in.size());
    return std::vector<std::string>(a.in.begin(), a.in.begin() + n);
}
//=============================================================================
// fmax(fmax(in0, in1), in2)... ; a single input is passed through (a scalar
// diagram: the vector expansion lowers the element reduction beforehand).
std::string
foldExpr(const std::vector<std::string>& in, const std::string& fn)
{
    std::string acc = in.empty() ? std::string("0.0") : in[0];
    for (size_t i = 1; i < in.size(); ++i) {
        acc = fn + "(" + acc + ", " + in[i] + ")";
    }
    return acc;
}
//=============================================================================
std::string
foldTypedC(const std::vector<std::string>& in, bool isMax)
{
    std::string acc = in.empty() ? std::string("0") : in[0];
    for (size_t i = 1; i < in.size(); ++i) {
        const std::string& x = acc;
        const std::string& y = in[i];
        acc = "(" + x + " < " + y + ") ? " + (isMax ? y : x) + " : " + (isMax ? x : y);
        if (i + 1 < in.size()) {
            acc = "(" + acc + ")";
        }
    }
    return acc;
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::handleMinMax(SimCtx& ctx, const Block& b, Phase phase)
{
    if (phase != Phase::ALGEBRAIC) {
        return false;
    }
    nflow::BlockDescriptor bd(b, ctx.variables);
    const bool isMax = isMaxFunction(bd);
    const int n = numInputs(ctx, b.nid);
    if (nflow::isElementReduction(b.type, asJson(b.params))) {
        // One input: reduce its elements to a scalar.
        if (!hasInput(ctx, b.nid, 0)) {
            return false;
        }
        SigView u = getInputSig(ctx, b.nid, 0);
        if (u.width <= 0) {
            return false;
        }
        if (const PortSig* ps = exact64OutPort(ctx, b.nid)) {
            const SigType ty = ps->type;
            long long acc = sigAtI64(u, 0, ty);
            for (int i = 1; i < u.width; ++i) {
                const long long v = sigAtI64(u, i, ty);
                acc = (i64Less(acc, v, ty) == isMax) ? v : acc;
            }
            return emitElementwiseI64(ctx, b.nid, [&](int) { return acc; });
        }
        double acc = sigAt(u, 0);
        for (int i = 1; i < u.width; ++i) {
            acc = isMax ? std::max(acc, sigAt(u, i)) : std::min(acc, sigAt(u, i));
        }
        return emitElementwise(ctx, b.nid, [&](int) { return acc; });
    }
    if (n < 2 || !hasInput(ctx, b.nid, 0) || !hasInput(ctx, b.nid, 1)) {
        return false;
    }
    std::vector<SigView> ins;
    for (int i = 0; i < n; ++i) {
        if (hasInput(ctx, b.nid, i)) {
            ins.push_back(getInputSig(ctx, b.nid, i));
        }
    }
    if (const PortSig* ps = exact64OutPort(ctx, b.nid)) {
        const SigType ty = ps->type;
        return emitElementwiseI64(ctx, b.nid, [&](int k) {
            long long acc = sigAtI64(ins[0], k, ty);
            for (size_t i = 1; i < ins.size(); ++i) {
                const long long v = sigAtI64(ins[i], k, ty);
                if (isMax) {
                    acc = i64Less(acc, v, ty) ? v : acc;
                } else {
                    acc = i64Less(acc, v, ty) ? acc : v;
                }
            }
            return acc;
        });
    }
    return emitElementwise(ctx, b.nid, [&](int k) {
        double acc = sigAt(ins[0], k);
        for (size_t i = 1; i < ins.size(); ++i) {
            acc = isMax ? std::max(acc, sigAt(ins[i], k)) : std::min(acc, sigAt(ins[i], k));
        }
        return acc;
    });
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCMinMax()
{
    BlockCodegenTemplate t;
    t.emitStep = [](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const std::string fn = isMaxFunction(bd) ? "fmax" : "fmin";
        a.line("out_" + a.id + " = " + foldExpr(wiredInputs(a), fn) + ";");
    };
    t.emitStepTyped = [](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        a.line("out_" + a.id + " = " + foldTypedC(wiredInputs(a), isMaxFunction(bd)) + ";");
    };
    return t;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustMinMax()
{
    BlockCodegenTemplate t;
    t.emitStep = [](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const std::string fn = isMaxFunction(bd) ? "libm::fmax" : "libm::fmin";
        a.line("out_" + a.id + " = " + foldExpr(wiredInputs(a), fn) + ";");
    };
    t.emitStepTyped = [](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const std::string fn = isMaxFunction(bd) ? "core::cmp::max" : "core::cmp::min";
        a.line("out_" + a.id + " = " + foldExpr(wiredInputs(a), fn) + ";");
    };
    return t;
}
//=============================================================================
