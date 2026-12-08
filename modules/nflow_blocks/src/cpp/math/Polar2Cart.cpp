//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Polar2Cart: the polar coordinates r (port 0) and theta (port 1)
// become the Cartesian coordinates x = r cos(theta) (port 0) and
// y = r sin(theta) (port 1).
// Direct feedthrough, element-wise; a scalar input applies to every element of
// the other. The angle is in radians.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "math_blocks.hpp"
#include <algorithm>
#include <cmath>
#include <string>
//=============================================================================
bool
Nelson::NFlow::handlePolar2Cart(SimCtx& ctx, const Block& b, Phase phase)
{
    if (phase != Phase::ALGEBRAIC) {
        return false;
    }
    if (!hasInput(ctx, b.nid, 0) || !hasInput(ctx, b.nid, 1)) {
        return false;
    }
    SigView in0 = getInputSig(ctx, b.nid, 0);
    SigView in1 = getInputSig(ctx, b.nid, 1);
    const int w = std::max(1, outputWidth(ctx, b.nid, 0));
    double* y0 = outputSlice(ctx, b.nid, 0);
    double* y1 = outputSlice(ctx, b.nid, 1);
    bool changed = false;
    for (int i = 0; i < w; ++i) {
        const double a = sigAt(in0, i);
        const double c = sigAt(in1, i);
        const double v0 = a * std::cos(c);
        const double v1 = a * std::sin(c);
        changed = changed || y0[i] != v0 || y1[i] != v1;
        y0[i] = v0;
        y1[i] = v1;
    }
    return changed;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCPolar2Cart()
{
    BlockCodegenTemplate t;
    t.emitStep = [](const BlockCodegenArgs& a) {
        a.line("{");
        a.line("    const double nf_a = " + a.in[0] + ";");
        a.line("    const double nf_c = " + a.in[1] + ";");
        a.line("    out_" + a.id + " = nf_a * cos(nf_c);");
        a.line("    out_" + a.id + "_p1 = nf_a * sin(nf_c);");
        a.line("}");
    };
    return t;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustPolar2Cart()
{
    BlockCodegenTemplate t;
    t.emitStep = [](const BlockCodegenArgs& a) {
        a.line("{");
        a.line("    let nf_a: f64 = " + a.in[0] + ";");
        a.line("    let nf_c: f64 = " + a.in[1] + ";");
        a.line("    out_" + a.id + " = nf_a * libm::cos(nf_c);");
        a.line("    out_" + a.id + "_p1 = nf_a * libm::sin(nf_c);");
        a.line("}");
    };
    return t;
}
//=============================================================================
