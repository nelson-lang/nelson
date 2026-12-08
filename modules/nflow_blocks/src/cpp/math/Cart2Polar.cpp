//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Cart2Polar: the Cartesian coordinates x (port 0) and y (port 1)
// become the polar coordinates r = sqrt(x^2 + y^2) (port 0) and
// theta = atan2(y, x) (port 1), theta in [-pi, pi].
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
Nelson::NFlow::handleCart2Polar(SimCtx& ctx, const Block& b, Phase phase)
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
        const double v0 = std::sqrt(a * a + c * c);
        const double v1 = std::atan2(c, a);
        changed = changed || y0[i] != v0 || y1[i] != v1;
        y0[i] = v0;
        y1[i] = v1;
    }
    return changed;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCCart2Polar()
{
    BlockCodegenTemplate t;
    t.emitStep = [](const BlockCodegenArgs& a) {
        a.line("{");
        a.line("    const double nf_a = " + a.in[0] + ";");
        a.line("    const double nf_c = " + a.in[1] + ";");
        a.line("    out_" + a.id + " = sqrt(nf_a * nf_a + nf_c * nf_c);");
        a.line("    out_" + a.id + "_p1 = atan2(nf_c, nf_a);");
        a.line("}");
    };
    return t;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustCart2Polar()
{
    BlockCodegenTemplate t;
    t.emitStep = [](const BlockCodegenArgs& a) {
        a.line("{");
        a.line("    let nf_a: f64 = " + a.in[0] + ";");
        a.line("    let nf_c: f64 = " + a.in[1] + ";");
        a.line("    out_" + a.id + " = libm::sqrt(nf_a * nf_a + nf_c * nf_c);");
        a.line("    out_" + a.id + "_p1 = libm::atan2(nf_c, nf_a);");
        a.line("}");
    };
    return t;
}
//=============================================================================
