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
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "NFlowCodegenHelpers.hpp"
#include <cmath>
#include <algorithm>
#include "discrete_blocks.hpp"
//=============================================================================
namespace {
//=============================================================================
// The coefficients of a parameter, or `fallback` when the parameter is absent.
std::vector<double>
listOr(const nflow::BlockDescriptor& bd, const char* key, const std::vector<double>& fallback)
{
    const nflow::json& params = bd.raw()[nflow::kParams];
    if (!params.is_object() || !params.contains(key) || params[key].is_null()) {
        return fallback;
    }
    return bd.paramList(key);
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::DtfKernelModel
Nelson::NFlow::dtfKernelModel(const nflow::BlockDescriptor& bd, const nflow::VarMap& vars)
{
    DtfKernelModel m;
    const std::string type = bd.type();
    std::vector<double> num;
    std::vector<double> den;
    bool withStates = false;
    if (type == "DiscreteFilter" || type == "DiscreteFir") {
        // Ascending powers of z^-1: padded on the right to a common length
        // n + 1, the same lists are the polynomials in z of degree n.
        if (type == "DiscreteFilter") {
            num = listOr(bd, nflow::kNum, { 1.0 });
            den = listOr(bd, nflow::kDen, { 1.0, 0.5 });
        } else {
            num = listOr(bd, "Coefficients", { 0.5, 0.5 });
            den = { 1.0 };
        }
        const char* numName = (type == "DiscreteFir") ? "Coefficients" : nflow::kNum;
        if (num.empty()) {
            m.error = std::string(numName) + " is empty";
        } else if (den.empty() || den[0] == 0.0 || !std::isfinite(den[0])) {
            m.error = "the first Denominator coefficient (z^0) must be nonzero";
        }
        const size_t len = std::max(num.size(), den.size());
        num.resize(len, 0.0);
        den.resize(len, 0.0);
        withStates = true;
    } else if (type == "DiscreteZeroPole") {
        if (!nflow::zeroPolePolynomials(bd.raw()[nflow::kParams], vars, true, num, den, m.error)) {
            num = { 0.0 };
            den = { 1.0 };
        }
    } else {
        // DiscreteTransferFcn: descending powers of z. Coefficients as the
        // emitted code reads them (paramList): arrays, numbers and expression
        // texts alike.
        num = bd.paramList(nflow::kNum);
        den = bd.paramList(nflow::kDen);
    }
    // buildDiscreteTf normalises by the leading denominator coefficient and pads
    // a lower-degree numerator on the left, so both lists are polynomials in z.
    m.tf = nflow::buildDiscreteTf(num, den);
    const size_t nx = m.tf.num.size();
    const size_t n = m.tf.den.empty() ? 0 : m.tf.den.size() - 1;
    m.xHist0.assign(nx, 0.0);
    m.yHist0.assign(n, 0.0);
    if (!withStates || !m.error.empty()) {
        return m;
    }
    std::vector<double> w = listOr(bd, "InitialStates", { 0.0 });
    if (w.size() == 1) {
        // assign(n, t) requires t not to refer into the vector: copy the value
        // first (libc++ frees the old storage before filling, so assign(n, w[0])
        // spread freed memory over the states).
        const double w0 = w[0];
        w.assign(n, w0);
    } else if (w.size() != n) {
        m.error = "InitialStates has " + std::to_string(w.size()) + " values; expected 1 or "
            + std::to_string(n) + " (the number of states)";
        return m;
    }
    // Direct form II: w(k) = u(k) - a1 w(k-1) - ..., y(k) = b0 w(k) + b1 w(k-1)
    // + ... With w(-j) = InitialStates(j) for j = 1..n and 0 before, the inputs
    // u(-j) = sum a_i w(-j-i) and the outputs y(-j) = sum b_i w(-j-i) are the
    // histories of the direct form I recurrence that continue the same w.
    const std::vector<double>& a = m.tf.den;
    const std::vector<double>& b = m.tf.num;
    if (nx != n + 1) {
        return m;
    }
    for (size_t j = 1; j <= n; ++j) {
        double u = 0.0;
        double y = 0.0;
        for (size_t i = 0; j + i <= n; ++i) {
            u += a[i] * w[j + i - 1];
            y += b[i] * w[j + i - 1];
        }
        m.xHist0[j - 1] = u;
        m.yHist0[j - 1] = y;
    }
    return m;
}
//=============================================================================
// DiscreteTransferFcn, and DiscreteFilter, DiscreteFir and DiscreteZeroPole
// through dtfKernelModel().
bool
Nelson::NFlow::handleDtf(SimCtx& ctx, const Block& b, Phase phase)
{
    auto& st = getState(ctx, b.nid);
    if (phase == Phase::INIT) {
        nflow::BlockDescriptor bd(b, ctx.variables);
        const DtfKernelModel model = dtfKernelModel(bd, ctx.variables);
        if (!model.error.empty()) {
            failBlock(ctx, b, "invalid_parameter", model.error);
            return false;
        }
        const std::vector<double>& numArr = model.tf.num;
        const std::vector<double>& denArr = model.tf.den;
        // Per-element input/output histories: xHist is flat [width * nx],
        // yHist flat [width * ny]; the coefficients and the initial histories
        // are shared.
        const int w = std::max(1, outputWidth(ctx, b.nid, 0));
        st.tfNum = numArr;
        st.tfDen = denArr;
        st.xHist.clear();
        st.yHist.clear();
        for (int e = 0; e < w; ++e) {
            st.xHist.insert(st.xHist.end(), model.xHist0.begin(), model.xHist0.end());
            st.yHist.insert(st.yHist.end(), model.yHist0.begin(), model.yHist0.end());
        }
        st.outLatch.assign(w, 0.0);
        st.dNextTime = 0.0;
        st.output = 0.0;
        return false;
    }
    if (phase == Phase::ALGEBRAIC) {
        // The output answers the CURRENT input: a biproper system feeds through
        // and only a lower-degree numerator delays.
        const int w = std::max(1, outputWidth(ctx, b.nid, 0));
        const bool onHit = (ctx.t + 1e-6 >= st.dNextTime);
        if (!onHit) {
            if (w <= 1) {
                setOutput(ctx, b.nid, st.outLatch.empty() ? st.output : st.outLatch[0]);
            } else {
                double* yv = outputSlice(ctx, b.nid, 0);
                for (int e = 0; e < w; ++e) {
                    yv[e] = (e < (int)st.outLatch.size()) ? st.outLatch[e] : 0.0;
                }
            }
            return false;
        }
        const int nx = (int)st.tfNum.size();
        const int ny = std::max((int)st.tfDen.size() - 1, 0);
        SigView u = getInputSig(ctx, b.nid, 0);
        std::vector<double> xs(nx), ys(ny);
        if (w <= 1) {
            const double* xh = st.xHist.data();
            const double* yh = st.yHist.data();
            if (nx > 0) {
                xs[0] = sigAt(u, 0);
            }
            for (int k = 1; k < nx; ++k) {
                xs[k] = xh[k - 1];
            }
            for (int k = 0; k < ny; ++k) {
                ys[k] = yh[k];
            }
            setOutput(ctx, b.nid, evalDiscreteTf(st.tfNum, st.tfDen, xs, ys));
        } else {
            double* yv = outputSlice(ctx, b.nid, 0);
            for (int e = 0; e < w; ++e) {
                const double* xh = st.xHist.data() + (size_t)e * nx;
                const double* yh = st.yHist.data() + (size_t)e * ny;
                if (nx > 0) {
                    xs[0] = sigAt(u, e);
                }
                for (int k = 1; k < nx; ++k) {
                    xs[k] = xh[k - 1];
                }
                for (int k = 0; k < ny; ++k) {
                    ys[k] = yh[k];
                }
                yv[e] = evalDiscreteTf(st.tfNum, st.tfDen, xs, ys);
            }
        }
        return false;
    }
    if (phase == Phase::UPDATE) {
        nflow::BlockDescriptor bd(b, ctx.variables);
        double ts = selfClockPeriod(bd, ctx.dt);
        if (ctx.t + 1e-6 >= st.dNextTime) {
            const int w = std::max(1, outputWidth(ctx, b.nid, 0));
            const int nx = (int)st.tfNum.size();
            const int ny = std::max((int)st.tfDen.size() - 1, 0);
            SigView u = getInputSig(ctx, b.nid, 0);
            if ((int)st.outLatch.size() != w) {
                st.outLatch.assign(w, 0.0);
            }
            std::vector<double> xs(nx), ys(ny);
            for (int e = 0; e < w; ++e) {
                double* xh = st.xHist.data() + (size_t)e * nx;
                double* yh = st.yHist.data() + (size_t)e * ny;
                for (int k = nx - 1; k > 0; --k) {
                    xh[k] = xh[k - 1];
                }
                if (nx > 0) {
                    xh[0] = sigAt(u, e);
                }
                for (int k = 0; k < nx; ++k) {
                    xs[k] = xh[k];
                }
                for (int k = 0; k < ny; ++k) {
                    ys[k] = yh[k];
                }
                double y = evalDiscreteTf(st.tfNum, st.tfDen, xs, ys);
                for (int k = ny - 1; k > 0; --k) {
                    yh[k] = yh[k - 1];
                }
                if (ny > 0) {
                    yh[0] = y;
                }
                st.outLatch[e] = y;
            }
            st.dNextTime = ctx.t + ts;
            st.output = st.outLatch.empty() ? 0.0 : st.outLatch[0];
        }
        return false;
    }
    return false;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCDtf()
{
    BlockCodegenTemplate t;
    t.emitState = [](const BlockCodegenStateArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const DtfKernelModel kernel = dtfKernelModel(bd, *a.variables);
        const nflow::DiscreteTf& model = kernel.tf;
        int numLen = static_cast<int>(model.num.size());
        int denLen = static_cast<int>(model.den.size());
        a.addConst("static const int dtf_num_" + a.id + "_n = " + std::to_string(numLen) + ";");
        a.addConst("static const int dtf_den_" + a.id + "_n = " + std::to_string(denLen) + ";");
        std::string numStr = "";
        for (int i = 0; i < numLen; ++i) {
            if (i > 0) {
                numStr += ", ";
            }
            numStr += a.fmt(model.num[i]);
        }
        std::string denStr = "";
        for (int i = 0; i < denLen; ++i) {
            if (i > 0) {
                denStr += ", ";
            }
            denStr += a.fmt(model.den[i]);
        }
        a.addConst("static const double dtf_num_" + a.id + "[" + std::to_string(numLen) + "] = {"
            + numStr + "};");
        a.addConst("static const double dtf_den_" + a.id + "[" + std::to_string(denLen) + "] = {"
            + denStr + "};");
        a.declState("double dtf_x_" + a.id + "[" + std::to_string(numLen) + "];");
        a.declState("double dtf_y_" + a.id + "[" + std::to_string(std::max(0, denLen - 1)) + "];");
        a.addState("dtf_next_" + a.id, "", "");
        a.addState("dtf_last_" + a.id, "", "");
        a.addInit("  for (int i = 0; i < " + std::to_string(numLen) + "; i++) s->dtf_x_" + a.id
            + "[i] = 0.0;");
        a.addInit("  for (int i = 0; i < " + std::to_string(std::max(0, denLen - 1))
            + "; i++) s->dtf_y_" + a.id + "[i] = 0.0;");
        // Initial states (DiscreteFilter, DiscreteFir): the histories they give.
        for (size_t i = 0; i < kernel.xHist0.size(); ++i) {
            if (kernel.xHist0[i] != 0.0) {
                a.addInit("  s->dtf_x_" + a.id + "[" + std::to_string(i)
                    + "] = " + a.fmt(kernel.xHist0[i]) + ";");
            }
        }
        for (size_t i = 0; i < kernel.yHist0.size(); ++i) {
            if (kernel.yHist0[i] != 0.0) {
                a.addInit("  s->dtf_y_" + a.id + "[" + std::to_string(i)
                    + "] = " + a.fmt(kernel.yHist0[i]) + ";");
            }
        }
    };
    t.emitOutput = [](const BlockCodegenArgs& a) {
        a.line("out_" + a.id + " = (dtf_den_" + a.id + "_n > 1) ? s->dtf_y_" + a.id + "[0] : 0.0;");
    };
    t.emitStep = [](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const std::string error = dtfKernelModel(bd, *a.variables).error;
        if (!error.empty()) {
            codegenError(a, false, error);
            return;
        }
        double ts = selfClockPeriod(bd, a.dt);
        // The output is the value computed ON the hit (held between hits), not
        // the one from the previous hit: a biproper system feeds through.
        a.line("if (t + 1e-6 >= s->dtf_next_" + a.id + ") {");
        a.line("  for (int i = dtf_num_" + a.id + "_n - 1; i > 0; i--) s->dtf_x_" + a.id
            + "[i] = s->dtf_x_" + a.id + "[i - 1];");
        a.line("  s->dtf_x_" + a.id + "[0] = " + a.in[0] + ";");
        a.line("  double y = 0.0;");
        a.line("  for (int i = 0; i < dtf_num_" + a.id + "_n; i++) y += dtf_num_" + a.id
            + "[i] * s->dtf_x_" + a.id + "[i];");
        a.line("  for (int i = 1; i < dtf_den_" + a.id + "_n; i++) y -= dtf_den_" + a.id
            + "[i] * s->dtf_y_" + a.id + "[i - 1];");
        a.line("  for (int i = dtf_den_" + a.id + "_n - 2; i > 0; i--) s->dtf_y_" + a.id
            + "[i] = s->dtf_y_" + a.id + "[i - 1];");
        a.line("  if (dtf_den_" + a.id + "_n > 1) s->dtf_y_" + a.id + "[0] = y;");
        a.line("  s->dtf_last_" + a.id + " = y;");
        a.line("  s->dtf_next_" + a.id + " = t + " + clockPeriodLiteral(ts, a.fmt, false) + ";");
        a.line("}");
        a.line("out_" + a.id + " = s->dtf_last_" + a.id + ";");
    };
    return t;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustDtf()
{
    BlockCodegenTemplate t;
    t.emitState = [](const BlockCodegenStateArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const DtfKernelModel kernel = dtfKernelModel(bd, *a.variables);
        const nflow::DiscreteTf& model = kernel.tf;
        int numLen = static_cast<int>(model.num.size());
        int denLen = static_cast<int>(model.den.size());
        std::string cu = a.id;
        for (auto& c : cu) {
            c = static_cast<char>(std::toupper(static_cast<unsigned char>(c)));
        }
        a.addConst("const DTF_NUM_" + cu + "_N: usize = " + std::to_string(numLen) + ";");
        a.addConst("const DTF_DEN_" + cu + "_N: usize = " + std::to_string(denLen) + ";");
        std::string numStr;
        for (int i = 0; i < numLen; ++i) {
            if (i > 0) {
                numStr += ", ";
            }
            numStr += a.fmt(model.num[i]);
        }
        std::string denStr;
        for (int i = 0; i < denLen; ++i) {
            if (i > 0) {
                denStr += ", ";
            }
            denStr += a.fmt(model.den[i]);
        }
        a.addConst(
            "const DTF_NUM_" + cu + ": [f64; " + std::to_string(numLen) + "] = [" + numStr + "];");
        a.addConst(
            "const DTF_DEN_" + cu + ": [f64; " + std::to_string(denLen) + "] = [" + denStr + "];");
        a.declState("    pub dtf_x_" + a.id + ": [f64; " + std::to_string(numLen) + "],");
        a.declState(
            "    pub dtf_y_" + a.id + ": [f64; " + std::to_string(std::max(1, denLen - 1)) + "],");
        a.declState("    pub dtf_next_" + a.id + ": f64,");
        a.declState("    pub dtf_last_" + a.id + ": f64,");
        a.addInit(
            "    s.dtf_x_" + a.id + " = [" + a.fmt(0.0) + "; " + std::to_string(numLen) + "]; ");
        a.addInit("    s.dtf_y_" + a.id + " = [" + a.fmt(0.0) + "; "
            + std::to_string(std::max(1, denLen - 1)) + "]; ");
        a.addInit("    s.dtf_next_" + a.id + " = 0.0_f64;");
        a.addInit("    s.dtf_last_" + a.id + " = 0.0_f64;");
        // Initial states (DiscreteFilter, DiscreteFir): the histories they give.
        for (size_t i = 0; i < kernel.xHist0.size(); ++i) {
            if (kernel.xHist0[i] != 0.0) {
                a.addInit("    s.dtf_x_" + a.id + "[" + std::to_string(i)
                    + "] = " + a.fmt(kernel.xHist0[i]) + ";");
            }
        }
        for (size_t i = 0; i < kernel.yHist0.size(); ++i) {
            if (kernel.yHist0[i] != 0.0) {
                a.addInit("    s.dtf_y_" + a.id + "[" + std::to_string(i)
                    + "] = " + a.fmt(kernel.yHist0[i]) + ";");
            }
        }
    };
    t.emitOutput
        = [](const BlockCodegenArgs& a) { a.line("out_" + a.id + " = s.dtf_last_" + a.id + ";"); };
    t.emitStep = [](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        const std::string error = dtfKernelModel(bd, *a.variables).error;
        if (!error.empty()) {
            codegenError(a, true, error);
            return;
        }
        double ts = selfClockPeriod(bd, a.dt);
        std::string cu = a.id;
        for (auto& c : cu) {
            c = static_cast<char>(std::toupper(static_cast<unsigned char>(c)));
        }
        // The value computed ON the hit is what leaves, held between hits: a
        // biproper system feeds through.
        a.line("if (t + 1e-6 >= s.dtf_next_" + a.id + ") {");
        a.line("    for i in (1..DTF_NUM_" + cu + "_N).rev() { s.dtf_x_" + a.id + "[i] = s.dtf_x_"
            + a.id + "[i - 1]; }");
        a.line("    s.dtf_x_" + a.id + "[0] = " + a.in[0] + ";");
        a.line("    let mut y = 0.0_f64;");
        a.line("    for i in 0..DTF_NUM_" + cu + "_N { y += DTF_NUM_" + cu + "[i] * s.dtf_x_" + a.id
            + "[i]; }");
        a.line("    for i in 1..DTF_DEN_" + cu + "_N { y -= DTF_DEN_" + cu + "[i] * s.dtf_y_" + a.id
            + "[i - 1]; }");
        a.line("    for i in (1..(DTF_DEN_" + cu + "_N - 1)).rev() { s.dtf_y_" + a.id
            + "[i] = s.dtf_y_" + a.id + "[i - 1]; }");
        a.line("    if DTF_DEN_" + cu + "_N > 1 { s.dtf_y_" + a.id + "[0] = y; }");
        a.line("    s.dtf_last_" + a.id + " = y;");
        a.line("    s.dtf_next_" + a.id + " = t + " + clockPeriodLiteral(ts, a.fmt, true) + ";");
        a.line("}");
        a.line("out_" + a.id + " = s.dtf_last_" + a.id + ";");
    };
    return t;
}
//=============================================================================
