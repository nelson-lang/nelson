//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// PID1dof: the PID controller of the de facto standard, continuous-time or
// discrete-time by its TimeDomain.
//
// e the input; Controller keeps the terms (PID, PI, PD, P, I); Form combines
// them:
//   Parallel: y = P e + I/s e + D N/(1 + N/s) e
//   Ideal:    y = P (e + I/s e + D N/(1 + N/s) e)
// so the integral and derivative paths read e_in = P e in the ideal form (with
// a P term) and e otherwise. Discrete-time, IntegratorMethod and FilterMethod
// replace 1/s by Ts/(z-1) (Forward Euler), Ts z/(z-1) (Backward Euler) or
// Ts/2 (z+1)/(z-1) (Trapezoidal); the block runs at its SampleTime (-1: the
// base step) and holds its output between hits.
//
// Integrator x_I (output units, x_I(0) = InitialConditionForIntegrator; the
// continuous-time state is x_I / I when I is nonzero, the integral of e_in of
// the earlier versions, so a solver sees the same state):
//   x_I' = v, v = I e_in                           AntiWindupMode none
//             v = I e_in + Kb (ysat - y)            back-calculation
//             v = 0 while y saturates and I e_in has the sign of y - ysat,
//               I e_in otherwise                     clamping
// Filter state x_F (x_F(0) = InitialConditionForFilter): d = N (D e_in - x_F),
// x_F' = d. LimitOutput clamps y to [LowerSaturationLimit,
// UpperSaturationLimit] (ysat); anti-windup acts only then.
//
// A discrete method with coefficient c (0, Ts, Ts/2 for Forward Euler,
// Backward Euler, Trapezoidal) gives, at a hit:
//   d = N (D e_in - x_F) / (1 + N c_F)    x_F <- x_F + Ts d
//   I_out = x_I + c_I v                   x_I <- x_I + Ts v
// with the back-calculation loop through c_I v solved exactly.
//
// N = 0 (or inf) is the unfiltered derivative D (e_in(k) - e_in(k-1)) / Ts,
// the previous input starting at InitialConditionForFilter Ts / D (as the
// discrete derivative of the standard): kept for the models of the earlier
// versions. Continuous-time, with no solver the block takes the discrete form
// at the base step (Backward Euler integrator, Forward Euler filter), and under
// a solver the unfiltered derivative differences against the input of the last
// major step.
//
// Feedthrough: a P or a derivative term, or (discrete) a Backward Euler or
// trapezoidal integrator (nflow::pidHasFeedthrough).
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "continuous_blocks.hpp"
#include "../discrete/discrete_blocks.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <string>
#include <vector>
//=============================================================================
namespace {
//=============================================================================
enum class PidAntiWindup
{
    None,
    BackCalculation,
    Clamping
};
//=============================================================================
struct PidConfig
{
    bool discrete = false;
    bool hasP = true;
    bool hasI = true;
    bool hasD = true;
    bool ideal = false;
    double P = 1.0;
    double I = 1.0;
    double D = 0.0;
    double N = 100.0;
    bool filtered = true; // N finite and > 0
    bool filterActive = false; // a filter state (D term, filtered, D or its IC nonzero)
    bool diffActive = false; // an unfiltered derivative (D term, N = 0, D nonzero)
    double period = 0.0; // discrete: the sample period
    double cI = 0.0; // discrete: integrator method coefficient (0, Ts, Ts/2)
    double cF = 0.0; // discrete: filter method coefficient
    double icI = 0.0;
    double icF = 0.0;
    bool limit = false;
    double upper = std::numeric_limits<double>::infinity();
    double lower = -std::numeric_limits<double>::infinity();
    PidAntiWindup aw = PidAntiWindup::None;
    double Kb = 1.0;
    // Continuous-time with an integral gain: the integrator state is x_I / I
    // (the integral of e_in, as in the earlier versions), scale = I.
    bool scaled = false;
    double scale = 1.0;
};
//=============================================================================
double
methodCoefficient(const std::string& method, double ts)
{
    if (method == "Backward Euler") {
        return ts;
    }
    if (method == "Trapezoidal") {
        return ts * 0.5;
    }
    return 0.0;
}
//=============================================================================
// Reads and checks the parameters; `error` names the first invalid one. `dt`
// is the base step (the period of SampleTime -1).
PidConfig
readPidConfig(const nflow::BlockDescriptor& bd, double dt, std::string& error)
{
    using namespace Nelson::NFlow;
    PidConfig c;
    const std::string controller
        = choiceParam(bd, "Controller", "PID", { "PID", "PI", "PD", "P", "I" }, error);
    c.hasP = controller.find('P') != std::string::npos;
    c.hasI = controller.find('I') != std::string::npos;
    c.hasD = controller.find('D') != std::string::npos;
    c.ideal = choiceParam(bd, "Form", "Parallel", { "Parallel", "Ideal" }, error) == "Ideal";
    c.discrete = choiceParam(bd, "TimeDomain", "Continuous-time",
                     { "Continuous-time", "Discrete-time" }, error)
        == "Discrete-time";
    c.P = bd.paramDouble(nflow::kKp, 1.0);
    c.I = bd.paramDouble(nflow::kKi, 1.0);
    c.D = bd.paramDouble(nflow::kKd, 0.0);
    c.N = bd.paramDouble(nflow::kPidN, 100.0);
    for (const auto& [name, value] :
        { std::pair<const char*, double> { "P", c.P }, std::pair<const char*, double> { "I", c.I },
            std::pair<const char*, double> { "D", c.D } }) {
        if (!std::isfinite(value) && error.empty()) {
            error = std::string("parameter '") + name + "' must be finite";
        }
    }
    if (c.N < 0.0 && error.empty()) {
        error = "parameter 'N' (filter coefficient) must be positive, or 0 for no filter";
    }
    c.filtered = (c.N > 0.0) && std::isfinite(c.N);
    const std::vector<std::string> methods = { "Forward Euler", "Backward Euler", "Trapezoidal" };
    const std::string intMethod
        = choiceParam(bd, "IntegratorMethod", "Forward Euler", methods, error);
    const std::string filtMethod = choiceParam(bd, "FilterMethod", "Forward Euler", methods, error);
    c.icI = bd.paramDouble("InitialConditionForIntegrator", 0.0);
    c.icF = bd.paramDouble("InitialConditionForFilter", 0.0);
    c.filterActive = c.hasD && c.filtered && (c.D != 0.0 || c.icF != 0.0);
    c.diffActive = c.hasD && !c.filtered && c.D != 0.0;
    c.limit = checkboxParam(bd, "LimitOutput", false, error);
    if (c.limit) {
        c.upper = bd.paramDouble(nflow::kMax, std::numeric_limits<double>::infinity());
        c.lower = bd.paramDouble(nflow::kMin, -std::numeric_limits<double>::infinity());
        if (c.lower > c.upper && error.empty()) {
            error = "LowerSaturationLimit is above UpperSaturationLimit";
        }
    }
    const std::string aw = choiceParam(
        bd, "AntiWindupMode", "none", { "none", "back-calculation", "clamping" }, error);
    if (aw == "back-calculation") {
        c.aw = PidAntiWindup::BackCalculation;
    } else if (aw == "clamping") {
        c.aw = PidAntiWindup::Clamping;
    }
    c.Kb = bd.paramDouble("Kb", 1.0);
    if (!std::isfinite(c.Kb) && error.empty()) {
        error = "parameter 'Kb' must be finite";
    }
    c.scaled = !c.discrete && c.hasI && c.I != 0.0;
    c.scale = c.scaled ? c.I : 1.0;
    if (c.discrete) {
        const double ts = bd.paramDouble(nflow::kTs, -1.0);
        if (ts == -1.0) {
            c.period = dt;
        } else if (ts > 0.0 && std::isfinite(ts)) {
            c.period = ts;
        } else {
            c.period = dt;
            if (error.empty()) {
                error = "a discrete-time PID needs a positive finite SampleTime, or -1 to "
                        "inherit the base step";
            }
        }
        c.cI = methodCoefficient(intMethod, c.period);
        c.cF = methodCoefficient(filtMethod, c.period);
        if (c.limit && c.hasI && c.aw == PidAntiWindup::BackCalculation && 1.0 + c.cI * c.Kb <= 0.0
            && error.empty()) {
            error = "Kb makes the back-calculation loop of the integrator singular "
                    "(1 + Kb c <= 0)";
        }
    } else {
        // No solver: the base step, Backward Euler integrator, Forward Euler
        // filter (the behavior of the earlier versions).
        c.period = dt;
        c.cI = dt;
        c.cF = 0.0;
    }
    return c;
}
//=============================================================================
// One value per element (1 or the width), else `error`.
std::vector<double>
elementValues(
    const nflow::BlockDescriptor& bd, const char* key, double fallback, int w, std::string& error)
{
    std::vector<double> list = bd.paramList(key);
    if (list.empty()) {
        list.push_back(bd.paramDouble(key, fallback));
    }
    if (list.size() != 1 && (int)list.size() != w) {
        if (error.empty()) {
            error = std::string(key) + " has " + std::to_string(list.size())
                + " values; expected 1 or the signal width " + std::to_string(w);
        }
        return std::vector<double>(w, fallback);
    }
    std::vector<double> out(w);
    for (int i = 0; i < w; ++i) {
        out[i] = list.size() == 1 ? list[0] : list[i];
    }
    return out;
}
//=============================================================================
double
saturate(const PidConfig& c, double y)
{
    if (!c.limit) {
        return y;
    }
    if (y > c.upper) {
        return c.upper;
    }
    if (y < c.lower) {
        return c.lower;
    }
    return y;
}
//=============================================================================
struct PidStep
{
    double y = 0.0; // the output (saturated when LimitOutput)
    double yRaw = 0.0; // before the saturation
    double v = 0.0; // integrator state increment rate (state units)
    double d = 0.0; // derivative term
    double ein = 0.0; // input of the integral and derivative paths
    double nextI = 0.0;
    double nextF = 0.0;
};
//=============================================================================
// The discrete form at a hit (see the header): period ts, method coefficients
// cI and cF, integrator state z (x_I / scale), filter state xF, previous
// derivative input prev.
PidStep
discreteStep(
    const PidConfig& c, double ts, double cI, double cF, double z, double xF, double prev, double e)
{
    PidStep s;
    const double pe = c.hasP ? c.P * e : 0.0;
    s.ein = (c.ideal && c.hasP) ? c.P * e : e;
    if (c.filterActive) {
        s.d = c.N * (c.D * s.ein - xF) / (1.0 + c.N * cF);
    } else if (c.diffActive) {
        s.d = c.D * ((s.ein - prev) / std::max(ts, 1e-6));
    }
    const double ii = c.hasI ? c.I * s.ein : 0.0;
    s.v = c.scaled ? s.ein : ii;
    double iout = 0.0;
    if (c.hasI) {
        iout = c.scaled ? c.scale * (z + cI * s.v) : z + cI * s.v;
    }
    s.yRaw = pe + iout + s.d;
    s.y = saturate(c, s.yRaw);
    if (c.limit && c.hasI && s.y != s.yRaw) {
        if (c.aw == PidAntiWindup::Clamping) {
            if ((s.yRaw - s.y) * ii > 0.0) {
                s.v = 0.0;
                iout = c.scaled ? c.scale * z : z;
                s.yRaw = pe + iout + s.d;
                s.y = saturate(c, s.yRaw);
            }
        } else if (c.aw == PidAntiWindup::BackCalculation) {
            if (cI != 0.0) {
                // y = y0 + cI Kb (ysat - y) on the saturated side, y0 the output
                // without the correction: y keeps the side of y0.
                s.yRaw = (s.yRaw + cI * c.Kb * s.y) / (1.0 + cI * c.Kb);
            }
            s.v = c.scaled ? s.ein + c.Kb * (s.y - s.yRaw) / c.scale : ii + c.Kb * (s.y - s.yRaw);
        }
    }
    s.nextI = c.hasI ? z + ts * s.v : z;
    s.nextF = c.filterActive ? xF + ts * s.d : xF;
    return s;
}
//=============================================================================
// Under a solver: the output and the derivatives from the states.
PidStep
continuousStep(const PidConfig& c, double dt, double z, double xF, double prev, double e)
{
    PidStep s;
    const double pe = c.hasP ? c.P * e : 0.0;
    s.ein = (c.ideal && c.hasP) ? c.P * e : e;
    if (c.filterActive) {
        s.d = c.N * (c.D * s.ein - xF);
    } else if (c.diffActive) {
        s.d = c.D * ((s.ein - prev) / std::max(dt, 1e-6));
    }
    const double ii = c.hasI ? c.I * s.ein : 0.0;
    s.yRaw = pe + (c.hasI ? (c.scaled ? c.scale * z : z) : 0.0) + s.d;
    s.y = saturate(c, s.yRaw);
    s.v = c.scaled ? s.ein : ii;
    if (c.limit && c.hasI && s.y != s.yRaw) {
        if (c.aw == PidAntiWindup::Clamping && (s.yRaw - s.y) * ii > 0.0) {
            s.v = 0.0;
        } else if (c.aw == PidAntiWindup::BackCalculation) {
            s.v = c.scaled ? s.ein + c.Kb * (s.y - s.yRaw) / c.scale : ii + c.Kb * (s.y - s.yRaw);
        }
    }
    if (!c.hasI) {
        s.v = 0.0;
    }
    return s;
}
//=============================================================================
// Per-element memory (BlockState):
//   vec       x_I / scale (w values), then x_F (w values) when the filter is active:
//             the layout of the continuous states under a solver
//   vec2      previous derivative input (unfiltered derivative)
//   outLatch  held output (discrete-time)
//=============================================================================
double
initialPrev(const PidConfig& c, double ts, double icF)
{
    return (c.diffActive && c.D != 0.0) ? icF * ts / c.D : 0.0;
}
//=============================================================================
} // namespace
//=============================================================================
int
Nelson::NFlow::pidContinuousStateCount(const Block& b, const ValMap& vars)
{
    const int w = std::max(1, b.outWidth(0));
    nflow::BlockDescriptor bd(b, vars);
    std::string error;
    const PidConfig c = readPidConfig(bd, 0.0, error);
    if (c.discrete) {
        return 0;
    }
    return c.filterActive ? 2 * w : w;
}
//=============================================================================
bool
Nelson::NFlow::handlePid(SimCtx& ctx, const Block& b, Phase phase)
{
    auto& st = getState(ctx, b.nid);
    const int w = std::max(1, outputWidth(ctx, b.nid, 0));
    nflow::BlockDescriptor bd(b, ctx.variables);
    std::string error;
    const PidConfig c = readPidConfig(bd, ctx.dt, error);
    const std::vector<double> icI
        = elementValues(bd, "InitialConditionForIntegrator", 0.0, w, error);
    const std::vector<double> icF = elementValues(bd, "InitialConditionForFilter", 0.0, w, error);
    if (phase == Phase::INIT) {
        if (!error.empty()) {
            failBlock(ctx, b, "invalid_parameter", error);
            return false;
        }
        st.vec.assign(c.filterActive ? 2 * w : w, 0.0);
        st.vec2.assign(w, 0.0);
        st.outLatch.assign(w, 0.0);
        for (int i = 0; i < w; ++i) {
            st.vec[i] = c.hasI ? icI[i] / c.scale : 0.0;
            if (c.filterActive) {
                st.vec[w + i] = icF[i];
            }
            st.vec2[i] = initialPrev(c, c.period, icF[i]);
        }
        st.dTs = c.period;
        st.dNextTime = ctx.tStart;
        return false;
    }
    if (!error.empty() || (int)st.vec2.size() != w) {
        return false;
    }
    auto xFOf = [&](const double* xs, int i) {
        return !c.filterActive ? 0.0 : (xs ? xs[w + i] : st.vec[w + i]);
    };
    SigView u = getInputSig(ctx, b.nid, 0);
    if (c.discrete) {
        const bool hit = (ctx.t + 1e-6 >= st.dNextTime);
        if (phase == Phase::OUTPUT || phase == Phase::ALGEBRAIC) {
            double* y = outputSlice(ctx, b.nid, 0);
            for (int i = 0; i < w; ++i) {
                y[i] = hit ? discreteStep(c, c.period, c.cI, c.cF, st.vec[i], xFOf(nullptr, i),
                                 st.vec2[i], sigAt(u, i))
                                 .y
                           : st.outLatch[i];
            }
            return false;
        }
        if (phase == Phase::UPDATE && hit) {
            for (int i = 0; i < w; ++i) {
                const PidStep s = discreteStep(
                    c, c.period, c.cI, c.cF, st.vec[i], xFOf(nullptr, i), st.vec2[i], sigAt(u, i));
                st.vec[i] = s.nextI;
                if (c.filterActive) {
                    st.vec[w + i] = s.nextF;
                }
                st.vec2[i] = s.ein;
                st.outLatch[i] = s.y;
            }
            st.dNextTime = ctx.t + c.period;
        }
        return false;
    }
    // Continuous-time. Under a solver the states are in the global vector and
    // UPDATE only latches the previous input of the unfiltered derivative;
    // without one the block takes the discrete form at the base step.
    double* xs = blockX(ctx, b.nid);
    if (phase == Phase::ALGEBRAIC) {
        double* y = outputSlice(ctx, b.nid, 0);
        for (int i = 0; i < w; ++i) {
            const double e = sigAt(u, i);
            y[i] = xs
                ? continuousStep(c, ctx.dt, xs[i], xFOf(xs, i), st.vec2[i], e).y
                : discreteStep(c, ctx.dt, ctx.dt, 0.0, st.vec[i], xFOf(nullptr, i), st.vec2[i], e)
                      .y;
        }
        return false;
    }
    if (phase == Phase::UPDATE) {
        for (int i = 0; i < w; ++i) {
            const double e = sigAt(u, i);
            if (xs) {
                st.vec2[i] = (c.ideal && c.hasP) ? c.P * e : e;
                continue;
            }
            const PidStep s
                = discreteStep(c, ctx.dt, ctx.dt, 0.0, st.vec[i], xFOf(nullptr, i), st.vec2[i], e);
            st.vec[i] = s.nextI;
            if (c.filterActive) {
                st.vec[w + i] = s.nextF;
            }
            st.vec2[i] = s.ein;
        }
        return false;
    }
    if (phase == Phase::DERIVATIVE) {
        double* xdot = blockXdot(ctx, b.nid);
        if (xdot == nullptr || xs == nullptr) {
            return false;
        }
        for (int i = 0; i < w; ++i) {
            const PidStep s
                = continuousStep(c, ctx.dt, xs[i], xFOf(xs, i), st.vec2[i], sigAt(u, i));
            xdot[i] = s.v;
            if (c.filterActive) {
                xdot[w + i] = s.d;
            }
        }
        return false;
    }
    return false;
}
//=============================================================================
// Code generation (scalar), C and Rust alike: the discrete form gated on the
// sample hits (discrete-time), the discrete form at every step (continuous-time,
// Euler emission), or the states of the RK4 / Dormand-Prince right-hand side.
//=============================================================================
namespace {
//=============================================================================
struct PidEmit
{
    bool rust = false;
    std::function<std::string(double)> fmt;
    std::function<void(const std::string&)> line;
    std::string
    decl(const std::string& name, bool mut) const
    {
        return rust ? std::string("let ") + (mut ? "mut " : "") + name + ": f64 = "
                    : std::string(mut ? "double " : "const double ") + name + " = ";
    }
    std::string
    ifOpen(const std::string& cond) const
    {
        return rust ? "if " + cond + " {" : "if (" + cond + ") {";
    }
    // nf_ys = y clamped to the limits (the configuration has LimitOutput).
    void
    saturate(const PidConfig& c, const std::string& target, const std::string& y, bool declare,
        bool mut) const
    {
        line((declare ? decl(target, mut) : target + " = ") + y + ";");
        std::string branch;
        if (std::isfinite(c.upper)) {
            branch = ifOpen(y + " > " + fmt(c.upper)) + " " + target + " = " + fmt(c.upper) + "; }";
        }
        if (std::isfinite(c.lower)) {
            const std::string low
                = ifOpen(y + " < " + fmt(c.lower)) + " " + target + " = " + fmt(c.lower) + "; }";
            branch = branch.empty() ? low : branch + " else " + low;
        }
        if (!branch.empty()) {
            line(branch);
        }
    }
};
//=============================================================================
// Emits the evaluation of one step, declaring nf_e, nf_d, nf_pe, nf_y (raw)
// and nf_ys (the output), plus nf_ein when a path reads it and nf_v (the rate
// of the integrator state) when needV. continuous: the solver form (states, no
// method coefficient), where the anti-windup acts on nf_v only. xi (the
// integrator state, x_I / scale) / xf / pe: the state expressions. Same
// operations, in the same order, as discreteStep / continuousStep.
void
emitPidEval(const PidEmit& em, const PidConfig& c, bool continuous, bool needV, double ts,
    double cI, double cF, const std::string& e, const std::string& xi, const std::string& xf,
    const std::string& pe)
{
    const bool useV = c.hasI && needV;
    const bool aw = useV && c.limit && c.aw != PidAntiWindup::None;
    const bool clampAw = aw && c.aw == PidAntiWindup::Clamping;
    const bool solveAw = aw && c.aw == PidAntiWindup::BackCalculation && !continuous && cI != 0.0;
    em.line(em.decl("nf_e", false) + e + ";");
    if (useV || c.filterActive || c.diffActive) {
        const bool times = c.ideal && c.hasP;
        em.line(em.decl("nf_ein", false) + (times ? em.fmt(c.P) + " * nf_e" : "nf_e") + ";");
    }
    std::string d = em.fmt(0.0);
    if (c.filterActive) {
        d = em.fmt(c.N) + " * (" + em.fmt(c.D) + " * nf_ein - " + xf + ")";
        if (!continuous) {
            d += " / " + em.fmt(1.0 + c.N * cF);
        }
    } else if (c.diffActive) {
        d = em.fmt(c.D) + " * ((nf_ein - " + pe + ") / " + em.fmt(std::max(ts, 1e-6)) + ")";
    }
    em.line(em.decl("nf_d", false) + d + ";");
    em.line(em.decl("nf_pe", false) + (c.hasP ? em.fmt(c.P) + " * nf_e" : em.fmt(0.0)) + ";");
    const std::string k = em.fmt(c.scale);
    std::string iout = em.fmt(0.0);
    if (useV) {
        if (!c.scaled || clampAw) {
            em.line(em.decl("nf_ii", false) + em.fmt(c.I) + " * nf_ein;");
        }
        em.line(em.decl("nf_v", aw) + (c.scaled ? "nf_ein;" : "nf_ii;"));
        if (continuous || cI == 0.0) {
            iout = c.scaled ? k + " * " + xi : xi;
        } else {
            const std::string sum = xi + " + " + em.fmt(cI) + " * nf_v";
            iout = c.scaled ? k + " * (" + sum + ")" : sum;
        }
    } else if (c.hasI) {
        iout = c.scaled ? k + " * " + xi : xi;
    }
    em.line(em.decl("nf_iout", clampAw && !continuous) + iout + ";");
    em.line(em.decl("nf_y", (clampAw && !continuous) || solveAw) + "nf_pe + nf_iout + nf_d;");
    if (!c.limit) {
        em.line(em.decl("nf_ys", false) + "nf_y;");
        return;
    }
    const bool finite = std::isfinite(c.upper) || std::isfinite(c.lower);
    em.saturate(c, "nf_ys", "nf_y", true, finite || (clampAw && !continuous));
    if (!aw) {
        return;
    }
    em.line(em.ifOpen("nf_ys != nf_y"));
    if (clampAw) {
        em.line(em.ifOpen("(nf_y - nf_ys) * nf_ii > 0.0"));
        em.line("nf_v = 0.0;");
        if (!continuous) {
            em.line("nf_iout = " + (c.scaled ? k + " * " + xi : xi) + ";");
            em.line("nf_y = nf_pe + nf_iout + nf_d;");
            em.saturate(c, "nf_ys", "nf_y", false, false);
        }
        em.line("}");
    } else if (solveAw) {
        em.line(
            "nf_y = (nf_y + " + em.fmt(cI * c.Kb) + " * nf_ys) / " + em.fmt(1.0 + cI * c.Kb) + ";");
    }
    if (c.aw == PidAntiWindup::BackCalculation) {
        const std::string corr = em.fmt(c.Kb) + " * (nf_ys - nf_y)";
        em.line("nf_v = " + (c.scaled ? "nf_ein + " + corr + " / " + k : "nf_ii + " + corr) + ";");
    }
    em.line("}");
}
//=============================================================================
// The output read from the states only (input 0), for a block that breaks a
// loop: exact when the block has no feedthrough.
std::string
pidStateOutput(
    const PidEmit& em, const PidConfig& c, double cF, const std::string& xi, const std::string& xf)
{
    std::string y = c.hasI ? (c.scaled ? em.fmt(c.scale) + " * " + xi : xi) : em.fmt(0.0);
    if (c.filterActive) {
        y += " + " + em.fmt(c.N) + " * (0.0 - " + xf + ") / " + em.fmt(1.0 + c.N * cF);
    }
    if (!c.limit) {
        return y;
    }
    std::string r = "(" + y + ")";
    if (std::isfinite(c.upper)) {
        r = em.rust ? "libm::fmin(" + r + ", " + em.fmt(c.upper) + ")"
                    : "fmin(" + r + ", " + em.fmt(c.upper) + ")";
    }
    if (std::isfinite(c.lower)) {
        r = em.rust ? "libm::fmax(" + r + ", " + em.fmt(c.lower) + ")"
                    : "fmax(" + r + ", " + em.fmt(c.lower) + ")";
    }
    return r;
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
pidTemplate(bool rust)
{
    using namespace Nelson::NFlow;
    BlockCodegenTemplate t;
    const std::string s = rust ? "s." : "s->";
    auto config
        = [](const nflow::json& block, const nflow::VarMap& vars, double dt, std::string& err) {
              nflow::BlockDescriptor bd(block, vars);
              return readPidConfig(bd, dt, err);
          };
    t.emitState = [config](const BlockCodegenStateArgs& a) {
        std::string error;
        const PidConfig c = config(*a.block, *a.variables, a.dt, error);
        a.addState("pid_xi_" + a.id, a.fmt(c.hasI ? c.icI / c.scale : 0.0), "");
        a.addState("pid_xf_" + a.id, a.fmt(c.filterActive ? c.icF : 0.0), "");
        a.addState("pid_pe_" + a.id, a.fmt(initialPrev(c, c.period, c.icF)), "");
        if (c.discrete) {
            a.addState("pid_y_" + a.id, a.fmt(0.0), "");
            a.addState("pid_next_" + a.id, a.fmt(0.0), "");
        }
    };
    t.emitOutput = [s, rust, config](const BlockCodegenArgs& a) {
        std::string error;
        const PidConfig c = config(*a.block, *a.variables, a.dt, error);
        PidEmit em { rust, a.fmt, a.line };
        const std::string xi = s + "pid_xi_" + a.id;
        const std::string xf = s + "pid_xf_" + a.id;
        if (!c.discrete) {
            a.line("out_" + a.id + " = " + pidStateOutput(em, c, 0.0, xi, xf) + ";");
            return;
        }
        const std::string atHit = pidStateOutput(em, c, c.cF, xi, xf);
        const std::string hit = "t + 1e-6 >= " + s + "pid_next_" + a.id;
        a.line("out_" + a.id + " = "
            + (rust ? "if " + hit + " { " + atHit + " } else { " + s + "pid_y_" + a.id + " }"
                    : "(" + hit + ") ? " + atHit + " : " + s + "pid_y_" + a.id)
            + ";");
    };
    t.emitStep = [s, rust, config](const BlockCodegenArgs& a) {
        std::string error;
        const PidConfig c = config(*a.block, *a.variables, a.dt, error);
        if (!error.empty()) {
            codegenError(a, rust, error);
            return;
        }
        PidEmit em { rust, a.fmt, a.line };
        const std::string id = a.id;
        const std::string xi = s + "pid_xi_" + id;
        const std::string xf = s + "pid_xf_" + id;
        const std::string pe = s + "pid_pe_" + id;
        const double ts = c.discrete ? c.period : a.dt;
        const double cI = c.discrete ? c.cI : a.dt;
        const double cF = c.discrete ? c.cF : 0.0;
        a.line("{");
        if (c.discrete) {
            a.line(em.ifOpen("t + 1e-6 >= " + s + "pid_next_" + id));
        }
        emitPidEval(em, c, false, c.hasI, ts, cI, cF, a.in[0], xi, xf, pe);
        if (c.hasI) {
            a.line(xi + " = " + xi + " + " + a.fmt(ts) + " * nf_v;");
        }
        if (c.filterActive) {
            a.line(xf + " = " + xf + " + " + a.fmt(ts) + " * nf_d;");
        }
        if (c.diffActive) {
            a.line(pe + " = nf_ein;");
        }
        if (c.discrete) {
            a.line(s + "pid_y_" + id + " = nf_ys;");
            a.line(s + "pid_next_" + id + " = t + " + a.fmt(c.period) + ";");
            a.line("}");
            a.line("out_" + id + " = " + s + "pid_y_" + id + ";");
        } else {
            a.line("out_" + id + " = nf_ys;");
        }
        a.line("}");
    };
    // The RK4 / Dormand-Prince right-hand side: x_I, then x_F when the filter
    // is active. A discrete-time PID and an unfiltered derivative (no
    // continuous form) take the Euler emission.
    t.continuousWidth = [config](const BlockCodegenArgs& a) -> int {
        std::string error;
        const PidConfig c = config(*a.block, *a.variables, a.dt, error);
        // A sampled PID or an unfiltered derivative keeps a per-step state
        // (held output, previous input): no continuous form, so the model
        // falls back to the Euler emission.
        if (c.discrete || c.diffActive || !error.empty()) {
            return -1;
        }
        return c.filterActive ? 2 : 1;
    };
    t.emitRk4 = [s, rust, config](const BlockCodegenArgs& a) {
        std::string error;
        const PidConfig c = config(*a.block, *a.variables, a.dt, error);
        PidEmit em { rust, a.fmt, a.line };
        const std::string xi = s + "pid_xi_" + a.id;
        const std::string xf = s + "pid_xf_" + a.id;
        const std::string off = std::to_string(a.stateOffset);
        const std::string off1 = std::to_string(a.stateOffset + 1);
        const std::string u = a.in.empty() ? a.fmt(0.0) : a.in[0];
        switch (a.rk4Op) {
        case Rk4Gather:
            a.line(a.rk4Arr + "[" + off + "] = " + xi + ";");
            if (c.filterActive) {
                a.line(a.rk4Arr + "[" + off1 + "] = " + xf + ";");
            }
            break;
        case Rk4Scatter:
            a.line(xi + " = " + a.rk4Arr + "[" + off + "];");
            if (c.filterActive) {
                a.line(xf + " = " + a.rk4Arr + "[" + off1 + "];");
            }
            break;
        case Rk4Output:
            a.line("{");
            emitPidEval(em, c, true, false, a.dt, 0.0, 0.0, u, xi, xf, em.fmt(0.0));
            a.line("out_" + a.id + " = nf_ys;");
            a.line("}");
            break;
        case Rk4Deriv:
            a.line("{");
            emitPidEval(em, c, true, c.hasI, a.dt, 0.0, 0.0, u, xi, xf, em.fmt(0.0));
            a.line(a.rk4Arr + "[" + off + "] = " + (c.hasI ? "nf_v" : a.fmt(0.0)) + ";");
            if (c.filterActive) {
                a.line(a.rk4Arr + "[" + off1 + "] = nf_d;");
            }
            a.line("}");
            break;
        default:
            break;
        }
    };
    return t;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCPid()
{
    return pidTemplate(false);
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustPid()
{
    return pidTemplate(true);
}
//=============================================================================
