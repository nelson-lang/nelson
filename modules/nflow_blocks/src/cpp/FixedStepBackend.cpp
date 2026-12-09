//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SolverBackend.hpp"
#include "ImplicitSupport.hpp"
#include "StiffBackends.hpp"
#include <cmath>
#include <vector>
#include <algorithm>
#include <mutex>
#include <unordered_map>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace {
        // Butcher tableau of an explicit Runge-Kutta method (a is the strictly
        // lower-triangular stage matrix, row-major, stages x stages).
        struct ExplicitTableau
        {
            int stages;
            const double* c;
            const double* a;
            const double* b;
        };
        //=============================================================================
        // ode2: Heun's method (explicit trapezoidal rule), order 2.
        const double kHeunC[] = { 0.0, 1.0 };
        const double kHeunA[] = { 0.0, 0.0, 1.0, 0.0 };
        const double kHeunB[] = { 0.5, 0.5 };
        // ode3: Bogacki-Shampine, order 3 (the 3rd-order solution of the 3(2) pair).
        const double kBs3C[] = { 0.0, 0.5, 0.75 };
        const double kBs3A[] = { 0.0, 0.0, 0.0, 0.5, 0.0, 0.0, 0.0, 0.75, 0.0 };
        const double kBs3B[] = { 2.0 / 9.0, 1.0 / 3.0, 4.0 / 9.0 };
        // ode5: Dormand-Prince, order 5 (the 5th-order solution of the 5(4) pair).
        const double kDp5C[] = { 0.0, 0.2, 0.3, 0.8, 8.0 / 9.0, 1.0 };
        const double kDp5A[] = {
            0.0, 0.0, 0.0, 0.0, 0.0,
            0.0, //
            0.2, 0.0, 0.0, 0.0, 0.0,
            0.0, //
            3.0 / 40, 9.0 / 40, 0.0, 0.0, 0.0,
            0.0, //
            44.0 / 45, -56.0 / 15, 32.0 / 9, 0.0, 0.0,
            0.0, //
            19372.0 / 6561, -25360.0 / 2187, 64448.0 / 6561, -212.0 / 729, 0.0,
            0.0, //
            9017.0 / 3168, -355.0 / 33, 46732.0 / 5247, 49.0 / 176, -5103.0 / 18656,
            0.0, //
        };
        const double kDp5B[]
            = { 35.0 / 384, 0.0, 500.0 / 1113, 125.0 / 192, -2187.0 / 6784, 11.0 / 84 };
        //=============================================================================
        // ode8: Dormand-Prince RK8(7)13M, order 8 (the 8th-order solution of the
        // 8(7) pair), rational coefficients of P. J. Prince and J. R. Dormand,
        // "High order embedded Runge-Kutta formulae", Journal of Computational and
        // Applied Mathematics 7(1), 1981, table 2.
        const double kDp8C[] = { 0.0, 1.0 / 18, 1.0 / 12, 1.0 / 8, 5.0 / 16, 3.0 / 8, 59.0 / 400,
            93.0 / 200, 5490023248.0 / 9719169821, 13.0 / 20, 1201146811.0 / 1299019798, 1.0, 1.0 };
        const double kDp8B[] = { 14005451.0 / 335480064, 0.0, 0.0, 0.0, 0.0,
            -59238493.0 / 1068277825, 181606767.0 / 758867731, 561292985.0 / 797845732,
            -1041891430.0 / 1371343529, 760417239.0 / 1151165299, 118820643.0 / 751138087,
            -528747749.0 / 2220607170, 1.0 / 4 };
        // Lower-triangular stage matrix, row-major 13 x 13 (row i holds a(i, 0..i-1)).
        const double*
        dp8StageMatrix()
        {
            static const std::vector<double> a = [] {
                const int s = 13;
                std::vector<double> m(static_cast<size_t>(s * s), 0.0);
                const std::vector<std::vector<double>> rows = {
                    {},
                    { 1.0 / 18 },
                    { 1.0 / 48, 1.0 / 16 },
                    { 1.0 / 32, 0.0, 3.0 / 32 },
                    { 5.0 / 16, 0.0, -75.0 / 64, 75.0 / 64 },
                    { 3.0 / 80, 0.0, 0.0, 3.0 / 16, 3.0 / 20 },
                    { 29443841.0 / 614563906, 0.0, 0.0, 77736538.0 / 692538347,
                        -28693883.0 / 1125000000, 23124283.0 / 1800000000 },
                    { 16016141.0 / 946692911, 0.0, 0.0, 61564180.0 / 158732637,
                        22789713.0 / 633445777, 545815736.0 / 2771057229,
                        -180193667.0 / 1043307555 },
                    { 39632708.0 / 573591083, 0.0, 0.0, -433636366.0 / 683701615,
                        -421739975.0 / 2616292301, 100302831.0 / 723423059, 790204164.0 / 839813087,
                        800635310.0 / 3783071287 },
                    { 246121993.0 / 1340847787, 0.0, 0.0, -37695042795.0 / 15268766246,
                        -309121744.0 / 1061227803, -12992083.0 / 490766935,
                        6005943493.0 / 2108947869, 393006217.0 / 1396673457,
                        123872331.0 / 1001029789 },
                    { -1028468189.0 / 846180014, 0.0, 0.0, 8478235783.0 / 508512852,
                        1311729495.0 / 1432422823, -10304129995.0 / 1701304382,
                        -48777925059.0 / 3047939560, 15336726248.0 / 1032824649,
                        -45442868181.0 / 3398467696, 3065993473.0 / 597172653 },
                    { 185892177.0 / 718116043, 0.0, 0.0, -3185094517.0 / 667107341,
                        -477755414.0 / 1098053517, -703635378.0 / 230739211,
                        5731566787.0 / 1027545527, 5232866602.0 / 850066563,
                        -4093664535.0 / 808688257, 3962137247.0 / 1805957418,
                        65686358.0 / 487910083 },
                    { 403863854.0 / 491063109, 0.0, 0.0, -5068492393.0 / 434740067,
                        -411421997.0 / 543043805, 652783627.0 / 914296604,
                        11173962825.0 / 925320556, -13158990841.0 / 6184727034,
                        3936647629.0 / 1978049680, -160528059.0 / 685178525,
                        248638103.0 / 1413531060, 0.0 },
                };
                for (int i = 0; i < s; ++i) {
                    for (size_t j = 0; j < rows[static_cast<size_t>(i)].size(); ++j) {
                        m[static_cast<size_t>(i * s) + j] = rows[static_cast<size_t>(i)][j];
                    }
                }
                return m;
            }();
            return a.data();
        }
        //=============================================================================
        // One explicit RK step of size h from (t, x): x is advanced in place.
        // rhsEvals, when given, counts the RHS evaluations.
        bool
        explicitRkStep(const OdeProblem& problem, const ExplicitTableau& tb, double t,
            std::vector<double>& x, double h, long* rhsEvals)
        {
            const int n = problem.nx;
            std::vector<std::vector<double>> k(
                static_cast<size_t>(tb.stages), std::vector<double>(n, 0.0));
            std::vector<double> tmp(n, 0.0);
            for (int st = 0; st < tb.stages; ++st) {
                for (int i = 0; i < n; ++i) {
                    double acc = 0.0;
                    for (int j = 0; j < st; ++j) {
                        acc += tb.a[st * tb.stages + j] * k[j][i];
                    }
                    tmp[i] = x[i] + h * acc;
                }
                if (rhsEvals) {
                    ++(*rhsEvals);
                }
                if (!problem.rhs(t + tb.c[st] * h, tmp.data(), k[st].data())) {
                    return false;
                }
            }
            for (int i = 0; i < n; ++i) {
                double acc = 0.0;
                for (int st = 0; st < tb.stages; ++st) {
                    acc += tb.b[st] * k[st][i];
                }
                x[i] += h * acc;
            }
            return true;
        }
        //=============================================================================
        // Native explicit fixed-step Runge-Kutta backend. Supports ode1 (forward
        // Euler), ode2 (Heun), ode3 (Bogacki-Shampine), ode4 (classical RK4) and
        // ode5 (Dormand-Prince) over the shared OdeProblem RHS, with sign-change
        // zero-crossing detection localised by bisection.
        class FixedStepBackend : public ISolverBackend
        {
        public:
            const char*
            name() const override
            {
                return opts_.name.c_str();
            }

            bool
            init(const OdeProblem& problem, const SolverOptions& opts, SimDiagnostic& diag) override
            {
                problem_ = problem;
                opts_ = opts;
                // "discrete" (and any other name) keeps forward Euler.
                order_ = 1;
                if (opts.name == "ode2") {
                    order_ = 2;
                } else if (opts.name == "ode3") {
                    order_ = 3;
                } else if (opts.name == "ode4") {
                    order_ = 4;
                } else if (opts.name == "ode5") {
                    order_ = 5;
                } else if (opts.name == "ode8") {
                    order_ = 8;
                }
                // ode1be: backward Euler (order 1, implicit), Newton on W = I - hJ.
                implicit_ = (opts.name == "ode1be");
                h_ = (opts.fixedStep > 0.0) ? opts.fixedStep : opts.maxStep;
                if (h_ <= 0.0) {
                    diag.code = "solver.no_step";
                    diag.message = "fixed-step solver requires a positive step size";
                    return false;
                }
                t_ = 0.0;
                x_ = problem.x0;
                x_.resize(problem_.nx, 0.0);
                stats_ = SolverStats {};
                stats_.solverName = opts.name;
                stats_.lastStepSize = h_;
                return true;
            }

            AdvanceResult
            advanceTo(double tStop, double* x) override
            {
                for (int i = 0; i < problem_.nx; ++i) {
                    x_[i] = x[i];
                }
                AdvanceResult res;

                std::vector<double> gPrev, gNew;
                const bool haveRoots = (problem_.ng > 0 && problem_.roots);
                if (haveRoots) {
                    gPrev.assign(problem_.ng, 0.0);
                    gNew.assign(problem_.ng, 0.0);
                    ++stats_.rootEvals;
                    problem_.roots(t_, x_.data(), gPrev.data());
                }

                const double eps = 1e-12;
                while (t_ < tStop - eps) {
                    const double h = std::min(h_, tStop - t_);
                    std::vector<double> xStart = x_;
                    newtonFailed_ = false;
                    if (!step(h)) {
                        res.status = AdvanceStatus::Failed;
                        res.t = t_;
                        if (newtonFailed_) {
                            res.diagnostic.code = "solver.newton_failure";
                            res.diagnostic.message = "the Newton iteration of the implicit"
                                                     " fixed-step solver '"
                                + opts_.name + "' did not converge; reduce the step size";
                        } else {
                            res.diagnostic.code = "solver.rhs_failure";
                            res.diagnostic.message = "RHS reported an unrecoverable failure";
                        }
                        res.diagnostic.time = t_;
                        writeOut(x);
                        return res;
                    }
                    const double tEnd = t_ + h;
                    ++stats_.steps;

                    if (haveRoots) {
                        ++stats_.rootEvals;
                        problem_.roots(tEnd, x_.data(), gNew.data());
                        int crossed = firstCrossing(gPrev, gNew);
                        if (crossed >= 0) {
                            const double tc = localizeRoot(xStart, t_, tEnd, crossed);
                            res.status = AdvanceStatus::RootFound;
                            res.t = tc;
                            res.rootsFound.push_back(crossed);
                            t_ = tc;
                            stats_.tFinal = t_;
                            writeOut(x);
                            return res;
                        }
                        gPrev = gNew;
                    }
                    t_ = tEnd;
                }

                res.status = AdvanceStatus::ReachedStop;
                res.t = t_;
                stats_.tFinal = t_;
                writeOut(x);
                return res;
            }

            bool
            reinit(double t, const double* x, SimDiagnostic&) override
            {
                t_ = t;
                for (int i = 0; i < problem_.nx; ++i) {
                    x_[i] = x[i];
                }
                return true;
            }

            SolverStats
            stats() const override
            {
                return stats_;
            }

        private:
            void
            writeOut(double* x)
            {
                for (int i = 0; i < problem_.nx; ++i) {
                    x[i] = x_[i];
                }
            }

            // Butcher tableau of the ode2 / ode3 / ode5 / ode8 steppers.
            ExplicitTableau
            tableau() const
            {
                if (order_ == 2) {
                    return { 2, kHeunC, kHeunA, kHeunB };
                }
                if (order_ == 3) {
                    return { 3, kBs3C, kBs3A, kBs3B };
                }
                if (order_ == 8) {
                    return { 13, kDp8C, dp8StageMatrix(), kDp8B };
                }
                return { 6, kDp5C, kDp5A, kDp5B };
            }

            // One backward-Euler step x(t+h) = x(t) + h f(t+h, x(t+h)) from (t, x),
            // solved by a simplified Newton iteration on W = I - hJ (J at the start
            // of the step, refreshed once at the current iterate when the iteration
            // stalls). x is advanced in place. `count` adds the work to the stats.
            bool
            backwardEulerStep(double t, std::vector<double>& x, double h, bool count)
            {
                const int n = problem_.nx;
                long scratch = 0;
                long* evals = count ? &stats_.rhsEvals : &scratch;
                std::vector<double> f(n, 0.0), J, W, g(n, 0.0);
                ++(*evals);
                if (!problem_.rhs(t, x.data(), f.data())) {
                    return false;
                }
                // Constant predictor y = x: an explicit predictor overshoots on a
                // stiff component (it is what the implicit step must avoid).
                std::vector<double> y = x;
                implicit::DenseLU lu;
                auto refresh = [&](double tj, const std::vector<double>& xj,
                                   const std::vector<double>& fj) -> bool {
                    if (count) {
                        ++stats_.jacEvals;
                    }
                    if (!implicit::evalJacobian(
                            problem_, tj, xj.data(), fj.data(), 1e-6, J, evals)) {
                        return false;
                    }
                    implicit::iterationMatrix(J, n, h, W);
                    return lu.factor(W, n);
                };
                if (!refresh(t, x, f)) {
                    newtonFailed_ = true;
                    return false;
                }
                const std::vector<double> noAbsTol;
                int refreshes = 0;
                double prevNorm = 0.0;
                for (int iter = 0; iter < 20; ++iter) {
                    ++(*evals);
                    if (!problem_.rhs(t + h, y.data(), f.data())) {
                        return false;
                    }
                    for (int i = 0; i < n; ++i) {
                        g[i] = -(y[i] - x[i] - h * f[i]);
                    }
                    lu.solve(g.data());
                    for (int i = 0; i < n; ++i) {
                        y[i] += g[i];
                    }
                    const double dxNorm
                        = implicit::maxScaledNorm(n, g.data(), y.data(), 1e-10, noAbsTol, 1e-12);
                    if (dxNorm <= 1.0) {
                        x = y;
                        return true;
                    }
                    if (iter > 0 && prevNorm > 0.0) {
                        // Linear convergence at `rate`: the remaining error is about
                        // dxNorm * rate / (1 - rate).
                        const double rate = dxNorm / prevNorm;
                        if (rate < 0.9 && dxNorm * rate / (1.0 - rate) <= 1.0) {
                            x = y;
                            return true;
                        }
                        if (rate > 0.5 && refreshes < 4) {
                            // Slow: Jacobian at the current iterate.
                            ++(*evals);
                            if (!problem_.rhs(t + h, y.data(), f.data()) || !refresh(t + h, y, f)) {
                                break;
                            }
                            ++refreshes;
                        }
                    }
                    prevNorm = dxNorm;
                }
                if (count) {
                    ++stats_.convFails;
                }
                newtonFailed_ = true;
                return false;
            }

            // Advance x_ by one step of size h from t_ (does not modify t_).
            // ode1 and ode4 keep their dedicated code (bit-identical results).
            bool
            step(double h)
            {
                if (implicit_) {
                    return backwardEulerStep(t_, x_, h, true);
                }
                if (order_ != 1 && order_ != 4) {
                    return explicitRkStep(problem_, tableau(), t_, x_, h, &stats_.rhsEvals);
                }
                const int n = problem_.nx;
                std::vector<double> k1(n, 0.0);
                ++stats_.rhsEvals;
                if (!problem_.rhs(t_, x_.data(), k1.data())) {
                    return false;
                }
                if (order_ == 1) {
                    for (int i = 0; i < n; ++i) {
                        x_[i] += h * k1[i];
                    }
                    return true;
                }
                std::vector<double> tmp(n, 0.0), k2(n, 0.0), k3(n, 0.0), k4(n, 0.0);
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + 0.5 * h * k1[i];
                }
                ++stats_.rhsEvals;
                if (!problem_.rhs(t_ + 0.5 * h, tmp.data(), k2.data())) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + 0.5 * h * k2[i];
                }
                ++stats_.rhsEvals;
                if (!problem_.rhs(t_ + 0.5 * h, tmp.data(), k3.data())) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + h * k3[i];
                }
                ++stats_.rhsEvals;
                if (!problem_.rhs(t_ + h, tmp.data(), k4.data())) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    x_[i] += (h / 6.0) * (k1[i] + 2.0 * k2[i] + 2.0 * k3[i] + k4[i]);
                }
                return true;
            }

            // Index of the first surface whose sign changes (honouring
            // rootDirection), or -1.
            int
            firstCrossing(const std::vector<double>& gPrev, const std::vector<double>& gNew) const
            {
                for (int i = 0; i < problem_.ng; ++i) {
                    if (gPrev[i] == 0.0 || gNew[i] == 0.0) {
                        // Treat an exact zero at the new point as a crossing.
                        if (gNew[i] == 0.0 && gPrev[i] != 0.0) {
                            return i;
                        }
                        continue;
                    }
                    if (gPrev[i] * gNew[i] < 0.0) {
                        const int dir = (gNew[i] > gPrev[i]) ? 1 : -1;
                        const int want = (i < (int)problem_.rootDirection.size())
                            ? problem_.rootDirection[i]
                            : 0;
                        if (want == 0 || want == dir) {
                            return i;
                        }
                    }
                }
                return -1;
            }

            // Bisection on the crossing surface within [tA, tB], integrating a
            // trial step from xStart (state at tA) to the mid time.
            double
            localizeRoot(const std::vector<double>& xStart, double tA, double tB, int surface)
            {
                std::vector<double> g(problem_.ng, 0.0);
                problem_.roots(tA, xStart.data(), g.data());
                const double gA = g[surface];
                double lo = tA, hi = tB;
                std::vector<double> xMid;
                for (int iter = 0; iter < 60 && (hi - lo) > 1e-12; ++iter) {
                    const double mid = 0.5 * (lo + hi);
                    xMid = xStart;
                    integrateFixedTo(xMid, tA, mid);
                    problem_.roots(mid, xMid.data(), g.data());
                    const double gm = g[surface];
                    if ((gA <= 0.0 && gm <= 0.0) || (gA > 0.0 && gm > 0.0)) {
                        lo = mid;
                    } else {
                        hi = mid;
                    }
                    // Leave x_ at the located crossing state.
                    x_ = xMid;
                }
                return 0.5 * (lo + hi);
            }

            // Integrate a copy of the state from tFrom to tTo using the base
            // order and one sub-step (used only inside root localisation).
            void
            integrateFixedTo(std::vector<double>& x, double tFrom, double tTo)
            {
                const int n = problem_.nx;
                const double h = tTo - tFrom;
                if (h <= 0.0) {
                    return;
                }
                if (implicit_) {
                    std::vector<double> xTrial = x;
                    if (backwardEulerStep(tFrom, xTrial, h, false)) {
                        x = xTrial;
                    }
                    newtonFailed_ = false;
                    return;
                }
                if (order_ != 1 && order_ != 4) {
                    explicitRkStep(problem_, tableau(), tFrom, x, h, nullptr);
                    return;
                }
                std::vector<double> k1(n, 0.0);
                problem_.rhs(tFrom, x.data(), k1.data());
                if (order_ == 1) {
                    for (int i = 0; i < n; ++i) {
                        x[i] += h * k1[i];
                    }
                    return;
                }
                std::vector<double> tmp(n, 0.0), k2(n, 0.0), k3(n, 0.0), k4(n, 0.0);
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x[i] + 0.5 * h * k1[i];
                }
                problem_.rhs(tFrom + 0.5 * h, tmp.data(), k2.data());
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x[i] + 0.5 * h * k2[i];
                }
                problem_.rhs(tFrom + 0.5 * h, tmp.data(), k3.data());
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x[i] + h * k3[i];
                }
                problem_.rhs(tTo, tmp.data(), k4.data());
                for (int i = 0; i < n; ++i) {
                    x[i] += (h / 6.0) * (k1[i] + 2.0 * k2[i] + 2.0 * k3[i] + k4[i]);
                }
            }

            OdeProblem problem_;
            SolverOptions opts_;
            SolverStats stats_;
            std::vector<double> x_;
            double t_ = 0.0;
            double h_ = 0.0;
            int order_ = 1;
            bool implicit_ = false;
            bool newtonFailed_ = false;
        };
        //=============================================================================
        // Native explicit adaptive backend over the shared OdeProblem RHS:
        // Dormand-Prince 5(4) ("ode45") or Bogacki-Shampine 3(2) ("ode23"). The
        // embedded lower-order error estimate drives step-size control (no PI
        // controller); each communication step lands exactly on tStop.
        // Zero-crossings are localised by bisection with a fixed-RK4 trial
        // integration, as in the fixed-step backend.
        class DormandPrinceBackend : public ISolverBackend
        {
        public:
            explicit DormandPrinceBackend(bool bogackiShampine = false)
                : bs23_(bogackiShampine)
                // The step-size exponent is -1/(q+1), q the order of the error
                // estimate (4 for ode45, 2 for ode23).
                , errExponent_(bogackiShampine ? -1.0 / 3.0 : -0.2)
            {
            }
            const char*
            name() const override
            {
                return bs23_ ? "ode23" : "ode45";
            }
            bool
            init(const OdeProblem& problem, const SolverOptions& opts, SimDiagnostic& diag) override
            {
                (void)diag;
                problem_ = problem;
                opts_ = opts;
                t_ = 0.0;
                x_ = problem.x0;
                x_.resize(problem_.nx, 0.0);
                rtol_ = (opts.relTol > 0.0) ? opts.relTol : 1e-6;
                atol_ = (!opts.absTol.empty() && opts.absTol[0] > 0.0) ? opts.absTol[0] : 1e-8;
                hMax_ = (opts.maxStep > 0.0) ? opts.maxStep : 0.0;
                hMin_ = (opts.minStep > 0.0) ? opts.minStep : 0.0;
                minStepRun_ = 0;
                // Initial step: InitialStep when given, else the communication step
                // if known, else a small default; adapted after the first accepted
                // step.
                if (opts.initStep > 0.0) {
                    h_ = opts.initStep;
                } else {
                    h_ = (opts.fixedStep > 0.0) ? opts.fixedStep : (hMax_ > 0.0 ? hMax_ : 1e-2);
                }
                if (hMin_ > 0.0 && h_ < hMin_) {
                    h_ = hMin_;
                }
                stats_ = SolverStats {};
                stats_.solverName = name();
                stats_.lastStepSize = h_;
                return true;
            }
            AdvanceResult
            advanceTo(double tStop, double* x) override
            {
                for (int i = 0; i < problem_.nx; ++i) {
                    x_[i] = x[i];
                }
                AdvanceResult res;
                const int n = problem_.nx;
                const bool haveRoots = (problem_.ng > 0 && problem_.roots);
                std::vector<double> gPrev, gNew;
                if (haveRoots) {
                    gPrev.assign(problem_.ng, 0.0);
                    gNew.assign(problem_.ng, 0.0);
                    ++stats_.rootEvals;
                    problem_.roots(t_, x_.data(), gPrev.data());
                }
                const double eps = 1e-12;
                std::vector<double> xNew(n, 0.0), err(n, 0.0);
                while (t_ < tStop - eps) {
                    double h = h_;
                    if (hMax_ > 0.0 && h > hMax_) {
                        h = hMax_;
                    }
                    if (h > tStop - t_) {
                        h = tStop - t_; // land exactly on the communication point
                    }
                    double errNorm = 0.0;
                    bool ok = false;
                    for (int attempt = 0; attempt < 50; ++attempt) {
                        const bool stepOk = bs23_ ? bs23Step(h, xNew, err) : dp45Step(h, xNew, err);
                        if (!stepOk) {
                            res.status = AdvanceStatus::Failed;
                            res.t = t_;
                            res.diagnostic.code = "solver.rhs_failure";
                            res.diagnostic.message = "RHS reported an unrecoverable failure";
                            res.diagnostic.time = t_;
                            writeOut(x);
                            return res;
                        }
                        errNorm = errorNorm(xNew, err);
                        if (errNorm <= 1.0 || h <= 1e-13) {
                            ok = true;
                            minStepRun_ = 0;
                            break;
                        }
                        double fac = 0.9 * std::pow(errNorm, errExponent_);
                        fac = std::max(0.2, std::min(1.0, fac));
                        // MinStep: the step is not reduced below it; a step that
                        // still fails there ends the run with a diagnostic.
                        if (hMin_ > 0.0 && h * fac < hMin_) {
                            if (h <= hMin_ * (1.0 + 1e-12)) {
                                // A MinStep violation: accepted while fewer than
                                // MaxConsecutiveMinStep happened in a row.
                                if (++minStepRun_ < std::max(1, opts_.maxConsecutiveMinStep)) {
                                    ok = true;
                                    break;
                                }
                                res.status = AdvanceStatus::Failed;
                                res.t = t_;
                                res.diagnostic.code = "solver.min_step";
                                res.diagnostic.message = "the error control needs a step"
                                                         " smaller than MinStep ("
                                    + std::to_string(hMin_) + ")";
                                res.diagnostic.time = t_;
                                writeOut(x);
                                return res;
                            }
                            fac = hMin_ / h;
                        }
                        h *= fac;
                        if (h < tStop - t_ && hMax_ > 0.0 && h > hMax_) {
                            h = hMax_;
                        }
                    }
                    (void)ok;
                    const double tEnd = t_ + h;
                    std::vector<double> xStart = x_;
                    x_ = xNew;
                    ++stats_.steps;
                    if (haveRoots) {
                        ++stats_.rootEvals;
                        problem_.roots(tEnd, x_.data(), gNew.data());
                        int crossed = firstCrossing(gPrev, gNew);
                        if (crossed >= 0) {
                            const double tRoot = localizeRoot(xStart, t_, tEnd, crossed);
                            res.status = AdvanceStatus::RootFound;
                            res.t = tRoot;
                            res.rootsFound.push_back(crossed);
                            t_ = tRoot;
                            stats_.tFinal = t_;
                            stats_.lastStepSize = h;
                            writeOut(x);
                            return res;
                        }
                        gPrev = gNew;
                    }
                    t_ = tEnd;
                    double grow = 0.9 * std::pow(std::max(errNorm, 1e-10), errExponent_);
                    grow = std::max(0.2, std::min(5.0, grow));
                    h_ = h * grow;
                    if (hMin_ > 0.0 && h_ < hMin_) {
                        h_ = hMin_;
                    }
                    stats_.lastStepSize = h;
                }
                writeOut(x);
                res.status = AdvanceStatus::ReachedStop;
                res.t = t_;
                stats_.tFinal = t_;
                return res;
            }
            bool
            reinit(double t, const double* x, SimDiagnostic&) override
            {
                t_ = t;
                for (int i = 0; i < problem_.nx; ++i) {
                    x_[i] = x[i];
                }
                return true;
            }
            SolverStats
            stats() const override
            {
                return stats_;
            }

        private:
            void
            writeOut(double* x)
            {
                for (int i = 0; i < problem_.nx; ++i) {
                    x[i] = x_[i];
                }
            }
            // One Dormand-Prince 5(4) step of size h from (t_, x_): fills xNew with
            // the 5th-order solution and err with the (5th-4th) error estimate.
            bool
            dp45Step(double h, std::vector<double>& xNew, std::vector<double>& err)
            {
                const int n = problem_.nx;
                std::vector<double> k1(n), k2(n), k3(n), k4(n), k5(n), k6(n), k7(n), tmp(n);
                auto rhs = [&](double tt, const std::vector<double>& xx,
                               std::vector<double>& kk) -> bool {
                    ++stats_.rhsEvals;
                    return problem_.rhs(tt, xx.data(), kk.data());
                };
                if (!rhs(t_, x_, k1)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + h * (0.2 * k1[i]);
                }
                if (!rhs(t_ + 0.2 * h, tmp, k2)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + h * (3.0 / 40 * k1[i] + 9.0 / 40 * k2[i]);
                }
                if (!rhs(t_ + 0.3 * h, tmp, k3)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + h * (44.0 / 45 * k1[i] - 56.0 / 15 * k2[i] + 32.0 / 9 * k3[i]);
                }
                if (!rhs(t_ + 0.8 * h, tmp, k4)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i]
                        + h
                            * (19372.0 / 6561 * k1[i] - 25360.0 / 2187 * k2[i]
                                + 64448.0 / 6561 * k3[i] - 212.0 / 729 * k4[i]);
                }
                if (!rhs(t_ + 8.0 / 9 * h, tmp, k5)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i]
                        + h
                            * (9017.0 / 3168 * k1[i] - 355.0 / 33 * k2[i] + 46732.0 / 5247 * k3[i]
                                + 49.0 / 176 * k4[i] - 5103.0 / 18656 * k5[i]);
                }
                if (!rhs(t_ + h, tmp, k6)) {
                    return false;
                }
                // 5th-order solution (b5 = the k7 row, FSAL).
                for (int i = 0; i < n; ++i) {
                    xNew[i] = x_[i]
                        + h
                            * (35.0 / 384 * k1[i] + 500.0 / 1113 * k3[i] + 125.0 / 192 * k4[i]
                                - 2187.0 / 6784 * k5[i] + 11.0 / 84 * k6[i]);
                }
                if (!rhs(t_ + h, xNew, k7)) {
                    return false;
                }
                // Error = 5th-order - 4th-order solution (coefficient differences).
                for (int i = 0; i < n; ++i) {
                    err[i] = h
                        * ((35.0 / 384 - 5179.0 / 57600) * k1[i]
                            + (500.0 / 1113 - 7571.0 / 16695) * k3[i]
                            + (125.0 / 192 - 393.0 / 640) * k4[i]
                            + (-2187.0 / 6784 - (-92097.0 / 339200)) * k5[i]
                            + (11.0 / 84 - 187.0 / 2100) * k6[i] + (0.0 - 1.0 / 40) * k7[i]);
                }
                return true;
            }
            // One Bogacki-Shampine 3(2) step of size h from (t_, x_): fills xNew with
            // the 3rd-order solution and err with the (3rd-2nd) error estimate.
            bool
            bs23Step(double h, std::vector<double>& xNew, std::vector<double>& err)
            {
                const int n = problem_.nx;
                std::vector<double> k1(n), k2(n), k3(n), k4(n), tmp(n);
                auto rhs = [&](double tt, const std::vector<double>& xx,
                               std::vector<double>& kk) -> bool {
                    ++stats_.rhsEvals;
                    return problem_.rhs(tt, xx.data(), kk.data());
                };
                if (!rhs(t_, x_, k1)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + h * (0.5 * k1[i]);
                }
                if (!rhs(t_ + 0.5 * h, tmp, k2)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + h * (0.75 * k2[i]);
                }
                if (!rhs(t_ + 0.75 * h, tmp, k3)) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    xNew[i] = x_[i] + h * (2.0 / 9 * k1[i] + 1.0 / 3 * k2[i] + 4.0 / 9 * k3[i]);
                }
                if (!rhs(t_ + h, xNew, k4)) {
                    return false;
                }
                // 3rd-order minus 2nd-order (7/24, 1/4, 1/3, 1/8) solution.
                for (int i = 0; i < n; ++i) {
                    err[i] = h
                        * (-5.0 / 72 * k1[i] + 1.0 / 12 * k2[i] + 1.0 / 9 * k3[i]
                            - 1.0 / 8 * k4[i]);
                }
                return true;
            }
            double
            errorNorm(const std::vector<double>& xNew, const std::vector<double>& err) const
            {
                const int n = problem_.nx;
                if (n == 0) {
                    return 0.0;
                }
                double acc = 0.0;
                for (int i = 0; i < n; ++i) {
                    const double sc = atol_ + rtol_ * std::max(std::abs(x_[i]), std::abs(xNew[i]));
                    const double r = (sc > 0.0) ? err[i] / sc : 0.0;
                    acc += r * r;
                }
                return std::sqrt(acc / n);
            }
            int
            firstCrossing(const std::vector<double>& gPrev, const std::vector<double>& gNew) const
            {
                for (int i = 0; i < problem_.ng; ++i) {
                    if (gPrev[i] == 0.0 || gNew[i] == 0.0) {
                        if (gNew[i] == 0.0 && gPrev[i] != 0.0) {
                            return i;
                        }
                        continue;
                    }
                    if (gPrev[i] * gNew[i] < 0.0) {
                        const int dir = (gNew[i] > gPrev[i]) ? 1 : -1;
                        const int want = (i < (int)problem_.rootDirection.size())
                            ? problem_.rootDirection[i]
                            : 0;
                        if (want == 0 || want == dir) {
                            return i;
                        }
                    }
                }
                return -1;
            }
            // Fixed-RK4 trial integration for root bisection (localisation does not
            // need adaptivity), mirroring the fixed-step backend.
            void
            integrateFixedTo(std::vector<double>& x, double tFrom, double tTo)
            {
                const int n = problem_.nx;
                const double h = tTo - tFrom;
                if (h <= 0.0) {
                    return;
                }
                std::vector<double> k1(n), k2(n), k3(n), k4(n), tmp(n);
                problem_.rhs(tFrom, x.data(), k1.data());
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x[i] + 0.5 * h * k1[i];
                }
                problem_.rhs(tFrom + 0.5 * h, tmp.data(), k2.data());
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x[i] + 0.5 * h * k2[i];
                }
                problem_.rhs(tFrom + 0.5 * h, tmp.data(), k3.data());
                for (int i = 0; i < n; ++i) {
                    tmp[i] = x[i] + h * k3[i];
                }
                problem_.rhs(tTo, tmp.data(), k4.data());
                for (int i = 0; i < n; ++i) {
                    x[i] += (h / 6.0) * (k1[i] + 2.0 * k2[i] + 2.0 * k3[i] + k4[i]);
                }
            }
            double
            localizeRoot(const std::vector<double>& xStart, double tA, double tB, int surface)
            {
                std::vector<double> g(problem_.ng, 0.0);
                problem_.roots(tA, xStart.data(), g.data());
                const double gA = g[surface];
                double lo = tA, hi = tB;
                std::vector<double> xMid;
                for (int iter = 0; iter < 60 && (hi - lo) > 1e-12; ++iter) {
                    const double mid = 0.5 * (lo + hi);
                    xMid = xStart;
                    integrateFixedTo(xMid, tA, mid);
                    problem_.roots(mid, xMid.data(), g.data());
                    const double gm = g[surface];
                    if ((gA <= 0.0 && gm <= 0.0) || (gA > 0.0 && gm > 0.0)) {
                        lo = mid;
                    } else {
                        hi = mid;
                    }
                    x_ = xMid;
                }
                return 0.5 * (lo + hi);
            }
            OdeProblem problem_;
            SolverOptions opts_;
            SolverStats stats_;
            std::vector<double> x_;
            double t_ = 0.0;
            double h_ = 0.0;
            double rtol_ = 1e-6;
            double atol_ = 1e-8;
            double hMax_ = 0.0;
            double hMin_ = 0.0;
            int minStepRun_ = 0; // consecutive MinStep violations
            bool bs23_ = false;
            double errExponent_ = -0.2;
        };
        //=============================================================================
    } // namespace
    //=============================================================================
    namespace {
        // Registry of externally-provided backend factories (name -> factory),
        // guarded for concurrent registration/lookup.
        std::mutex&
        registryMutex()
        {
            static std::mutex m;
            return m;
        }
        //=============================================================================
        std::unordered_map<std::string, SolverBackendFactory>&
        backendRegistry()
        {
            static std::unordered_map<std::string, SolverBackendFactory> registry;
            return registry;
        }
        //=============================================================================
    } // namespace
    //=============================================================================
    void
    registerSolverBackend(const std::string& name, SolverBackendFactory factory)
    {
        std::lock_guard<std::mutex> lock(registryMutex());
        backendRegistry()[name] = std::move(factory);
    }
    //=============================================================================
    void
    unregisterSolverBackend(const std::string& name)
    {
        std::lock_guard<std::mutex> lock(registryMutex());
        backendRegistry().erase(name);
    }
    //=============================================================================
    bool
    fixedStepExplicitTableau(const std::string& name, int& stages, std::vector<double>& c,
        std::vector<double>& a, std::vector<double>& b)
    {
        ExplicitTableau tb {};
        if (name == "ode2") {
            tb = { 2, kHeunC, kHeunA, kHeunB };
        } else if (name == "ode3") {
            tb = { 3, kBs3C, kBs3A, kBs3B };
        } else if (name == "ode5") {
            tb = { 6, kDp5C, kDp5A, kDp5B };
        } else if (name == "ode8") {
            tb = { 13, kDp8C, dp8StageMatrix(), kDp8B };
        } else {
            return false;
        }
        stages = tb.stages;
        c.assign(tb.c, tb.c + tb.stages);
        a.assign(tb.a, tb.a + tb.stages * tb.stages);
        b.assign(tb.b, tb.b + tb.stages);
        return true;
    }
    //=============================================================================
    std::unique_ptr<ISolverBackend>
    makeSolverBackend(const SolverOptions& opts, SimDiagnostic& diag)
    {
        if (opts.name == "ode1" || opts.name == "ode2" || opts.name == "ode3" || opts.name == "ode4"
            || opts.name == "ode5" || opts.name == "ode8" || opts.name == "ode1be"
            || opts.name == "discrete") {
            return std::make_unique<FixedStepBackend>();
        }
        // Native variable-step implicit one-step solvers (ode23s, ode23t, ode23tb).
        if (std::unique_ptr<ISolverBackend> stiff = makeStiffBackend(opts.name)) {
            return stiff;
        }
        if (opts.name == "ode45") {
            return std::make_unique<DormandPrinceBackend>(false);
        }
        if (opts.name == "ode23") {
            return std::make_unique<DormandPrinceBackend>(true);
        }
        // Externally registered backends (e.g. CVODES from ode_solvers).
        SolverBackendFactory factory;
        {
            std::lock_guard<std::mutex> lock(registryMutex());
            auto it = backendRegistry().find(opts.name);
            if (it != backendRegistry().end()) {
                factory = it->second;
            }
        }
        if (factory) {
            return factory(opts, diag);
        }
        diag.code = "solver.backend_unavailable";
        diag.message = "solver '" + opts.name + "' is not available in this build";
        return nullptr;
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
