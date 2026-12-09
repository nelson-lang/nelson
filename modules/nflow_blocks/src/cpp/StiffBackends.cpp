//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Native variable-step implicit one-step solvers over the shared OdeProblem RHS.
//
//   ode23s  - Rosenbrock 2(3) of L. F. Shampine and M. W. Reichelt, SIAM Journal
//             on Scientific Computing 18(1), 1997: d = 1/(2+sqrt(2)), one Jacobian and one
//             LU per step, error estimate h/6 (k1 - 2 k2 + k3), the method's own
//             continuous extension for dense output.
//   ode23tb - TR-BDF2 of M. E. Hosea and L. F. Shampine, Appl. Numer. Math. 20,
//             1996: trapezoidal stage to t + gamma h (gamma = 2 - sqrt(2)), then
//             a BDF2 stage to t + h, both on the same iteration matrix
//             W = I - (gamma/2) h J; third-order error estimate filtered by W.
//   ode23t  - trapezoidal rule with its free (quadratic) interpolant, after
//             L. F. Shampine, M. W. Reichelt and J. A. Kierzenka, SIAM Review
//             41(3), 1999: no numerical damping; the local error -h^3/12 y''' is
//             estimated from the free interpolant (one extra RHS evaluation at
//             the midpoint) and filtered by W = I - (h/2) J.
//
// Common driver (NFlow choices, to be aligned on reference data later): RMS
// error norm weighted by AbsTol + RelTol * max(|x|, |xnew|), step factor
// 0.9 err^(-1/3) bounded to [0.2, 5] (no growth after a rejection), a step that
// fails its Newton iteration is retried at a quarter of its size, one
// Jacobian (finite differences unless OdeProblem::jac) per step, zero
// crossings located by bisection on the dense output.
//=============================================================================
#include "StiffBackends.hpp"
#include "ImplicitSupport.hpp"
#include <cmath>
#include <limits>
#include <algorithm>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace {
        //=============================================================================
        enum class StiffMethod
        {
            Rosenbrock23,
            TrBdf2,
            Trapezoid
        };
        //=============================================================================
        enum class AttemptStatus
        {
            Ok,
            NewtonFailure, // also a singular iteration matrix: retry with a smaller step
            RhsFailure // unrecoverable
        };
        //=============================================================================
        class StiffOneStepBackend : public ISolverBackend
        {
        public:
            explicit StiffOneStepBackend(StiffMethod method) : method_(method) { }

            const char*
            name() const override
            {
                switch (method_) {
                case StiffMethod::Rosenbrock23:
                    return "ode23s";
                case StiffMethod::TrBdf2:
                    return "ode23tb";
                default:
                    return "ode23t";
                }
            }

            bool
            init(const OdeProblem& problem, const SolverOptions& opts, SimDiagnostic& diag) override
            {
                (void)diag;
                problem_ = problem;
                opts_ = opts;
                n_ = problem.nx;
                t_ = 0.0;
                x_ = problem.x0;
                x_.resize(static_cast<size_t>(n_), 0.0);
                rtol_ = (opts.relTol > 0.0) ? opts.relTol : 1e-6;
                absTol_ = opts.absTol;
                hMax_ = (opts.maxStep > 0.0) ? opts.maxStep : 0.0;
                hMin_ = (opts.minStep > 0.0) ? opts.minStep : 0.0;
                maxMinStepRun_ = std::max(1, opts.maxConsecutiveMinStep);
                minStepRun_ = 0;
                h_ = (opts.initStep > 0.0) ? opts.initStep : 0.0; // 0: chosen at the first step
                fValid_ = false;
                jacValid_ = false;
                denseValid_ = false;
                tCap_ = -std::numeric_limits<double>::infinity();
                fCur_.assign(static_cast<size_t>(n_), 0.0);
                stats_ = SolverStats {};
                stats_.solverName = name();
                return true;
            }

            AdvanceResult
            advanceTo(double tStop, double* x) override
            {
                AdvanceResult res;
                // The engine may rewrite the state between calls (it calls reinit
                // after an event); any change invalidates the cached derivative.
                for (int i = 0; i < n_; ++i) {
                    if (x_[static_cast<size_t>(i)] != x[i]) {
                        fValid_ = false;
                        jacValid_ = false;
                    }
                    x_[static_cast<size_t>(i)] = x[i];
                }
                const bool haveRoots = (problem_.ng > 0 && problem_.roots);
                std::vector<double> gPrev, gNew;
                if (haveRoots) {
                    gPrev.assign(static_cast<size_t>(problem_.ng), 0.0);
                    gNew.assign(static_cast<size_t>(problem_.ng), 0.0);
                    ++stats_.rootEvals;
                    problem_.roots(t_, x_.data(), gPrev.data());
                }
                if (!ensureDerivative()) {
                    return fail(
                        res, x, "solver.rhs_failure", "RHS reported an unrecoverable failure");
                }
                if (h_ <= 0.0) {
                    h_ = initialStep(tStop);
                }
                const double eps = 1e-12;
                std::vector<double> xNew(static_cast<size_t>(n_), 0.0);
                std::vector<double> fNew(static_cast<size_t>(n_), 0.0);
                std::vector<double> err(static_cast<size_t>(n_), 0.0);
                while (t_ < tStop - eps) {
                    double h = h_;
                    if (hMax_ > 0.0 && h > hMax_) {
                        h = hMax_;
                    }
                    bool truncated = false;
                    if (h >= tStop - t_) {
                        h = tStop - t_; // land exactly on the communication point
                        truncated = true;
                    }
                    if (tCap_ > t_ + eps && t_ + h > tCap_) {
                        h = tCap_ - t_; // never step over a scheduled discontinuity
                        truncated = true;
                    }
                    double errNorm = 0.0;
                    bool rejected = false;
                    bool accepted = false;
                    for (int attempt = 0; attempt < 100 && !accepted; ++attempt) {
                        if (!jacValid_) {
                            if (!refreshJacobian()) {
                                return fail(res, x, "solver.rhs_failure",
                                    "RHS reported an unrecoverable failure");
                            }
                        }
                        const AttemptStatus st = attemptStep(h, xNew, fNew, err);
                        if (st == AttemptStatus::RhsFailure) {
                            return fail(res, x, "solver.rhs_failure",
                                "RHS reported an unrecoverable failure");
                        }
                        double fac = 0.25;
                        if (st == AttemptStatus::Ok) {
                            errNorm = implicit::wrmsNorm(n_, err.data(), x_.data(), xNew.data(),
                                rtol_, absTol_, kDefaultAbsTol);
                            if (errNorm <= 1.0) {
                                accepted = true;
                                minStepRun_ = 0;
                                break;
                            }
                            ++stats_.errTestFails;
                            fac = std::max(0.2, std::min(0.9, 0.9 * std::pow(errNorm, -1.0 / 3.0)));
                        } else {
                            ++stats_.convFails;
                        }
                        ++stats_.stepRejections;
                        rejected = true;
                        truncated = false;
                        double hNext = h * fac;
                        if (hMin_ > 0.0 && hNext < hMin_) {
                            if (h <= hMin_ * (1.0 + 1e-12)) {
                                // A MinStep violation of the error test: accepted
                                // while fewer than MaxConsecutiveMinStep in a row.
                                if (st == AttemptStatus::Ok && ++minStepRun_ < maxMinStepRun_) {
                                    accepted = true;
                                    break;
                                }
                                return fail(res, x, "solver.min_step",
                                    "the error control needs a step smaller than MinStep ("
                                        + std::to_string(hMin_) + ")");
                            }
                            hNext = hMin_;
                        }
                        const double hFloor = 16.0 * std::numeric_limits<double>::epsilon()
                            * std::max(1.0, std::abs(t_));
                        if (hNext < hFloor) {
                            if (st != AttemptStatus::Ok) {
                                return fail(res, x, "solver.newton_failure",
                                    std::string("the Newton iteration of '") + name()
                                        + "' does not converge even with the smallest step");
                            }
                            return fail(res, x, "solver.step_too_small",
                                std::string("'") + name()
                                    + "' needs a step below the time resolution; the model may be"
                                      " discontinuous or the tolerances too tight");
                        }
                        h = hNext;
                    }
                    if (!accepted) {
                        return fail(res, x, "solver.step_failure",
                            std::string("'") + name() + "' could not complete a step");
                    }
                    // Accept: keep the step for dense output, advance.
                    const double tEnd = t_ + h;
                    tPrev_ = t_;
                    xPrev_ = x_;
                    fPrev_ = fCur_;
                    hLast_ = h;
                    xLast_ = xNew;
                    fLast_ = fNew;
                    denseValid_ = true;
                    x_ = xNew;
                    fCur_ = fNew;
                    fValid_ = true;
                    jacValid_ = false;
                    ++stats_.steps;
                    stats_.lastStepSize = h;
                    if (haveRoots) {
                        ++stats_.rootEvals;
                        problem_.roots(tEnd, x_.data(), gNew.data());
                        const int crossed = firstCrossing(gPrev, gNew);
                        if (crossed >= 0) {
                            const double tRoot
                                = localizeRoot(crossed, gPrev[static_cast<size_t>(crossed)]);
                            denseAt(tRoot, x_.data());
                            t_ = tRoot;
                            fValid_ = false;
                            res.status = AdvanceStatus::RootFound;
                            res.t = tRoot;
                            res.rootsFound.push_back(crossed);
                            stats_.tFinal = t_;
                            for (int i = 0; i < n_; ++i) {
                                x[i] = x_[static_cast<size_t>(i)];
                            }
                            return res;
                        }
                        gPrev = gNew;
                    }
                    t_ = tEnd;
                    double grow = 0.9 * std::pow(std::max(errNorm, 1e-10), -1.0 / 3.0);
                    grow = std::max(0.2, std::min(rejected ? 1.0 : 5.0, grow));
                    const double hProposed = h * grow;
                    h_ = truncated ? std::max(h_, hProposed) : hProposed;
                    if (hMin_ > 0.0 && h_ < hMin_) {
                        h_ = hMin_;
                    }
                }
                for (int i = 0; i < n_; ++i) {
                    x[i] = x_[static_cast<size_t>(i)];
                }
                res.status = AdvanceStatus::ReachedStop;
                res.t = t_;
                stats_.tFinal = t_;
                return res;
            }

            bool
            reinit(double t, const double* x, SimDiagnostic&) override
            {
                t_ = t;
                for (int i = 0; i < n_; ++i) {
                    x_[static_cast<size_t>(i)] = x[i];
                }
                fValid_ = false;
                jacValid_ = false;
                denseValid_ = false;
                return true;
            }

            void
            setStopTime(double t) override
            {
                tCap_ = t;
            }

            bool
            interpolate(double t, double* x) override
            {
                if (!denseValid_) {
                    return false;
                }
                const double tol = 1e-12 * std::max(1.0, std::abs(t));
                if (t < tPrev_ - tol || t > tPrev_ + hLast_ + tol) {
                    return false;
                }
                denseAt(t, x);
                return true;
            }

            SolverStats
            stats() const override
            {
                return stats_;
            }

        private:
            static constexpr double kDefaultAbsTol = 1e-8;

            AdvanceResult&
            fail(AdvanceResult& res, double* x, const char* code, const std::string& message)
            {
                res.status = AdvanceStatus::Failed;
                res.t = t_;
                res.diagnostic.code = code;
                res.diagnostic.message = message;
                res.diagnostic.time = t_;
                stats_.tFinal = t_;
                for (int i = 0; i < n_; ++i) {
                    x[i] = x_[static_cast<size_t>(i)];
                }
                return res;
            }

            bool
            rhs(double t, const double* x, double* f)
            {
                ++stats_.rhsEvals;
                return problem_.rhs(t, x, f);
            }

            bool
            ensureDerivative()
            {
                if (fValid_) {
                    return true;
                }
                if (!rhs(t_, x_.data(), fCur_.data())) {
                    return false;
                }
                fValid_ = true;
                return true;
            }

            bool
            refreshJacobian()
            {
                ++stats_.jacEvals;
                if (!implicit::evalJacobian(
                        problem_, t_, x_.data(), fCur_.data(), 1e-6, J_, &stats_.rhsEvals)) {
                    return false;
                }
                if (method_ == StiffMethod::Rosenbrock23) {
                    if (!implicit::evalTimeDerivative(
                            problem_, t_, x_.data(), fCur_.data(), dfdt_, &stats_.rhsEvals)) {
                        return false;
                    }
                }
                jacValid_ = true;
                return true;
            }

            // First step: InitialStep when given, else 0.01 ||x0|| / ||f0|| in the
            // weighted norm (1e-6 when either is negligible), bounded by MaxStep and
            // the first communication interval.
            double
            initialStep(double tStop)
            {
                std::vector<double> zero(static_cast<size_t>(n_), 0.0);
                const double d0 = implicit::wrmsNorm(
                    n_, x_.data(), x_.data(), x_.data(), rtol_, absTol_, kDefaultAbsTol);
                const double d1 = implicit::wrmsNorm(
                    n_, fCur_.data(), x_.data(), x_.data(), rtol_, absTol_, kDefaultAbsTol);
                double h0 = (d0 < 1e-5 || d1 < 1e-5) ? 1e-6 : 0.01 * d0 / d1;
                if (hMax_ > 0.0) {
                    h0 = std::min(h0, hMax_);
                }
                if (tStop > t_) {
                    h0 = std::min(h0, tStop - t_);
                }
                if (hMin_ > 0.0) {
                    h0 = std::max(h0, hMin_);
                }
                return h0;
            }

            // Simplified Newton on W (factored in lu_) for z = base + c * f(tz, z):
            // G(z) = z - base - c f(tz, z). On success fz = f(tz, z).
            AttemptStatus
            newtonSolve(double tz, const std::vector<double>& base, double c,
                std::vector<double>& z, std::vector<double>& fz)
            {
                std::vector<double> r(static_cast<size_t>(n_), 0.0);
                double prevNorm = 0.0;
                for (int iter = 0; iter < 5; ++iter) {
                    if (!rhs(tz, z.data(), fz.data())) {
                        return AttemptStatus::RhsFailure;
                    }
                    for (int i = 0; i < n_; ++i) {
                        const size_t k = static_cast<size_t>(i);
                        r[k] = -(z[k] - base[k] - c * fz[k]);
                    }
                    lu_.solve(r.data());
                    for (int i = 0; i < n_; ++i) {
                        z[static_cast<size_t>(i)] += r[static_cast<size_t>(i)];
                    }
                    const double nrm = implicit::maxScaledNorm(
                        n_, r.data(), z.data(), rtol_, absTol_, kDefaultAbsTol);
                    if (!std::isfinite(nrm)) {
                        return AttemptStatus::NewtonFailure;
                    }
                    if (nrm <= 0.05) {
                        if (!rhs(tz, z.data(), fz.data())) {
                            return AttemptStatus::RhsFailure;
                        }
                        return AttemptStatus::Ok;
                    }
                    if (iter > 0 && nrm > 0.9 * prevNorm) {
                        return AttemptStatus::NewtonFailure; // diverging or too slow
                    }
                    prevNorm = nrm;
                }
                return AttemptStatus::NewtonFailure;
            }

            AttemptStatus
            attemptStep(double h, std::vector<double>& xNew, std::vector<double>& fNew,
                std::vector<double>& err)
            {
                switch (method_) {
                case StiffMethod::Rosenbrock23:
                    return rosenbrockStep(h, xNew, fNew, err);
                case StiffMethod::TrBdf2:
                    return trBdf2Step(h, xNew, fNew, err);
                default:
                    return trapezoidStep(h, xNew, fNew, err);
                }
            }

            // ode23s: Rosenbrock 2(3).
            AttemptStatus
            rosenbrockStep(double h, std::vector<double>& xNew, std::vector<double>& fNew,
                std::vector<double>& err)
            {
                const double d = 1.0 / (2.0 + std::sqrt(2.0));
                const double e32 = 6.0 + std::sqrt(2.0);
                const size_t n = static_cast<size_t>(n_);
                implicit::iterationMatrix(J_, n_, d * h, W_);
                if (!lu_.factor(W_, n_)) {
                    return AttemptStatus::NewtonFailure;
                }
                std::vector<double> k1(n), k2(n), k3(n), tmp(n), f1(n);
                for (size_t i = 0; i < n; ++i) {
                    k1[i] = fCur_[i] + h * d * dfdt_[i];
                }
                lu_.solve(k1.data());
                for (size_t i = 0; i < n; ++i) {
                    tmp[i] = x_[i] + 0.5 * h * k1[i];
                }
                if (!rhs(t_ + 0.5 * h, tmp.data(), f1.data())) {
                    return AttemptStatus::RhsFailure;
                }
                for (size_t i = 0; i < n; ++i) {
                    k2[i] = f1[i] - k1[i];
                }
                lu_.solve(k2.data());
                for (size_t i = 0; i < n; ++i) {
                    k2[i] += k1[i];
                    xNew[i] = x_[i] + h * k2[i];
                }
                if (!rhs(t_ + h, xNew.data(), fNew.data())) {
                    return AttemptStatus::RhsFailure;
                }
                for (size_t i = 0; i < n; ++i) {
                    k3[i] = fNew[i] - e32 * (k2[i] - f1[i]) - 2.0 * (k1[i] - fCur_[i])
                        + h * d * dfdt_[i];
                }
                lu_.solve(k3.data());
                for (size_t i = 0; i < n; ++i) {
                    err[i] = (h / 6.0) * (k1[i] - 2.0 * k2[i] + k3[i]);
                    if (!std::isfinite(xNew[i]) || !std::isfinite(err[i])) {
                        return AttemptStatus::NewtonFailure;
                    }
                }
                rk1_ = k1;
                rk2_ = k2;
                return AttemptStatus::Ok;
            }

            // ode23tb: TR-BDF2.
            AttemptStatus
            trBdf2Step(double h, std::vector<double>& xNew, std::vector<double>& fNew,
                std::vector<double>& err)
            {
                const double sq2 = std::sqrt(2.0);
                const double gamma = 2.0 - sq2;
                const double d = gamma / 2.0; // = (1 - gamma) / (2 - gamma)
                const size_t n = static_cast<size_t>(n_);
                implicit::iterationMatrix(J_, n_, d * h, W_);
                if (!lu_.factor(W_, n_)) {
                    return AttemptStatus::NewtonFailure;
                }
                // Trapezoidal stage to t + gamma h, linearly implicit predictor.
                std::vector<double> base(n), z(n), fz(n);
                for (size_t i = 0; i < n; ++i) {
                    z[i] = fCur_[i];
                }
                lu_.solve(z.data());
                for (size_t i = 0; i < n; ++i) {
                    z[i] = x_[i] + gamma * h * z[i];
                    base[i] = x_[i] + 0.5 * gamma * h * fCur_[i];
                }
                AttemptStatus st = newtonSolve(t_ + gamma * h, base, 0.5 * gamma * h, z, fz);
                if (st != AttemptStatus::Ok) {
                    return st;
                }
                // BDF2 stage to t + h: y = (z - (1-gamma)^2 x) / (gamma (2-gamma)) + d h f(y).
                const double cz = 1.0 / (gamma * (2.0 - gamma));
                const double cx = (1.0 - gamma) * (1.0 - gamma) / (gamma * (2.0 - gamma));
                for (size_t i = 0; i < n; ++i) {
                    base[i] = cz * z[i] - cx * x_[i];
                    xNew[i] = base[i] + d * h * fz[i]; // predictor: f(y) ~ f(z)
                }
                st = newtonSolve(t_ + h, base, d * h, xNew, fNew);
                if (st != AttemptStatus::Ok) {
                    return st;
                }
                // Third-order error estimate, filtered through W.
                for (size_t i = 0; i < n; ++i) {
                    err[i] = h
                        * (((sq2 - 1.0) / 3.0) * fCur_[i] - (1.0 / 3.0) * fz[i]
                            + ((2.0 - sq2) / 3.0) * fNew[i]);
                }
                lu_.solve(err.data());
                return AttemptStatus::Ok;
            }

            // ode23t: trapezoidal rule, free interpolant.
            AttemptStatus
            trapezoidStep(double h, std::vector<double>& xNew, std::vector<double>& fNew,
                std::vector<double>& err)
            {
                const size_t n = static_cast<size_t>(n_);
                implicit::iterationMatrix(J_, n_, 0.5 * h, W_);
                if (!lu_.factor(W_, n_)) {
                    return AttemptStatus::NewtonFailure;
                }
                std::vector<double> base(n), xm(n), fm(n);
                // Linearly implicit trapezoid predictor: x + h W^-1 f.
                for (size_t i = 0; i < n; ++i) {
                    xNew[i] = fCur_[i];
                }
                lu_.solve(xNew.data());
                for (size_t i = 0; i < n; ++i) {
                    xNew[i] = x_[i] + h * xNew[i];
                    base[i] = x_[i] + 0.5 * h * fCur_[i];
                }
                const AttemptStatus st = newtonSolve(t_ + h, base, 0.5 * h, xNew, fNew);
                if (st != AttemptStatus::Ok) {
                    return st;
                }
                // Free interpolant at the midpoint: x + h/2 f0 + h/8 (f1 - f0).
                for (size_t i = 0; i < n; ++i) {
                    xm[i] = x_[i] + 0.5 * h * fCur_[i] + 0.125 * h * (fNew[i] - fCur_[i]);
                }
                if (!rhs(t_ + 0.5 * h, xm.data(), fm.data())) {
                    return AttemptStatus::RhsFailure;
                }
                // -h^3/12 y''' with y''' ~ 4 (f0 - 2 fm + f1) / h^2, filtered by W.
                for (size_t i = 0; i < n; ++i) {
                    err[i] = (h / 3.0) * (fCur_[i] - 2.0 * fm[i] + fNew[i]);
                }
                lu_.solve(err.data());
                return AttemptStatus::Ok;
            }

            // Dense output on the last accepted step [tPrev_, tPrev_ + hLast_].
            void
            denseAt(double t, double* out) const
            {
                const double h = hLast_;
                const double s = (h > 0.0) ? (t - tPrev_) / h : 1.0;
                for (int i = 0; i < n_; ++i) {
                    const size_t k = static_cast<size_t>(i);
                    switch (method_) {
                    case StiffMethod::Rosenbrock23: {
                        const double d = 1.0 / (2.0 + std::sqrt(2.0));
                        out[i] = xPrev_[k]
                            + h
                                * ((s * (1.0 - s) / (1.0 - 2.0 * d)) * rk1_[k]
                                    + (s * (s - 2.0 * d) / (1.0 - 2.0 * d)) * rk2_[k]);
                    } break;
                    case StiffMethod::Trapezoid:
                        out[i] = xPrev_[k] + h * s * fPrev_[k]
                            + 0.5 * h * s * s * (fLast_[k] - fPrev_[k]);
                        break;
                    default: {
                        // Cubic Hermite on (x, f) at both ends.
                        const double h00 = (1.0 + 2.0 * s) * (1.0 - s) * (1.0 - s);
                        const double h10 = s * (1.0 - s) * (1.0 - s);
                        const double h01 = s * s * (3.0 - 2.0 * s);
                        const double h11 = s * s * (s - 1.0);
                        out[i] = h00 * xPrev_[k] + h * h10 * fPrev_[k] + h01 * xLast_[k]
                            + h * h11 * fLast_[k];
                    } break;
                    }
                }
            }

            int
            firstCrossing(const std::vector<double>& gPrev, const std::vector<double>& gNew) const
            {
                for (int i = 0; i < problem_.ng; ++i) {
                    const size_t k = static_cast<size_t>(i);
                    if (gPrev[k] == 0.0 || gNew[k] == 0.0) {
                        if (gNew[k] == 0.0 && gPrev[k] != 0.0) {
                            return i;
                        }
                        continue;
                    }
                    if (gPrev[k] * gNew[k] < 0.0) {
                        const int dir = (gNew[k] > gPrev[k]) ? 1 : -1;
                        const int want = (i < static_cast<int>(problem_.rootDirection.size()))
                            ? problem_.rootDirection[k]
                            : 0;
                        if (want == 0 || want == dir) {
                            return i;
                        }
                    }
                }
                return -1;
            }

            // Bisection on surface `surface` over the last step, the state taken
            // from the dense output (no extra RHS evaluation).
            double
            localizeRoot(int surface, double gA)
            {
                std::vector<double> g(static_cast<size_t>(problem_.ng), 0.0);
                std::vector<double> xm(static_cast<size_t>(n_), 0.0);
                double lo = tPrev_;
                double hi = tPrev_ + hLast_;
                for (int iter = 0; iter < 60 && (hi - lo) > 1e-12 * std::max(1.0, std::abs(hi));
                    ++iter) {
                    const double mid = 0.5 * (lo + hi);
                    denseAt(mid, xm.data());
                    ++stats_.rootEvals;
                    problem_.roots(mid, xm.data(), g.data());
                    const double gm = g[static_cast<size_t>(surface)];
                    if ((gA <= 0.0 && gm <= 0.0) || (gA > 0.0 && gm > 0.0)) {
                        lo = mid;
                    } else {
                        hi = mid;
                    }
                }
                return hi; // the first time known to be past the crossing
            }

            StiffMethod method_;
            OdeProblem problem_;
            SolverOptions opts_;
            SolverStats stats_;
            int n_ = 0;
            double t_ = 0.0;
            double h_ = 0.0;
            double rtol_ = 1e-6;
            std::vector<double> absTol_;
            double hMax_ = 0.0;
            double hMin_ = 0.0;
            int maxMinStepRun_ = 1;
            int minStepRun_ = 0; // consecutive MinStep violations
            double tCap_ = 0.0;
            std::vector<double> x_, fCur_;
            bool fValid_ = false;
            // Jacobian (and df/dt for ode23s) at (t_, x_), iteration matrix, LU.
            std::vector<double> J_, dfdt_, W_;
            bool jacValid_ = false;
            implicit::DenseLU lu_;
            // Last accepted step, for dense output and root location.
            bool denseValid_ = false;
            double tPrev_ = 0.0;
            double hLast_ = 0.0;
            std::vector<double> xPrev_, fPrev_, xLast_, fLast_, rk1_, rk2_;
        };
        //=============================================================================
    } // namespace
    //=============================================================================
    std::unique_ptr<ISolverBackend>
    makeStiffBackend(const std::string& name)
    {
        if (name == "ode23s") {
            return std::make_unique<StiffOneStepBackend>(StiffMethod::Rosenbrock23);
        }
        if (name == "ode23tb") {
            return std::make_unique<StiffOneStepBackend>(StiffMethod::TrBdf2);
        }
        if (name == "ode23t") {
            return std::make_unique<StiffOneStepBackend>(StiffMethod::Trapezoid);
        }
        return nullptr;
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
