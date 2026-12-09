//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Solver methods: observed convergence order of every native solver (ode1 to
// ode5, ode8, ode1be, ode23s, ode23t, ode23tb), stiff stability, the implicit
// support (dense LU, finite-difference Jacobian), Robertson, root location on
// the dense output and the absence of numerical damping of ode23t.
//=============================================================================
#include "test_helpers.hpp"
#include "SolverBackend.hpp"
#include "ImplicitSupport.hpp"
#include "SparseFdJacobian.hpp"
#include <cmath>
#include <string>
#include <algorithm>
#include <iostream>
#include <memory>
#include <vector>
//=============================================================================
using Nelson::NFlow::AdvanceStatus;
using Nelson::NFlow::makeSolverBackend;
using Nelson::NFlow::OdeProblem;
using Nelson::NFlow::SimDiagnostic;
using Nelson::NFlow::SolverOptions;
using Nelson::NFlow::SolverStats;
//=============================================================================
namespace {
// x' = cos(t) x, x(0) = 1  =>  x(t) = exp(sin t). Non-autonomous, smooth.
OdeProblem
expSinProblem()
{
    OdeProblem p;
    p.nx = 1;
    p.x0 = { 1.0 };
    p.rhs = [](double t, const double* x, double* xdot) {
        xdot[0] = std::cos(t) * x[0];
        return true;
    };
    return p;
}
//=============================================================================
// Error at t = tEnd of `solver` run with the constant step h. A variable-step
// solver runs at constant step: InitialStep = MaxStep = h and a tolerance so
// loose that no step is rejected. `linear` integrates x' = x instead (a constant
// error constant, for the high orders whose errors otherwise reach rounding).
double
runError(const std::string& solver, double h, double tEnd, bool variable, bool linear = false)
{
    SolverOptions opts;
    opts.name = solver;
    if (variable) {
        opts.initStep = h;
        opts.maxStep = h;
        opts.relTol = 1e6;
        opts.absTol = { 1e6 };
    } else {
        opts.fixedStep = h;
    }
    SimDiagnostic diag;
    auto s = makeSolverBackend(opts, diag);
    if (!s) {
        return -1.0;
    }
    OdeProblem p = expSinProblem();
    if (linear) {
        p.rhs = [](double, const double* x, double* xdot) {
            xdot[0] = x[0];
            return true;
        };
    }
    if (!s->init(p, opts, diag)) {
        return -1.0;
    }
    std::vector<double> x = p.x0;
    auto res = s->advanceTo(tEnd, x.data());
    if (res.status != AdvanceStatus::ReachedStop) {
        return -1.0;
    }
    return std::abs(x[0] - (linear ? std::exp(tEnd) : std::exp(std::sin(tEnd))));
}
//=============================================================================
double
observedOrder(
    const std::string& solver, double h, double tEnd, bool variable, bool linear = false)
{
    const double e1 = runError(solver, h, tEnd, variable, linear);
    const double e2 = runError(solver, h / 2.0, tEnd, variable, linear);
    if (e1 <= 0.0 || e2 <= 0.0) {
        return -1.0;
    }
    return std::log2(e1 / e2);
}
//=============================================================================
// Robertson chemical kinetics (stiff, three states).
OdeProblem
robertsonProblem()
{
    OdeProblem p;
    p.nx = 3;
    p.x0 = { 1.0, 0.0, 0.0 };
    p.rhs = [](double, const double* y, double* f) {
        f[0] = -0.04 * y[0] + 1e4 * y[1] * y[2];
        f[1] = 0.04 * y[0] - 1e4 * y[1] * y[2] - 3e7 * y[1] * y[1];
        f[2] = 3e7 * y[1] * y[1];
        return true;
    };
    return p;
}
} // namespace
//=============================================================================
TEST_CASE("dense LU solves a pivoting 3x3 system")
{
    // A = [0 2 1; 1 1 1; 2 1 3], x = [1 2 3] => b = A x = [7 6 13]
    std::vector<double> A = { 0, 2, 1, 1, 1, 1, 2, 1, 3 };
    Nelson::NFlow::implicit::DenseLU lu;
    REQUIRE(lu.factor(A, 3));
    double b[3] = { 7, 6, 13 };
    lu.solve(b);
    nflow_tests::checkClose(b[0], 1.0, 1e-13);
    nflow_tests::checkClose(b[1], 2.0, 1e-13);
    nflow_tests::checkClose(b[2], 3.0, 1e-13);
    std::vector<double> S = { 1, 2, 2, 4 };
    CHECK_FALSE(lu.factor(S, 2)); // singular
}
//=============================================================================
TEST_CASE("finite-difference Jacobian matches the analytic one")
{
    OdeProblem p = robertsonProblem();
    const double y[3] = { 0.9, 2e-5, 0.1 };
    double f0[3];
    p.rhs(0.0, y, f0);
    std::vector<double> J;
    long evals = 0;
    REQUIRE(Nelson::NFlow::implicit::evalJacobian(p, 0.0, y, f0, 1e-6, J, &evals));
    CHECK(evals == 3);
    const double exact[9] = { -0.04, 1e4 * y[2], 1e4 * y[1], 0.04,
        -1e4 * y[2] - 6e7 * y[1], -1e4 * y[1], 0.0, 6e7 * y[1], 0.0 };
    for (int k = 0; k < 9; ++k) {
        CHECK(std::abs(J[static_cast<size_t>(k)] - exact[k]) <= 1e-5 * (1.0 + std::abs(exact[k])));
    }
}
//=============================================================================
TEST_CASE("fixed-step explicit solvers reach their order (ode1 to ode5, ode8)")
{
    struct Case
    {
        const char* name;
        double order;
        double h;
    };
    const Case cases[] = { { "ode1", 1, 0.02 }, { "ode2", 2, 0.05 }, { "ode3", 3, 0.05 },
        { "ode4", 4, 0.1 }, { "ode5", 5, 0.1 }, { "ode8", 8, 0.25 } };
    for (const Case& c : cases) {
        // ode8 on x' = x over [0, 2]: errors well above rounding.
        const bool linear = (c.order == 8);
        const double p = observedOrder(c.name, c.h, linear ? 2.0 : 4.0, false, linear);
        if (std::abs(p - c.order) > 0.35) {
            std::cerr << c.name << " observed order " << p << std::endl;
        }
        CHECK(std::abs(p - c.order) <= 0.35);
    }
}
//=============================================================================
TEST_CASE("ode1be is first order and stable on a stiff problem")
{
    const double p = observedOrder("ode1be", 0.02, 4.0, false);
    CHECK(std::abs(p - 1.0) <= 0.15);
    // x' = -1e4 (x - cos t): h * lambda = -1e3 at h = 0.1.
    OdeProblem stiff;
    stiff.nx = 1;
    stiff.x0 = { 0.0 };
    stiff.rhs = [](double t, const double* x, double* xdot) {
        xdot[0] = -1e4 * (x[0] - std::cos(t));
        return true;
    };
    for (const char* name : { "ode1be", "ode1" }) {
        SolverOptions opts;
        opts.name = name;
        opts.fixedStep = 0.1;
        SimDiagnostic diag;
        auto s = makeSolverBackend(opts, diag);
        REQUIRE(s != nullptr);
        REQUIRE(s->init(stiff, opts, diag));
        std::vector<double> x = stiff.x0;
        s->advanceTo(2.0, x.data());
        if (std::string(name) == "ode1be") {
            // Backward Euler tracks the slow manifold x ~ cos t (lag ~ h sin t * 1e-4).
            CHECK(std::abs(x[0] - std::cos(2.0)) < 1e-3);
            CHECK(s->stats().jacEvals > 0);
        } else {
            CHECK(!(std::abs(x[0]) < 1e3)); // explicit Euler blows up
        }
    }
}
//=============================================================================
TEST_CASE("ode23s, ode23t and ode23tb are second order at constant step")
{
    for (const char* name : { "ode23s", "ode23t", "ode23tb" }) {
        const double p = observedOrder(name, 0.05, 4.0, true);
        if (std::abs(p - 2.0) > 0.25) {
            std::cerr << name << " observed order " << p << std::endl;
        }
        CHECK(std::abs(p - 2.0) <= 0.25);
    }
}
//=============================================================================
TEST_CASE("stiff one-step solvers meet the tolerance on x' = cos(t) x")
{
    for (const char* name : { "ode23s", "ode23t", "ode23tb" }) {
        SolverOptions opts;
        opts.name = name;
        opts.relTol = 1e-6;
        opts.absTol = { 1e-9 };
        SimDiagnostic diag;
        auto s = makeSolverBackend(opts, diag);
        REQUIRE(s != nullptr);
        OdeProblem p = expSinProblem();
        REQUIRE(s->init(p, opts, diag));
        std::vector<double> x = p.x0;
        // Several communication points, as the engine does.
        for (int k = 1; k <= 40; ++k) {
            auto res = s->advanceTo(0.1 * k, x.data());
            REQUIRE(res.status == AdvanceStatus::ReachedStop);
        }
        const double err = std::abs(x[0] - std::exp(std::sin(4.0)));
        if (err > 1e-4) {
            std::cerr << name << " error " << err << std::endl;
        }
        CHECK(err < 1e-4);
        CHECK(std::string(s->stats().solverName) == name);
    }
}
//=============================================================================
TEST_CASE("stiff one-step solvers integrate Robertson")
{
    // Reference values at t = 40 (classical test set).
    const double ref[3] = { 0.7158270687, 9.185534764e-6, 0.2841637457 };
    for (const char* name : { "ode23s", "ode23t", "ode23tb" }) {
        SolverOptions opts;
        opts.name = name;
        opts.relTol = 1e-6;
        opts.absTol = { 1e-10 };
        SimDiagnostic diag;
        auto s = makeSolverBackend(opts, diag);
        REQUIRE(s != nullptr);
        OdeProblem p = robertsonProblem();
        REQUIRE(s->init(p, opts, diag));
        std::vector<double> x = p.x0;
        auto res = s->advanceTo(40.0, x.data());
        REQUIRE(res.status == AdvanceStatus::ReachedStop);
        for (int i = 0; i < 3; ++i) {
            const double rel = std::abs(x[static_cast<size_t>(i)] - ref[i]) / ref[i];
            if (rel > 1e-3) {
                std::cerr << name << " component " << i << " rel err " << rel << std::endl;
            }
            CHECK(rel < 1e-3);
        }
        // Stiff: far fewer steps than an explicit method would need.
        CHECK(s->stats().steps < 2000);
    }
}
//=============================================================================
TEST_CASE("ode23t does not damp an undamped oscillator")
{
    SolverOptions opts;
    opts.name = "ode23t";
    opts.relTol = 1e-5;
    opts.absTol = { 1e-8 };
    SimDiagnostic diag;
    auto s = makeSolverBackend(opts, diag);
    REQUIRE(s != nullptr);
    OdeProblem p;
    p.nx = 2;
    p.x0 = { 1.0, 0.0 };
    p.rhs = [](double, const double* x, double* xdot) {
        xdot[0] = x[1];
        xdot[1] = -x[0];
        return true;
    };
    REQUIRE(s->init(p, opts, diag));
    std::vector<double> x = p.x0;
    auto res = s->advanceTo(50.0, x.data());
    REQUIRE(res.status == AdvanceStatus::ReachedStop);
    // The trapezoidal rule preserves the quadratic invariant of a linear
    // oscillator exactly (up to the Newton tolerance).
    const double energy = x[0] * x[0] + x[1] * x[1];
    CHECK(std::abs(energy - 1.0) < 1e-6);
}
//=============================================================================
TEST_CASE("stiff one-step solvers locate a zero crossing on their dense output")
{
    for (const char* name : { "ode23s", "ode23t", "ode23tb" }) {
        SolverOptions opts;
        opts.name = name;
        opts.relTol = 1e-6;
        opts.absTol = { 1e-9 };
        SimDiagnostic diag;
        auto s = makeSolverBackend(opts, diag);
        REQUIRE(s != nullptr);
        // x' = -1, x(0) = 1: the surface g = x crosses zero at t = 1.
        OdeProblem p;
        p.nx = 1;
        p.ng = 1;
        p.x0 = { 1.0 };
        p.rhs = [](double, const double*, double* xdot) {
            xdot[0] = -1.0;
            return true;
        };
        p.roots = [](double, const double* x, double* g) {
            g[0] = x[0];
            return true;
        };
        REQUIRE(s->init(p, opts, diag));
        std::vector<double> x = p.x0;
        auto res = s->advanceTo(3.0, x.data());
        REQUIRE(res.status == AdvanceStatus::RootFound);
        nflow_tests::checkClose(res.t, 1.0, 1e-9);
        CHECK(std::abs(x[0]) < 1e-9);
        double xi = 0.0;
        CHECK(s->interpolate(0.5 * res.t, &xi));
    }
}
//=============================================================================
TEST_CASE("stiff one-step solvers respect a scheduled stop time")
{
    // A step source at t = 0.5 jumps the derivative; setStopTime keeps the
    // solver from stepping over it.
    for (const char* name : { "ode23s", "ode23t", "ode23tb" }) {
        SolverOptions opts;
        opts.name = name;
        SimDiagnostic diag;
        auto s = makeSolverBackend(opts, diag);
        REQUIRE(s != nullptr);
        OdeProblem p;
        p.nx = 1;
        p.x0 = { 0.0 };
        p.rhs = [](double t, const double*, double* xdot) {
            xdot[0] = (t < 0.5) ? 0.0 : 1.0;
            return true;
        };
        REQUIRE(s->init(p, opts, diag));
        std::vector<double> x = p.x0;
        s->setStopTime(0.5);
        auto res = s->advanceTo(0.5, x.data());
        REQUIRE(res.status == AdvanceStatus::ReachedStop);
        SimDiagnostic d2;
        s->reinit(0.5, x.data(), d2);
        res = s->advanceTo(1.0, x.data());
        REQUIRE(res.status == AdvanceStatus::ReachedStop);
        nflow_tests::checkClose(x[0], 0.5, 1e-6);
    }
}
//=============================================================================
TEST_CASE("sparse finite-difference Jacobian: pattern, groups and values")
{
    // Tridiagonal chain x_i' = -2 x_i + x_{i-1} + x_{i+1} + 0.1 x_i^2: three
    // column groups whatever the size.
    const int n = 60;
    auto rhs = [n](double, const double* x, double* f) {
        for (int i = 0; i < n; ++i) {
            const double left = (i > 0) ? x[i - 1] : 0.0;
            const double right = (i + 1 < n) ? x[i + 1] : 0.0;
            f[i] = -2.0 * x[i] + left + right + 0.1 * x[i] * x[i];
        }
        return true;
    };
    std::vector<double> x0(static_cast<size_t>(n));
    for (int i = 0; i < n; ++i) {
        x0[static_cast<size_t>(i)] = 0.5 + 0.01 * i;
    }
    Nelson::NFlow::SparseFdJacobian sj;
    REQUIRE(sj.init(rhs, n, 0.0, x0.data()));
    CHECK(sj.nonzeros() == 3 * n - 2);
    CHECK(sj.groups() == 3);
    std::vector<double> J(static_cast<size_t>(n * n), 0.0);
    REQUIRE(sj.evaluate(rhs, 0.0, x0.data(), nullptr, J.data()));
    double worst = 0.0;
    for (int i = 0; i < n; ++i) {
        for (int j = 0; j < n; ++j) {
            double exact = 0.0;
            if (i == j) {
                exact = -2.0 + 0.2 * x0[static_cast<size_t>(i)];
            } else if (std::abs(i - j) == 1) {
                exact = 1.0;
            }
            worst = std::max(worst, std::abs(J[static_cast<size_t>(i * n + j)] - exact));
        }
    }
    CHECK(worst < 1e-6);
}
//=============================================================================
TEST_CASE("sparse finite-difference Jacobian keeps an entry that vanishes at x0")
{
    // f0 = x0 * x1 with x1(0) = 0: df0/dx0 = x1 is zero at x0 only.
    auto rhs = [](double, const double* x, double* f) {
        f[0] = x[0] * x[1];
        f[1] = -x[1];
        return true;
    };
    const double x0[2] = { 1.0, 0.0 };
    Nelson::NFlow::SparseFdJacobian sj;
    REQUIRE(sj.init(rhs, 2, 0.0, x0));
    bool found = false;
    for (int r : sj.columnRows(0)) {
        found = found || (r == 0);
    }
    CHECK(found);
    bool found01 = false;
    for (int r : sj.columnRows(1)) {
        found01 = found01 || (r == 0);
    }
    CHECK(found01);
}
//=============================================================================
TEST_CASE("stiff solvers give the same Robertson result with a sparse Jacobian")
{
    for (const char* name : { "ode23s", "ode23t", "ode23tb" }) {
        const bool fixed = false;
        std::vector<double> results[2];
        for (int sparse = 0; sparse < 2; ++sparse) {
            SolverOptions opts;
            opts.name = name;
            opts.relTol = 1e-6;
            opts.absTol = { 1e-10 };
            if (fixed) {
                opts.fixedStep = 0.01;
            }
            SimDiagnostic diag;
            auto s = makeSolverBackend(opts, diag);
            REQUIRE(s != nullptr);
            OdeProblem p = robertsonProblem();
            auto sj = std::make_shared<Nelson::NFlow::SparseFdJacobian>();
            if (sparse) {
                REQUIRE(sj->init(p.rhs, 3, 0.0, p.x0.data()));
                auto rhs = p.rhs;
                p.jac = [sj, rhs](double t, const double* x, double* J) {
                    return sj->evaluate(rhs, t, x, nullptr, J);
                };
            }
            REQUIRE(s->init(p, opts, diag));
            std::vector<double> x = p.x0;
            auto res = s->advanceTo(1.0, x.data());
            if (res.status != AdvanceStatus::ReachedStop) {
                std::cerr << name << " sparse=" << sparse << " " << res.diagnostic.code << " "
                          << res.diagnostic.message << " t=" << res.t << std::endl;
            }
            REQUIRE(res.status == AdvanceStatus::ReachedStop);
            results[sparse] = x;
        }
        for (int i = 0; i < 3; ++i) {
            const double a = results[0][static_cast<size_t>(i)];
            const double b = results[1][static_cast<size_t>(i)];
            CHECK(std::abs(a - b) <= 1e-6 * std::max(std::abs(a), 1e-6));
        }
    }
}
//=============================================================================
TEST_CASE("MaxConsecutiveMinStep accepts violations before the N-th")
{
    // x' = -1000 (x - cos t): MinStep far above what the tolerance needs.
    auto problem = []() {
        OdeProblem p;
        p.nx = 1;
        p.x0 = { 0.0 };
        p.rhs = [](double t, const double* x, double* f) {
            f[0] = 50.0 * std::cos(50.0 * t) * (1.0 + x[0] * 0.0);
            return true;
        };
        return p;
    };
    for (const char* name : { "ode45", "ode23", "ode23s", "ode23tb" }) {
        for (int limit : { 1, 1000000 }) {
            SolverOptions opts;
            opts.name = name;
            opts.relTol = 1e-10;
            opts.absTol = { 1e-12 };
            opts.minStep = 0.05;
            opts.maxConsecutiveMinStep = limit;
            SimDiagnostic diag;
            auto s = makeSolverBackend(opts, diag);
            REQUIRE(s != nullptr);
            OdeProblem p = problem();
            REQUIRE(s->init(p, opts, diag));
            std::vector<double> x = p.x0;
            auto res = s->advanceTo(1.0, x.data());
            if (limit == 1) {
                CHECK(res.status == AdvanceStatus::Failed);
                CHECK(res.diagnostic.code == "solver.min_step");
            } else {
                CHECK(res.status == AdvanceStatus::ReachedStop);
            }
        }
    }
}
//=============================================================================
TEST_CASE("ode1be gives the same result with a sparse Jacobian on a stiff chain")
{
    const int n = 60;
    auto rhs = [n](double, const double* x, double* f) {
        for (int i = 0; i < n; ++i) {
            const double left = (i > 0) ? x[i - 1] : 1.0;
            const double right = (i + 1 < n) ? x[i + 1] : 0.0;
            f[i] = 400.0 * (left - 2.0 * x[i] + right) - x[i] * x[i];
        }
        return true;
    };
    std::vector<double> results[2];
    for (int sparse = 0; sparse < 2; ++sparse) {
        SolverOptions opts;
        opts.name = "ode1be";
        opts.fixedStep = 0.01;
        SimDiagnostic diag;
        auto s = makeSolverBackend(opts, diag);
        REQUIRE(s != nullptr);
        OdeProblem p;
        p.nx = n;
        p.x0.assign(static_cast<size_t>(n), 0.0);
        p.rhs = rhs;
        auto sj = std::make_shared<Nelson::NFlow::SparseFdJacobian>();
        if (sparse) {
            REQUIRE(sj->init(p.rhs, n, 0.0, p.x0.data()));
            CHECK(sj->groups() == 3);
            p.jac = [sj, rhs](double t, const double* x, double* J) {
                return sj->evaluate(rhs, t, x, nullptr, J);
            };
        }
        REQUIRE(s->init(p, opts, diag));
        std::vector<double> x = p.x0;
        auto res = s->advanceTo(1.0, x.data());
        REQUIRE(res.status == AdvanceStatus::ReachedStop);
        results[sparse] = x;
    }
    double worst = 0.0;
    for (int i = 0; i < n; ++i) {
        worst = std::max(worst,
            std::abs(results[0][static_cast<size_t>(i)] - results[1][static_cast<size_t>(i)]));
    }
    CHECK(worst < 1e-8);
}
//=============================================================================
