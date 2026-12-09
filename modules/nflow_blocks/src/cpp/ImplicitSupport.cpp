//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ImplicitSupport.hpp"
#include <cmath>
#include <limits>
#include <algorithm>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace implicit {
        //=============================================================================
        bool
        DenseLU::factor(const std::vector<double>& a, int n)
        {
            n_ = n;
            lu_ = a;
            piv_.assign(static_cast<size_t>(n), 0);
            double maxAbs = 0.0;
            for (double v : lu_) {
                maxAbs = std::max(maxAbs, std::abs(v));
            }
            const double tiny = std::numeric_limits<double>::epsilon()
                * (maxAbs > 0.0 ? maxAbs : 1.0) * static_cast<double>(std::max(n, 1));
            for (int k = 0; k < n; ++k) {
                int p = k;
                double best = std::abs(lu_[static_cast<size_t>(k * n + k)]);
                for (int i = k + 1; i < n; ++i) {
                    const double v = std::abs(lu_[static_cast<size_t>(i * n + k)]);
                    if (v > best) {
                        best = v;
                        p = i;
                    }
                }
                piv_[static_cast<size_t>(k)] = p;
                if (best <= tiny) {
                    return false;
                }
                if (p != k) {
                    for (int j = 0; j < n; ++j) {
                        std::swap(lu_[static_cast<size_t>(k * n + j)],
                            lu_[static_cast<size_t>(p * n + j)]);
                    }
                }
                const double pivot = lu_[static_cast<size_t>(k * n + k)];
                for (int i = k + 1; i < n; ++i) {
                    double& lik = lu_[static_cast<size_t>(i * n + k)];
                    lik /= pivot;
                    if (lik != 0.0) {
                        for (int j = k + 1; j < n; ++j) {
                            lu_[static_cast<size_t>(i * n + j)]
                                -= lik * lu_[static_cast<size_t>(k * n + j)];
                        }
                    }
                }
            }
            return true;
        }
        //=============================================================================
        void
        DenseLU::solve(double* b) const
        {
            const int n = n_;
            for (int k = 0; k < n; ++k) {
                const int p = piv_[static_cast<size_t>(k)];
                if (p != k) {
                    std::swap(b[k], b[p]);
                }
            }
            for (int i = 1; i < n; ++i) {
                double acc = b[i];
                for (int j = 0; j < i; ++j) {
                    acc -= lu_[static_cast<size_t>(i * n + j)] * b[j];
                }
                b[i] = acc;
            }
            for (int i = n - 1; i >= 0; --i) {
                double acc = b[i];
                for (int j = i + 1; j < n; ++j) {
                    acc -= lu_[static_cast<size_t>(i * n + j)] * b[j];
                }
                b[i] = acc / lu_[static_cast<size_t>(i * n + i)];
            }
        }
        //=============================================================================
        double
        absTolAt(const std::vector<double>& absTol, int i, double defaultValue)
        {
            if (absTol.empty()) {
                return defaultValue;
            }
            if (absTol.size() == 1) {
                return absTol[0] > 0.0 ? absTol[0] : defaultValue;
            }
            const double v = (i < static_cast<int>(absTol.size())) ? absTol[static_cast<size_t>(i)]
                                                                   : absTol.back();
            return v > 0.0 ? v : defaultValue;
        }
        //=============================================================================
        bool
        evalJacobian(const OdeProblem& problem, double t, const double* x, const double* f0,
            double threshold, std::vector<double>& J, long* rhsEvals)
        {
            const int n = problem.nx;
            J.assign(static_cast<size_t>(n) * static_cast<size_t>(n), 0.0);
            if (n == 0) {
                return true;
            }
            if (problem.jac) {
                return problem.jac(t, x, J.data());
            }
            const double sqrtEps = std::sqrt(std::numeric_limits<double>::epsilon());
            const double thr = threshold > 0.0 ? threshold : 1e-8;
            std::vector<double> xp(x, x + n);
            std::vector<double> fp(static_cast<size_t>(n), 0.0);
            for (int j = 0; j < n; ++j) {
                const double xj = x[j];
                double del = sqrtEps * std::max(std::abs(xj), thr);
                if (xj < 0.0) {
                    del = -del;
                }
                xp[static_cast<size_t>(j)] = xj + del;
                del = xp[static_cast<size_t>(j)] - xj; // exactly representable increment
                if (rhsEvals) {
                    ++(*rhsEvals);
                }
                if (!problem.rhs(t, xp.data(), fp.data())) {
                    return false;
                }
                for (int i = 0; i < n; ++i) {
                    J[static_cast<size_t>(i * n + j)] = (fp[static_cast<size_t>(i)] - f0[i]) / del;
                }
                xp[static_cast<size_t>(j)] = xj;
            }
            return true;
        }
        //=============================================================================
        bool
        evalTimeDerivative(const OdeProblem& problem, double t, const double* x, const double* f0,
            std::vector<double>& dfdt, long* rhsEvals)
        {
            const int n = problem.nx;
            dfdt.assign(static_cast<size_t>(n), 0.0);
            if (n == 0) {
                return true;
            }
            const double sqrtEps = std::sqrt(std::numeric_limits<double>::epsilon());
            double del = sqrtEps * std::max(1.0, std::abs(t));
            const double tp = t + del;
            del = tp - t;
            std::vector<double> ft(static_cast<size_t>(n), 0.0);
            if (rhsEvals) {
                ++(*rhsEvals);
            }
            if (!problem.rhs(tp, x, ft.data())) {
                return false;
            }
            for (int i = 0; i < n; ++i) {
                dfdt[static_cast<size_t>(i)] = (ft[static_cast<size_t>(i)] - f0[i]) / del;
            }
            return true;
        }
        //=============================================================================
        void
        iterationMatrix(const std::vector<double>& J, int n, double gh, std::vector<double>& W)
        {
            W.assign(static_cast<size_t>(n) * static_cast<size_t>(n), 0.0);
            for (int i = 0; i < n; ++i) {
                for (int j = 0; j < n; ++j) {
                    W[static_cast<size_t>(i * n + j)] = -gh * J[static_cast<size_t>(i * n + j)];
                }
                W[static_cast<size_t>(i * n + i)] += 1.0;
            }
        }
        //=============================================================================
        double
        wrmsNorm(int n, const double* e, const double* a, const double* b, double rtol,
            const std::vector<double>& absTol, double defaultAbsTol)
        {
            if (n <= 0) {
                return 0.0;
            }
            double acc = 0.0;
            for (int i = 0; i < n; ++i) {
                const double sc = absTolAt(absTol, i, defaultAbsTol)
                    + rtol * std::max(std::abs(a[i]), std::abs(b[i]));
                const double r = (sc > 0.0) ? e[i] / sc : 0.0;
                acc += r * r;
            }
            return std::sqrt(acc / n);
        }
        //=============================================================================
        double
        maxScaledNorm(int n, const double* e, const double* a, double rtol,
            const std::vector<double>& absTol, double defaultAbsTol)
        {
            double m = 0.0;
            for (int i = 0; i < n; ++i) {
                const double sc = absTolAt(absTol, i, defaultAbsTol) + rtol * std::abs(a[i]);
                const double r = (sc > 0.0) ? std::abs(e[i]) / sc : 0.0;
                m = std::max(m, r);
            }
            return m;
        }
        //=============================================================================
    } // namespace implicit
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
