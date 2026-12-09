//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SparseFdJacobian.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace {
        double
        increment(double xj)
        {
            const double sqrtEps = std::sqrt(std::numeric_limits<double>::epsilon());
            double del = sqrtEps * std::max(std::abs(xj), 1e-6);
            if (xj < 0.0) {
                del = -del;
            }
            const double xp = xj + del;
            return xp - xj; // exactly representable increment
        }
    } // namespace
    //=============================================================================
    bool
    SparseFdJacobian::init(const Rhs& rhs, int n, double t0, const double* x0)
    {
        n_ = n;
        colRows_.assign(static_cast<size_t>(n), {});
        groups_.clear();
        if (n <= 0) {
            return true;
        }
        // Two base points: the initial state and a shifted one, so an entry that
        // vanishes at x0 only (a product with a zero state) is still found.
        std::vector<std::vector<char>> mark(
            static_cast<size_t>(n), std::vector<char>(static_cast<size_t>(n), 0));
        std::vector<double> base(x0, x0 + n);
        std::vector<double> f0(static_cast<size_t>(n)), fp(static_cast<size_t>(n));
        for (int pass = 0; pass < 2; ++pass) {
            if (pass == 1) {
                for (int j = 0; j < n; ++j) {
                    base[static_cast<size_t>(j)]
                        = x0[j] + 1e-3 * (1.0 + std::abs(x0[j])) * (1.0 + 0.1 * (j % 7));
                }
            }
            if (!rhs(t0, base.data(), f0.data())) {
                return false;
            }
            std::vector<double> xp = base;
            for (int j = 0; j < n; ++j) {
                const double xj = base[static_cast<size_t>(j)];
                const double del = increment(xj);
                xp[static_cast<size_t>(j)] = xj + del;
                if (!rhs(t0, xp.data(), fp.data())) {
                    return false;
                }
                xp[static_cast<size_t>(j)] = xj;
                for (int i = 0; i < n; ++i) {
                    if (fp[static_cast<size_t>(i)] != f0[static_cast<size_t>(i)]) {
                        mark[static_cast<size_t>(j)][static_cast<size_t>(i)] = 1;
                    }
                }
            }
        }
        for (int j = 0; j < n; ++j) {
            mark[static_cast<size_t>(j)][static_cast<size_t>(j)] = 1; // the diagonal always
            for (int i = 0; i < n; ++i) {
                if (mark[static_cast<size_t>(j)][static_cast<size_t>(i)]) {
                    colRows_[static_cast<size_t>(j)].push_back(i);
                }
            }
        }
        // Greedy grouping (Curtis-Powell-Reid): a column joins the first group
        // none of whose columns shares one of its rows.
        std::vector<std::vector<char>> rowUsed;
        for (int j = 0; j < n; ++j) {
            const std::vector<int>& rows = colRows_[static_cast<size_t>(j)];
            size_t g = 0;
            for (; g < groups_.size(); ++g) {
                bool clash = false;
                for (int r : rows) {
                    if (rowUsed[g][static_cast<size_t>(r)]) {
                        clash = true;
                        break;
                    }
                }
                if (!clash) {
                    break;
                }
            }
            if (g == groups_.size()) {
                groups_.emplace_back();
                rowUsed.emplace_back(static_cast<size_t>(n), 0);
            }
            groups_[g].push_back(j);
            for (int r : rows) {
                rowUsed[g][static_cast<size_t>(r)] = 1;
            }
        }
        return true;
    }
    //=============================================================================
    int
    SparseFdJacobian::nonzeros() const
    {
        size_t nz = 0;
        for (const auto& rows : colRows_) {
            nz += rows.size();
        }
        return static_cast<int>(nz);
    }
    //=============================================================================
    bool
    SparseFdJacobian::evaluate(
        const Rhs& rhs, double t, const double* x, const double* f0, double* J) const
    {
        const int n = n_;
        std::fill(J, J + static_cast<size_t>(n) * static_cast<size_t>(n), 0.0);
        if (n == 0) {
            return true;
        }
        std::vector<double> fBase;
        if (f0 == nullptr) {
            fBase.resize(static_cast<size_t>(n));
            if (!rhs(t, x, fBase.data())) {
                return false;
            }
            f0 = fBase.data();
        }
        std::vector<double> xp(x, x + n);
        std::vector<double> fp(static_cast<size_t>(n));
        std::vector<double> del(static_cast<size_t>(n), 0.0);
        for (const std::vector<int>& group : groups_) {
            for (int j : group) {
                del[static_cast<size_t>(j)] = increment(x[j]);
                xp[static_cast<size_t>(j)] = x[j] + del[static_cast<size_t>(j)];
            }
            if (!rhs(t, xp.data(), fp.data())) {
                return false;
            }
            for (int j : group) {
                xp[static_cast<size_t>(j)] = x[j];
                for (int i : colRows_[static_cast<size_t>(j)]) {
                    J[static_cast<size_t>(i) * static_cast<size_t>(n) + static_cast<size_t>(j)]
                        = (fp[static_cast<size_t>(i)] - f0[i]) / del[static_cast<size_t>(j)];
                }
            }
        }
        return true;
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
