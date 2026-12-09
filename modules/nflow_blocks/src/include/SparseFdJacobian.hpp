//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <functional>
#include <vector>
#include "nlsNflow_blocks_exports.h"
//=============================================================================
// Sparse finite-difference Jacobian (SolverJacobianMethodControl
// 'SparsePerturbation'). The structural pattern of df/dx is detected once, from
// full finite differences at the initial state and at a shifted state; the
// columns are then grouped (no two columns of a group share a row), and each
// later Jacobian costs one RHS call per group instead of one per state.
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
#ifdef _MSC_VER
#pragma warning(push)
#pragma warning(disable : 4251) // private std::vector members of an exported class
#endif
    class NLSNFLOW_BLOCKS_IMPEXP SparseFdJacobian
    {
    public:
        using Rhs = std::function<bool(double t, const double* x, double* f)>;

        // Detects the pattern near (t0, x0). False when the RHS fails.
        bool
        init(const Rhs& rhs, int n, double t0, const double* x0);

        // Row-major n x n Jacobian at (t, x); f0 = f(t, x) (computed when null).
        bool
        evaluate(const Rhs& rhs, double t, const double* x, const double* f0, double* J) const;

        int
        size() const
        {
            return n_;
        }
        // Structural nonzeros.
        int
        nonzeros() const;
        // Column groups: RHS calls per Jacobian (plus one for f0).
        int
        groups() const
        {
            return static_cast<int>(groups_.size());
        }
        // Rows of column j that are structurally nonzero.
        const std::vector<int>&
        columnRows(int j) const
        {
            return colRows_[static_cast<size_t>(j)];
        }

    private:
        int n_ = 0;
        std::vector<std::vector<int>> colRows_;
        std::vector<std::vector<int>> groups_;
    };
#ifdef _MSC_VER
#pragma warning(pop)
#endif
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
