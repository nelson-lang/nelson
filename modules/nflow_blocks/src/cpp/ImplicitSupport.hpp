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
#include <vector>
#include "SolverBackend.hpp"
//=============================================================================
// Shared numerics of the native implicit solvers (ode1be, ode23s, ode23t,
// ode23tb): dense LU factorization with partial pivoting, the Jacobian of the
// shared OdeProblem RHS (analytic when OdeProblem::jac is set, else finite
// differences column by column), the time derivative df/dt, the iteration
// matrix W = I - gh*J and the weighted norms. Internal to nflow_blocks.
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace implicit {
        //=============================================================================
        // LU factorization of a dense n x n row-major matrix, partial pivoting.
        class DenseLU
        {
        public:
            // Factor a copy of `a`; false when the matrix is numerically singular.
            bool
            factor(const std::vector<double>& a, int n);
            // Solve A x = b in place (b holds x on return). factor() must have
            // succeeded.
            void
            solve(double* b) const;
            int
            size() const
            {
                return n_;
            }

        private:
            int n_ = 0;
            std::vector<double> lu_;
            std::vector<int> piv_;
        };
        //=============================================================================
        // Absolute tolerance of component i (absTol of size 1 or nx; default
        // when empty).
        double
        absTolAt(const std::vector<double>& absTol, int i, double defaultValue);
        //=============================================================================
        // Jacobian J = df/dx (row-major nx x nx) at (t, x), f0 = f(t, x). Uses
        // OdeProblem::jac when set, else forward differences with the column
        // increment sqrt(eps) * max(|x_j|, threshold). Counts the RHS
        // evaluations in *rhsEvals. False when the RHS reports a failure.
        bool
        evalJacobian(const OdeProblem& problem, double t, const double* x, const double* f0,
            double threshold, std::vector<double>& J, long* rhsEvals);
        //=============================================================================
        // Partial derivative df/dt at (t, x) by a forward difference (zero for
        // an autonomous RHS up to rounding).
        bool
        evalTimeDerivative(const OdeProblem& problem, double t, const double* x, const double* f0,
            std::vector<double>& dfdt, long* rhsEvals);
        //=============================================================================
        // W = I - gh * J, row-major.
        void
        iterationMatrix(const std::vector<double>& J, int n, double gh, std::vector<double>& W);
        //=============================================================================
        // Root-mean-square norm of e weighted by atol_i + rtol * max(|a_i|, |b_i|).
        double
        wrmsNorm(int n, const double* e, const double* a, const double* b, double rtol,
            const std::vector<double>& absTol, double defaultAbsTol);
        //=============================================================================
        // Max norm of e weighted by atol_i + rtol * |a_i| (Newton convergence).
        double
        maxScaledNorm(int n, const double* e, const double* a, double rtol,
            const std::vector<double>& absTol, double defaultAbsTol);
        //=============================================================================
    } // namespace implicit
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
