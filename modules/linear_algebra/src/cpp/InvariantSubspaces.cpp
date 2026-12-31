//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include <complex>
#include <limits>
#include <vector>
#include <Eigen/Dense>
#include "InvariantSubspaces.hpp"
#include "LapackPrototypes.hpp"
#include "SchurHelpers.hpp"
#include "Error.hpp"
//=============================================================================
#if !defined(EIGEN_USE_MKL)
#define LAPACK_dtrsyl LAPACK_GLOBAL(dtrsyl, DTRSYL)
#define LAPACK_dtrexc LAPACK_GLOBAL(dtrexc, DTREXC)
extern "C"
{
    void
    LAPACK_dtrsyl(char*, char*, lapack_int*, lapack_int*, lapack_int*, double*, lapack_int*,
        double*, lapack_int*, double*, lapack_int*, double*, lapack_int*);
    void
    LAPACK_dtrexc(char*, lapack_int*, double*, lapack_int*, double*, lapack_int*, lapack_int*,
        lapack_int*, double*, lapack_int*);
}
typedef LAPACK_dgges_select SelectEigenvalue;
#else
typedef MKL_D_SELECT3 SelectEigenvalue;
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
static lapack_int
selectLeftHalfPlane(const double* alphar, const double* /*alphai*/, const double* beta)
{
    return *beta != 0 && (*alphar < 0) == (*beta > 0) && *alphar != 0;
}
//=============================================================================
static lapack_int
selectOutsideUnitCircle(const double* alphar, const double* alphai, const double* beta)
{
    return std::hypot(*alphar, *alphai) > std::abs(*beta);
}
//=============================================================================
using Matrix = Eigen::MatrixXd;
//=============================================================================
struct RiccatiData
{
    Matrix A, B, Q, R, S, E;
    bool isDiscrete;
};
//=============================================================================
static Matrix
toMatrix(const ArrayOf& value, Eigen::Index rows, Eigen::Index columns)
{
    if (value.isSparse() || value.isComplex()) {
        RaiseError("Real full matrices expected.", "Nelson:linear_algebra:realMatrixExpected");
    }
    if (static_cast<Eigen::Index>(value.rows()) != rows
        || static_cast<Eigen::Index>(value.columns()) != columns) {
        RaiseError("Matrix dimensions must agree.", "Nelson:linear_algebra:wrongSize");
    }
    ArrayOf converted = value;
    converted.promoteType(NLS_DOUBLE);
    return Eigen::Map<const Matrix>(
        static_cast<const double*>(converted.dataPointer()), rows, columns);
}
//=============================================================================
// Powers of two that balance states against costates
static Eigen::VectorXd
costateScaling(const Matrix& H, const Matrix& J, lapack_int n)
{
    lapack_int size = 2 * n;
    Matrix M = H.topLeftCorner(size, size).cwiseAbs() + J.topLeftCorner(size, size).cwiseAbs();
    M.diagonal().setZero();
    char job = 'S';
    lapack_int ilo = 0, ihi = 0, info = 0;
    std::vector<double> d(size);
    LAPACK_dgebal(&job, &size, M.data(), &size, &ilo, &ihi, d.data(), &info);
    Eigen::VectorXd s(n);
    for (lapack_int k = 0; k < n; ++k) {
        s[k] = std::exp2(std::round((std::log2(d[k]) - std::log2(d[n + k])) / 2));
    }
    return s;
}
//=============================================================================
// Returns H and J with the m input columns removed by an orthogonal transformation
static void
compressPencil(Matrix& H, Matrix& J, lapack_int n, lapack_int m)
{
    lapack_int rows = 2 * n + m, columns = 2 * n, info = 0, lwork = 64 * (rows + 1);
    if (m == 0) {
        return;
    }
    Matrix V = H.rightCols(m);
    Matrix left = H.leftCols(columns);
    Matrix right = J.leftCols(columns);
    std::vector<double> tau(m), work(lwork);
    LAPACK_dgeqrf(&rows, &m, V.data(), &rows, tau.data(), work.data(), &lwork, &info);
    char side = 'L', trans = 'T';
    for (Matrix* part : { &left, &right }) {
        LAPACK_dormqr(&side, &trans, &rows, &columns, &m, V.data(), &rows, tau.data(),
            part->data(), &rows, work.data(), &lwork, &info);
    }
    H = left.bottomRows(columns);
    J = right.bottomRows(columns);
}
//=============================================================================
// Right Schur vectors of A - lambda B with the selected eigenvalues first
static lapack_int
orderedQz(Matrix& A, Matrix& B, Matrix& Z, std::vector<std::complex<double>>& values,
    bool outsideUnitCircle)
{
    lapack_int n = static_cast<lapack_int>(A.rows());
    char jobLeft = 'N', jobRight = 'V', sort = 'S';
    SelectEigenvalue select = reinterpret_cast<SelectEigenvalue>(
        outsideUnitCircle ? selectOutsideUnitCircle : selectLeftHalfPlane);
    std::vector<double> alphar(n), alphai(n), beta(n);
    std::vector<lapack_int> bwork(n);
    double unused = 0, query = 0;
    lapack_int one = 1, lwork = -1, sdim = 0, info = 0;
    Z.resize(n, n);
    LAPACK_dgges(&jobLeft, &jobRight, &sort, select, &n, A.data(), &n, B.data(), &n, &sdim,
        alphar.data(), alphai.data(), beta.data(), &unused, &one, Z.data(), &n, &query, &lwork,
        bwork.data(), &info);
    lwork = std::max<lapack_int>(8 * n + 16, static_cast<lapack_int>(query));
    std::vector<double> work(lwork);
    LAPACK_dgges(&jobLeft, &jobRight, &sort, select, &n, A.data(), &n, B.data(), &n, &sdim,
        alphar.data(), alphai.data(), beta.data(), &unused, &one, Z.data(), &n, work.data(),
        &lwork, bwork.data(), &info);
    values.resize(n);
    for (lapack_int k = 0; k < n; ++k) {
        values[k] = { alphar[k] / beta[k], alphai[k] / beta[k] };
    }
    // n + 2 only reports that rounding changed the selection after reordering
    return (info != 0 && info != n + 2) ? -1 : sdim;
}
//=============================================================================
// Residual of the equation at X, its relative size and the closed loop matrix
static double
riccatiResidual(const RiccatiData& d, const Matrix& X, Matrix& residual, Matrix& closedLoop)
{
    Matrix XE = X * d.E;
    Matrix G, T1, T2;
    if (d.isDiscrete) {
        Matrix XA = X * d.A;
        Matrix coupling = d.B.transpose() * XA + d.S.transpose();
        G = (d.B.transpose() * X * d.B + d.R).partialPivLu().solve(coupling);
        T1 = d.A.transpose() * XA - d.E.transpose() * XE;
        T2 = coupling.transpose() * G;
    } else {
        Matrix coupling = d.B.transpose() * XE + d.S.transpose();
        G = d.R.partialPivLu().solve(coupling);
        T1 = d.A.transpose() * XE;
        T1 += T1.transpose().eval();
        T2 = coupling.transpose() * G;
    }
    residual = T1 - T2 + d.Q;
    closedLoop = d.A - d.B * G;
    double scale = T1.norm() + T2.norm() + d.Q.norm();
    return scale > 0 ? residual.norm() / scale : 0;
}
//=============================================================================
// Solves C' * Z + Z * C = F
static bool
solveLyapunov(Matrix C, const Matrix& F, Matrix& Z)
{
    lapack_int n = static_cast<lapack_int>(C.rows());
    char jobvs = 'V', sort = 'N';
    lapack_int sdim = 0, info = 0, lwork = 64 * n;
    std::vector<double> wr(n), wi(n), work(lwork);
    Matrix U(n, n);
    LAPACK_dgees(&jobvs, &sort, nullptr, &n, C.data(), &n, &sdim, wr.data(), wi.data(), U.data(),
        &n, work.data(), &lwork, nullptr, &info);
    if (info != 0) {
        return false;
    }
    Matrix Y = U.transpose() * F * U;
    char transposed = 'T', plain = 'N';
    lapack_int isgn = 1;
    double scale = 1;
    LAPACK_dtrsyl(&transposed, &plain, &isgn, &n, &n, C.data(), &n, C.data(), &n, Y.data(), &n,
        &scale, &info);
    if (info != 0 || scale == 0) {
        return false;
    }
    Z = U * (Y / scale) * U.transpose();
    return true;
}
//=============================================================================
// Eigen threads compete with the BLAS threads and slow down the QZ step
struct SingleEigenThread
{
    int previous = Eigen::nbThreads();
    SingleEigenThread() { Eigen::setNbThreads(1); }
    ~SingleEigenThread() { Eigen::setNbThreads(previous); }
};
//=============================================================================
// Rejects a wrong solution; an inaccurate one must still give a stable closed loop
static bool
isAcceptable(const RiccatiData& d, const Matrix& X)
{
    Matrix residual, closedLoop;
    double error = riccatiResidual(d, X, residual, closedLoop);
    if (!(error <= 1e-6)) {
        return false;
    }
    if (error <= 1e-8) {
        return true;
    }
    Eigen::EigenSolver<Matrix> solver(d.E.partialPivLu().solve(closedLoop), false);
    auto values = solver.eigenvalues();
    return d.isDiscrete ? values.cwiseAbs().maxCoeff() < 1 : values.real().maxCoeff() < 0;
}
//=============================================================================
// Newton steps, kept only while they reduce the residual
static void
refineSolution(const RiccatiData& d, Matrix& X)
{
    Matrix residual, closedLoop;
    double error = riccatiResidual(d, X, residual, closedLoop);
    Eigen::PartialPivLU<Matrix> luE(d.E);
    for (int step = 0; step < 3 && error > 1e-9; ++step) {
        Matrix correction;
        Eigen::PartialPivLU<Matrix> luTransposedE(d.E.transpose());
        if (d.isDiscrete) {
            // Bilinear transform of the Stein equation into a Lyapunov one
            Matrix Am = luTransposedE.solve(closedLoop.transpose()).transpose();
            Matrix identity = Matrix::Identity(Am.rows(), Am.cols());
            Eigen::PartialPivLU<Matrix> lu((Am + identity).transpose());
            Matrix C = lu.solve((Am - identity).transpose()).transpose();
            Matrix F = lu.solve(lu.solve(residual).transpose()).transpose();
            if (!solveLyapunov(C, -2 * F, correction)) {
                return;
            }
        } else if (!solveLyapunov(luE.solve(closedLoop), -residual, correction)) {
            return;
        }
        // Z = E' * dX * E
        Matrix dX = luTransposedE.solve(correction);
        dX = luTransposedE.solve(dX.transpose()).transpose();
        Matrix candidate = X + (dX + dX.transpose()) / 2;
        Matrix nextResidual, nextClosedLoop;
        double nextError = riccatiResidual(d, candidate, nextResidual, nextClosedLoop);
        if (!(nextError < error / 2)) {
            return;
        }
        X = candidate;
        residual = nextResidual;
        closedLoop = nextClosedLoop;
        error = nextError;
    }
}
//=============================================================================
ArrayOfVector
SolveRiccati(const ArrayOf& A, const ArrayOf& B, const ArrayOf& Q, const ArrayOf& R,
    const ArrayOf& S, const ArrayOf& E, bool isDiscrete)
{
    lapack_int n = static_cast<lapack_int>(A.rows());
    lapack_int m = static_cast<lapack_int>(B.columns());
    SingleEigenThread singleThread;
    RiccatiData d;
    d.isDiscrete = isDiscrete;
    d.A = toMatrix(A, n, n);
    d.B = toMatrix(B, n, m);
    d.Q = toMatrix(Q, n, n);
    d.R = toMatrix(R, m, m);
    d.S = S.isEmpty() ? Matrix::Zero(n, m).eval() : toMatrix(S, n, m);
    d.E = E.isEmpty() ? Matrix::Identity(n, n).eval() : toMatrix(E, n, n);

    lapack_int size = 2 * n + m;
    Matrix H = Matrix::Zero(size, size);
    Matrix J = Matrix::Zero(size, size);
    H.block(0, 0, n, n) = d.A;
    H.block(0, 2 * n, n, m) = d.B;
    H.block(n, 0, n, n) = -d.Q;
    H.block(n, 2 * n, n, m) = -d.S;
    H.block(2 * n, 0, m, n) = d.S.transpose();
    H.block(2 * n, 2 * n, m, m) = d.R;
    J.block(0, 0, n, n) = d.E;
    if (isDiscrete) {
        H.block(n, n, n, n) = d.E.transpose();
        J.block(n, n, n, n) = d.A.transpose();
        J.block(2 * n, n, m, n) = -d.B.transpose();
    } else {
        H.block(n, n, n, n) = -d.A.transpose();
        H.block(2 * n, n, m, n) = d.B.transpose();
        J.block(n, n, n, n) = d.E.transpose();
    }

    ArrayOf X = ArrayOf::doubleMatrix2d(n, n);
    ArrayOf L(NLS_DCOMPLEX, Dimensions(n, 1),
        ArrayOf::allocateArrayOf(NLS_DCOMPLEX, n, stringVector(), false));
    bool solved = n == 0;
    if (n > 0) {
        // Scale states and costates by reciprocal powers of two
        Eigen::VectorXd s = costateScaling(H, J, n);
        Eigen::VectorXd left(size), right(size);
        left << s.cwiseInverse(), s, Eigen::VectorXd::Ones(m);
        right << s, s.cwiseInverse(), Eigen::VectorXd::Ones(m);
        H = left.asDiagonal() * H * right.asDiagonal();
        J = left.asDiagonal() * J * right.asDiagonal();
        compressPencil(H, J, n, m);

        Matrix Z;
        std::vector<std::complex<double>> values;
        // Swapping the discrete pencil needs much less eigenvalue reordering
        lapack_int count = isDiscrete ? orderedQz(J, H, Z, values, true)
                                      : orderedQz(H, J, Z, values, false);
        Matrix Es = s.cwiseInverse().asDiagonal() * d.E * s.asDiagonal();
        Matrix U1 = Es * Z.topLeftCorner(n, n);
        Eigen::PartialPivLU<Matrix> lu(U1.transpose());
        solved = count == n && lu.rcond() >= std::numeric_limits<double>::epsilon();
        if (solved) {
            Matrix solution = lu.solve(Z.block(n, 0, n, n).transpose()).transpose();
            solution = s.cwiseInverse().asDiagonal() * solution * s.cwiseInverse().asDiagonal();
            solution = ((solution + solution.transpose()) / 2).eval();
            refineSolution(d, solution);
            solved = isAcceptable(d, solution);
            Eigen::Map<Matrix>(schurData<double>(X), n, n) = solution;
            auto* l = schurData<std::complex<double>>(L);
            for (lapack_int k = 0; k < n; ++k) {
                l[k] = isDiscrete ? 1. / values[k] : values[k];
            }
        }
    }
    ArrayOf ok = ArrayOf::doubleMatrix2d(1, 1);
    *schurData<double>(ok) = solved ? 1 : 0;
    ArrayOfVector retval;
    retval << X << L << ok;
    return retval;
}
//=============================================================================
// Size of the diagonal block of a real Schur matrix starting at column k
static lapack_int
blockSize(const double* t, lapack_int n, lapack_int k)
{
    return (k + 1 < n && t[(k + 1) + k * n] != 0) ? 2 : 1;
}
//=============================================================================
static std::complex<double>
blockEigenvalue(const double* t, lapack_int n, lapack_int k)
{
    if (blockSize(t, n, k) == 1) {
        return { t[k + k * n], 0 };
    }
    double imaginary = std::sqrt(std::abs(t[k + (k + 1) * n]))
        * std::sqrt(std::abs(t[(k + 1) + k * n]));
    return { t[k + k * n], imaginary };
}
//=============================================================================
// Solves A11 * P - P * A22 = -A12, returns false when P is too large
static bool
solveCoupling(double* t, lapack_int n, lapack_int start, lapack_int size, double condMax,
    std::vector<double>& p)
{
    lapack_int rest = n - start - size;
    p.resize(static_cast<size_t>(size) * rest);
    for (lapack_int j = 0; j < rest; ++j) {
        for (lapack_int i = 0; i < size; ++i) {
            p[i + j * size] = -t[(start + i) + (start + size + j) * n];
        }
    }
    char trans = 'N';
    lapack_int isgn = -1, info = 0;
    double scale = 1;
    LAPACK_dtrsyl(&trans, &trans, &isgn, &size, &rest, t + start + start * n, &n,
        t + (start + size) * (n + 1), &n, p.data(), &size, &scale, &info);
    if (info != 0 || scale == 0) {
        return false;
    }
    for (double& value : p) {
        value /= scale;
        if (!(std::abs(value) <= condMax)) {
            return false;
        }
    }
    return true;
}
//=============================================================================
// Moves the block starting at column k to start at column target
static bool
moveBlock(double* t, double* x, lapack_int n, lapack_int k, lapack_int target,
    std::vector<double>& work)
{
    if (k == target) {
        return true;
    }
    char compq = 'V';
    lapack_int from = k + 1, to = target + 1, info = 0;
    LAPACK_dtrexc(&compq, &n, t, &n, x, &n, &from, &to, work.data(), &info);
    return info == 0;
}
//=============================================================================
ArrayOfVector
BlockDiagonalSchur(ArrayOf A, double condMax)
{
    A.promoteType(NLS_DOUBLE);
    lapack_int n = static_cast<lapack_int>(A.rows());
    A.ensureSingleOwner();
    double* t = schurData<double>(A);
    ArrayOf X = ArrayOf::doubleMatrix2d(n, n);
    double* x = schurData<double>(X);
    std::vector<double> sizes;
    if (n > 0) {
        char jobvs = 'V', sort = 'N';
        lapack_int sdim = 0, info = 0, lwork = -1;
        std::vector<double> wr(n), wi(n);
        double query = 0;
        LAPACK_dgees(&jobvs, &sort, nullptr, &n, t, &n, &sdim, wr.data(), wi.data(), x, &n, &query,
            &lwork, nullptr, &info);
        lwork = std::max<lapack_int>(4 * n, static_cast<lapack_int>(query));
        std::vector<double> work(lwork);
        LAPACK_dgees(&jobvs, &sort, nullptr, &n, t, &n, &sdim, wr.data(), wi.data(), x, &n,
            work.data(), &lwork, nullptr, &info);
        if (info != 0) {
            RaiseError("Schur decomposition failed.", "Nelson:linear_algebra:schurFailed");
        }
    }
    std::vector<double> p, work(n);
    // Eigenvalues closer than this stay in the same block
    double largest = 0;
    for (lapack_int k = 0; k < n; k += blockSize(t, n, k)) {
        largest = std::max(largest, std::abs(blockEigenvalue(t, n, k)));
    }
    double threshold = std::sqrt(std::sqrt(std::numeric_limits<double>::epsilon() / 2)) * largest;
    lapack_int start = 0;
    while (start < n) {
        lapack_int size = blockSize(t, n, start);
        std::complex<double> first = blockEigenvalue(t, n, start);
        for (lapack_int k = start + size; k < n;) {
            lapack_int added = blockSize(t, n, k);
            if (std::abs(first - blockEigenvalue(t, n, k)) <= threshold
                && moveBlock(t, x, n, k, start + size, work)) {
                size += added;
            }
            k += added;
        }
        while (start + size < n && !solveCoupling(t, n, start, size, condMax, p)) {
            // Move the block closest to the cluster mean next to the cluster
            std::complex<double> sum = 0;
            for (lapack_int k = start; k < start + size; k += blockSize(t, n, k)) {
                sum += blockEigenvalue(t, n, k) * static_cast<double>(blockSize(t, n, k));
            }
            std::complex<double> mean = sum / static_cast<double>(size);
            lapack_int closest = start + size;
            double best = -1;
            for (lapack_int k = start + size; k < n; k += blockSize(t, n, k)) {
                double distance = std::abs(blockEigenvalue(t, n, k) - mean);
                if (best < 0 || distance < best) {
                    best = distance;
                    closest = k;
                }
            }
            lapack_int added = blockSize(t, n, closest);
            // A failed swap leaves the blocks in place, so take all up to the chosen one
            if (!moveBlock(t, x, n, closest, start + size, work)) {
                added = closest + added - start - size;
            }
            size += added;
        }
        lapack_int rest = n - start - size;
        if (rest > 0) {
            // X(:, rest) += X(:, block) * P, then drop the coupling block
            for (lapack_int j = 0; j < rest; ++j) {
                for (lapack_int k = 0; k < size; ++k) {
                    double factor = p[k + j * size];
                    for (lapack_int i = 0; i < n; ++i) {
                        x[i + (start + size + j) * n] += x[i + (start + k) * n] * factor;
                    }
                }
                for (lapack_int i = 0; i < size; ++i) {
                    t[(start + i) + (start + size + j) * n] = 0;
                }
            }
        }
        // Scale the columns of X to unit norm, keeping the similarity
        for (lapack_int j = start; j < start + size; ++j) {
            double norm = 0;
            for (lapack_int i = 0; i < n; ++i) {
                norm = std::hypot(norm, x[i + j * n]);
            }
            if (norm > std::numeric_limits<double>::min()) {
                for (lapack_int i = 0; i < n; ++i) {
                    x[i + j * n] /= norm;
                }
                for (lapack_int k = start; k < start + size; ++k) {
                    t[j + k * n] *= norm;
                }
                for (lapack_int k = start; k < start + size; ++k) {
                    t[k + j * n] /= norm;
                }
            }
        }
        sizes.push_back(static_cast<double>(size));
        start += size;
    }
    ArrayOf blocks = ArrayOf::doubleMatrix2d(sizes.size(), 1);
    std::copy(sizes.begin(), sizes.end(), schurData<double>(blocks));
    ArrayOfVector retval;
    retval << X << A << blocks;
    return retval;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
