//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GeneralizedSchurDecomposition.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "SchurHelpers.hpp"
#include <cmath>
//=============================================================================
namespace Nelson {
//=============================================================================
static lapack_int
gges(char job, lapack_int n, single* a, single* b, single* vsl, single* vsr)
{
    char sort = 'N';
    lapack_int sdim = 0, info = 0, lwork = -1;
    std::vector<single> alphar(n), alphai(n), beta(n);
    std::vector<lapack_int> bwork(n);
    single query {};
    LAPACK_sgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alphar.data(), alphai.data(),
        beta.data(), vsl, &n, vsr, &n, &query, &lwork, bwork.data(), &info);
    lwork = std::max<lapack_int>(8 * n + 16, static_cast<lapack_int>(query));
    std::vector<single> work(lwork);
    LAPACK_sgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alphar.data(), alphai.data(),
        beta.data(), vsl, &n, vsr, &n, work.data(), &lwork, bwork.data(), &info);
    return info;
}
//=============================================================================
static lapack_int
tgevc(lapack_int n, single* a, single* b, single* vl, single* vr)
{
    char side = 'B', howmny = 'B';
    lapack_int m = 0, info = 0;
    std::vector<single> work(6 * static_cast<size_t>(n));
    LAPACK_stgevc(
        &side, &howmny, nullptr, &n, a, &n, b, &n, vl, &n, vr, &n, &n, &m, work.data(), &info);
    return info;
}
//=============================================================================
static lapack_int
gges(char job, lapack_int n, double* a, double* b, double* vsl, double* vsr)
{
    char sort = 'N';
    lapack_int sdim = 0, info = 0, lwork = -1;
    std::vector<double> alphar(n), alphai(n), beta(n);
    std::vector<lapack_int> bwork(n);
    double query {};
    LAPACK_dgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alphar.data(), alphai.data(),
        beta.data(), vsl, &n, vsr, &n, &query, &lwork, bwork.data(), &info);
    lwork = std::max<lapack_int>(8 * n + 16, static_cast<lapack_int>(query));
    std::vector<double> work(lwork);
    LAPACK_dgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alphar.data(), alphai.data(),
        beta.data(), vsl, &n, vsr, &n, work.data(), &lwork, bwork.data(), &info);
    return info;
}
//=============================================================================
static lapack_int
tgevc(lapack_int n, double* a, double* b, double* vl, double* vr)
{
    char side = 'B', howmny = 'B';
    lapack_int m = 0, info = 0;
    std::vector<double> work(6 * static_cast<size_t>(n));
    LAPACK_dtgevc(
        &side, &howmny, nullptr, &n, a, &n, b, &n, vl, &n, vr, &n, &n, &m, work.data(), &info);
    return info;
}
//=============================================================================
static lapack_int
gges(char job, lapack_int n, singlecomplex* a, singlecomplex* b, singlecomplex* vsl,
    singlecomplex* vsr)
{
    char sort = 'N';
    lapack_int sdim = 0, info = 0, lwork = -1;
    std::vector<singlecomplex> alpha(n), beta(n);
    std::vector<single> rwork(8 * static_cast<size_t>(n));
    std::vector<lapack_int> bwork(n);
    singlecomplex query {};
    LAPACK_cgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alpha.data(), beta.data(),
        vsl, &n, vsr, &n, &query, &lwork, rwork.data(), bwork.data(), &info);
    lwork = std::max<lapack_int>(2 * n, static_cast<lapack_int>(query.real()));
    std::vector<singlecomplex> work(lwork);
    LAPACK_cgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alpha.data(), beta.data(),
        vsl, &n, vsr, &n, work.data(), &lwork, rwork.data(), bwork.data(), &info);
    return info;
}
//=============================================================================
static lapack_int
tgevc(lapack_int n, singlecomplex* a, singlecomplex* b, singlecomplex* vl, singlecomplex* vr)
{
    char side = 'B', howmny = 'B';
    lapack_int m = 0, info = 0;
    std::vector<singlecomplex> work(2 * static_cast<size_t>(n));
    std::vector<single> rwork(2 * static_cast<size_t>(n));
    LAPACK_ctgevc(&side, &howmny, nullptr, &n, a, &n, b, &n, vl, &n, vr, &n, &n, &m, work.data(),
        rwork.data(), &info);
    return info;
}
//=============================================================================
static lapack_int
gges(char job, lapack_int n, doublecomplex* a, doublecomplex* b, doublecomplex* vsl,
    doublecomplex* vsr)
{
    char sort = 'N';
    lapack_int sdim = 0, info = 0, lwork = -1;
    std::vector<doublecomplex> alpha(n), beta(n);
    std::vector<double> rwork(8 * static_cast<size_t>(n));
    std::vector<lapack_int> bwork(n);
    doublecomplex query {};
    LAPACK_zgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alpha.data(), beta.data(),
        vsl, &n, vsr, &n, &query, &lwork, rwork.data(), bwork.data(), &info);
    lwork = std::max<lapack_int>(2 * n, static_cast<lapack_int>(query.real()));
    std::vector<doublecomplex> work(lwork);
    LAPACK_zgges(&job, &job, &sort, nullptr, &n, a, &n, b, &n, &sdim, alpha.data(), beta.data(),
        vsl, &n, vsr, &n, work.data(), &lwork, rwork.data(), bwork.data(), &info);
    return info;
}
//=============================================================================
static lapack_int
tgevc(lapack_int n, doublecomplex* a, doublecomplex* b, doublecomplex* vl, doublecomplex* vr)
{
    char side = 'B', howmny = 'B';
    lapack_int m = 0, info = 0;
    std::vector<doublecomplex> work(2 * static_cast<size_t>(n));
    std::vector<double> rwork(2 * static_cast<size_t>(n));
    LAPACK_ztgevc(&side, &howmny, nullptr, &n, a, &n, b, &n, vl, &n, vr, &n, &n, &m, work.data(),
        rwork.data(), &info);
    return info;
}
//=============================================================================
template <typename T>
static ArrayOfVector
computeQZ(ArrayOf& A, ArrayOf& B, int nLhs)
{
    const size_t n = static_cast<size_t>(A.rows());
    const T* a = schurData<T>(A);
    const T* b = schurData<T>(B);
    for (size_t k = 0; k < n * n; ++k) {
        if (!std::isfinite(std::abs(a[k])) || !std::isfinite(std::abs(b[k]))) {
            Error("Nelson:qz:matrixWithNaNInf", "Input matrices must not contain NaN or Inf.");
        }
    }
    A.ensureSingleOwner();
    B.ensureSingleOwner();
    const bool wantVectors = nLhs > 2;
    ArrayOf Q;
    ArrayOf Z;
    if (wantVectors) {
        Q = A;
        Q.ensureSingleOwner();
        Z = A;
        Z.ensureSingleOwner();
    }
    T* q = wantVectors ? schurData<T>(Q) : nullptr;
    T* z = wantVectors ? schurData<T>(Z) : nullptr;
    const auto order = static_cast<lapack_int>(n);
    if (gges(wantVectors ? 'V' : 'N', order, schurData<T>(A), schurData<T>(B), q, z) != 0) {
        Error("Nelson:qz:decompositionFailed", "QZ decomposition failed.");
    }
    ArrayOfVector results;
    results << A << B;
    if (wantVectors) {
        ArrayOf V;
        ArrayOf W;
        if (nLhs > 4) {
            V = Z;
            V.ensureSingleOwner();
            W = Q;
            W.ensureSingleOwner();
            if (tgevc(order, schurData<T>(A), schurData<T>(B), schurData<T>(W), schurData<T>(V))
                != 0) {
                Error("Nelson:qz:decompositionFailed", "QZ decomposition failed.");
            }
        }
        conjugateTransposeInPlace(schurData<T>(Q), n);
        results << Q << Z;
        if (nLhs > 4) {
            results << V << W;
        }
    }
    return results;
}
//=============================================================================
ArrayOfVector
GeneralizedSchurDecomposition(ArrayOf A, ArrayOf B, bool asComplex, int nLhs)
{
    if (A.isSparse() || B.isSparse()) {
        Error("Nelson:qz:sparseNotSupported", "Sparse matrices are not supported.");
    }
    if (!isFullFloatingPoint(A) || !isFullFloatingPoint(B)) {
        Error("Nelson:qz:invalidInputType", "Input matrices must be of type double or single.");
    }
    if (!A.isSquare() || !B.isSquare()) {
        Error("Nelson:linear_algebra:expectedSquareMatrix", "Square matrix expected.");
    }
    if (A.rows() != B.rows()) {
        Error(
            "Nelson:linear_algebra:inputMatricesSameSize", "input matrices must be the same size.");
    }
    NelsonType type = commonFloatingPointType({ &A, &B }, asComplex && !A.isEmpty());
    A.promoteType(type);
    B.promoteType(type);
    ArrayOfVector results;
    const int nbResults = std::max(1, nLhs);
    if (A.isEmpty()) {
        for (int k = 0; k < nbResults; ++k) {
            results << A;
        }
        return results;
    }
    switch (type) {
    case NLS_SINGLE:
        results = computeQZ<single>(A, B, nLhs);
        break;
    case NLS_SCOMPLEX:
        results = computeQZ<singlecomplex>(A, B, nLhs);
        break;
    case NLS_DCOMPLEX:
        results = computeQZ<doublecomplex>(A, B, nLhs);
        break;
    default:
        results = computeQZ<double>(A, B, nLhs);
        break;
    }
    results.resize(std::min(results.size(), static_cast<size_t>(nbResults)));
    for (ArrayOf& result : results) {
        dropZeroImaginaryPart(result);
    }
    return results;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
