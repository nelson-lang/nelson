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
#include <functional>
#include <limits>
#include <vector>
#include "SchurReordering.hpp"
#include "SchurLapackWrappers.hpp"
#include "ClassName.hpp"
#include "NewWithException.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
using ComplexVector = std::vector<std::complex<double>>;
//=============================================================================
static void
checkSchurFactor(const ArrayOf& M, const char* functionName)
{
    bool isSupportedType = (M.dataClass() == NLS_DOUBLE || M.dataClass() == NLS_SINGLE
                               || M.dataClass() == NLS_DCOMPLEX || M.dataClass() == NLS_SCOMPLEX)
        && !M.isSparse();
    if (!isSupportedType) {
        Error("Nelson:UndefinedFunction:undefinedFunctionValueInputArgumentsType",
            "Undefined function '%s' for input arguments of type '%s'.", functionName,
            ClassName(M));
    }
    if (!M.is2D() || !M.isSquare()) {
        Error("Nelson:linear_algebra:squareMatrixExpected", "%s expected.", "Square matrix");
    }
}
//=============================================================================
static void
sameSizeExpected()
{
    Error("Nelson:linear_algebra:sameSizeExpected", "%s expected.",
        "Square matrices of the same size");
}
//=============================================================================
static void
invalidSelection()
{
    Error("Nelson:linear_algebra:invalidSelection",
        "A logical vector or a real vector of cluster indices with one element per eigenvalue "
        "expected.");
}
//=============================================================================
static void
reorderingFailed()
{
    Error("Nelson:linear_algebra:reorderingFailed",
        "Reordering failed: some eigenvalues are too close to separate.");
}
//=============================================================================
static bool
isSingleClass(const ArrayOf& M)
{
    return M.dataClass() == NLS_SINGLE || M.dataClass() == NLS_SCOMPLEX;
}
//=============================================================================
static NelsonType
workingClass(bool isSingle, bool isComplex)
{
    if (isComplex) {
        return isSingle ? NLS_SCOMPLEX : NLS_DCOMPLEX;
    }
    return isSingle ? NLS_SINGLE : NLS_DOUBLE;
}
//=============================================================================
// Eigenvalues, in order of appearance down the diagonal.
//=============================================================================
template <typename R>
static std::vector<std::complex<R>>
quasiTriangularEigenvalues(size_t n, const R* t)
{
    std::vector<std::complex<R>> e(n);
    size_t k = 0;
    while (k < n) {
        if (k + 1 < n && t[(k + 1) + k * n] != R(0)) {
            R a = t[k + k * n];
            R b = t[k + (k + 1) * n];
            R c = t[(k + 1) + k * n];
            R d = t[(k + 1) + (k + 1) * n];
            R mean = (a + d) / 2;
            R half = (a - d) / 2;
            R discriminant = half * half + b * c;
            if (discriminant >= 0) {
                R root = std::sqrt(discriminant);
                e[k] = std::complex<R>(mean + root, 0);
                e[k + 1] = std::complex<R>(mean - root, 0);
            } else {
                R root = std::sqrt(-discriminant);
                e[k] = std::complex<R>(mean, root);
                e[k + 1] = std::complex<R>(mean, -root);
            }
            k += 2;
        } else {
            e[k] = std::complex<R>(t[k + k * n], 0);
            k += 1;
        }
    }
    return e;
}
//=============================================================================
template <typename R>
static std::vector<std::complex<R>>
triangularEigenvalues(size_t n, const std::complex<R>* t)
{
    std::vector<std::complex<R>> e(n);
    for (size_t k = 0; k < n; ++k) {
        e[k] = t[k + k * n];
    }
    return e;
}
//=============================================================================
template <typename R>
static R
realRatio(R numerator, R denominator)
{
    if (numerator == R(0) && denominator != R(0)) {
        return R(0);
    }
    return numerator / denominator;
}
//=============================================================================
template <typename R>
static std::vector<std::complex<R>>
quasiTriangularPairEigenvalues(size_t n, const R* aa, const R* bb)
{
    // The pair is copied: the LAPACK routine normalizes it even when nothing moves.
    std::vector<R> a(aa, aa + n * n);
    std::vector<R> b(bb, bb + n * n);
    std::vector<R> alphar(n);
    std::vector<R> alphai(n);
    std::vector<R> beta(n);
    std::vector<lapack_int> select(n, 0);
    lapack_int lwork = static_cast<lapack_int>(4 * n + 16);
    std::vector<R> work(static_cast<size_t>(lwork));
    R unusedQ = 0;
    R unusedZ = 0;
    lapack_int info = 0;
    SchurLapack::tgsen(static_cast<lapack_int>(n), false, select.data(), a.data(), b.data(),
        alphar.data(), alphai.data(), beta.data(), &unusedQ, &unusedZ, work.data(), lwork, info);
    if (info != 0) {
        reorderingFailed();
    }
    std::vector<std::complex<R>> e(n);
    for (size_t k = 0; k < n; ++k) {
        R imaginary = alphai[k] == R(0) ? R(0) : alphai[k] / beta[k];
        e[k] = std::complex<R>(alphar[k] / beta[k], imaginary);
    }
    return e;
}
//=============================================================================
template <typename R>
static std::vector<std::complex<R>>
triangularPairEigenvalues(size_t n, const std::complex<R>* aa, const std::complex<R>* bb)
{
    std::vector<std::complex<R>> e(n);
    for (size_t k = 0; k < n; ++k) {
        std::complex<R> alpha = aa[k + k * n];
        std::complex<R> beta = bb[k + k * n];
        if (beta == std::complex<R>(0, 0)) {
            // Infinite eigenvalue, or undetermined when both diagonal entries are zero.
            bool isUndetermined = (alpha == std::complex<R>(0, 0));
            e[k] = std::complex<R>(isUndetermined ? std::numeric_limits<R>::quiet_NaN()
                                                  : std::numeric_limits<R>::infinity(),
                0);
        } else if (beta.imag() == R(0)) {
            e[k] = std::complex<R>(
                realRatio(alpha.real(), beta.real()), realRatio(alpha.imag(), beta.real()));
        } else {
            e[k] = alpha / beta;
        }
    }
    return e;
}
//=============================================================================
template <typename R>
static ComplexVector
toDoubleComplex(const std::vector<std::complex<R>>& values)
{
    ComplexVector result(values.size());
    for (size_t k = 0; k < values.size(); ++k) {
        result[k] = std::complex<double>(
            static_cast<double>(values[k].real()), static_cast<double>(values[k].imag()));
    }
    return result;
}
//=============================================================================
template <typename R>
static ArrayOf
eigenvalueColumn(const std::vector<std::complex<R>>& e, NelsonType complexClass)
{
    size_t n = e.size();
    if (n == 0) {
        ArrayOf result = ArrayOf::empty(Dimensions(0, 1));
        result.promoteType(complexClass == NLS_SCOMPLEX ? NLS_SINGLE : NLS_DOUBLE);
        return result;
    }
    auto* data = static_cast<std::complex<R>*>(new_with_exception<std::complex<R>>(n, false));
    std::copy(e.begin(), e.end(), data);
    ArrayOf result(complexClass, Dimensions(n, 1), data);
    result.demoteIfReal();
    return result;
}
//=============================================================================
static ComplexVector
schurEigenvalues(const ArrayOf& T)
{
    size_t n = static_cast<size_t>(T.rows());
    switch (T.dataClass()) {
    case NLS_SINGLE:
        return toDoubleComplex(
            quasiTriangularEigenvalues<single>(n, static_cast<const single*>(T.dataPointer())));
    case NLS_SCOMPLEX:
        return toDoubleComplex(
            triangularEigenvalues<single>(n, static_cast<const singlecomplex*>(T.dataPointer())));
    case NLS_DCOMPLEX:
        return toDoubleComplex(
            triangularEigenvalues<double>(n, static_cast<const doublecomplex*>(T.dataPointer())));
    default:
        return toDoubleComplex(
            quasiTriangularEigenvalues<double>(n, static_cast<const double*>(T.dataPointer())));
    }
}
//=============================================================================
static ComplexVector
schurPairEigenvalues(const ArrayOf& AA, const ArrayOf& BB)
{
    size_t n = static_cast<size_t>(AA.rows());
    switch (AA.dataClass()) {
    case NLS_SINGLE:
        return toDoubleComplex(
            quasiTriangularPairEigenvalues<single>(n, static_cast<const single*>(AA.dataPointer()),
                static_cast<const single*>(BB.dataPointer())));
    case NLS_SCOMPLEX:
        return toDoubleComplex(triangularPairEigenvalues<single>(n,
            static_cast<const singlecomplex*>(AA.dataPointer()),
            static_cast<const singlecomplex*>(BB.dataPointer())));
    case NLS_DCOMPLEX:
        return toDoubleComplex(triangularPairEigenvalues<double>(n,
            static_cast<const doublecomplex*>(AA.dataPointer()),
            static_cast<const doublecomplex*>(BB.dataPointer())));
    default:
        return toDoubleComplex(
            quasiTriangularPairEigenvalues<double>(n, static_cast<const double*>(AA.dataPointer()),
                static_cast<const double*>(BB.dataPointer())));
    }
}
//=============================================================================
// Cluster index of each eigenvalue: the highest index goes to the leading block.
//=============================================================================
static std::vector<double>
clustersFromOrdering(SchurOrdering ordering, const ArrayOf& selection, size_t n,
    const std::function<ComplexVector()>& eigenvalues)
{
    std::vector<double> clusters(n, 0.);
    if (ordering == SchurOrdering::SELECT || ordering == SchurOrdering::CLUSTERS) {
        bool isSupported = (selection.isLogical() || selection.isNumeric()) && !selection.isSparse()
            && !selection.isComplex() && static_cast<size_t>(selection.elementCount()) == n
            && (n <= 1 || selection.isVector());
        if (!isSupported) {
            invalidSelection();
        }
        ArrayOf values(selection);
        values.promoteType(NLS_DOUBLE);
        const double* data = static_cast<const double*>(values.dataPointer());
        for (size_t k = 0; k < n; ++k) {
            if (!std::isfinite(data[k])) {
                invalidSelection();
            }
            clusters[k] = data[k];
        }
        return clusters;
    }
    ComplexVector e = eigenvalues();
    for (size_t k = 0; k < n; ++k) {
        bool selected = false;
        switch (ordering) {
        case SchurOrdering::LEFT_HALF_PLANE:
            selected = e[k].real() < 0;
            break;
        case SchurOrdering::RIGHT_HALF_PLANE:
            selected = e[k].real() >= 0;
            break;
        case SchurOrdering::INSIDE_UNIT_DISK:
            selected = std::abs(e[k]) < 1;
            break;
        default:
            selected = std::abs(e[k]) >= 1;
            break;
        }
        clusters[k] = selected ? 1. : 0.;
    }
    return clusters;
}
//=============================================================================
// Both eigenvalues of a 2-by-2 diagonal block belong to the same cluster.
template <typename R>
static void
mergePairClusters(size_t n, const R* t, std::vector<double>& clusters)
{
    size_t k = 0;
    while (k < n) {
        if (k + 1 < n && t[(k + 1) + k * n] != R(0)) {
            double cluster = std::max(clusters[k], clusters[k + 1]);
            clusters[k] = cluster;
            clusters[k + 1] = cluster;
            k += 2;
        } else {
            k += 1;
        }
    }
}
//=============================================================================
// Moves the clusters to the leading blocks, highest index first. Each LAPACK
// call is a stable partition of the diagonal blocks: the selected ones keep
// their relative order, and so do the others.
static void
reorderByClusters(std::vector<double>& clusters,
    const std::function<lapack_int(lapack_int*)>& reorder,
    const std::function<void(std::vector<double>&)>& mergePairs)
{
    size_t n = clusters.size();
    mergePairs(clusters);
    std::vector<double> levels(clusters);
    std::sort(levels.begin(), levels.end(), std::greater<double>());
    levels.erase(std::unique(levels.begin(), levels.end()), levels.end());
    std::vector<lapack_int> select(n);
    for (size_t level = 0; level + 1 < levels.size(); ++level) {
        double threshold = levels[level];
        bool leadingBlockDone = false;
        bool moveNeeded = false;
        for (size_t k = 0; k < n; ++k) {
            bool selected = clusters[k] >= threshold;
            select[k] = selected ? 1 : 0;
            if (!selected) {
                leadingBlockDone = true;
            } else if (leadingBlockDone) {
                moveNeeded = true;
            }
        }
        if (!moveNeeded) {
            continue;
        }
        if (reorder(select.data()) != 0) {
            reorderingFailed();
        }
        std::stable_partition(clusters.begin(), clusters.end(),
            [threshold](double cluster) { return cluster >= threshold; });
        mergePairs(clusters);
    }
}
//=============================================================================
template <typename R>
static void
reorderRealSchur(size_t n, R* u, R* t, std::vector<double>& clusters)
{
    std::vector<R> wr(n);
    std::vector<R> wi(n);
    std::vector<R> work(std::max<size_t>(1, n));
    reorderByClusters(
        clusters,
        [&](lapack_int* select) {
            lapack_int info = 0;
            SchurLapack::trsen(static_cast<lapack_int>(n), select, t, u, wr.data(), wi.data(),
                work.data(), static_cast<lapack_int>(work.size()), info);
            return info;
        },
        [&](std::vector<double>& values) { mergePairClusters<R>(n, t, values); });
}
//=============================================================================
template <typename R>
static void
reorderComplexSchur(size_t n, std::complex<R>* u, std::complex<R>* t, std::vector<double>& clusters)
{
    std::vector<std::complex<R>> w(n);
    std::vector<std::complex<R>> work(std::max<size_t>(1, n));
    reorderByClusters(
        clusters,
        [&](lapack_int* select) {
            lapack_int info = 0;
            SchurLapack::trsen(static_cast<lapack_int>(n), select, t, u, w.data(), work.data(),
                static_cast<lapack_int>(work.size()), info);
            return info;
        },
        [](std::vector<double>&) {});
}
//=============================================================================
template <typename R>
static void
reorderRealPair(size_t n, R* a, R* b, R* q, R* z, std::vector<double>& clusters)
{
    std::vector<R> alphar(n);
    std::vector<R> alphai(n);
    std::vector<R> beta(n);
    std::vector<R> work(4 * n + 16);
    reorderByClusters(
        clusters,
        [&](lapack_int* select) {
            lapack_int info = 0;
            SchurLapack::tgsen(static_cast<lapack_int>(n), true, select, a, b, alphar.data(),
                alphai.data(), beta.data(), q, z, work.data(), static_cast<lapack_int>(work.size()),
                info);
            return info;
        },
        [&](std::vector<double>& values) { mergePairClusters<R>(n, a, values); });
}
//=============================================================================
template <typename R>
static void
reorderComplexPair(size_t n, std::complex<R>* a, std::complex<R>* b, std::complex<R>* q,
    std::complex<R>* z, std::vector<double>& clusters)
{
    std::vector<std::complex<R>> alpha(n);
    std::vector<std::complex<R>> beta(n);
    std::vector<std::complex<R>> work(std::max<size_t>(1, n));
    reorderByClusters(
        clusters,
        [&](lapack_int* select) {
            lapack_int info = 0;
            SchurLapack::tgsen(static_cast<lapack_int>(n), true, select, a, b, alpha.data(),
                beta.data(), q, z, work.data(), static_cast<lapack_int>(work.size()), info);
            return info;
        },
        [](std::vector<double>&) {});
}
//=============================================================================
template <typename R>
static void
transposeInPlace(size_t n, R* m)
{
    for (size_t j = 0; j < n; ++j) {
        for (size_t i = j + 1; i < n; ++i) {
            std::swap(m[i + j * n], m[j + i * n]);
        }
    }
}
//=============================================================================
template <typename R>
static void
transposeInPlace(size_t n, std::complex<R>* m)
{
    for (size_t j = 0; j < n; ++j) {
        m[j + j * n] = std::conj(m[j + j * n]);
        for (size_t i = j + 1; i < n; ++i) {
            std::complex<R> lower = std::conj(m[i + j * n]);
            m[i + j * n] = std::conj(m[j + i * n]);
            m[j + i * n] = lower;
        }
    }
}
//=============================================================================
ArrayOf
OrderedEigenvalues(const ArrayOf& T)
{
    checkSchurFactor(T, "ordeig");
    size_t n = static_cast<size_t>(T.rows());
    switch (T.dataClass()) {
    case NLS_SINGLE:
        return eigenvalueColumn<single>(
            quasiTriangularEigenvalues<single>(n, static_cast<const single*>(T.dataPointer())),
            NLS_SCOMPLEX);
    case NLS_SCOMPLEX:
        return eigenvalueColumn<single>(
            triangularEigenvalues<single>(n, static_cast<const singlecomplex*>(T.dataPointer())),
            NLS_SCOMPLEX);
    case NLS_DCOMPLEX:
        return eigenvalueColumn<double>(
            triangularEigenvalues<double>(n, static_cast<const doublecomplex*>(T.dataPointer())),
            NLS_DCOMPLEX);
    default:
        return eigenvalueColumn<double>(
            quasiTriangularEigenvalues<double>(n, static_cast<const double*>(T.dataPointer())),
            NLS_DCOMPLEX);
    }
}
//=============================================================================
ArrayOf
OrderedEigenvalues(const ArrayOf& AA, const ArrayOf& BB)
{
    checkSchurFactor(AA, "ordeig");
    checkSchurFactor(BB, "ordeig");
    if (AA.rows() != BB.rows()) {
        sameSizeExpected();
    }
    bool isSingle = isSingleClass(AA) || isSingleClass(BB);
    bool isComplex = AA.isComplex() || BB.isComplex();
    NelsonType commonClass = workingClass(isSingle, isComplex);
    ArrayOf a(AA);
    a.promoteType(commonClass);
    ArrayOf b(BB);
    b.promoteType(commonClass);
    size_t n = static_cast<size_t>(a.rows());
    if (n == 0) {
        return eigenvalueColumn<double>(
            std::vector<std::complex<double>>(), isSingle ? NLS_SCOMPLEX : NLS_DCOMPLEX);
    }
    switch (commonClass) {
    case NLS_SINGLE:
        return eigenvalueColumn<single>(
            quasiTriangularPairEigenvalues<single>(n, static_cast<const single*>(a.dataPointer()),
                static_cast<const single*>(b.dataPointer())),
            NLS_SCOMPLEX);
    case NLS_SCOMPLEX:
        return eigenvalueColumn<single>(
            triangularPairEigenvalues<single>(n, static_cast<const singlecomplex*>(a.dataPointer()),
                static_cast<const singlecomplex*>(b.dataPointer())),
            NLS_SCOMPLEX);
    case NLS_DCOMPLEX:
        return eigenvalueColumn<double>(
            triangularPairEigenvalues<double>(n, static_cast<const doublecomplex*>(a.dataPointer()),
                static_cast<const doublecomplex*>(b.dataPointer())),
            NLS_DCOMPLEX);
    default:
        return eigenvalueColumn<double>(
            quasiTriangularPairEigenvalues<double>(n, static_cast<const double*>(a.dataPointer()),
                static_cast<const double*>(b.dataPointer())),
            NLS_DCOMPLEX);
    }
}
//=============================================================================
void
SchurReordering(const ArrayOf& U, const ArrayOf& T, SchurOrdering ordering,
    const ArrayOf& selection, ArrayOf& US, ArrayOf& TS)
{
    checkSchurFactor(U, "ordschur");
    checkSchurFactor(T, "ordschur");
    if (U.rows() != T.rows()) {
        sameSizeExpected();
    }
    bool isSingle = isSingleClass(U) || isSingleClass(T);
    bool isComplex = U.isComplex() || T.isComplex();
    NelsonType commonClass = workingClass(isSingle, isComplex);
    US = U;
    US.promoteType(commonClass);
    US.ensureSingleOwner();
    TS = T;
    TS.promoteType(commonClass);
    TS.ensureSingleOwner();
    size_t n = static_cast<size_t>(TS.rows());
    std::vector<double> clusters
        = clustersFromOrdering(ordering, selection, n, [&]() { return schurEigenvalues(TS); });
    if (n == 0) {
        return;
    }
    switch (commonClass) {
    case NLS_SINGLE:
        reorderRealSchur<single>(n, static_cast<single*>(US.readWriteDataPointer()),
            static_cast<single*>(TS.readWriteDataPointer()), clusters);
        break;
    case NLS_SCOMPLEX:
        reorderComplexSchur<single>(n, static_cast<singlecomplex*>(US.readWriteDataPointer()),
            static_cast<singlecomplex*>(TS.readWriteDataPointer()), clusters);
        break;
    case NLS_DCOMPLEX:
        reorderComplexSchur<double>(n, static_cast<doublecomplex*>(US.readWriteDataPointer()),
            static_cast<doublecomplex*>(TS.readWriteDataPointer()), clusters);
        break;
    default:
        reorderRealSchur<double>(n, static_cast<double*>(US.readWriteDataPointer()),
            static_cast<double*>(TS.readWriteDataPointer()), clusters);
        break;
    }
    if (isComplex) {
        US.demoteIfReal();
        TS.demoteIfReal();
    }
}
//=============================================================================
void
GeneralizedSchurReordering(const ArrayOf& AA, const ArrayOf& BB, const ArrayOf& Q, const ArrayOf& Z,
    SchurOrdering ordering, const ArrayOf& selection, ArrayOf& AAS, ArrayOf& BBS, ArrayOf& QS,
    ArrayOf& ZS)
{
    checkSchurFactor(AA, "ordqz");
    checkSchurFactor(BB, "ordqz");
    checkSchurFactor(Q, "ordqz");
    checkSchurFactor(Z, "ordqz");
    if (AA.rows() != BB.rows() || AA.rows() != Q.rows() || AA.rows() != Z.rows()) {
        sameSizeExpected();
    }
    bool isSingle = isSingleClass(AA) || isSingleClass(BB) || isSingleClass(Q) || isSingleClass(Z);
    bool isComplex = AA.isComplex() || BB.isComplex() || Q.isComplex() || Z.isComplex();
    NelsonType commonClass = workingClass(isSingle, isComplex);
    AAS = AA;
    AAS.promoteType(commonClass);
    AAS.ensureSingleOwner();
    BBS = BB;
    BBS.promoteType(commonClass);
    BBS.ensureSingleOwner();
    QS = Q;
    QS.promoteType(commonClass);
    QS.ensureSingleOwner();
    ZS = Z;
    ZS.promoteType(commonClass);
    ZS.ensureSingleOwner();
    size_t n = static_cast<size_t>(AAS.rows());
    std::vector<double> clusters = clustersFromOrdering(
        ordering, selection, n, [&]() { return schurPairEigenvalues(AAS, BBS); });
    if (n == 0) {
        return;
    }
    // LAPACK keeps A = Q * S * Z', the factorization given here is Q * A * Z = S:
    // Q is transposed on the way in and on the way out.
    switch (commonClass) {
    case NLS_SINGLE: {
        auto* q = static_cast<single*>(QS.readWriteDataPointer());
        transposeInPlace(n, q);
        reorderRealPair<single>(n, static_cast<single*>(AAS.readWriteDataPointer()),
            static_cast<single*>(BBS.readWriteDataPointer()), q,
            static_cast<single*>(ZS.readWriteDataPointer()), clusters);
        transposeInPlace(n, q);
    } break;
    case NLS_SCOMPLEX: {
        auto* q = static_cast<singlecomplex*>(QS.readWriteDataPointer());
        transposeInPlace(n, q);
        reorderComplexPair<single>(n, static_cast<singlecomplex*>(AAS.readWriteDataPointer()),
            static_cast<singlecomplex*>(BBS.readWriteDataPointer()), q,
            static_cast<singlecomplex*>(ZS.readWriteDataPointer()), clusters);
        transposeInPlace(n, q);
    } break;
    case NLS_DCOMPLEX: {
        auto* q = static_cast<doublecomplex*>(QS.readWriteDataPointer());
        transposeInPlace(n, q);
        reorderComplexPair<double>(n, static_cast<doublecomplex*>(AAS.readWriteDataPointer()),
            static_cast<doublecomplex*>(BBS.readWriteDataPointer()), q,
            static_cast<doublecomplex*>(ZS.readWriteDataPointer()), clusters);
        transposeInPlace(n, q);
    } break;
    default: {
        auto* q = static_cast<double*>(QS.readWriteDataPointer());
        transposeInPlace(n, q);
        reorderRealPair<double>(n, static_cast<double*>(AAS.readWriteDataPointer()),
            static_cast<double*>(BBS.readWriteDataPointer()), q,
            static_cast<double*>(ZS.readWriteDataPointer()), clusters);
        transposeInPlace(n, q);
    } break;
    }
    if (isComplex) {
        AAS.demoteIfReal();
        BBS.demoteIfReal();
        QS.demoteIfReal();
        ZS.demoteIfReal();
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
