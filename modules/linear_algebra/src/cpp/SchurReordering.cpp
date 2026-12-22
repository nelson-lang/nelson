//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SchurReordering.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "SchurHelpers.hpp"
#include <cmath>
#include <cwctype>
#include <functional>
#include <limits>
#include <set>
//=============================================================================
namespace Nelson {
//=============================================================================
static bool
isSchurForm(const ArrayOf& T);
static bool
isUpperTriangular(const ArrayOf& T);
static void
reorderByClusters(const ArrayOf& T, std::vector<double> clusters,
    const std::function<void(std::vector<lapack_int>&)>& moveSelectedFirst);
static std::vector<double>
selectionToClusters(const ArrayOf& selection, const ArrayOf& eigenvalues);
//=============================================================================
static lapack_int
trsen(lapack_int n, std::vector<lapack_int>& select, single* t, single* q)
{
    char job = 'N', compq = 'V';
    lapack_int m = 0, info = 0, lwork = n, liwork = n;
    single s = 0, sep = 0;
    std::vector<single> wr(n), wi(n), work(lwork);
    std::vector<lapack_int> iwork(liwork);
    LAPACK_strsen(&job, &compq, select.data(), &n, t, &n, q, &n, wr.data(), wi.data(), &m, &s, &sep,
        work.data(), &lwork, iwork.data(), &liwork, &info);
    return info;
}
//=============================================================================
static lapack_int
tgsen(lapack_int n, std::vector<lapack_int>& select, single* a, single* b, single* q, single* z)
{
    lapack_int ijob = 0, want = 1, m = 0, info = 0, lwork = 4 * n + 16, liwork = n + 6;
    single pl = 0, pr = 0, dif[2] = { 0, 0 };
    std::vector<single> alphar(n), alphai(n), beta(n), work(lwork);
    std::vector<lapack_int> iwork(liwork);
    LAPACK_stgsen(&ijob, &want, &want, select.data(), &n, a, &n, b, &n, alphar.data(),
        alphai.data(), beta.data(), q, &n, z, &n, &m, &pl, &pr, dif, work.data(), &lwork,
        iwork.data(), &liwork, &info);
    return info;
}
//=============================================================================
static lapack_int
trsen(lapack_int n, std::vector<lapack_int>& select, double* t, double* q)
{
    char job = 'N', compq = 'V';
    lapack_int m = 0, info = 0, lwork = n, liwork = n;
    double s = 0, sep = 0;
    std::vector<double> wr(n), wi(n), work(lwork);
    std::vector<lapack_int> iwork(liwork);
    LAPACK_dtrsen(&job, &compq, select.data(), &n, t, &n, q, &n, wr.data(), wi.data(), &m, &s, &sep,
        work.data(), &lwork, iwork.data(), &liwork, &info);
    return info;
}
//=============================================================================
static lapack_int
tgsen(lapack_int n, std::vector<lapack_int>& select, double* a, double* b, double* q, double* z)
{
    lapack_int ijob = 0, want = 1, m = 0, info = 0, lwork = 4 * n + 16, liwork = n + 6;
    double pl = 0, pr = 0, dif[2] = { 0, 0 };
    std::vector<double> alphar(n), alphai(n), beta(n), work(lwork);
    std::vector<lapack_int> iwork(liwork);
    LAPACK_dtgsen(&ijob, &want, &want, select.data(), &n, a, &n, b, &n, alphar.data(),
        alphai.data(), beta.data(), q, &n, z, &n, &m, &pl, &pr, dif, work.data(), &lwork,
        iwork.data(), &liwork, &info);
    return info;
}
//=============================================================================
static lapack_int
trsen(lapack_int n, std::vector<lapack_int>& select, singlecomplex* t, singlecomplex* q)
{
    char job = 'N', compq = 'V';
    lapack_int m = 0, info = 0, lwork = n;
    single s = 0, sep = 0;
    std::vector<singlecomplex> w(n), work(lwork);
    LAPACK_ctrsen(&job, &compq, select.data(), &n, t, &n, q, &n, w.data(), &m, &s, &sep,
        work.data(), &lwork, &info);
    return info;
}
//=============================================================================
static lapack_int
tgsen(lapack_int n, std::vector<lapack_int>& select, singlecomplex* a, singlecomplex* b,
    singlecomplex* q, singlecomplex* z)
{
    lapack_int ijob = 0, want = 1, m = 0, info = 0, lwork = 1, liwork = n + 2;
    single pl = 0, pr = 0, dif[2] = { 0, 0 };
    std::vector<singlecomplex> alpha(n), beta(n), work(lwork);
    std::vector<lapack_int> iwork(liwork);
    LAPACK_ctgsen(&ijob, &want, &want, select.data(), &n, a, &n, b, &n, alpha.data(), beta.data(),
        q, &n, z, &n, &m, &pl, &pr, dif, work.data(), &lwork, iwork.data(), &liwork, &info);
    return info;
}
//=============================================================================
static lapack_int
trsen(lapack_int n, std::vector<lapack_int>& select, doublecomplex* t, doublecomplex* q)
{
    char job = 'N', compq = 'V';
    lapack_int m = 0, info = 0, lwork = n;
    double s = 0, sep = 0;
    std::vector<doublecomplex> w(n), work(lwork);
    LAPACK_ztrsen(&job, &compq, select.data(), &n, t, &n, q, &n, w.data(), &m, &s, &sep,
        work.data(), &lwork, &info);
    return info;
}
//=============================================================================
static lapack_int
tgsen(lapack_int n, std::vector<lapack_int>& select, doublecomplex* a, doublecomplex* b,
    doublecomplex* q, doublecomplex* z)
{
    lapack_int ijob = 0, want = 1, m = 0, info = 0, lwork = 1, liwork = n + 2;
    double pl = 0, pr = 0, dif[2] = { 0, 0 };
    std::vector<doublecomplex> alpha(n), beta(n), work(lwork);
    std::vector<lapack_int> iwork(liwork);
    LAPACK_ztgsen(&ijob, &want, &want, select.data(), &n, a, &n, b, &n, alpha.data(), beta.data(),
        q, &n, z, &n, &m, &pl, &pr, dif, work.data(), &lwork, iwork.data(), &liwork, &info);
    return info;
}
//=============================================================================
template <typename T>
static void
eigenvaluesOfBlock(T a11, T a21, T a12, T a22, std::complex<T>* values)
{
    const T mean = (a11 + a22) / 2;
    const T half = (a11 - a22) / 2;
    const T discriminant = half * half + a12 * a21;
    if (discriminant < 0) {
        const T imaginary = std::sqrt(-discriminant);
        values[0] = { mean, imaginary };
        values[1] = { mean, -imaginary };
    } else {
        values[0] = { mean + std::sqrt(discriminant), 0 };
        values[1] = { mean - std::sqrt(discriminant), 0 };
    }
}
//=============================================================================
template <typename T>
static std::complex<typename SchurScalar<T>::Real>
eigenvalueRatio(const T& alpha, const T& beta)
{
    using Real = typename SchurScalar<T>::Real;
    if (beta != T(0)) {
        return std::complex<Real>(alpha / beta);
    }
    if (alpha == T(0)) {
        return { std::numeric_limits<Real>::quiet_NaN(), 0 };
    }
    const Real sign = std::real(alpha) < 0 && std::imag(alpha) == 0 ? Real(-1) : Real(1);
    return { sign * std::numeric_limits<Real>::infinity(), 0 };
}
//=============================================================================
// b is null for a standard problem.
template <typename T>
static ArrayOf
computeEigenvalues(ArrayOf& A, ArrayOf* B, NelsonType complexType)
{
    using Complex = std::complex<typename SchurScalar<T>::Real>;
    const size_t n = static_cast<size_t>(A.rows());
    const T* a = schurData<T>(A);
    const T* b = B != nullptr ? schurData<T>(*B) : nullptr;
    auto* values
        = static_cast<Complex*>(ArrayOf::allocateArrayOf(complexType, n, stringVector(), false));
    ArrayOf result(complexType, Dimensions(n, 1), values);
    for (size_t k = 0; k < n; ++k) {
        if constexpr (!SchurScalar<T>::isComplex) {
            if (k + 1 < n && a[k + 1 + k * n] != T(0)) {
                T a11 = a[k + k * n];
                T a21 = a[k + 1 + k * n];
                T a12 = a[k + (k + 1) * n];
                T a22 = a[k + 1 + (k + 1) * n];
                if (b != nullptr) {
                    // Block of A * inv(B), B being upper triangular.
                    const T b11 = b[k + k * n];
                    const T b12 = b[k + (k + 1) * n];
                    const T b22 = b[k + 1 + (k + 1) * n];
                    a11 /= b11;
                    a21 /= b11;
                    a12 = (a12 - a11 * b12) / b22;
                    a22 = (a22 - a21 * b12) / b22;
                }
                eigenvaluesOfBlock(a11, a21, a12, a22, values + k);
                ++k;
                continue;
            }
        }
        values[k]
            = b != nullptr ? eigenvalueRatio(a[k + k * n], b[k + k * n]) : Complex(a[k + k * n]);
    }
    dropZeroImaginaryPart(result);
    return result;
}
//=============================================================================
static ArrayOf
schurEigenvalues(ArrayOf A, ArrayOf* B)
{
    switch (A.dataClass()) {
    case NLS_SINGLE:
        return computeEigenvalues<single>(A, B, NLS_SCOMPLEX);
    case NLS_SCOMPLEX:
        return computeEigenvalues<singlecomplex>(A, B, NLS_SCOMPLEX);
    case NLS_DCOMPLEX:
        return computeEigenvalues<doublecomplex>(A, B, NLS_DCOMPLEX);
    default:
        return computeEigenvalues<double>(A, B, NLS_DCOMPLEX);
    }
}
//=============================================================================
ArrayOf
SchurEigenvalues(const ArrayOf& T)
{
    if (!isFullFloatingPoint(T)) {
        Error("Nelson:ordeig:invalidInputType",
            "Input matrices must be full, of type double or single.");
    }
    if (!T.isSquare()) {
        Error("Nelson:linear_algebra:expectedSquareMatrix", "Square matrix expected.");
    }
    if (!isSchurForm(T)) {
        Error("Nelson:ordeig:invalidSchurForm", "Input matrix must be in Schur form.");
    }
    return schurEigenvalues(T, nullptr);
}
//=============================================================================
ArrayOf
SchurEigenvalues(const ArrayOf& AA, const ArrayOf& BB)
{
    if (!isFullFloatingPoint(AA) || !isFullFloatingPoint(BB)) {
        Error("Nelson:ordeig:invalidInputType",
            "Input matrices must be full, of type double or single.");
    }
    if (!AA.isSquare() || !BB.isSquare()) {
        Error("Nelson:linear_algebra:expectedSquareMatrix", "Square matrix expected.");
    }
    if (AA.rows() != BB.rows()) {
        Error(
            "Nelson:linear_algebra:inputMatricesSameSize", "input matrices must be the same size.");
    }
    if (!isSchurForm(AA) || !isUpperTriangular(BB)) {
        Error("Nelson:ordeig:invalidGeneralizedSchurForm",
            "Input matrices must be in generalized Schur form.");
    }
    ArrayOf A = AA;
    ArrayOf B = BB;
    NelsonType type = commonFloatingPointType({ &A, &B });
    A.promoteType(type);
    B.promoteType(type);
    return schurEigenvalues(A, &B);
}
//=============================================================================
template <typename T>
static void
reorderSchur(ArrayOf& U, ArrayOf& S, const std::vector<double>& clusters)
{
    const auto n = static_cast<lapack_int>(S.rows());
    reorderByClusters(S, clusters, [&](std::vector<lapack_int>& select) {
        if (trsen(n, select, schurData<T>(S), schurData<T>(U)) != 0) {
            Error("Nelson:schur:reorderingFailed",
                "Reordering failed: some eigenvalues are too close to swap.");
        }
    });
}
//=============================================================================
void
ReorderSchur(ArrayOf& U, ArrayOf& T, const ArrayOf& selection)
{
    if (!isFullFloatingPoint(U)) {
        Error("Nelson:ordeig:invalidInputType",
            "Input matrices must be full, of type double or single.");
    }
    ArrayOf eigenvalues = SchurEigenvalues(T);
    if (!U.isSquare() || U.rows() != T.rows()) {
        Error(
            "Nelson:linear_algebra:inputMatricesSameSize", "input matrices must be the same size.");
    }
    std::vector<double> clusters = selectionToClusters(selection, eigenvalues);
    NelsonType type = commonFloatingPointType({ &U, &T });
    U.promoteType(type);
    T.promoteType(type);
    if (T.isEmpty()) {
        return;
    }
    U.ensureSingleOwner();
    T.ensureSingleOwner();
    switch (type) {
    case NLS_SINGLE:
        reorderSchur<single>(U, T, clusters);
        break;
    case NLS_SCOMPLEX:
        reorderSchur<singlecomplex>(U, T, clusters);
        break;
    case NLS_DCOMPLEX:
        reorderSchur<doublecomplex>(U, T, clusters);
        break;
    default:
        reorderSchur<double>(U, T, clusters);
        break;
    }
    dropZeroImaginaryPart(U);
    dropZeroImaginaryPart(T);
}
//=============================================================================
template <typename T>
static void
reorderGeneralizedSchur(
    ArrayOf& AA, ArrayOf& BB, ArrayOf& Q, ArrayOf& Z, const std::vector<double>& clusters)
{
    const auto n = static_cast<lapack_int>(AA.rows());
    // LAPACK works on the conjugate transpose of the returned Q.
    conjugateTransposeInPlace(schurData<T>(Q), static_cast<size_t>(n));
    reorderByClusters(AA, clusters, [&](std::vector<lapack_int>& select) {
        if (tgsen(n, select, schurData<T>(AA), schurData<T>(BB), schurData<T>(Q), schurData<T>(Z))
            != 0) {
            Error("Nelson:schur:reorderingFailed",
                "Reordering failed: some eigenvalues are too close to swap.");
        }
    });
    conjugateTransposeInPlace(schurData<T>(Q), static_cast<size_t>(n));
}
//=============================================================================
void
ReorderGeneralizedSchur(ArrayOf& AA, ArrayOf& BB, ArrayOf& Q, ArrayOf& Z, const ArrayOf& selection)
{
    ArrayOf eigenvalues = SchurEigenvalues(AA, BB);
    for (ArrayOf* value : { &Q, &Z }) {
        if (!isFullFloatingPoint(*value)) {
            Error("Nelson:ordeig:invalidInputType",
                "Input matrices must be full, of type double or single.");
        }
        if (!value->isSquare() || value->rows() != AA.rows()) {
            Error("Nelson:linear_algebra:inputMatricesSameSize",
                "input matrices must be the same size.");
        }
    }
    std::vector<double> clusters = selectionToClusters(selection, eigenvalues);
    NelsonType type = commonFloatingPointType({ &AA, &BB, &Q, &Z });
    const bool isEmpty = AA.isEmpty();
    for (ArrayOf* value : { &AA, &BB, &Q, &Z }) {
        value->promoteType(type);
        if (!isEmpty) {
            value->ensureSingleOwner();
        }
    }
    if (isEmpty) {
        return;
    }
    switch (type) {
    case NLS_SINGLE:
        reorderGeneralizedSchur<single>(AA, BB, Q, Z, clusters);
        break;
    case NLS_SCOMPLEX:
        reorderGeneralizedSchur<singlecomplex>(AA, BB, Q, Z, clusters);
        break;
    case NLS_DCOMPLEX:
        reorderGeneralizedSchur<doublecomplex>(AA, BB, Q, Z, clusters);
        break;
    default:
        reorderGeneralizedSchur<double>(AA, BB, Q, Z, clusters);
        break;
    }
    for (ArrayOf* value : { &AA, &BB, &Q, &Z }) {
        dropZeroImaginaryPart(*value);
    }
}
//=============================================================================
template <typename T>
static bool
isNonZero(const ArrayOf& value, size_t row, size_t column)
{
    const auto* data = static_cast<const T*>(value.dataPointer());
    return data[row + column * static_cast<size_t>(value.rows())] != T(0);
}
//=============================================================================
static bool
isNonZeroElement(const ArrayOf& value, size_t row, size_t column)
{
    switch (value.dataClass()) {
    case NLS_SINGLE:
        return isNonZero<single>(value, row, column);
    case NLS_SCOMPLEX:
        return isNonZero<singlecomplex>(value, row, column);
    case NLS_DCOMPLEX:
        return isNonZero<doublecomplex>(value, row, column);
    default:
        return isNonZero<double>(value, row, column);
    }
}
//=============================================================================
bool
isUpperTriangular(const ArrayOf& T)
{
    const size_t n = static_cast<size_t>(T.rows());
    for (size_t j = 0; j < n; ++j) {
        for (size_t i = j + 1; i < n; ++i) {
            if (isNonZeroElement(T, i, j)) {
                return false;
            }
        }
    }
    return true;
}
//=============================================================================
// Triangular, with isolated 2-by-2 blocks on the diagonal when the matrix is real.
bool
isSchurForm(const ArrayOf& T)
{
    if (T.isComplex()) {
        return isUpperTriangular(T);
    }
    const size_t n = static_cast<size_t>(T.rows());
    bool previousIsBlock = false;
    for (size_t j = 0; j + 1 < n; ++j) {
        const bool isBlock = isNonZeroElement(T, j + 1, j);
        if (isBlock && previousIsBlock) {
            return false;
        }
        previousIsBlock = isBlock;
        for (size_t i = j + 2; i < n; ++i) {
            if (isNonZeroElement(T, i, j)) {
                return false;
            }
        }
    }
    return true;
}
//=============================================================================
static std::vector<double>
regionToClusters(const ArrayOf& selection, const ArrayOf& eigenvalues)
{
    ArrayOf converted = eigenvalues;
    converted.promoteType(NLS_DCOMPLEX);
    const auto* values = static_cast<const doublecomplex*>(converted.dataPointer());
    std::function<bool(const doublecomplex&)> isSelected;
    std::wstring region = selection.asWideString();
    std::transform(region.begin(), region.end(), region.begin(),
        [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
    if (region == L"lhp") {
        isSelected = [](const doublecomplex& v) { return v.real() < 0; };
    } else if (region == L"rhp") {
        isSelected = [](const doublecomplex& v) { return v.real() > 0; };
    } else if (region == L"udi") {
        isSelected = [](const doublecomplex& v) { return std::abs(v) < 1; };
    } else if (region == L"udo") {
        isSelected = [](const doublecomplex& v) { return std::abs(v) > 1; };
    } else {
        Error("Nelson:schur:invalidRegion",
            "Eigenvalue region must be 'lhp', 'rhp', 'udi' or 'udo'.");
    }
    std::vector<double> clusters(static_cast<size_t>(eigenvalues.elementCount()));
    for (size_t k = 0; k < clusters.size(); ++k) {
        clusters[k] = isSelected(values[k]) ? 1 : 0;
    }
    return clusters;
}
//=============================================================================
std::vector<double>
selectionToClusters(const ArrayOf& selection, const ArrayOf& eigenvalues)
{
    if (selection.isRowVectorCharacterArray()
        || (selection.isStringArray() && selection.isScalar())) {
        return regionToClusters(selection, eigenvalues);
    }
    if (selection.isSparse() || selection.isComplex()
        || !(selection.isLogical() || selection.isNumeric())) {
        Error("Nelson:schur:invalidSelection",
            "Selection must be a logical vector or a vector of cluster indices.");
    }
    if (selection.elementCount() != eigenvalues.elementCount()) {
        Error("Nelson:schur:invalidSelectionLength",
            "Selection must have one element for each eigenvalue.");
    }
    ArrayOf converted = selection;
    converted.promoteType(NLS_DOUBLE);
    const auto* values = static_cast<const double*>(converted.dataPointer());
    std::vector<double> clusters(values, values + selection.elementCount());
    for (double cluster : clusters) {
        if (!std::isfinite(cluster) || cluster != std::floor(cluster)) {
            Error("Nelson:schur:invalidSelection",
                "Selection must be a logical vector or a vector of cluster indices.");
        }
    }
    return clusters;
}
//=============================================================================
// Clusters end in descending order: each pass moves one of them before the others.
void
reorderByClusters(const ArrayOf& T, std::vector<double> clusters,
    const std::function<void(std::vector<lapack_int>&)>& moveSelectedFirst)
{
    const size_t n = clusters.size();
    if (!T.isComplex()) {
        // Both eigenvalues of a 2-by-2 block move together.
        for (size_t k = 0; k + 1 < n; ++k) {
            if (isNonZeroElement(T, k + 1, k)) {
                clusters[k] = clusters[k + 1] = std::max(clusters[k], clusters[k + 1]);
                ++k;
            }
        }
    }
    std::set<double> remaining(clusters.begin(), clusters.end());
    if (!remaining.empty()) {
        remaining.erase(remaining.begin());
    }
    for (double cluster : remaining) {
        std::vector<lapack_int> select(n);
        for (size_t k = 0; k < n; ++k) {
            select[k] = clusters[k] == cluster ? 1 : 0;
        }
        moveSelectedFirst(select);
        std::stable_partition(
            clusters.begin(), clusters.end(), [cluster](double value) { return value == cluster; });
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
