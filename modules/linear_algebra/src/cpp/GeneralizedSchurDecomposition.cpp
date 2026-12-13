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
#include <vector>
#include "GeneralizedSchurDecomposition.hpp"
#include "SchurLapackWrappers.hpp"
#include "ClassName.hpp"
#include "NewWithException.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static void
checkQzInput(const ArrayOf& M)
{
    bool isSupportedType = (M.dataClass() == NLS_DOUBLE || M.dataClass() == NLS_SINGLE
                               || M.dataClass() == NLS_DCOMPLEX || M.dataClass() == NLS_SCOMPLEX)
        && !M.isSparse();
    if (!isSupportedType) {
        Error("Nelson:UndefinedFunction:undefinedFunctionValueInputArgumentsType",
            "Undefined function '%s' for input arguments of type '%s'.", "qz", ClassName(M));
    }
    if (!M.is2D() || !M.isSquare()) {
        Error("Nelson:linear_algebra:squareMatrixExpected", "%s expected.", "Square matrix");
    }
}
//=============================================================================
template <typename T>
static bool
isFiniteElement(const T& value)
{
    return std::isfinite(value);
}
//=============================================================================
template <typename T>
static bool
isFiniteElement(const std::complex<T>& value)
{
    return std::isfinite(value.real()) && std::isfinite(value.imag());
}
//=============================================================================
template <typename T>
static void
checkFiniteMatrix(const T* data, indexType count)
{
    for (indexType k = 0; k < count; ++k) {
        if (!isFiniteElement(data[k])) {
            Error("Nelson:linear_algebra:inputMustBeFinite", "%s must not contain NaN or Inf.",
                "Input argument");
        }
    }
}
//=============================================================================
static void
qzFailed()
{
    Error("Nelson:qz:decompositionFailed", "%s failed.", "QZ decomposition");
}
//=============================================================================
template <typename T>
static ArrayOf
newSquareMatrix(NelsonType destinationClass, indexType n, T*& data)
{
    data = static_cast<T*>(
        new_with_exception<T>(static_cast<size_t>(n) * static_cast<size_t>(n), true));
    return ArrayOf(destinationClass, Dimensions(n, n), data);
}
//=============================================================================
// a and b are overwritten by the quasitriangular pair, q receives the transpose
// of the left Schur vectors, z the right Schur vectors. v and w (both or none)
// receive the right and left eigenvectors, complex pairs stored as two real
// columns.
template <typename R>
static void
realGeneralizedSchur(lapack_int n, R* a, R* b, R* q, R* z, R* v, R* w)
{
    size_t count = static_cast<size_t>(n);
    std::vector<R> alphar(count);
    std::vector<R> alphai(count);
    std::vector<R> beta(count);
    std::vector<R> vsl(count * count);
    std::vector<lapack_int> bwork(count);
    lapack_int info = 0;
    R workQuery = 0;
    SchurLapack::gges(n, a, b, alphar.data(), alphai.data(), beta.data(), vsl.data(), z, &workQuery,
        -1, bwork.data(), info);
    if (info != 0) {
        qzFailed();
    }
    lapack_int lwork = std::max<lapack_int>(8 * n + 16, static_cast<lapack_int>(workQuery));
    std::vector<R> work(static_cast<size_t>(lwork));
    SchurLapack::gges(n, a, b, alphar.data(), alphai.data(), beta.data(), vsl.data(), z,
        work.data(), lwork, bwork.data(), info);
    if (info != 0) {
        qzFailed();
    }
    if (v != nullptr && w != nullptr) {
        std::copy(vsl.begin(), vsl.end(), w);
        std::copy(z, z + count * count, v);
        std::vector<R> vectorWork(6 * count);
        SchurLapack::tgevc(n, a, b, w, v, vectorWork.data(), info);
        if (info != 0) {
            qzFailed();
        }
    }
    for (size_t j = 0; j < count; ++j) {
        for (size_t i = 0; i < count; ++i) {
            q[i + j * count] = vsl[j + i * count];
        }
    }
}
//=============================================================================
// Same as above for complex matrices: the pair is triangular and q receives
// the conjugate transpose of the left Schur vectors.
template <typename R>
static void
complexGeneralizedSchur(lapack_int n, std::complex<R>* a, std::complex<R>* b, std::complex<R>* q,
    std::complex<R>* z, std::complex<R>* v, std::complex<R>* w)
{
    using C = std::complex<R>;
    size_t count = static_cast<size_t>(n);
    std::vector<C> alpha(count);
    std::vector<C> beta(count);
    std::vector<C> vsl(count * count);
    std::vector<R> rwork(8 * count);
    std::vector<lapack_int> bwork(count);
    lapack_int info = 0;
    C workQuery = 0;
    SchurLapack::gges(n, a, b, alpha.data(), beta.data(), vsl.data(), z, &workQuery, -1,
        rwork.data(), bwork.data(), info);
    if (info != 0) {
        qzFailed();
    }
    lapack_int lwork = std::max<lapack_int>(2 * n, static_cast<lapack_int>(workQuery.real()));
    lwork = std::max<lapack_int>(1, lwork);
    std::vector<C> work(static_cast<size_t>(lwork));
    SchurLapack::gges(n, a, b, alpha.data(), beta.data(), vsl.data(), z, work.data(), lwork,
        rwork.data(), bwork.data(), info);
    if (info != 0) {
        qzFailed();
    }
    if (v != nullptr && w != nullptr) {
        std::copy(vsl.begin(), vsl.end(), w);
        std::copy(z, z + count * count, v);
        std::vector<C> vectorWork(2 * count);
        std::vector<R> vectorRealWork(2 * count);
        SchurLapack::tgevc(n, a, b, w, v, vectorWork.data(), vectorRealWork.data(), info);
        if (info != 0) {
            qzFailed();
        }
    }
    for (size_t j = 0; j < count; ++j) {
        for (size_t i = 0; i < count; ++i) {
            q[i + j * count] = std::conj(vsl[j + i * count]);
        }
    }
}
//=============================================================================
template <typename T, typename Kernel>
static ArrayOfVector
runGeneralizedSchur(
    const ArrayOf& A, const ArrayOf& B, NelsonType workClass, int nLhs, Kernel kernel)
{
    ArrayOf AA(A);
    AA.promoteType(workClass);
    AA.ensureSingleOwner();
    ArrayOf BB(B);
    BB.promoteType(workClass);
    BB.ensureSingleOwner();
    indexType n = AA.rows();
    T* a = static_cast<T*>(AA.readWriteDataPointer());
    T* b = static_cast<T*>(BB.readWriteDataPointer());
    checkFiniteMatrix<T>(a, n * n);
    checkFiniteMatrix<T>(b, n * n);
    T* q = nullptr;
    T* z = nullptr;
    T* v = nullptr;
    T* w = nullptr;
    ArrayOf Q = newSquareMatrix<T>(workClass, n, q);
    ArrayOf Z = newSquareMatrix<T>(workClass, n, z);
    ArrayOf V;
    ArrayOf W;
    if (nLhs > 4) {
        V = newSquareMatrix<T>(workClass, n, v);
        W = newSquareMatrix<T>(workClass, n, w);
    }
    kernel(static_cast<lapack_int>(n), a, b, q, z, v, w);
    ArrayOfVector results;
    results << AA;
    results << BB;
    results << Q;
    results << Z;
    if (nLhs > 4) {
        results << V;
        results << W;
    }
    return results;
}
//=============================================================================
ArrayOfVector
GeneralizedSchurDecomposition(const ArrayOf& A, const ArrayOf& B, bool realMode, int nLhs)
{
    checkQzInput(A);
    checkQzInput(B);
    if (A.rows() != B.rows()) {
        Error("Nelson:qz:sameSizeExpected", "%s expected.", "Square matrices of the same size");
    }
    bool isSingle = (A.dataClass() == NLS_SINGLE || A.dataClass() == NLS_SCOMPLEX
        || B.dataClass() == NLS_SINGLE || B.dataClass() == NLS_SCOMPLEX);
    bool isComplex = A.isComplex() || B.isComplex() || !realMode;
    ArrayOfVector results;
    if (A.isEmpty()) {
        int count = nLhs > 4 ? 6 : 4;
        for (int k = 0; k < count; ++k) {
            ArrayOf value = ArrayOf::empty(Dimensions(0, 0));
            value.promoteType(isSingle ? NLS_SINGLE : NLS_DOUBLE);
            results << value;
        }
        return results;
    }
    if (isComplex) {
        if (isSingle) {
            results = runGeneralizedSchur<singlecomplex>(A, B, NLS_SCOMPLEX, nLhs,
                [](lapack_int n, singlecomplex* a, singlecomplex* b, singlecomplex* q,
                    singlecomplex* z, singlecomplex* v,
                    singlecomplex* w) { complexGeneralizedSchur<single>(n, a, b, q, z, v, w); });
        } else {
            results = runGeneralizedSchur<doublecomplex>(A, B, NLS_DCOMPLEX, nLhs,
                [](lapack_int n, doublecomplex* a, doublecomplex* b, doublecomplex* q,
                    doublecomplex* z, doublecomplex* v,
                    doublecomplex* w) { complexGeneralizedSchur<double>(n, a, b, q, z, v, w); });
        }
        for (auto& value : results) {
            value.demoteIfReal();
        }
    } else if (isSingle) {
        results = runGeneralizedSchur<single>(A, B, NLS_SINGLE, nLhs,
            [](lapack_int n, single* a, single* b, single* q, single* z, single* v, single* w) {
                realGeneralizedSchur<single>(n, a, b, q, z, v, w);
            });
    } else {
        results = runGeneralizedSchur<double>(A, B, NLS_DOUBLE, nLhs,
            [](lapack_int n, double* a, double* b, double* q, double* z, double* v, double* w) {
                realGeneralizedSchur<double>(n, a, b, q, z, v, w);
            });
    }
    return results;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
