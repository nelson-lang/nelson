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
#include <complex>
#include <limits>
#include <vector>
#include "SylvesterEquation.hpp"
#include "SchurDecomposition.hpp"
#include "SchurLapackWrappers.hpp"
#include "ClassName.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// c = op(a) * op(b), all matrices with their natural leading dimension.
//=============================================================================
static void
multiply(char opA, char opB, lapack_int m, lapack_int n, lapack_int k, const single* a,
    lapack_int lda, const single* b, lapack_int ldb, single* c)
{
    single one = 1;
    single zero = 0;
    BLAS_sgemm(&opA, &opB, &m, &n, &k, &one, a, &lda, b, &ldb, &zero, c, &m);
}
//=============================================================================
static void
multiply(char opA, char opB, lapack_int m, lapack_int n, lapack_int k, const double* a,
    lapack_int lda, const double* b, lapack_int ldb, double* c)
{
    double one = 1;
    double zero = 0;
    BLAS_dgemm(&opA, &opB, &m, &n, &k, &one, a, &lda, b, &ldb, &zero, c, &m);
}
//=============================================================================
static void
multiply(char opA, char opB, lapack_int m, lapack_int n, lapack_int k, const singlecomplex* a,
    lapack_int lda, const singlecomplex* b, lapack_int ldb, singlecomplex* c)
{
    singlecomplex one(1, 0);
    singlecomplex zero(0, 0);
    BLAS_cgemm(&opA, &opB, &m, &n, &k, &one, a, &lda, b, &ldb, &zero, c, &m);
}
//=============================================================================
static void
multiply(char opA, char opB, lapack_int m, lapack_int n, lapack_int k, const doublecomplex* a,
    lapack_int lda, const doublecomplex* b, lapack_int ldb, doublecomplex* c)
{
    doublecomplex one(1, 0);
    doublecomplex zero(0, 0);
    BLAS_zgemm(&opA, &opB, &m, &n, &k, &one, a, &lda, b, &ldb, &zero, c, &m);
}
//=============================================================================
static void
checkSylvesterInput(const ArrayOf& M)
{
    bool isSupportedType = (M.dataClass() == NLS_DOUBLE || M.dataClass() == NLS_SINGLE
                               || M.dataClass() == NLS_DCOMPLEX || M.dataClass() == NLS_SCOMPLEX)
        && !M.isSparse();
    if (!isSupportedType) {
        Error("Nelson:UndefinedFunction:undefinedFunctionValueInputArgumentsType",
            "Undefined function '%s' for input arguments of type '%s'.", "sylvester", ClassName(M));
    }
}
//=============================================================================
// With A = ua * ta * ua' and B = ub * tb * ub', the equation becomes
// ta * Y + Y * tb = ua' * C * ub and X = ua * Y * ub'. x holds C on input.
template <typename T, typename R>
static bool
solveWithSchurForms(lapack_int m, lapack_int n, T* ua, T* ta, T* ub, T* tb, T* x)
{
    std::vector<T> product(static_cast<size_t>(m) * static_cast<size_t>(n));
    multiply('C', 'N', m, n, m, ua, m, x, m, product.data());
    multiply('N', 'N', m, n, n, product.data(), m, ub, n, x);
    R scale = 1;
    lapack_int info = 0;
    SchurLapack::trsyl(m, n, ta, tb, x, scale, info);
    if (info != 0) {
        return false;
    }
    multiply('N', 'N', m, n, m, ua, m, x, m, product.data());
    multiply('N', 'C', m, n, n, product.data(), m, ub, n, x);
    if (scale != R(1)) {
        size_t count = static_cast<size_t>(m) * static_cast<size_t>(n);
        for (size_t k = 0; k < count; ++k) {
            x[k] /= scale;
        }
    }
    return true;
}
//=============================================================================
template <typename T, typename R>
static bool
solveSylvester(ArrayOf& UA, ArrayOf& TA, ArrayOf& UB, ArrayOf& TB, ArrayOf& X)
{
    return solveWithSchurForms<T, R>(static_cast<lapack_int>(X.rows()),
        static_cast<lapack_int>(X.columns()), static_cast<T*>(UA.readWriteDataPointer()),
        static_cast<T*>(TA.readWriteDataPointer()), static_cast<T*>(UB.readWriteDataPointer()),
        static_cast<T*>(TB.readWriteDataPointer()), static_cast<T*>(X.readWriteDataPointer()));
}
//=============================================================================
ArrayOf
SylvesterEquation(const ArrayOf& A, const ArrayOf& B, const ArrayOf& C)
{
    checkSylvesterInput(A);
    checkSylvesterInput(B);
    checkSylvesterInput(C);
    if (!A.is2D() || !A.isSquare() || !B.is2D() || !B.isSquare()) {
        Error("Nelson:linear_algebra:squareMatrixExpected", "%s expected.", "Square matrix");
    }
    if (!C.is2D() || C.rows() != A.rows() || C.columns() != B.rows()) {
        Error("Nelson:sylvester:sizeMismatch",
            "The third input argument must have as many rows as the first one and as many "
            "columns as the second one.");
    }
    bool isSingle = (A.dataClass() == NLS_SINGLE || A.dataClass() == NLS_SCOMPLEX
        || B.dataClass() == NLS_SINGLE || B.dataClass() == NLS_SCOMPLEX
        || C.dataClass() == NLS_SINGLE || C.dataClass() == NLS_SCOMPLEX);
    bool isComplex = A.isComplex() || B.isComplex() || C.isComplex();
    NelsonType commonClass = isComplex ? (isSingle ? NLS_SCOMPLEX : NLS_DCOMPLEX)
                                       : (isSingle ? NLS_SINGLE : NLS_DOUBLE);
    ArrayOf X(C);
    X.promoteType(commonClass);
    X.ensureSingleOwner();
    if (X.isEmpty()) {
        X.demoteIfReal();
        return X;
    }
    ArrayOf UA;
    ArrayOf TA;
    ArrayOf UB;
    ArrayOf TB;
    SchurDecomposition(A, isComplex, UA, TA);
    SchurDecomposition(B, isComplex, UB, TB);
    UA.promoteType(commonClass);
    UA.ensureSingleOwner();
    TA.promoteType(commonClass);
    TA.ensureSingleOwner();
    UB.promoteType(commonClass);
    UB.ensureSingleOwner();
    TB.promoteType(commonClass);
    TB.ensureSingleOwner();
    bool solved = false;
    switch (commonClass) {
    case NLS_SINGLE:
        solved = solveSylvester<single, single>(UA, TA, UB, TB, X);
        break;
    case NLS_SCOMPLEX:
        solved = solveSylvester<singlecomplex, single>(UA, TA, UB, TB, X);
        break;
    case NLS_DCOMPLEX:
        solved = solveSylvester<doublecomplex, double>(UA, TA, UB, TB, X);
        break;
    default:
        solved = solveSylvester<double, double>(UA, TA, UB, TB, X);
        break;
    }
    if (!solved) {
        // A and -B share an eigenvalue: the equation has no unique solution.
        // In that case a non-finite result is returned rather than raising an error.
        size_t count = static_cast<size_t>(X.rows()) * static_cast<size_t>(X.columns());
        switch (commonClass) {
        case NLS_SINGLE: {
            single* ptr = static_cast<single*>(X.readWriteDataPointer());
            std::fill(ptr, ptr + count, std::numeric_limits<single>::quiet_NaN());
        } break;
        case NLS_SCOMPLEX: {
            single* ptr = static_cast<single*>(X.readWriteDataPointer());
            std::fill(ptr, ptr + 2 * count, std::numeric_limits<single>::quiet_NaN());
        } break;
        case NLS_DCOMPLEX: {
            double* ptr = static_cast<double*>(X.readWriteDataPointer());
            std::fill(ptr, ptr + 2 * count, std::numeric_limits<double>::quiet_NaN());
        } break;
        default: {
            double* ptr = static_cast<double*>(X.readWriteDataPointer());
            std::fill(ptr, ptr + count, std::numeric_limits<double>::quiet_NaN());
        } break;
        }
    }
    if (isComplex) {
        X.demoteIfReal();
    }
    return X;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
