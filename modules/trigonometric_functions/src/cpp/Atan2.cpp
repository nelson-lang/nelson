//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nlsBuildConfig.h"
#include "ErrorID.hpp"
#include "omp_for_loop.hpp"
#include "lapack_eigen_config.hpp"
#if defined(_NLS_WITH_VML)
#include <mkl.h>
#endif
#include <algorithm>
#include "Atan2.hpp"
#include "ArrayOf.hpp"
#include "MatrixCheck.hpp"
#include "NewWithException.hpp"
#include "nlsTrigonometric_functions_exports.h"
#include "Error.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static ArrayOf
matrix_matrix_atan2_double(const ArrayOf& a, const ArrayOf& b)
{
    Dimensions dimsC = a.dimensions();
    indexType Clen = dimsC.elementCount();
    double* ptrA = (double*)a.dataPointer();
    double* ptrB = (double*)b.dataPointer();
    double* ptrC = (double*)ArrayOf::allocateArrayOf(NLS_DOUBLE, Clen);
#if defined(_NLS_WITH_VML)
    vdAtan2((MKL_INT)Clen, ptrA, ptrB, ptrC);
#else
    OMP_PARALLEL_FOR_LOOP(Clen)
    for (ompIndexType k = 0; k < (ompIndexType)Clen; k++) {
        ptrC[k] = atan2(ptrA[k], ptrB[k]);
    }
#endif
    return ArrayOf(NLS_DOUBLE, dimsC, ptrC, false);
}
//=============================================================================
static ArrayOf
matrix_matrix_atan2_single(const ArrayOf& a, const ArrayOf& b)
{
    Dimensions dimsC = a.dimensions();
    indexType Clen = dimsC.elementCount();
    single* ptrA = (single*)a.dataPointer();
    single* ptrB = (single*)b.dataPointer();
    single* ptrC = (single*)ArrayOf::allocateArrayOf(NLS_SINGLE, Clen);
#if defined(_NLS_WITH_VML)
    vsAtan2((MKL_INT)Clen, ptrA, ptrB, ptrC);
#else
    OMP_PARALLEL_FOR_LOOP(Clen)
    for (ompIndexType k = 0; k < (ompIndexType)Clen; k++) {
        ptrC[k] = atan2(ptrA[k], ptrB[k]);
    }
#endif
    return ArrayOf(NLS_SINGLE, dimsC, ptrC, false);
}
//=============================================================================
template <class T>
static ArrayOf
scalar_matrix_atan2(NelsonType classDestination, const ArrayOf& a, const ArrayOf& b)
{
    Dimensions dimsC = b.dimensions();
    indexType Clen = dimsC.elementCount();
    void* Cp = new_with_exception<T>(Clen, false);
    T* ptrA = (T*)a.dataPointer();
    T* ptrB = (T*)b.dataPointer();
    T* ptrC = (T*)Cp;
    OMP_PARALLEL_FOR_LOOP(Clen)
    for (ompIndexType k = 0; k < (ompIndexType)Clen; k++) {
        ptrC[k] = atan2(ptrA[0], ptrB[k]);
    }
    return ArrayOf(classDestination, dimsC, Cp, false);
}
//=============================================================================
template <class T>
static ArrayOf
matrix_scalar_atan2(NelsonType classDestination, const ArrayOf& a, const ArrayOf& b)
{
    Dimensions dimsC = a.dimensions();
    indexType Clen = dimsC.elementCount();
    void* Cp = new_with_exception<T>(Clen, false);
    T* ptrA = (T*)a.dataPointer();
    T* ptrB = (T*)b.dataPointer();
    T* ptrC = (T*)Cp;
    OMP_PARALLEL_FOR_LOOP(Clen)
    for (ompIndexType k = 0; k < (ompIndexType)Clen; k++) {
        ptrC[k] = atan2(ptrA[k], ptrB[0]);
    }
    return ArrayOf(classDestination, dimsC, Cp, false);
}
//=============================================================================
template <class T>
static ArrayOf
singleton_expanded_atan2(NelsonType classDestination, const ArrayOf& a, const ArrayOf& b)
{
    Dimensions dimsA = a.dimensions();
    Dimensions dimsB = b.dimensions();
    Dimensions dimsC(std::max(dimsA.rows(), dimsB.rows()),
        std::max(dimsA.columns(), dimsB.columns()));
    const T* ptrA = (const T*)a.dataPointer();
    const T* ptrB = (const T*)b.dataPointer();
    T* ptrC = (T*)ArrayOf::allocateArrayOf(classDestination, dimsC.elementCount());
    for (indexType column = 0; column < dimsC.columns(); column++) {
        indexType columnA = dimsA.columns() == 1 ? 0 : column;
        indexType columnB = dimsB.columns() == 1 ? 0 : column;
        for (indexType row = 0; row < dimsC.rows(); row++) {
            indexType rowA = dimsA.rows() == 1 ? 0 : row;
            indexType rowB = dimsB.rows() == 1 ? 0 : row;
            indexType indexA = rowA + columnA * dimsA.rows();
            indexType indexB = rowB + columnB * dimsB.rows();
            ptrC[row + column * dimsC.rows()] = atan2(ptrA[indexA], ptrB[indexB]);
        }
    }
    return ArrayOf(classDestination, dimsC, ptrC, false);
}
//=============================================================================
static ArrayOf
Atan2(NelsonType classDestination, const ArrayOf& A, const ArrayOf& B)
{
    Dimensions dimsA = A.dimensions();
    Dimensions dimsB = B.dimensions();
    if (A.isEmpty() || B.isEmpty()) {
        if (A.isScalar() || B.isScalar()) {
            if (A.isScalar()) {
                return ArrayOf(B);
            }
            return ArrayOf(A);
        }
        if (!(SameSizeCheck(dimsA, dimsB))) {
            RaiseError(resolveMessageTemplate(L"Nelson:graphics:sizeMismatchArgumentsArithmetic",
                           L"Size mismatch on arguments to arithmetic operator")
                    + L" " + L"atan2",
                L"Nelson:dimagree");
        }
        return ArrayOf(B);
    }
    if (SameSizeCheck(dimsA, dimsB)) {
        if (classDestination == NLS_DOUBLE) {
            return matrix_matrix_atan2_double(A, B);
        }
        return matrix_matrix_atan2_single(A, B);
    }
    if (A.isScalar() || B.isScalar()) {
        if (A.isScalar()) {
            if (classDestination == NLS_DOUBLE) {
                return scalar_matrix_atan2<double>(classDestination, A, B);
            }
            return scalar_matrix_atan2<single>(classDestination, A, B);
        }
        // b.isScalar()
        if (classDestination == NLS_DOUBLE) {
            return matrix_scalar_atan2<double>(classDestination, A, B);
        }
        return matrix_scalar_atan2<single>(classDestination, A, B);
    }
    if (dimsA.is2D() && dimsB.is2D()
        && (dimsA.rows() == dimsB.rows() || dimsA.rows() == 1 || dimsB.rows() == 1)
        && (dimsA.columns() == dimsB.columns() || dimsA.columns() == 1 || dimsB.columns() == 1)) {
        if (classDestination == NLS_DOUBLE) {
            return singleton_expanded_atan2<double>(classDestination, A, B);
        }
        return singleton_expanded_atan2<single>(classDestination, A, B);
    }
    RaiseError(resolveMessageTemplate(L"Nelson:graphics:sizeMismatchArgumentsArithmetic",
                   L"Size mismatch on arguments to arithmetic operator")
            + L" " + L"atan2",
        L"Nelson:dimagree");
    return {};
}
//=============================================================================
ArrayOf
Atan2(ArrayOf A, ArrayOf B, bool& needToOverload)
{
    ArrayOf res;
    needToOverload = false;
    if (A.isSparse()) {
        needToOverload = true;
        return res;
    }
    if ((A.dataClass() == NLS_DOUBLE || A.dataClass() == NLS_SINGLE)
        && (B.dataClass() == NLS_DOUBLE || B.dataClass() == NLS_SINGLE)) {
        NelsonType destinationClass;
        if (A.dataClass() == B.dataClass()) {
            destinationClass = A.dataClass();
        } else {
            destinationClass = NLS_SINGLE;
        }
        if (destinationClass == NLS_SINGLE) {
            A.promoteType(NLS_SINGLE);
            B.promoteType(NLS_SINGLE);
            res = Atan2(destinationClass, A, B);
        } else {
            A.promoteType(NLS_DOUBLE);
            B.promoteType(NLS_DOUBLE);
            res = Atan2(destinationClass, A, B);
        }
    } else {
        needToOverload = true;
    }

    return res;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
