//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#if _MSC_VER
#pragma warning(disable : 4146)
#endif
//=============================================================================
#include <algorithm>
#include <cmath>
#include <limits>
#include <type_traits>
#include <complex>
#include <cstring>
#include <vector>
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include "IntegerOperations.hpp"
#include "DotPower.hpp"
#include "BinaryOperatorsHelpers.hpp"
#include "IntegerCompatibilityHelpers.hpp"
#include "IntegerDoubleArithmetic.hpp"
#include "MatrixCheck.hpp"
#include "complex_abs.hpp"
#include "IEEEFP.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "SparseOperatorsHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
template <class T>
static T
getScalarPowerExponent(const ArrayOf& B)
{
    if (B.isSparse()) {
        return getSparseScalarValue<T>(B);
    }
    return static_cast<const T*>(B.dataPointer())[0];
}
//=============================================================================
void
cccpower(int n, single* c, const single* a, int stride1, const single* b, int stride2);
void
zzzpower(int n, double* c, const double* a, int stride1, const double* b, int stride2);
//=============================================================================
template <class T>
static ArrayOf
sparseScalarExponentFullPatternPower(NelsonType dataClass, const ArrayOf& A, const ArrayOf& B)
{
    Dimensions dims = A.dimensions();
    indexType rows = dims.rows();
    indexType cols = dims.columns();
    T exponent = getScalarPowerExponent<T>(B);
    std::vector<Eigen::Triplet<T, signedIndexType>> triplets;
    triplets.reserve(static_cast<size_t>(dims.elementCount()));
    const auto* sparseA = getSparseMatrixPointer<T>(A);
    for (indexType col = 0; col < cols; ++col) {
        for (indexType row = 0; row < rows; ++row) {
            signedIndexType sparseRow = static_cast<signedIndexType>(row);
            signedIndexType sparseCol = static_cast<signedIndexType>(col);
            T value = std::pow(sparseA->coeff(sparseRow, sparseCol), exponent);
            if (value != T(0)) {
                triplets.emplace_back(sparseRow, sparseCol, value);
            }
        }
    }
    auto* sparseResult = new NelsonSparseMatrix<T>(rows, cols);
    sparseResult->setFromTriplets(triplets.begin(), triplets.end());
    return makeSparseOperatorResult<T>(dataClass, dims, sparseResult);
}
//=============================================================================
template <class T>
static ArrayOf
sparseScalarExponentPower(
    NelsonType dataClass, const ArrayOf& A, const ArrayOf& B, bool& needToOverload)
{
    needToOverload = false;
    if (!A.isSparse() || !B.isScalar()) {
        needToOverload = true;
        return {};
    }
    T exponent = getScalarPowerExponent<T>(B);
    if (exponent == T(0)) {
        return sparseScalarExponentFullPatternPower<T>(dataClass, A, B);
    }
    auto* sparseResult = new NelsonSparseMatrix<T>(*getSparseMatrixPointer<T>(A));
    for (signedIndexType k = 0; k < sparseResult->outerSize(); ++k) {
        for (typename NelsonSparseMatrix<T>::InnerIterator it(*sparseResult, k); it; ++it) {
            it.valueRef() = std::pow(it.value(), exponent);
        }
    }
    return makeSparseOperatorResult<T>(dataClass, A.dimensions(), sparseResult);
}
//=============================================================================
template <>
ArrayOf
sparseScalarExponentPower<double>(
    NelsonType dataClass, const ArrayOf& A, const ArrayOf& B, bool& needToOverload)
{
    needToOverload = false;
    if (!A.isSparse() || !B.isScalar()) {
        needToOverload = true;
        return {};
    }
    double exponent = getScalarPowerExponent<double>(B);
    if (exponent <= 0) {
        return sparseScalarExponentFullPatternPower<double>(dataClass, A, B);
    }
    auto* sparseResult = new NelsonSparseMatrix<double>(*getSparseMatrixPointer<double>(A));
    for (signedIndexType k = 0; k < sparseResult->outerSize(); ++k) {
        for (NelsonSparseMatrix<double>::InnerIterator it(*sparseResult, k); it; ++it) {
            it.valueRef() = std::pow(it.value(), exponent);
        }
    }
    return makeSparseOperatorResult<double>(dataClass, A.dimensions(), sparseResult);
}
//=============================================================================
template <>
ArrayOf
sparseScalarExponentPower<single>(
    NelsonType dataClass, const ArrayOf& A, const ArrayOf& B, bool& needToOverload)
{
    needToOverload = false;
    if (!A.isSparse() || !B.isScalar()) {
        needToOverload = true;
        return {};
    }
    single exponent = getScalarPowerExponent<single>(B);
    if (exponent <= single(0)) {
        return sparseScalarExponentFullPatternPower<single>(dataClass, A, B);
    }
    auto* sparseResult = new NelsonSparseMatrix<single>(*getSparseMatrixPointer<single>(A));
    for (signedIndexType k = 0; k < sparseResult->outerSize(); ++k) {
        for (NelsonSparseMatrix<single>::InnerIterator it(*sparseResult, k); it; ++it) {
            it.valueRef() = std::pow(it.value(), exponent);
        }
    }
    return makeSparseOperatorResult<single>(dataClass, A.dimensions(), sparseResult);
}
//=============================================================================
template <>
ArrayOf
sparseScalarExponentPower<doublecomplex>(
    NelsonType dataClass, const ArrayOf& A, const ArrayOf& B, bool& needToOverload)
{
    needToOverload = false;
    if (!A.isSparse() || !B.isScalar()) {
        needToOverload = true;
        return {};
    }
    doublecomplex exponent = getScalarPowerExponent<doublecomplex>(B);
    if (exponent.imag() != 0 || exponent.real() <= 0) {
        return sparseScalarExponentFullPatternPower<doublecomplex>(dataClass, A, B);
    }
    auto* sparseResult
        = new NelsonSparseMatrix<doublecomplex>(*getSparseMatrixPointer<doublecomplex>(A));
    // same kernel as the full arrays
    sparseResult->makeCompressed();
    auto* values = reinterpret_cast<double*>(sparseResult->valuePtr());
    std::vector<double> bases(2 * sparseResult->nonZeros());
    std::memcpy(bases.data(), values, bases.size() * sizeof(double));
    zzzpower(static_cast<int>(sparseResult->nonZeros()), values, bases.data(), 1,
        reinterpret_cast<const double*>(&exponent), 0);
    return makeSparseOperatorResult<doublecomplex>(dataClass, A.dimensions(), sparseResult);
}
//=============================================================================
template <>
ArrayOf
sparseScalarExponentPower<singlecomplex>(
    NelsonType dataClass, const ArrayOf& A, const ArrayOf& B, bool& needToOverload)
{
    needToOverload = false;
    if (!A.isSparse() || !B.isScalar()) {
        needToOverload = true;
        return {};
    }
    singlecomplex exponent = getScalarPowerExponent<singlecomplex>(B);
    if (exponent.imag() != 0 || exponent.real() <= single(0)) {
        return sparseScalarExponentFullPatternPower<singlecomplex>(dataClass, A, B);
    }
    auto* sparseResult
        = new NelsonSparseMatrix<singlecomplex>(*getSparseMatrixPointer<singlecomplex>(A));
    // same kernel as the full arrays
    sparseResult->makeCompressed();
    auto* values = reinterpret_cast<single*>(sparseResult->valuePtr());
    std::vector<single> bases(2 * sparseResult->nonZeros());
    std::memcpy(bases.data(), values, bases.size() * sizeof(single));
    cccpower(static_cast<int>(sparseResult->nonZeros()), values, bases.data(), 1,
        reinterpret_cast<const single*>(&exponent), 0);
    return makeSparseOperatorResult<singlecomplex>(dataClass, A.dimensions(), sparseResult);
}
//=============================================================================
template <class T>
static ArrayOf
sparseBroadcastPower(NelsonType dataClass, const ArrayOf& A, const ArrayOf& B);
//=============================================================================
// True if a negative base has a non-integer exponent: the result is complex.
template <class T>
static bool
isSparsePowerComplex(const ArrayOf& A, const ArrayOf& B)
{
    if (!A.isSparse() || A.isPositive()) {
        return false;
    }
    if (B.isScalar()) {
        const T exponent = getScalarPowerExponent<T>(B);
        return std::isfinite(exponent) && exponent != std::rint(exponent);
    }
    if (!B.isSparse()) {
        return false;
    }
    const auto* exponents = getSparseMatrixPointer<T>(B);
    const T* values = exponents->valuePtr();
    return std::any_of(values, values + exponents->nonZeros(),
        [](T value) { return std::isfinite(value) && value != std::rint(value); });
}
//=============================================================================
static ArrayOf
sparseDotPower(const ArrayOf& A, const ArrayOf& B, bool& needToOverload)
{
    if (A.dataClass() != B.dataClass()) {
        if ((A.isDoubleClass() && B.isSingleClass()) || (A.isSingleClass() && B.isDoubleClass())) {
            bool isComplex = A.isComplex() || B.isComplex();
            ArrayOf AA = A;
            ArrayOf BB = B;
            if (isComplex) {
                AA.promoteType(NLS_SCOMPLEX);
                BB.promoteType(NLS_SCOMPLEX);
            } else {
                AA.promoteType(NLS_SINGLE);
                BB.promoteType(NLS_SINGLE);
            }
            return sparseDotPower(AA, BB, needToOverload);
        }
        needToOverload = true;
        return {};
    }
    bool isComplexResult = (A.dataClass() == NLS_DOUBLE && isSparsePowerComplex<double>(A, B))
        || (A.dataClass() == NLS_SINGLE && isSparsePowerComplex<single>(A, B));
    if (isComplexResult) {
        ArrayOf AA = A;
        ArrayOf BB = B;
        NelsonType complexClass = A.dataClass() == NLS_DOUBLE ? NLS_DCOMPLEX : NLS_SCOMPLEX;
        AA.promoteType(complexClass);
        BB.promoteType(complexClass);
        ArrayOf res = sparseDotPower(AA, BB, needToOverload);
        res.demoteIfReal();
        return res;
    }
    switch (A.dataClass()) {
    case NLS_DOUBLE:
        if (!B.isScalar() && A.isSparse() && B.isSparse()) {
            needToOverload = false;
            return sparseBroadcastPower<double>(NLS_DOUBLE, A, B);
        }
        return sparseScalarExponentPower<double>(NLS_DOUBLE, A, B, needToOverload);
    case NLS_SINGLE:
        if (!B.isScalar() && A.isSparse() && B.isSparse()) {
            needToOverload = false;
            return sparseBroadcastPower<single>(NLS_SINGLE, A, B);
        }
        return sparseScalarExponentPower<single>(NLS_SINGLE, A, B, needToOverload);
    case NLS_DCOMPLEX:
        if (!B.isScalar() && A.isSparse() && B.isSparse()) {
            needToOverload = false;
            return sparseBroadcastPower<doublecomplex>(NLS_DCOMPLEX, A, B);
        }
        return sparseScalarExponentPower<doublecomplex>(NLS_DCOMPLEX, A, B, needToOverload);
    case NLS_SCOMPLEX:
        if (!B.isScalar() && A.isSparse() && B.isSparse()) {
            needToOverload = false;
            return sparseBroadcastPower<singlecomplex>(NLS_SCOMPLEX, A, B);
        }
        return sparseScalarExponentPower<singlecomplex>(NLS_SCOMPLEX, A, B, needToOverload);
    default:
        needToOverload = true;
        return {};
    }
}
//=============================================================================
template <class T>
static ArrayOf
sparseBroadcastPower(NelsonType dataClass, const ArrayOf& A, const ArrayOf& B)
{
    BinaryBroadcast info = binaryOperatorBroadcast(A, B, ".^");
    indexType rows = info.dimensions.rows();
    const auto* sparseA = getSparseMatrixPointer<T>(A);
    const auto* sparseB = getSparseMatrixPointer<T>(B);
    std::vector<Eigen::Triplet<T, signedIndexType>> triplets;
    triplets.reserve(static_cast<size_t>(info.dimensions.elementCount()));
    for (indexType idx = 0; idx < info.dimensions.elementCount(); ++idx) {
        indexType indexA = binaryOperatorBroadcastIndex(info, idx, info.aStrides);
        indexType indexB = binaryOperatorBroadcastIndex(info, idx, info.bStrides);
        T base = sparseA->coeff(static_cast<signedIndexType>(indexA % A.rows()),
            static_cast<signedIndexType>(indexA / A.rows()));
        T exponent = sparseB->coeff(static_cast<signedIndexType>(indexB % B.rows()),
            static_cast<signedIndexType>(indexB / B.rows()));
        T value = std::pow(base, exponent);
        if (value != T(0)) {
            triplets.emplace_back(static_cast<signedIndexType>(idx % rows),
                static_cast<signedIndexType>(idx / rows), value);
        }
    }
    auto* sparseResult = new NelsonSparseMatrix<T>(rows, info.dimensions.columns());
    sparseResult->setFromTriplets(triplets.begin(), triplets.end());
    return makeSparseOperatorResult<T>(dataClass, info.dimensions, sparseResult);
}
//=============================================================================
#include "DotPowerKernels.hpp"
//=============================================================================
double
nonNegativeBaseDoublePower(double a, double b)
{
    return power_dd(a, b);
}
//=============================================================================
inline ArrayOf
doPowerBroadcastAssist(
    ArrayOf A, NelsonType AClass, ArrayOf B, NelsonType BClass, NelsonType CClass, vvfun exec)
{
    A.promoteType(AClass);
    B.promoteType(BClass);
    BinaryBroadcast info = binaryOperatorBroadcast(A, B, ".^");
    indexType Clen = info.dimensions.elementCount();
    ArrayOf C(CClass, info.dimensions, nullptr);
    char* Cp = static_cast<char*>(ArrayOf::allocateArrayOf(CClass, Clen, stringVector(), false));
    const char* ptrA = static_cast<const char*>(A.dataPointer());
    const char* ptrB = static_cast<const char*>(B.dataPointer());
    for (indexType i = 0; i < Clen; ++i) {
        indexType indexA = binaryOperatorBroadcastIndex(info, i, info.aStrides);
        indexType indexB = binaryOperatorBroadcastIndex(info, i, info.bStrides);
        exec(1, Cp + i * C.elementSize(), ptrA + indexA * A.elementSize(), 1,
            ptrB + indexB * B.elementSize(), 1);
    }
    C.setDataPointer(Cp);
    return C;
}
//=============================================================================
inline ArrayOf
doPowerAssist(
    ArrayOf A, NelsonType AClass, ArrayOf B, NelsonType BClass, NelsonType CClass, vvfun exec)
{
    ArrayOf C;
    A.promoteType(AClass);
    B.promoteType(BClass);
    Dimensions dimsA = A.dimensions();
    Dimensions dimsB = B.dimensions();
    if (!SameSizeCheck(dimsA, dimsB) && !A.isScalar() && !B.isScalar()) {
        return doPowerBroadcastAssist(A, AClass, B, BClass, CClass, exec);
    }
    if (A.isScalar()) {
        indexType Blen(B.elementCount());
        C = ArrayOf(CClass, B.dimensions(), nullptr);
        void* Cp = ArrayOf::allocateArrayOf(CClass, Blen, stringVector(), false);
        exec(Blen, Cp, A.dataPointer(), 0, B.dataPointer(), 1);
        C.setDataPointer(Cp);
    } else if (B.isScalar()) {
        indexType Alen(A.elementCount());
        C = ArrayOf(CClass, A.dimensions(), nullptr);
        void* Cp = ArrayOf::allocateArrayOf(CClass, Alen, stringVector(), false);
        exec(Alen, Cp, A.dataPointer(), 1, B.dataPointer(), 0);
        C.setDataPointer(Cp);
    } else {
        indexType Alen(A.elementCount());
        C = ArrayOf(CClass, A.dimensions(), nullptr);
        void* Cp = ArrayOf::allocateArrayOf(CClass, Alen, stringVector(), false);
        exec(Alen, Cp, A.dataPointer(), 1, B.dataPointer(), 1);
        C.setDataPointer(Cp);
    }
    return C;
}
//=============================================================================
#define OPCASE(t, o)                                                                               \
    case t:                                                                                        \
        opType = o;                                                                                \
        break;
#define MAPOP(o, a, b, c, f)                                                                       \
    case o:                                                                                        \
        return doPowerAssist(A, a, B, b, c, f);
//=============================================================================
ArrayOf
DoPowerTwoArgFunction(const ArrayOf& A, const ArrayOf& B)
{
    ArrayOf C;
    bool Anegative;
    NelsonType AClass;
    NelsonType BClass;
    int opType;

    if (A.isEmpty() || B.isEmpty()) {
        BinaryBroadcast info = binaryOperatorBroadcast(A, B, ".^");
        return ArrayOf::empty(info.dimensions);
    }
    CheckNumeric(A, B, "^");
    Dimensions dimsA = A.dimensions();
    Dimensions dimsB = B.dimensions();
    bool sameSizeOrScalar = SameSizeCheck(dimsA, dimsB) || A.isScalar() || B.isScalar();
    if (!sameSizeOrScalar) {
        binaryOperatorBroadcast(A, B, ".^");
    }
    AClass = A.dataClass();
    BClass = B.dataClass();
    if ((A.isIntegerType() || A.isNdArrayIntegerType())
        && (B.isIntegerType() || B.isNdArrayIntegerType())) {
        if (!B.isPositive()) {
            Error(L"Nelson:operators:invalidBitInput:onlyPositiveIntegersExpected",
                L"Only positive integers expected.");
        }
        if (!sameSizeOrScalar) {
            switch (AClass) {
            case NLS_INT8:
                return binaryOperatorBroadcastNumeric<int8>(
                    A, B, AClass, ".^", [](int8 a, int8 b) { return powi<int8>(a, b); });
            case NLS_UINT8:
                return binaryOperatorBroadcastNumeric<uint8>(
                    A, B, AClass, ".^", [](uint8 a, uint8 b) { return powi<uint8>(a, b); });
            case NLS_INT16:
                return binaryOperatorBroadcastNumeric<int16>(
                    A, B, AClass, ".^", [](int16 a, int16 b) { return powi<int16>(a, b); });
            case NLS_UINT16:
                return binaryOperatorBroadcastNumeric<uint16>(
                    A, B, AClass, ".^", [](uint16 a, uint16 b) { return powi<uint16>(a, b); });
            case NLS_INT32:
                return binaryOperatorBroadcastNumeric<int32>(
                    A, B, AClass, ".^", [](int32 a, int32 b) { return powi<int32>(a, b); });
            case NLS_UINT32:
                return binaryOperatorBroadcastNumeric<uint32>(
                    A, B, AClass, ".^", [](uint32 a, uint32 b) { return powi<uint32>(a, b); });
            case NLS_INT64:
                return binaryOperatorBroadcastNumeric<int64>(
                    A, B, AClass, ".^", [](int64 a, int64 b) { return powi<int64>(a, b); });
            case NLS_UINT64:
                return binaryOperatorBroadcastNumeric<uint64>(
                    A, B, AClass, ".^", [](uint64 a, uint64 b) { return powi<uint64>(a, b); });
            default:
                break;
            }
        }
        void* Cp = nullptr;
        indexType stride1 = 0;
        indexType stride2 = 0;
        indexType n = 0;
        if (A.isScalar()) {
            indexType Blen(B.elementCount());
            C = ArrayOf(AClass, B.dimensions(), nullptr);
            Cp = ArrayOf::allocateArrayOf(AClass, Blen * C.elementSize(), stringVector(), false);
            stride1 = 0;
            stride2 = 1;
            n = Blen;
        } else if (B.isScalar()) {
            indexType Alen(A.elementCount());
            C = ArrayOf(AClass, A.dimensions(), nullptr);
            Cp = ArrayOf::allocateArrayOf(AClass, Alen * C.elementSize(), stringVector(), false);
            stride1 = 1;
            stride2 = 0;
            n = Alen;
        } else {
            indexType Alen(A.elementCount());
            C = ArrayOf(AClass, A.dimensions(), nullptr);
            Cp = ArrayOf::allocateArrayOf(AClass, Alen * C.elementSize(), stringVector(), false);
            stride1 = 1;
            stride2 = 1;
            n = Alen;
        }
        indexType m = 0;
        indexType p = 0;
        switch (AClass) {
        case NLS_INT8: {
            powerInteger<int8>(A, B, n, stride1, stride2, Cp);
        } break;
        case NLS_UINT8: {
            powerInteger<uint8>(A, B, n, stride1, stride2, Cp);
        } break;
        case NLS_INT16: {
            powerInteger<int16>(A, B, n, stride1, stride2, Cp);
        } break;
        case NLS_UINT16: {
            powerInteger<uint16>(A, B, n, stride1, stride2, Cp);
        } break;
        case NLS_INT32: {
            powerInteger<int32>(A, B, n, stride1, stride2, Cp);
        } break;
        case NLS_UINT32: {
            powerInteger<uint32>(A, B, n, stride1, stride2, Cp);
        } break;
        case NLS_INT64: {
            powerInteger<int64>(A, B, n, stride1, stride2, Cp);
        } break;
        case NLS_UINT64: {
            powerInteger<uint64>(A, B, n, stride1, stride2, Cp);
        } break;
        default: {
            // never here
        } break;
        }
        C.setDataPointer(Cp);
        return C;
    }
    if (AClass != BClass) {
        if (AClass < NLS_SCOMPLEX) {
            AClass = NLS_DCOMPLEX;
        }
    }

    Anegative = !(A.isPositive());
    opType = 0;
    if (AClass == NLS_SCOMPLEX) {
        switch (BClass) {
        default: {
            Error(L"Nelson:operators:typeNotManaged", L"Type not supported.");
        } break;
            OPCASE(NLS_INT64, 1);
            OPCASE(NLS_SINGLE, 2);
            OPCASE(NLS_DOUBLE, 3);
            OPCASE(NLS_SCOMPLEX, 4);
            OPCASE(NLS_DCOMPLEX, 5);
        }
    } else if (AClass == NLS_DCOMPLEX) {
        switch (BClass) {
        default: {
            Error(L"Nelson:operators:typeNotManaged", L"Type not supported.");
        } break;
            OPCASE(NLS_INT64, 6);
            OPCASE(NLS_SINGLE, 3);
            OPCASE(NLS_DOUBLE, 3);
            OPCASE(NLS_SCOMPLEX, 5);
            OPCASE(NLS_DCOMPLEX, 5);
        }
    } else if (AClass == NLS_DOUBLE && Anegative) {
        switch (BClass) {
        default: {
            Error(L"Nelson:operators:typeNotManaged", L"Type not supported.");
        } break;
            OPCASE(NLS_INT64, 7);
            OPCASE(NLS_SINGLE, 5);
            OPCASE(NLS_DOUBLE, 5);
            OPCASE(NLS_SCOMPLEX, 5);
            OPCASE(NLS_DCOMPLEX, 5);
        }
    } else if (AClass == NLS_DOUBLE && (!Anegative)) {
        switch (BClass) {
        default: {
            Error(L"Nelson:operators:typeNotManaged", L"Type not supported.");
        } break;
            OPCASE(NLS_INT64, 7);
            OPCASE(NLS_SINGLE, 8);
            OPCASE(NLS_DOUBLE, 8);
            OPCASE(NLS_SCOMPLEX, 5);
            OPCASE(NLS_DCOMPLEX, 5);
        }
    } else if (AClass == NLS_SINGLE && Anegative) {
        switch (BClass) {
        default: {
            Error(L"Nelson:operators:typeNotManaged", L"Type not supported.");
        } break;
            OPCASE(NLS_INT64, 9);
            OPCASE(NLS_SINGLE, 4);
            OPCASE(NLS_DOUBLE, 5);
            OPCASE(NLS_SCOMPLEX, 4);
            OPCASE(NLS_DCOMPLEX, 5);
        }
    } else if (AClass == NLS_SINGLE && (!Anegative)) {
        switch (BClass) {
        default: {
            Error("Nelson:operators:typeNotManaged", "Type not supported.");
        } break;
            OPCASE(NLS_INT64, 9);
            OPCASE(NLS_SINGLE, 10);
            OPCASE(NLS_DOUBLE, 8);
            OPCASE(NLS_SCOMPLEX, 4);
            OPCASE(NLS_DCOMPLEX, 5);
        }
    }
    switch (opType) {
    default:
        Error(L"Nelson:operators:typeNotManaged", L"Type not supported.");
        MAPOP(1, NLS_SCOMPLEX, NLS_INT64, NLS_SCOMPLEX, (vvfun)cicpower);
        MAPOP(2, NLS_SCOMPLEX, NLS_SINGLE, NLS_SCOMPLEX, (vvfun)cfcpower);
        MAPOP(3, NLS_DCOMPLEX, NLS_DOUBLE, NLS_DCOMPLEX, (vvfun)zdzpower);
        MAPOP(4, NLS_SCOMPLEX, NLS_SCOMPLEX, NLS_SCOMPLEX, (vvfun)cccpower);
        MAPOP(5, NLS_DCOMPLEX, NLS_DCOMPLEX, NLS_DCOMPLEX, (vvfun)zzzpower);
        MAPOP(6, NLS_DCOMPLEX, NLS_INT64, NLS_DCOMPLEX, (vvfun)zizpower);
        MAPOP(7, NLS_DOUBLE, NLS_INT64, NLS_DOUBLE, (vvfun)didpower);
        MAPOP(8, NLS_DOUBLE, NLS_DOUBLE, NLS_DOUBLE, (vvfun)dddpower);
        MAPOP(9, NLS_SINGLE, NLS_INT64, NLS_SINGLE, (vvfun)fifpower);
        MAPOP(10, NLS_SINGLE, NLS_SINGLE, NLS_SINGLE, (vvfun)fffpower);
    }
    return {};
}
//=============================================================================
// integer base with a non-negative integer or +Inf double exponent; exponents above 64
// saturate bases other than 0 and +-1, so they become 64 or 65 by parity (+Inf is even).
static ArrayOf
integerPowerDoubleExponent(const ArrayOf& exponent, NelsonType integerClass)
{
    double e = static_cast<const double*>(exponent.dataPointer())[0];
    if (e < 0) {
        Error(L"Nelson:operators:invalidBitInput:onlyPositiveIntegersExpected",
            L"Only positive integers expected.");
    }
    if (std::isnan(e) || (std::isfinite(e) && std::trunc(e) != e)) {
        Error(L"Nelson:interpreter:positiveIntegralPowerExpected",
            L"Positive integral powers expected.");
    }
    if (e > 64) {
        // doubles from 2^53 up are even
        e = (std::isinf(e) || e >= 9007199254740992.0) ? 64 : 64 + std::fmod(e, 2.0);
    }
    ArrayOf reduced = ArrayOf::doubleScalar(e);
    reduced.promoteType(integerClass);
    return reduced;
}
//=============================================================================
// double scalar base with integer exponents: the power is computed in double, the
// parity of the exact exponent gives the sign, then it is rounded and saturated.
template <class T>
static ArrayOf
doubleBasePowerInteger(NelsonType integerClass, double base, const ArrayOf& exponents)
{
    const T* ptrE = static_cast<const T*>(exponents.dataPointer());
    indexType n = exponents.elementCount();
    if constexpr (std::is_signed<T>::value) {
        for (indexType k = 0; k < n; ++k) {
            if (ptrE[k] < 0) {
                Error(L"Nelson:operators:invalidBitInput:onlyPositiveIntegersExpected",
                    L"Only positive integers expected.");
            }
        }
    }
    T* ptrC = static_cast<T*>(ArrayOf::allocateArrayOf(integerClass, n));
    ArrayOf res(integerClass, exponents.dimensions(), ptrC, false);
    if (std::isnan(base)) {
        // a NaN base gives 0, even for a zero exponent
        std::fill_n(ptrC, n, static_cast<T>(0));
        return res;
    }
    if (isExactIntegerValueOf<T>(base)) {
        // an integer base of the class: exact saturated integer power
        const T integerBase = static_cast<T>(base);
        OMP_PARALLEL_FOR_LOOP(n)
        for (ompIndexType k = 0; k < (ompIndexType)n; ++k) {
            const T e = ptrE[k];
            // above 64 only the parity matters (|base| >= 2 saturates)
            const T reduced = (e > 64) ? static_cast<T>(64 + (e & 1)) : e;
            ptrC[k] = powi<T>(integerBase, reduced);
        }
        return res;
    }
    OMP_PARALLEL_FOR_LOOP(n)
    for (ompIndexType k = 0; k < (ompIndexType)n; ++k) {
        // binary powering in double from the lowest exponent bit
        uint64 bits = static_cast<uint64>(ptrE[k]);
        double factor = base;
        double value = 1.0;
        while (bits != 0) {
            if ((bits & 1) != 0) {
                value *= factor;
            }
            bits >>= 1;
            factor *= factor;
        }
        ptrC[k] = numeric_cast<double, T>(std::round(value));
    }
    return res;
}
//=============================================================================
static ArrayOf
doubleBasePowerInteger(double base, const ArrayOf& exponents)
{
    switch (exponents.dataClass()) {
    case NLS_INT8:
        return doubleBasePowerInteger<int8>(NLS_INT8, base, exponents);
    case NLS_UINT8:
        return doubleBasePowerInteger<uint8>(NLS_UINT8, base, exponents);
    case NLS_INT16:
        return doubleBasePowerInteger<int16>(NLS_INT16, base, exponents);
    case NLS_UINT16:
        return doubleBasePowerInteger<uint16>(NLS_UINT16, base, exponents);
    case NLS_INT32:
        return doubleBasePowerInteger<int32>(NLS_INT32, base, exponents);
    case NLS_UINT32:
        return doubleBasePowerInteger<uint32>(NLS_UINT32, base, exponents);
    case NLS_INT64:
        return doubleBasePowerInteger<int64>(NLS_INT64, base, exponents);
    case NLS_UINT64:
    default:
        return doubleBasePowerInteger<uint64>(NLS_UINT64, base, exponents);
    }
}
//=============================================================================
ArrayOf
DotPower(const ArrayOf& A, const ArrayOf& B, bool& needToOverload)
{
    needToOverload = false;
    if (A.isSparse() || B.isSparse()) {
        return sparseDotPower(A, B, needToOverload);
    }

    if (A.dataClass() != B.dataClass()) {
        if ((A.isDoubleClass() && B.isSingleClass()) || (A.isSingleClass() && B.isDoubleClass())) {
            bool isComplex = A.isComplex() || B.isComplex();
            ArrayOf AA = A;
            ArrayOf BB = B;
            if (isComplex) {
                AA.promoteType(NLS_SCOMPLEX);
                BB.promoteType(NLS_SCOMPLEX);
            } else {
                AA.promoteType(NLS_SINGLE);
                BB.promoteType(NLS_SINGLE);
            }
            return DotPower(AA, BB, needToOverload);
        }

        if (A.isIntegerType()) {
            bool isCompatible = isScalarDoubleOrChar(B);
            if (!isCompatible) {
                Error(L"Nelson:operators:integerClassMismatch",
                    L"Integers can only be combined with integers of the same class, or scalar "
                    L"doubles.");
            }
            if (B.dataClass() == NLS_CHAR) {
                ArrayOf BB = B;
                BB.promoteType(A.dataClass());
                return DotPower(A, BB, needToOverload);
            }
            if (B.isComplex()) {
                Error(L"Nelson:operators:complexIntegerNotAllowed",
                    L"Complex integer not allowed for arithmetic operator *");
            }
            if (B.dataClass() == NLS_DOUBLE && !B.isSparse()) {
                return DotPower(A, integerPowerDoubleExponent(B, A.dataClass()), needToOverload);
            }
            ArrayOf AA = A;
            AA.promoteType(B.dataClass());
            ArrayOf res = DotPower(AA, B, needToOverload);
            if (!needToOverload) {
                res.promoteType(A.dataClass());
            }
            return res;
        } else if (B.isIntegerType()) {
            bool isCompatible = isScalarDoubleOrChar(A);
            if (!isCompatible) {
                Error(L"Nelson:operators:integerClassMismatch",
                    L"Integers can only be combined with integers of the same class, or scalar "
                    L"doubles.");
            }
            if (A.dataClass() == NLS_CHAR) {
                ArrayOf AA = A;
                AA.promoteType(B.dataClass());
                return DotPower(AA, B, needToOverload);
            }
            if (A.isComplex()) {
                Error(L"Nelson:operators:complexIntegerNotAllowed",
                    L"Complex integer not allowed for arithmetic operator *");
            }
            if (A.dataClass() == NLS_DOUBLE && !A.isSparse() && !B.isSparse()) {
                return doubleBasePowerInteger(static_cast<const double*>(A.dataPointer())[0], B);
            }
            ArrayOf BB = B;
            BB.promoteType(A.dataClass());
            ArrayOf res = DotPower(A, BB, needToOverload);
            if (!needToOverload) {
                res.promoteType(B.dataClass());
            }
            return res;
        }
    }

    switch (A.dataClass()) {
    case NLS_UINT8:
    case NLS_INT8:
    case NLS_UINT16:
    case NLS_INT16:
    case NLS_UINT32:
    case NLS_INT32:
    case NLS_UINT64:
    case NLS_INT64: {
        return DoPowerTwoArgFunction(A, B);
    } break;
    case NLS_SINGLE:
    case NLS_SCOMPLEX: {
        ArrayOf res = DoPowerTwoArgFunction(A, B);
        res.demoteIfReal();
        return res;
    } break;
    case NLS_DOUBLE:
    case NLS_DCOMPLEX: {
        ArrayOf res = DoPowerTwoArgFunction(A, B);
        res.demoteIfReal();
        return res;
    } break;
    case NLS_CHAR: {
        ArrayOf res = DoPowerTwoArgFunction(A, B);
        res.promoteType(NLS_DOUBLE);
        return res;
    } break;
    case NLS_LOGICAL:
    case NLS_GO_HANDLE:
    case NLS_HANDLE:
    case NLS_CELL_ARRAY:
    case NLS_STRING_ARRAY:
    case NLS_STRUCT_ARRAY:
    case NLS_CLASS_ARRAY:
    case NLS_CLASSDEF_ARRAY:
    case NLS_FUNCTION_HANDLE:
    default: {
        needToOverload = true;
    } break;
    }
    return {};
}
//=============================================================================
} // namespace Nelson
//=============================================================================
