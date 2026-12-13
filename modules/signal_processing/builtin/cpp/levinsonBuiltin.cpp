//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "levinsonBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "i18n.hpp"
#include <cmath>
#include <complex>
#include <vector>
//=============================================================================
// [a, e, k] = levinson(r, n)
//   Levinson-Durbin recursion: coefficients a of the autoregressive model of
//   order n whose autocorrelation sequence is r, prediction error e and
//   reflection coefficients k. Each column of a matrix r is one sequence: a has
//   one row per sequence, e one element per sequence, k one column per sequence.
//=============================================================================
namespace Nelson::SignalProcessingGateway {
//=============================================================================
template <class T>
static inline T
conjugateOf(const T& value)
{
    return value;
}
//=============================================================================
template <class T>
static inline std::complex<T>
conjugateOf(const std::complex<T>& value)
{
    return std::conj(value);
}
//=============================================================================
static indexType
modelOrder(const ArrayOfVector& argIn, indexType sequenceLength);
template <class T>
static T
levinsonDurbin(const T* r, indexType order, T* current, T* reflection);
template <class T>
static ArrayOfVector
levinsonOfClass(ArrayOf& r, NelsonType destinationClass, NelsonType realClass, indexType order,
    indexType sequenceLength, indexType sequenceCount, int nLhs);
//=============================================================================
ArrayOfVector
levinsonBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 3);
    ArrayOf r = argIn[0];
    if (!r.isNumeric()) {
        Error(L"Nelson:types:numericExpected", L"Input arguments must be numeric.");
    }
    if (r.isSparse()) {
        Error(L"Nelson:signal:levinson:sparseNotSupported", L"Sparse inputs are not supported.");
    }
    if (r.isEmpty()) {
        Error(
            L"Nelson:validators:mustBeNonempty", L"%s must be nonempty.", L"Autocorrelation input");
    }
    if (r.dimensions().length() > 2) {
        Error(L"Nelson:signal:levinson:matrixExpected",
            L"Autocorrelation input must be a vector or a matrix.");
    }
    bool isVector = r.isVector();
    indexType sequenceLength = isVector ? r.elementCount() : r.rows();
    indexType sequenceCount = isVector ? 1 : r.columns();
    indexType order = modelOrder(argIn, sequenceLength);

    bool isSingle = (r.dataClass() == NLS_SINGLE || r.dataClass() == NLS_SCOMPLEX);
    if (r.isComplex()) {
        if (isSingle) {
            return levinsonOfClass<std::complex<single>>(
                r, NLS_SCOMPLEX, NLS_SINGLE, order, sequenceLength, sequenceCount, nLhs);
        }
        return levinsonOfClass<std::complex<double>>(
            r, NLS_DCOMPLEX, NLS_DOUBLE, order, sequenceLength, sequenceCount, nLhs);
    }
    if (isSingle) {
        return levinsonOfClass<single>(
            r, NLS_SINGLE, NLS_SINGLE, order, sequenceLength, sequenceCount, nLhs);
    }
    return levinsonOfClass<double>(
        r, NLS_DOUBLE, NLS_DOUBLE, order, sequenceLength, sequenceCount, nLhs);
}
//=============================================================================
static indexType
modelOrder(const ArrayOfVector& argIn, indexType sequenceLength)
{
    if (argIn.size() < 2 || argIn[1].isEmpty()) {
        return sequenceLength - 1;
    }
    ArrayOf orderArg = argIn[1];
    if (!orderArg.isNumeric() || !orderArg.isScalar() || orderArg.isComplex()
        || orderArg.isSparse()) {
        Error(L"Nelson:signal:levinson:invalidOrder",
            L"Model order must be a nonnegative integer scalar.");
    }
    double value = orderArg.asDoubleScalar();
    if (!std::isfinite(value) || value < 0 || value != std::floor(value)) {
        Error(L"Nelson:signal:levinson:invalidOrder",
            L"Model order must be a nonnegative integer scalar.");
    }
    if (value > static_cast<double>(sequenceLength - 1)) {
        Error(L"Nelson:signal:levinson:orderTooLarge",
            L"Model order must be less than the length of the autocorrelation sequence.");
    }
    return static_cast<indexType>(value);
}
//=============================================================================
// One sequence: current holds order + 1 coefficients on return, reflection (when
// not null) the order reflection coefficients. Returns the prediction error.
// The coefficient update a(i) <- a(i) + k * conj(a(m - i)) is done in place by
// processing the pairs (i, m - i) together.
template <class T>
static T
levinsonDurbin(const T* r, indexType order, T* current, T* reflection)
{
    current[0] = T(1);
    T predictionError = r[0];
    for (indexType m = 1; m <= order; ++m) {
        T acc = r[m];
        for (indexType i = 1; i < m; ++i) {
            acc += current[i] * r[m - i];
        }
        T k = -acc / predictionError;
        indexType half = m / 2;
        for (indexType i = 1; i <= half; ++i) {
            indexType mirror = m - i;
            T low = current[i];
            T high = current[mirror];
            current[i] = low + k * conjugateOf(high);
            if (mirror != i) {
                current[mirror] = high + k * conjugateOf(low);
            }
        }
        current[m] = k;
        predictionError *= (T(1) - k * conjugateOf(k));
        if (reflection != nullptr) {
            reflection[m - 1] = k;
        }
    }
    return predictionError;
}
//=============================================================================
template <class T>
static ArrayOfVector
levinsonOfClass(ArrayOf& r, NelsonType destinationClass, NelsonType realClass, indexType order,
    indexType sequenceLength, indexType sequenceCount, int nLhs)
{
    r.promoteType(destinationClass);
    const T* rData = static_cast<const T*>(r.dataPointer());
    indexType coefficientCount = order + 1;

    Dimensions dimsA(sequenceCount, coefficientCount);
    T* aData = static_cast<T*>(
        ArrayOf::allocateArrayOf(destinationClass, dimsA.elementCount(), stringVector(), false));
    ArrayOf a = ArrayOf(destinationClass, dimsA, aData);

    Dimensions dimsE(sequenceCount, 1);
    T* eData = static_cast<T*>(
        ArrayOf::allocateArrayOf(destinationClass, dimsE.elementCount(), stringVector(), false));
    ArrayOf e = ArrayOf(destinationClass, dimsE, eData);

    bool wantReflection = (nLhs > 2);
    T* kData = nullptr;
    ArrayOf k;
    if (wantReflection) {
        Dimensions dimsK(order, sequenceCount);
        if (order == 0) {
            k = ArrayOf::empty(dimsK);
            k.promoteType(realClass);
        } else {
            kData = static_cast<T*>(ArrayOf::allocateArrayOf(
                destinationClass, dimsK.elementCount(), stringVector(), false));
            k = ArrayOf(destinationClass, dimsK, kData);
        }
    }

    std::vector<T> current(static_cast<size_t>(coefficientCount));
    for (indexType col = 0; col < sequenceCount; ++col) {
        const T* sequence = rData + col * sequenceLength;
        T* reflection = (kData != nullptr) ? (kData + col * order) : nullptr;
        eData[col] = levinsonDurbin<T>(sequence, order, current.data(), reflection);
        for (indexType i = 0; i < coefficientCount; ++i) {
            aData[col + i * sequenceCount] = current[static_cast<size_t>(i)];
        }
    }

    a.demoteIfReal();
    e.demoteIfReal();
    ArrayOfVector retval;
    retval << a;
    if (nLhs > 1) {
        retval << e;
    }
    if (wantReflection) {
        if (order != 0) {
            k.demoteIfReal();
        }
        retval << k;
    }
    return retval;
}
//=============================================================================
} // namespace Nelson::SignalProcessingGateway
//=============================================================================
