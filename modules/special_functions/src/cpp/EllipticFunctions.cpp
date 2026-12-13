//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include <limits>
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include "EllipticFunctions.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Both families are evaluated with the arithmetic-geometric mean (AGM):
//   a(0) = 1, b(0) = sqrt(1 - m), c(0) = sqrt(m)
//   a(i) = (a(i-1) + b(i-1)) / 2, b(i) = sqrt(a(i-1) * b(i-1)),
//   c(i) = (a(i-1) - b(i-1)) / 2
// Abramowitz and Stegun, Handbook of Mathematical Functions, 16.4 and 17.6.
//=============================================================================
static const int AGM_MAX_STEPS = 128;
//=============================================================================
static bool
isRealFloatingPoint(const ArrayOf& value)
{
    return (value.dataClass() == NLS_DOUBLE || value.dataClass() == NLS_SINGLE);
}
//=============================================================================
static bool
isDenseReal(const ArrayOf& value)
{
    return !value.isSparse() && value.dataClass() != NLS_DCOMPLEX
        && value.dataClass() != NLS_SCOMPLEX;
}
//=============================================================================
template <typename T>
static bool
isParameterInRange(const T* m, indexType elementCount)
{
    for (indexType k = 0; k < elementCount; ++k) {
        if (m[k] < (T)0 || m[k] > (T)1) {
            return false;
        }
    }
    return true;
}
//=============================================================================
// Number of AGM steps after which the correction 2^i * c(i)^2 of the series
// of E falls below the tolerance.
template <typename T>
static int
agmStepCount(T m, T tolerance)
{
    T a = (T)1;
    T b = std::sqrt((T)1 - m);
    T previousC = std::numeric_limits<T>::quiet_NaN();
    T scale = (T)1;
    int steps = 0;
    while (true) {
        T c = (a - b) / (T)2;
        T nextA = (a + b) / (T)2;
        b = std::sqrt(a * b);
        a = nextA;
        steps++;
        scale *= (T)2;
        if (!(scale * c * c > tolerance)) {
            break;
        }
        if (c == previousC || steps >= AGM_MAX_STEPS) {
            Error("Nelson:ellipke:failedConvergence",
                "Failed to converge: tolerance is below machine precision.");
        }
        previousC = c;
    }
    return steps;
}
//=============================================================================
template <typename T>
static void
completeIntegralsValue(T m, int steps, T& k, T* e)
{
    if (std::isnan(m)) {
        k = m;
        if (e) {
            *e = m;
        }
        return;
    }
    if (m == (T)1) {
        k = std::numeric_limits<T>::infinity();
        if (e) {
            *e = (T)1;
        }
        return;
    }
    const T halfPi = (T)1.57079632679489661923132169163975144;
    T a = (T)1;
    T b = std::sqrt((T)1 - m);
    T sum = m;
    T scale = (T)1;
    for (int i = 0; i < steps; ++i) {
        T c = (a - b) / (T)2;
        T nextA = (a + b) / (T)2;
        b = std::sqrt(a * b);
        a = nextA;
        scale *= (T)2;
        sum += scale * c * c;
    }
    k = halfPi / a;
    if (e) {
        *e = k * ((T)1 - sum / (T)2);
    }
}
//=============================================================================
template <typename T>
static void
completeIntegrals(NelsonType destinationType, const ArrayOf& M, T tolerance, bool computeE,
    ArrayOf& K, ArrayOf& E)
{
    Dimensions dims = M.dimensions();
    indexType elementCount = dims.elementCount();
    const T* ptrM = (const T*)M.dataPointer();
    if (!isParameterInRange<T>(ptrM, elementCount)) {
        Error("Nelson:ellipke:outOfRange", "M must be in the range 0 <= M <= 1.");
    }
    // AGM converges more slowly as M grows: the largest parameter below 1
    // gives the number of steps applied to the whole array.
    bool found = false;
    T largest = (T)0;
    for (indexType i = 0; i < elementCount; ++i) {
        T value = ptrM[i];
        if (value < (T)1 && (!found || value > largest)) {
            largest = value;
            found = true;
        }
    }
    int steps = found ? agmStepCount<T>(largest, tolerance) : 1;

    T* ptrK = (T*)ArrayOf::allocateArrayOf(destinationType, elementCount, stringVector(), false);
    K = ArrayOf(destinationType, dims, ptrK);
    T* ptrE = nullptr;
    if (computeE) {
        ptrE = (T*)ArrayOf::allocateArrayOf(destinationType, elementCount, stringVector(), false);
        E = ArrayOf(destinationType, dims, ptrE);
    }
    OMP_PARALLEL_FOR_LOOP(elementCount)
    for (ompIndexType i = 0; i < (ompIndexType)elementCount; ++i) {
        completeIntegralsValue<T>(ptrM[i], steps, ptrK[i], ptrE ? &ptrE[i] : nullptr);
    }
}
//=============================================================================
void
CompleteEllipticIntegrals(const ArrayOf& M, bool hasTolerance, double tolerance, bool computeE,
    ArrayOf& K, ArrayOf& E, bool& needToOverload)
{
    needToOverload = false;
    if (!isDenseReal(M)) {
        Error(L"Nelson:types:denseRealExpected", L"Input argument must be dense and real.");
    }
    if (!isRealFloatingPoint(M)) {
        needToOverload = true;
        return;
    }
    if (M.isEmpty()) {
        K = M;
        K.ensureSingleOwner();
        if (computeE) {
            E = M;
            E.ensureSingleOwner();
        }
        return;
    }
    if (M.dataClass() == NLS_DOUBLE) {
        double tol = hasTolerance ? tolerance : std::numeric_limits<double>::epsilon();
        completeIntegrals<double>(NLS_DOUBLE, M, tol, computeE, K, E);
    } else {
        single tol = hasTolerance ? (single)tolerance : std::numeric_limits<single>::epsilon();
        completeIntegrals<single>(NLS_SINGLE, M, tol, computeE, K, E);
    }
}
//=============================================================================
template <typename T>
static void
jacobiValue(T u, T m, T tolerance, T& sn, T& cn, T& dn)
{
    if (std::isnan(u) || std::isnan(m)) {
        sn = std::numeric_limits<T>::quiet_NaN();
        cn = sn;
        dn = sn;
        return;
    }
    if (m == (T)1) {
        // sn = tanh(u), cn = dn = sech(u)
        sn = std::tanh(u);
        cn = (T)1 / std::cosh(u);
        dn = cn;
        return;
    }
    T a[AGM_MAX_STEPS + 1];
    T c[AGM_MAX_STEPS + 1];
    a[0] = (T)1;
    c[0] = std::sqrt(m);
    T b = std::sqrt((T)1 - m);
    int n = 0;
    while (c[n] > tolerance && n < AGM_MAX_STEPS) {
        a[n + 1] = (a[n] + b) / (T)2;
        c[n + 1] = (a[n] - b) / (T)2;
        b = std::sqrt(a[n] * b);
        n++;
        if (c[n] == c[n - 1]) {
            break;
        }
    }
    // descending Landen transformation: phi(n) = 2^n * a(n) * u, then
    // sin(2 * phi(i-1) - phi(i)) = (c(i) / a(i)) * sin(phi(i))
    T phi = std::ldexp(a[n] * u, n);
    for (int i = n; i > 0; --i) {
        phi = (std::asin(c[i] * std::sin(phi) / a[i]) + phi) / (T)2;
    }
    sn = std::sin(phi);
    cn = std::cos(phi);
    dn = std::sqrt((T)1 - m * sn * sn);
}
//=============================================================================
template <typename T>
static void
jacobiFunctions(NelsonType destinationType, const Dimensions& dims, const ArrayOf& U,
    const ArrayOf& M, T tolerance, ArrayOf& SN, ArrayOf& CN, ArrayOf& DN)
{
    const T* ptrU = (const T*)U.dataPointer();
    const T* ptrM = (const T*)M.dataPointer();
    if (!isParameterInRange<T>(ptrM, M.elementCount())) {
        Error("Nelson:ellipj:outOfRange", "M must be in the range 0 <= M <= 1.");
    }
    indexType elementCount = dims.elementCount();
    T* ptrSN = (T*)ArrayOf::allocateArrayOf(destinationType, elementCount, stringVector(), false);
    SN = ArrayOf(destinationType, dims, ptrSN);
    T* ptrCN = (T*)ArrayOf::allocateArrayOf(destinationType, elementCount, stringVector(), false);
    CN = ArrayOf(destinationType, dims, ptrCN);
    T* ptrDN = (T*)ArrayOf::allocateArrayOf(destinationType, elementCount, stringVector(), false);
    DN = ArrayOf(destinationType, dims, ptrDN);
    bool scalarU = U.isScalar();
    bool scalarM = M.isScalar();
    OMP_PARALLEL_FOR_LOOP(elementCount)
    for (ompIndexType i = 0; i < (ompIndexType)elementCount; ++i) {
        T u = scalarU ? ptrU[0] : ptrU[i];
        T m = scalarM ? ptrM[0] : ptrM[i];
        jacobiValue<T>(u, m, tolerance, ptrSN[i], ptrCN[i], ptrDN[i]);
    }
}
//=============================================================================
void
JacobiEllipticFunctions(const ArrayOf& U, const ArrayOf& M, bool hasTolerance, double tolerance,
    ArrayOf& SN, ArrayOf& CN, ArrayOf& DN, bool& needToOverload)
{
    needToOverload = false;
    if (!isDenseReal(U) || !isDenseReal(M)) {
        Error(L"Nelson:types:denseRealExpected", L"Input argument must be dense and real.");
    }
    if (!isRealFloatingPoint(U) || !isRealFloatingPoint(M)) {
        needToOverload = true;
        return;
    }
    Dimensions dims;
    if (U.isScalar()) {
        dims = M.dimensions();
    } else if (M.isScalar()) {
        dims = U.dimensions();
    } else {
        dims = U.dimensions();
        if (!dims.equals(M.dimensions())) {
            Error("Nelson:ellipj:sizeMismatch", "U and M must be the same size.");
        }
    }
    bool asSingle = (U.dataClass() == NLS_SINGLE || M.dataClass() == NLS_SINGLE);
    NelsonType destinationType = asSingle ? NLS_SINGLE : NLS_DOUBLE;
    if (dims.elementCount() == 0) {
        SN = ArrayOf::empty(dims);
        SN.promoteType(destinationType);
        CN = SN;
        CN.ensureSingleOwner();
        DN = SN;
        DN.ensureSingleOwner();
        return;
    }
    ArrayOf UU(U);
    ArrayOf MM(M);
    UU.promoteType(destinationType);
    MM.promoteType(destinationType);
    if (asSingle) {
        single tol = hasTolerance ? (single)tolerance : std::numeric_limits<single>::epsilon();
        jacobiFunctions<single>(NLS_SINGLE, dims, UU, MM, tol, SN, CN, DN);
    } else {
        double tol = hasTolerance ? tolerance : std::numeric_limits<double>::epsilon();
        jacobiFunctions<double>(NLS_DOUBLE, dims, UU, MM, tol, SN, CN, DN);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
