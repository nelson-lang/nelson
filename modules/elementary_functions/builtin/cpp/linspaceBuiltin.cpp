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
#include <complex>
#include <limits>
#include <type_traits>
#include "linspaceBuiltin.hpp"
#include "NelsonComplexStorage.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
// Products and sums must round one by one: no fused multiply-add.
#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#elif defined(_MSC_VER)
#pragma fp_contract(off)
#endif
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace {
//=============================================================================
// A complex value with a zero imaginary part is used as a real value.
struct LinspaceValue
{
    double re = 0.;
    double im = 0.;
    bool isSingle = false;
};
//=============================================================================
const double linspaceNaN = std::copysign(std::numeric_limits<double>::quiet_NaN(), -1.);
// Up to this count, k and m are exact in single, and single operations on single values
// give the same result as double operations rounded to single.
constexpr indexType singleExactCount = indexType(1) << 24;
//=============================================================================
static LinspaceValue
linspaceEndpoint(const ArrayOf& param);
static double
roundIf(double x, bool toSingle);
static LinspaceValue
roundIf(const LinspaceValue& z, bool toSingle);
static LinspaceValue
divideValue(const LinspaceValue& z, double d, bool toSingle);
static LinspaceValue
scaleValue(double k, const LinspaceValue& z, bool toSingle);
static LinspaceValue
combineValues(const LinspaceValue& a, const LinspaceValue& b, bool subtract, bool toSingle);
template <class T, class F>
static void
fillInterior(T* y, indexType m, F point);
template <class T, class F>
static void
fillInteriorSingle(T* y, indexType m, F point);
template <class T>
static void
linspaceRealFill(T* y, const LinspaceValue& a, const LinspaceValue& b, indexType n);
template <class T>
static void
linspaceComplexFill(
    std::complex<T>* y, const LinspaceValue& a, const LinspaceValue& b, indexType n);
//=============================================================================
}
//=============================================================================
ArrayOfVector
Nelson::ElementaryFunctionsGateway::linspaceBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 2, 3);
    nargoutcheck(nLhs, 0, 1);
    indexType n = 100;
    bool nPointsIsNaN = false;
    if (argIn.size() == 3) {
        ArrayOf param3 = argIn[2];
        if (!param3.isScalar()) {
            Error(L"Nelson:elementary_functions:inputsParametersScalars",
                L"Inputs parameters must be scalars.");
        }
        param3.makeDense();
        double nd = 0.;
        if (param3.isComplex()) {
            // A complex count is accepted when its floored imaginary part is zero.
            param3.promoteType(NLS_DCOMPLEX);
            std::complex<double> z = param3.asDoubleComplexScalar();
            if (std::floor(z.imag()) != 0.) {
                Error(L"Nelson:elementary_functions:thirdArgumentIntegerValue",
                    L"Third argument should be an integer value.");
            }
            nd = z.real();
        } else {
            param3.promoteType(NLS_DOUBLE);
            nd = param3.asDoubleScalar();
        }
        if (std::isnan(nd)) {
            // NaN points: a single NaN
            nPointsIsNaN = true;
        } else if (nd > 0 && std::isinf(nd)) {
            Error(L"Nelson:elementary_functions:requestedArrayTooLarge",
                L"Requested array exceeds the maximum possible variable size.");
        } else {
            // non integer number of points: n is floored
            n = (nd < 1) ? 0 : static_cast<indexType>(std::floor(nd));
        }
    }
    if (!argIn[0].isScalar() || !argIn[1].isScalar()) {
        Error(L"Nelson:elementary_functions:inputsParametersScalars",
            L"Inputs parameters must be scalars.");
    }
    LinspaceValue a = linspaceEndpoint(argIn[0]);
    LinspaceValue b = linspaceEndpoint(argIn[1]);
    const bool isSingle = a.isSingle || b.isSingle;
    const NelsonType realClass = isSingle ? NLS_SINGLE : NLS_DOUBLE;
    if (nPointsIsNaN || n == 0) {
        ArrayOf res = nPointsIsNaN ? ArrayOf::doubleScalar(linspaceNaN) : ArrayOf::empty(1, 0);
        res.promoteType(realClass);
        retval << res;
        return retval;
    }
    const bool isComplex = a.im != 0. || b.im != 0.;
    const NelsonType destinationClass
        = isComplex ? (isSingle ? NLS_SCOMPLEX : NLS_DCOMPLEX) : realClass;
    void* values = ArrayOf::allocateArrayOf(destinationClass, n, stringVector(), false);
    ArrayOf res = ArrayOf(destinationClass, Dimensions(1, n), values);
    if (isComplex) {
        if (isSingle) {
            linspaceComplexFill<single>(
                TypeTraits::asComplex<single>(static_cast<single*>(values)), a, b, n);
        } else {
            linspaceComplexFill<double>(
                TypeTraits::asComplex<double>(static_cast<double*>(values)), a, b, n);
        }
        res.demoteIfReal();
    } else if (isSingle) {
        linspaceRealFill<single>(static_cast<single*>(values), a, b, n);
    } else {
        linspaceRealFill<double>(static_cast<double*>(values), a, b, n);
    }
    retval << res;
    return retval;
}
//=============================================================================
namespace {
//=============================================================================
LinspaceValue
linspaceEndpoint(const ArrayOf& param)
{
    LinspaceValue e;
    switch (param.dataClass()) {
    case NLS_SINGLE: {
        e.re = param.asSingleScalar();
        e.isSingle = true;
    } break;
    case NLS_SCOMPLEX: {
        std::complex<single> z = param.asSingleComplexScalar();
        e.re = z.real();
        e.im = z.imag();
        e.isSingle = true;
    } break;
    case NLS_DCOMPLEX: {
        std::complex<double> z = param.asDoubleComplexScalar();
        e.re = z.real();
        e.im = z.imag();
    } break;
    default: {
        ArrayOf p(param);
        p.promoteType(NLS_DOUBLE);
        e.re = p.asDoubleScalar();
    } break;
    }
    return e;
}
//=============================================================================
// Operations run in double; a result involving a single value is rounded to single.
double
roundIf(double x, bool toSingle)
{
    return toSingle ? static_cast<double>(static_cast<single>(x)) : x;
}
//=============================================================================
LinspaceValue
roundIf(const LinspaceValue& z, bool toSingle)
{
    return LinspaceValue { roundIf(z.re, toSingle), roundIf(z.im, toSingle), toSingle };
}
//=============================================================================
LinspaceValue
divideValue(const LinspaceValue& z, double d, bool toSingle)
{
    return roundIf(LinspaceValue { z.re / d, z.im / d }, toSingle);
}
//=============================================================================
// Real k times z: the zero imaginary part of k sets the sign of zero parts, and a
// NaN part makes the other part NaN unless the matching part of z is zero.
LinspaceValue
scaleValue(double k, const LinspaceValue& z, bool toSingle)
{
    if (z.im == 0.) {
        return roundIf(LinspaceValue { k * z.re, 0. }, toSingle);
    }
    LinspaceValue r { k * z.re, k * z.im };
    if (r.re == 0.) {
        r.re = (std::signbit(r.re) && !std::signbit(z.im)) ? -0. : 0.;
    }
    if (r.im == 0.) {
        r.im = (std::signbit(r.im) && std::signbit(z.re)) ? -0. : 0.;
    }
    const bool nanRe = r.re != r.re;
    const bool nanIm = r.im != r.im;
    if (nanRe && !nanIm) {
        r.im = linspaceNaN;
    } else if (nanIm && !nanRe && z.re != 0.) {
        r.re = linspaceNaN;
    }
    return roundIf(r, toSingle);
}
//=============================================================================
// a + b or a - b; a real operand leaves the imaginary part of the other one unchanged.
LinspaceValue
combineValues(const LinspaceValue& a, const LinspaceValue& b, bool subtract, bool toSingle)
{
    double im = a.im;
    if (b.im != 0.) {
        const double other = subtract ? 0. - b.im : b.im;
        im = (a.im == 0.) ? other : (subtract ? a.im - b.im : a.im + b.im);
    }
    return roundIf(LinspaceValue { subtract ? a.re - b.re : a.re + b.re, im }, toSingle);
}
//=============================================================================
// y[k] = point(k) for k = 1 .. m - 1; an int index lets the compiler vectorize the loop.
template <class T, class F>
void
fillInterior(T* y, indexType m, F point)
{
    if (m <= static_cast<indexType>(std::numeric_limits<int>::max())) {
        const int last = static_cast<int>(m);
        for (int k = 1; k < last; ++k) {
            y[k] = point(static_cast<double>(k));
        }
    } else {
        for (indexType k = 1; k < m; ++k) {
            y[k] = point(static_cast<double>(static_cast<long long>(k)));
        }
    }
}
//=============================================================================
// Same as fillInterior with k in single, for m <= singleExactCount.
template <class T, class F>
void
fillInteriorSingle(T* y, indexType m, F point)
{
    const int last = static_cast<int>(m);
    for (int k = 1; k < last; ++k) {
        y[k] = point(static_cast<single>(k));
    }
}
//=============================================================================
// Point k of m = n - 1 is (2k - m) * (b / m) when b == -a, else a + k * (b - a) / m,
// with overflow fallbacks; ends are a and b, a single a scales -a instead of b.
template <class T>
void
linspaceRealFill(T* y, const LinspaceValue& a, const LinspaceValue& b, indexType n)
{
    constexpr bool toSingle = std::is_same<T, single>::value;
    if (n == 1) {
        y[0] = static_cast<T>(b.re);
        return;
    }
    const indexType m = n - 1;
    const double dm = static_cast<double>(m);
    const double d1 = a.re;
    const double d2 = b.re;
    if (m >= 2 && d1 == -d2) {
        const bool negateStart = toSingle && a.isSingle;
        const double s = negateStart ? -d1 : d2;
        const double q = roundIf(s / dm, negateStart || b.isSingle);
        if (toSingle && m <= singleExactCount) {
            fillInteriorSingle(y, m, [=](single k) {
                return static_cast<T>((2.f * k - static_cast<single>(m)) * static_cast<single>(q));
            });
        } else {
            fillInterior(y, m, [=](double k) { return static_cast<T>((2. * k - dm) * q); });
        }
        if (m % 2 == 0) {
            y[m / 2] = T(0);
        }
        y[0] = static_cast<T>(d1);
        y[m] = static_cast<T>(s);
        return;
    }
    if (d1 == d2) {
        const T v = static_cast<T>(d1);
        for (indexType k = 0; k < n; ++k) {
            y[k] = v;
        }
        return;
    }
    const double diff = roundIf(d2 - d1, toSingle);
    if (std::isinf(roundIf(diff * (dm - 1.), toSingle))) {
        if (std::isinf(diff)) {
            const double q2 = roundIf(d2 / dm, b.isSingle);
            const double q1 = roundIf(d1 / dm, a.isSingle);
            const bool single1 = a.isSingle;
            const bool single2 = b.isSingle;
            fillInterior(y, m, [=](double k) {
                const double t = roundIf(d1 + roundIf(q2 * k, single2), toSingle);
                return static_cast<T>(t - roundIf(q1 * k, single1));
            });
        } else {
            const double step = roundIf(diff / dm, toSingle);
            fillInterior(
                y, m, [=](double k) { return static_cast<T>(d1 + roundIf(k * step, toSingle)); });
        }
    } else if (toSingle && m <= singleExactCount) {
        const single diffSingle = static_cast<single>(diff);
        const single mSingle = static_cast<single>(m);
        if (a.isSingle) {
            const single start = static_cast<single>(d1);
            fillInteriorSingle(
                y, m, [=](single k) { return static_cast<T>(start + (k * diffSingle) / mSingle); });
        } else {
            fillInteriorSingle(y, m, [=](single k) {
                return static_cast<T>(d1 + static_cast<double>((k * diffSingle) / mSingle));
            });
        }
    } else {
        fillInterior(y, m, [=](double k) {
            return static_cast<T>(d1 + roundIf(roundIf(k * diff, toSingle) / dm, toSingle));
        });
    }
    y[0] = static_cast<T>(d1);
    y[m] = static_cast<T>(d2);
}
//=============================================================================
// Same rules as linspaceRealFill on complex values.
template <class T>
void
linspaceComplexFill(std::complex<T>* y, const LinspaceValue& a, const LinspaceValue& b, indexType n)
{
    constexpr bool toSingle = std::is_same<T, single>::value;
    auto store = [](const LinspaceValue& z) {
        return std::complex<T>(static_cast<T>(z.re), static_cast<T>(z.im));
    };
    // a double endpoint converted to single loses the sign of a zero imaginary part
    auto storeEnd = [](const LinspaceValue& z) {
        const bool dropZeroSign = toSingle && !z.isSingle && z.im == 0.;
        return std::complex<T>(static_cast<T>(z.re), static_cast<T>(dropZeroSign ? 0. : z.im));
    };
    if (n == 1) {
        y[0] = storeEnd(b);
        return;
    }
    const indexType m = n - 1;
    const double dm = static_cast<double>(m);
    if (m >= 2 && a.re == -b.re && a.im == -b.im) {
        const bool negateStart = toSingle && a.isSingle;
        const LinspaceValue s = negateStart ? LinspaceValue { -a.re, -a.im, true } : b;
        const LinspaceValue q = divideValue(s, dm, s.isSingle);
        fillInterior(y, m, [=](double k) { return store(scaleValue(2. * k - dm, q, false)); });
        if (m % 2 == 0) {
            y[m / 2] = std::complex<T>(T(0), T(0));
        }
        y[0] = storeEnd(a);
        y[m] = storeEnd(s);
        return;
    }
    if (a.re == b.re && a.im == b.im) {
        const std::complex<T> v = storeEnd(a);
        for (indexType k = 0; k < n; ++k) {
            y[k] = v;
        }
        return;
    }
    const LinspaceValue diff = roundIf(LinspaceValue { b.re - a.re, b.im - a.im }, toSingle);
    const LinspaceValue c = scaleValue(dm - 1., diff, toSingle);
    if (std::isinf(c.re) || std::isinf(c.im)) {
        if (std::isinf(diff.re) || std::isinf(diff.im)) {
            const LinspaceValue q2 = divideValue(b, dm, b.isSingle);
            const LinspaceValue q1 = divideValue(a, dm, a.isSingle);
            fillInterior(y, m, [=](double k) {
                const LinspaceValue t
                    = combineValues(a, scaleValue(k, q2, b.isSingle), false, toSingle);
                return store(combineValues(t, scaleValue(k, q1, a.isSingle), true, toSingle));
            });
        } else {
            const LinspaceValue step = divideValue(diff, dm, toSingle);
            fillInterior(y, m, [=](double k) {
                return store(combineValues(a, scaleValue(k, step, toSingle), false, toSingle));
            });
        }
    } else if (std::isfinite(diff.re) && std::isfinite(diff.im) && diff.re != 0. && diff.im != 0.
        && a.im != 0.) {
        // finite nonzero parts: no zero sign, NaN or real operand case to handle
        const double ar = a.re;
        const double ai = a.im;
        fillInterior(y, m, [=](double k) {
            const double pr = roundIf(roundIf(k * diff.re, toSingle) / dm, toSingle);
            const double pi = roundIf(roundIf(k * diff.im, toSingle) / dm, toSingle);
            return std::complex<T>(static_cast<T>(ar + pr), static_cast<T>(ai + pi));
        });
    } else {
        fillInterior(y, m, [=](double k) {
            const LinspaceValue p = scaleValue(k, diff, toSingle);
            return store(combineValues(a, divideValue(p, dm, toSingle), false, toSingle));
        });
    }
    y[0] = storeEnd(a);
    y[m] = storeEnd(b);
}
//=============================================================================
}
//=============================================================================
