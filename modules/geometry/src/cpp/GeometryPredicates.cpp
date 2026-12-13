//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GeometryPredicates.hpp"
#include <algorithm>
#include <cmath>
#include <vector>
//=============================================================================
namespace Nelson::Geometry {
//=============================================================================
namespace {
    //=============================================================================
    // The terms of an expansion, kept inline while they are few to avoid allocations.
    class TermBuffer
    {
    public:
        TermBuffer() = default;
        TermBuffer(const TermBuffer& other);
        TermBuffer&
        operator=(const TermBuffer& other);
        size_t
        size() const
        {
            return m_size;
        }
        bool
        empty() const
        {
            return m_size == 0;
        }
        double*
        begin()
        {
            return m_heap.empty() ? m_inline : m_heap.data();
        }
        const double*
        begin() const
        {
            return m_heap.empty() ? m_inline : m_heap.data();
        }
        double*
        end()
        {
            return begin() + m_size;
        }
        const double*
        end() const
        {
            return begin() + m_size;
        }
        double&
        operator[](size_t k)
        {
            return begin()[k];
        }
        double
        operator[](size_t k) const
        {
            return begin()[k];
        }
        double
        back() const
        {
            return begin()[m_size - 1];
        }
        void
        shrink(size_t count)
        {
            m_size = count;
        }
        void
        push_back(double value);

    private:
        static constexpr size_t kInline = 32;
        double m_inline[kInline];
        std::vector<double> m_heap;
        size_t m_size = 0;
    };
    //=============================================================================
    // A sum of nonoverlapping doubles in increasing magnitude, without zeros: an exact real.
    class Expansion
    {
    public:
        Expansion() = default;
        static Expansion
        difference(double a, double b);
        int
        sign() const;
        friend Expansion
        operator+(const Expansion& e, const Expansion& f);
        friend Expansion
        operator-(const Expansion& e, const Expansion& f);
        friend Expansion
        operator*(const Expansion& e, const Expansion& f);

    private:
        TermBuffer m_terms;
        void
        grow(double b);
        Expansion
        scaled(double b) const;
    };
    //=============================================================================
    // A double that records whether any operation leading to it was rounded.
    struct CheckedValue
    {
        double value = 0.;
        bool exact = true;
        static CheckedValue
        difference(double a, double b);
    };
    CheckedValue
    operator+(const CheckedValue& a, const CheckedValue& b);
    CheckedValue
    operator-(const CheckedValue& a, const CheckedValue& b);
    CheckedValue
    operator*(const CheckedValue& a, const CheckedValue& b);
    //=============================================================================
    template <typename T> struct TypeTag
    {
        using type = T;
    };
    //=============================================================================
    // Floating error bounds of the filters, with a safety factor over the strict bounds.
    constexpr double kEpsilon = 1.1102230246251565e-16;
    constexpr double kOrientation2dBound = 8.0 * kEpsilon;
    constexpr double kOrientation3dBound = 16.0 * kEpsilon;
    constexpr double kInCircleBound = 24.0 * kEpsilon;
    constexpr double kInSphereBound = 40.0 * kEpsilon;
    //=============================================================================
} // namespace
//=============================================================================
static void
twoSum(double a, double b, double& sum, double& error);
static void
twoProduct(double a, double b, double& product, double& error);
template <typename T>
static T
orientation2dValue(const T& acx, const T& acy, const T& bcx, const T& bcy);
template <typename T>
static T
orientation3dValue(const T& adx, const T& ady, const T& adz, const T& bdx, const T& bdy,
    const T& bdz, const T& cdx, const T& cdy, const T& cdz);
template <typename T>
static T
inCircleValue(const T& adx, const T& ady, const T& bdx, const T& bdy, const T& cdx, const T& cdy);
template <typename T>
static T
inSphereValue(const T* ae, const T* be, const T* ce, const T* de);
template <typename Evaluate>
static int
exactSign(const Evaluate& evaluate);
static int
signOf(double value);
//=============================================================================
int
orientation2d(const double* a, const double* b, const double* c)
{
    double detLeft = (a[0] - c[0]) * (b[1] - c[1]);
    double detRight = (a[1] - c[1]) * (b[0] - c[0]);
    double det = detLeft - detRight;
    double bound = kOrientation2dBound * (std::fabs(detLeft) + std::fabs(detRight));
    if (det > bound || -det > bound) {
        return signOf(det);
    }
    return exactSign([&](auto tag) {
        using T = typename decltype(tag)::type;
        return orientation2dValue(T::difference(a[0], c[0]), T::difference(a[1], c[1]),
            T::difference(b[0], c[0]), T::difference(b[1], c[1]));
    });
}
//=============================================================================
int
orientation3d(const double* a, const double* b, const double* c, const double* d)
{
    double adx = a[0] - d[0], ady = a[1] - d[1], adz = a[2] - d[2];
    double bdx = b[0] - d[0], bdy = b[1] - d[1], bdz = b[2] - d[2];
    double cdx = c[0] - d[0], cdy = c[1] - d[1], cdz = c[2] - d[2];
    double det = orientation3dValue(adx, ady, adz, bdx, bdy, bdz, cdx, cdy, cdz);
    double permanent = (std::fabs(bdx * cdy) + std::fabs(cdx * bdy)) * std::fabs(adz)
        + (std::fabs(cdx * ady) + std::fabs(adx * cdy)) * std::fabs(bdz)
        + (std::fabs(adx * bdy) + std::fabs(bdx * ady)) * std::fabs(cdz);
    double bound = kOrientation3dBound * permanent;
    // det(a - d, b - d, c - d) is the opposite of det(b - a, c - a, d - a)
    if (det > bound || -det > bound) {
        return -signOf(det);
    }
    return -exactSign([&](auto tag) {
        using T = typename decltype(tag)::type;
        T e[9];
        for (int k = 0; k < 3; ++k) {
            e[k] = T::difference(a[k], d[k]);
            e[3 + k] = T::difference(b[k], d[k]);
            e[6 + k] = T::difference(c[k], d[k]);
        }
        return orientation3dValue(e[0], e[1], e[2], e[3], e[4], e[5], e[6], e[7], e[8]);
    });
}
//=============================================================================
int
inCircle(const double* a, const double* b, const double* c, const double* d)
{
    double adx = a[0] - d[0], ady = a[1] - d[1];
    double bdx = b[0] - d[0], bdy = b[1] - d[1];
    double cdx = c[0] - d[0], cdy = c[1] - d[1];
    double det = inCircleValue(adx, ady, bdx, bdy, cdx, cdy);
    double permanent = (std::fabs(bdx * cdy) + std::fabs(cdx * bdy)) * (adx * adx + ady * ady)
        + (std::fabs(cdx * ady) + std::fabs(adx * cdy)) * (bdx * bdx + bdy * bdy)
        + (std::fabs(adx * bdy) + std::fabs(bdx * ady)) * (cdx * cdx + cdy * cdy);
    double bound = kInCircleBound * permanent;
    if (det > bound || -det > bound) {
        return signOf(det);
    }
    return exactSign([&](auto tag) {
        using T = typename decltype(tag)::type;
        return inCircleValue(T::difference(a[0], d[0]), T::difference(a[1], d[1]),
            T::difference(b[0], d[0]), T::difference(b[1], d[1]), T::difference(c[0], d[0]),
            T::difference(c[1], d[1]));
    });
}
//=============================================================================
int
inSphere(const double* a, const double* b, const double* c, const double* d, const double* e)
{
    double ae[3], be[3], ce[3], de[3];
    for (int k = 0; k < 3; ++k) {
        ae[k] = a[k] - e[k];
        be[k] = b[k] - e[k];
        ce[k] = c[k] - e[k];
        de[k] = d[k] - e[k];
    }
    double det = inSphereValue(ae, be, ce, de);
    const double* rows[4] = { ae, be, ce, de };
    // each lift multiplies the permanent of the 3x3 minor of the other three rows
    double permanent = 0.;
    for (int k = 0; k < 4; ++k) {
        const double* p = rows[(k + 1) % 4];
        const double* q = rows[(k + 2) % 4];
        const double* r = rows[(k + 3) % 4];
        double minor = (std::fabs(q[0] * r[1]) + std::fabs(r[0] * q[1])) * std::fabs(p[2])
            + (std::fabs(r[0] * p[1]) + std::fabs(p[0] * r[1])) * std::fabs(q[2])
            + (std::fabs(p[0] * q[1]) + std::fabs(q[0] * p[1])) * std::fabs(r[2]);
        const double* s = rows[k];
        permanent += minor * (s[0] * s[0] + s[1] * s[1] + s[2] * s[2]);
    }
    double bound = kInSphereBound * permanent;
    // the determinant is positive inside for the opposite orientation convention
    if (det > bound || -det > bound) {
        return -signOf(det);
    }
    return -exactSign([&](auto tag) {
        using T = typename decltype(tag)::type;
        T exact[12];
        for (int k = 0; k < 3; ++k) {
            exact[k] = T::difference(a[k], e[k]);
            exact[3 + k] = T::difference(b[k], e[k]);
            exact[6 + k] = T::difference(c[k], e[k]);
            exact[9 + k] = T::difference(d[k], e[k]);
        }
        return inSphereValue(exact, exact + 3, exact + 6, exact + 9);
    });
}
//=============================================================================
void
twoSum(double a, double b, double& sum, double& error)
{
    sum = a + b;
    double bVirtual = sum - a;
    double aVirtual = sum - bVirtual;
    error = (a - aVirtual) + (b - bVirtual);
}
//=============================================================================
void
twoProduct(double a, double b, double& product, double& error)
{
    product = a * b;
    error = std::fma(a, b, -product);
}
//=============================================================================
template <typename T>
T
orientation2dValue(const T& acx, const T& acy, const T& bcx, const T& bcy)
{
    return acx * bcy - acy * bcx;
}
//=============================================================================
template <typename T>
T
orientation3dValue(const T& adx, const T& ady, const T& adz, const T& bdx, const T& bdy,
    const T& bdz, const T& cdx, const T& cdy, const T& cdz)
{
    return adz * (bdx * cdy - cdx * bdy) + bdz * (cdx * ady - adx * cdy)
        + cdz * (adx * bdy - bdx * ady);
}
//=============================================================================
template <typename T>
T
inCircleValue(const T& adx, const T& ady, const T& bdx, const T& bdy, const T& cdx, const T& cdy)
{
    T aLift = adx * adx + ady * ady;
    T bLift = bdx * bdx + bdy * bdy;
    T cLift = cdx * cdx + cdy * cdy;
    return aLift * (bdx * cdy - cdx * bdy) + bLift * (cdx * ady - adx * cdy)
        + cLift * (adx * bdy - bdx * ady);
}
//=============================================================================
template <typename T>
T
inSphereValue(const T* ae, const T* be, const T* ce, const T* de)
{
    T ab = ae[0] * be[1] - be[0] * ae[1];
    T bc = be[0] * ce[1] - ce[0] * be[1];
    T cd = ce[0] * de[1] - de[0] * ce[1];
    T da = de[0] * ae[1] - ae[0] * de[1];
    T ac = ae[0] * ce[1] - ce[0] * ae[1];
    T bd = be[0] * de[1] - de[0] * be[1];
    T abc = ae[2] * bc - be[2] * ac + ce[2] * ab;
    T bcd = be[2] * cd - ce[2] * bd + de[2] * bc;
    T cda = ce[2] * da + de[2] * ac + ae[2] * cd;
    T dab = de[2] * ab + ae[2] * bd + be[2] * da;
    T aLift = ae[0] * ae[0] + ae[1] * ae[1] + ae[2] * ae[2];
    T bLift = be[0] * be[0] + be[1] * be[1] + be[2] * be[2];
    T cLift = ce[0] * ce[0] + ce[1] * ce[1] + ce[2] * ce[2];
    T dLift = de[0] * de[0] + de[1] * de[1] + de[2] * de[2];
    return (dLift * abc - cLift * dab) + (bLift * cda - aLift * bcd);
}
//=============================================================================
template <typename Evaluate>
int
exactSign(const Evaluate& evaluate)
{
    // integer or dyadic data, as in most grids, usually evaluate without any rounding
    CheckedValue checked = evaluate(TypeTag<CheckedValue>());
    if (checked.exact) {
        return signOf(checked.value);
    }
    return evaluate(TypeTag<Expansion>()).sign();
}
//=============================================================================
int
signOf(double value)
{
    return (value > 0.) - (value < 0.);
}
//=============================================================================
namespace {
    //=============================================================================
    TermBuffer::TermBuffer(const TermBuffer& other) { *this = other; }
    //=============================================================================
    TermBuffer&
    TermBuffer::operator=(const TermBuffer& other)
    {
        if (this == &other) {
            return *this;
        }
        m_size = other.m_size;
        if (m_size <= kInline) {
            m_heap.clear();
            std::copy(other.begin(), other.end(), m_inline);
        } else {
            m_heap.assign(other.begin(), other.end());
        }
        return *this;
    }
    //=============================================================================
    void
    TermBuffer::push_back(double value)
    {
        if (m_heap.empty() && m_size < kInline) {
            m_inline[m_size++] = value;
            return;
        }
        if (m_heap.empty()) {
            m_heap.assign(m_inline, m_inline + m_size);
        }
        if (m_heap.size() > m_size) {
            m_heap[m_size] = value;
        } else {
            m_heap.push_back(value);
        }
        ++m_size;
    }
    //=============================================================================
    Expansion
    Expansion::difference(double a, double b)
    {
        Expansion result;
        double sum = 0.;
        double error = 0.;
        twoSum(a, -b, sum, error);
        if (error != 0.) {
            result.m_terms.push_back(error);
        }
        if (sum != 0.) {
            result.m_terms.push_back(sum);
        }
        return result;
    }
    //=============================================================================
    int
    Expansion::sign() const
    {
        return m_terms.empty() ? 0 : signOf(m_terms.back());
    }
    //=============================================================================
    void
    Expansion::grow(double b)
    {
        // in place: each error term is written at or before the term just read
        double carry = b;
        size_t count = 0;
        for (size_t k = 0; k < m_terms.size(); ++k) {
            double sum = 0.;
            double error = 0.;
            twoSum(carry, m_terms[k], sum, error);
            if (error != 0.) {
                m_terms[count++] = error;
            }
            carry = sum;
        }
        m_terms.shrink(count);
        if (carry != 0.) {
            m_terms.push_back(carry);
        }
    }
    //=============================================================================
    Expansion
    Expansion::scaled(double b) const
    {
        Expansion result;
        if (m_terms.empty() || b == 0.) {
            return result;
        }
        double carry = 0.;
        double error = 0.;
        twoProduct(m_terms[0], b, carry, error);
        if (error != 0.) {
            result.m_terms.push_back(error);
        }
        for (size_t k = 1; k < m_terms.size(); ++k) {
            double high = 0.;
            double low = 0.;
            twoProduct(m_terms[k], b, high, low);
            double sum = 0.;
            twoSum(carry, low, sum, error);
            if (error != 0.) {
                result.m_terms.push_back(error);
            }
            twoSum(high, sum, carry, error);
            if (error != 0.) {
                result.m_terms.push_back(error);
            }
        }
        if (carry != 0.) {
            result.m_terms.push_back(carry);
        }
        return result;
    }
    //=============================================================================
    Expansion
    operator+(const Expansion& e, const Expansion& f)
    {
        const Expansion& longer = e.m_terms.size() >= f.m_terms.size() ? e : f;
        const Expansion& shorter = e.m_terms.size() >= f.m_terms.size() ? f : e;
        Expansion result(longer);
        for (double term : shorter.m_terms) {
            result.grow(term);
        }
        return result;
    }
    //=============================================================================
    Expansion
    operator-(const Expansion& e, const Expansion& f)
    {
        Expansion result(e);
        for (double term : f.m_terms) {
            result.grow(-term);
        }
        return result;
    }
    //=============================================================================
    Expansion
    operator*(const Expansion& e, const Expansion& f)
    {
        const Expansion& longer = e.m_terms.size() >= f.m_terms.size() ? e : f;
        const Expansion& shorter = e.m_terms.size() >= f.m_terms.size() ? f : e;
        Expansion result;
        for (double term : shorter.m_terms) {
            Expansion part = longer.scaled(term);
            for (double value : part.m_terms) {
                result.grow(value);
            }
        }
        return result;
    }
    //=============================================================================
    CheckedValue
    CheckedValue::difference(double a, double b)
    {
        CheckedValue result;
        double error = 0.;
        twoSum(a, -b, result.value, error);
        result.exact = error == 0.;
        return result;
    }
    //=============================================================================
    CheckedValue
    operator+(const CheckedValue& a, const CheckedValue& b)
    {
        CheckedValue result;
        double error = 0.;
        twoSum(a.value, b.value, result.value, error);
        result.exact = a.exact && b.exact && error == 0.;
        return result;
    }
    //=============================================================================
    CheckedValue
    operator-(const CheckedValue& a, const CheckedValue& b)
    {
        CheckedValue result;
        double error = 0.;
        twoSum(a.value, -b.value, result.value, error);
        result.exact = a.exact && b.exact && error == 0.;
        return result;
    }
    //=============================================================================
    CheckedValue
    operator*(const CheckedValue& a, const CheckedValue& b)
    {
        // below 2^-969 the rounding error of a product may itself be lost
        constexpr double smallestSafeProduct = 2.0041683600089728e-292;
        CheckedValue result;
        double error = 0.;
        twoProduct(a.value, b.value, result.value, error);
        bool representable = result.value == 0. ? (a.value == 0. || b.value == 0.)
                                                : std::fabs(result.value) >= smallestSafeProduct;
        result.exact = a.exact && b.exact && error == 0. && representable;
        return result;
    }
    //=============================================================================
} // namespace
//=============================================================================
} // namespace Nelson::Geometry
//=============================================================================
