//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <cmath>
#include <cstdint>
#include <cstring>
#include "RandomInterface.hpp"
#include "ZigguratNormal.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Requests of at least this many values are filled in parallel by the
// counter-based engines (philox, threefry).
constexpr int64_t randomParallelThreshold = 65536;
//=============================================================================
// Uniform value in (0, 1) from a 53-bit integer m: the largest double below
// (m + 1) * 2^-53. Values under 0.5 keep their extra low bits set to one, so
// zero is never returned and the result never reaches 1.
inline double
openUnitFromMantissa53(uint64_t m)
{
    double upper = static_cast<double>(static_cast<int64_t>(m + 1)) * 1.1102230246251565e-16;
    uint64_t bits;
    std::memcpy(&bits, &upper, sizeof(bits));
    --bits;
    std::memcpy(&upper, &bits, sizeof(bits));
    return upper;
}
//=============================================================================
inline double
normalInversePolynomial(const double* coefficients, double x)
{
    return ((((((coefficients[7] * x + coefficients[6]) * x + coefficients[5]) * x
                  + coefficients[4])
                     * x
                 + coefficients[3])
                    * x
                + coefficients[2])
                   * x
               + coefficients[1])
        * x
        + coefficients[0];
}
//=============================================================================
// Inverse of the standard normal CDF for p in (0,1): Wichura algorithm
// AS 241 (PPND16), rational approximations accurate to about 1e-16.
inline double
normalInverse(double p)
{
    static const double a[8] = { 3.3871328727963666080e0, 1.3314166789178437745e+2,
        1.9715909503065514427e+3, 1.3731693765509461125e+4, 4.5921953931549871457e+4,
        6.7265770927008700853e+4, 3.3430575583588128105e+4, 2.5090809287301226727e+3 };
    static const double b[8] = { 1.0, 4.2313330701600911252e+1, 6.8718700749205790830e+2,
        5.3941960214247511077e+3, 2.1213794301586595867e+4, 3.9307895800092710610e+4,
        2.8729085735721942674e+4, 5.2264952788528545610e+3 };
    static const double c[8] = { 1.42343711074968357734e0, 4.63033784615654529590e0,
        5.76949722146069140550e0, 3.64784832476320460504e0, 1.27045825245236838258e0,
        2.41780725177450611770e-1, 2.27238449892691845833e-2, 7.74545014278341407640e-4 };
    static const double d[8] = { 1.0, 2.05319162663775882187e0, 1.67638483018380384940e0,
        6.89767334985100004550e-1, 1.48103976427480074590e-1, 1.51986665636164571966e-2,
        5.47593808499534494600e-4, 1.05075007164441684324e-9 };
    static const double e[8] = { 6.65790464350110377720e0, 5.46378491116411436990e0,
        1.78482653991729133580e0, 2.96560571828504891230e-1, 2.65321895265761230930e-2,
        1.24266094738807843860e-3, 2.71155556874348757815e-5, 2.01033439929228813265e-7 };
    static const double f[8] = { 1.0, 5.99832206555887937690e-1, 1.36929880922735805310e-1,
        1.48753612908506148525e-2, 7.86869131145613259100e-4, 1.84631831751005468180e-5,
        1.42151175831644588870e-7, 2.04426310338993978564e-15 };
    const double q = p - 0.5;
    if (std::fabs(q) <= 0.425) {
        const double r = 0.180625 - q * q;
        return q * normalInversePolynomial(a, r) / normalInversePolynomial(b, r);
    }
    double r = std::sqrt(-std::log(q < 0 ? p : 1.0 - p));
    double x;
    if (r <= 5.0) {
        r -= 1.6;
        x = normalInversePolynomial(c, r) / normalInversePolynomial(d, r);
    } else {
        r -= 5.0;
        x = normalInversePolynomial(e, r) / normalInversePolynomial(f, r);
    }
    return q < 0 ? -x : x;
}
//=============================================================================
// Engine whose normal values come from its uniform values by the method the
// stream chooses: 'Ziggurat' (two uniform values per try), 'Polar' (Marsaglia
// polar method, two values per accepted pair: the second one is kept for the
// next polar draw, outside the state, and survives a change of method) or
// 'Inversion' (inverse normal CDF).
class RandomTransformEngine : public RandomInterface
{
public:
    explicit RandomTransformEngine(RNG_NORMAL_TRANSFORM defaultTransform)
        : defaultNormalTransform(defaultTransform), normalTransform(defaultTransform)
    {
    }
    //=============================================================================
    bool
    setNormalTransform(RNG_NORMAL_TRANSFORM transform) override
    {
        normalTransform = transform;
        return true;
    }
    //=============================================================================
    bool
    getNormalTransform(RNG_NORMAL_TRANSFORM& transform) override
    {
        transform = normalTransform;
        return true;
    }
    //=============================================================================
    void
    setCachedNormal(bool hasValue, double value) override
    {
        hasCachedNormal = hasValue;
        cachedNormal = value;
    }
    //=============================================================================
    bool
    getCachedNormal(double& value) override
    {
        value = cachedNormal;
        return hasCachedNormal;
    }
    //=============================================================================
    void
    setStreamLayout(uint64 numStreams, uint64 streamIndex, uint64 substream) override
    {
        layoutNumStreams = numStreams;
        layoutStreamIndex = streamIndex;
        layoutSubstream = substream;
    }
    //=============================================================================
    bool
    getStreamLayout(uint64& numStreams, uint64& streamIndex, uint64& substream) override
    {
        numStreams = layoutNumStreams;
        streamIndex = layoutStreamIndex;
        substream = layoutSubstream;
        return true;
    }
    //=============================================================================
protected:
    // A new seed starts a new stream with the generator's own method.
    void
    resetNormalTransform()
    {
        normalTransform = defaultNormalTransform;
        hasCachedNormal = false;
    }
    //=============================================================================
    // True when each normal value is the inverse of one uniform value, so a
    // large request can be split.
    bool
    invertsEachUniform() const
    {
        return normalTransform == RNG_NORMAL_INVERSION;
    }
    //=============================================================================
    template <typename Uniform>
    double
    nextNormalValue(Uniform uniform)
    {
        switch (normalTransform) {
        case RNG_NORMAL_INVERSION:
            return normalInverse(uniform());
        case RNG_NORMAL_POLAR: {
            if (hasCachedNormal) {
                hasCachedNormal = false;
                return cachedNormal;
            }
            double x1, x2, r;
            do {
                x1 = 2.0 * uniform() - 1.0;
                x2 = 2.0 * uniform() - 1.0;
                r = x1 * x1 + x2 * x2;
            } while (r >= 1.0 || r == 0.0);
            const double f = std::sqrt(-2.0 * std::log(r) / r);
            cachedNormal = x2 * f;
            hasCachedNormal = true;
            return x1 * f;
        }
        case RNG_NORMAL_ZIGGURAT:
        default:
            return zigguratNormalFromUniform(uniform);
        }
    }
    //=============================================================================
private:
    uint64 layoutNumStreams = 1;
    uint64 layoutStreamIndex = 1;
    uint64 layoutSubstream = 1;
    RNG_NORMAL_TRANSFORM defaultNormalTransform;
    RNG_NORMAL_TRANSFORM normalTransform;
    bool hasCachedNormal = false;
    double cachedNormal = 0.0;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
