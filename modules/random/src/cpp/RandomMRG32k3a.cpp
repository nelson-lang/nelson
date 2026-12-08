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
#include "RandomMRG32k3a.hpp"
#include "RandomTransforms.hpp"
#include <cmath>
#include <cstdint>
#include <vector>
#if WITH_OPENMP
#include <omp.h>
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
// MRG32k3a (combined multiple recursive generator, L'Ecuyer 1999).
//=============================================================================
// Integer arithmetic: every product stays below 2^63 and the remainders are
// exact, as in the reference double precision formulation.
static const int64_t m1 = 4294967087LL;
static const int64_t m2 = 4294944443LL;
static const int64_t a12 = 1403580LL;
static const int64_t a13n = 810728LL;
static const int64_t a21 = 527612LL;
static const int64_t a23n = 1370589LL;
static const double norm = 2.328306549295728e-10;
// Low-order term used to widen a pair of MRG outputs to a 53-bit double.
static const double norm2 = norm * (1.0 / 16777216.0); // norm * 2^-24
//=============================================================================
// Affine expansion of a scalar seed into the six-word state:
// word i = (kSeedOffset[i] + seed * kSeedStride[i]) mod kStateModulus[i].
// First three words live modulo m1, last three modulo m2.
static const uint64_t kSeedOffset[6]
    = { 0x9D3120D3ULL, 0x682B512DULL, 0x7DF178ABULL, 0x9CF70DECULL, 0xD1B9A206ULL, 0x0DB189DCULL };
static const uint64_t kSeedStride[6]
    = { 0x15CDB297ULL, 0xD3FB9028ULL, 0x2F7ADEABULL, 0x2EB32853ULL, 0x7FC1FF52ULL, 0xACAC8601ULL };
static const uint64_t kStateModulus[6]
    = { 0xFFFFFF2FULL, 0xFFFFFF2FULL, 0xFFFFFF2FULL, 0xFFFFA6BBULL, 0xFFFFA6BBULL, 0xFFFFA6BBULL };
//=============================================================================
static inline double
mrgStepWords(int64_t* st);
static inline double
mrgUniformWords(int64_t* st);
static void
mrgJump(int64_t* st, uint64_t count, unsigned int log2Step = 0);
//=============================================================================
RandomMRG32k3a::RandomMRG32k3a() : RandomTransformEngine(RNG_NORMAL_ZIGGURAT)
{
    seed = 0;
    setSeed(seed);
}
//=============================================================================
RandomMRG32k3a::~RandomMRG32k3a() { }
//=============================================================================
std::wstring
RandomMRG32k3a::getGeneratorName()
{
    return std::wstring(L"combRecursive");
}
//=============================================================================
void
RandomMRG32k3a::setSeed(uint32_t _seed)
{
    seed = _seed;
    for (int i = 0; i < 6; ++i) {
        uint64_t prod = (static_cast<uint64_t>(_seed) * kSeedStride[i]) % kStateModulus[i];
        uint64_t word = (kSeedOffset[i] + prod) % kStateModulus[i];
        st[i] = static_cast<int64_t>(word);
        initialState[i] = static_cast<uint32_t>(word);
    }
    resetNormalTransform();
}
//=============================================================================
// Streams are 2^127 steps apart and substreams 2^76 steps apart.
bool
RandomMRG32k3a::setStreamPosition(uint64 streamIndex, uint64 substream)
{
    mrgJump(st, static_cast<uint64_t>(streamIndex) - 1, 127);
    mrgJump(st, static_cast<uint64_t>(substream) - 1, 76);
    for (int i = 0; i < 6; ++i) {
        initialState[i] = static_cast<uint32_t>(st[i]);
    }
    return true;
}
//=============================================================================
uint32_t
RandomMRG32k3a::getSeed()
{
    return seed;
}
//=============================================================================
double
RandomMRG32k3a::nextUniform()
{
    return mrgUniformWords(st);
}
//=============================================================================
int64
RandomMRG32k3a::nextInt(int64 min, int64 max)
{
    double u = nextUniform();
    return min + static_cast<int64>(u * static_cast<double>(max - min + 1));
}
//=============================================================================
double
RandomMRG32k3a::nextNormal()
{
    return nextNormalValue([this]() { return nextUniform(); });
}
//=============================================================================
template <typename T>
void
RandomMRG32k3a::fillDistribution(T* ar, indexType n, RNG_DISTRIBUTION_TYPE type)
{
    switch (type) {
    case RNG_DISTRIBUTION_UNIFORM_REAL: {
        fillUniform(ar, n, [](double u) { return u; });
    } break;
    case RNG_DISTRIBUTION_UNIFORM_INT: {
        const int64 imin = minInt;
        const double range = static_cast<double>(maxInt - minInt + 1);
        fillUniform(ar, n, [imin, range](double u) {
            return static_cast<double>(imin + static_cast<int64>(u * range));
        });
    } break;
    case RNG_DISTRIBUTION_NORMAL: {
        if (invertsEachUniform()) {
            fillUniform(ar, n, [](double u) { return normalInverse(u); });
        } else {
            for (indexType k = 0; k < n; ++k) {
                ar[k] = static_cast<T>(nextNormal());
            }
        }
    } break;
    default: {
        for (indexType k = 0; k < n; ++k) {
            ar[k] = static_cast<T>(std::nan(""));
        }
    } break;
    }
}
//=============================================================================
// Each uniform value takes two steps. A large request is cut into one chunk
// per thread; each chunk starts from the state jumped ahead by twice its
// offset, so the values are those of the sequential stream.
template <typename T, typename Transform>
void
RandomMRG32k3a::fillUniform(T* ar, indexType n, Transform transform)
{
    const int64_t count = static_cast<int64_t>(n);
#if WITH_OPENMP
    const int64_t nbThreads = static_cast<int64_t>(omp_get_max_threads());
#else
    const int64_t nbThreads = 1;
#endif
    if (count < randomParallelThreshold || nbThreads < 2) {
        for (int64_t k = 0; k < count; ++k) {
            ar[k] = static_cast<T>(transform(mrgUniformWords(st)));
        }
        return;
    }
    const int64_t chunk = (count + nbThreads - 1) / nbThreads;
    const int64_t origin[6] = { st[0], st[1], st[2], st[3], st[4], st[5] };
#if WITH_OPENMP
#pragma omp parallel for schedule(static, 1)
#endif
    for (ompIndexType t = 0; t < (ompIndexType)nbThreads; ++t) {
        const int64_t first = static_cast<int64_t>(t) * chunk;
        const int64_t last = (first + chunk < count) ? first + chunk : count;
        if (first < last) {
            int64_t local[6] = { origin[0], origin[1], origin[2], origin[3], origin[4], origin[5] };
            mrgJump(local, 2 * static_cast<uint64_t>(first));
            for (int64_t k = first; k < last; ++k) {
                ar[k] = static_cast<T>(transform(mrgUniformWords(local)));
            }
        }
    }
    mrgJump(st, 2 * static_cast<uint64_t>(count));
}
//=============================================================================
void
RandomMRG32k3a::getValuesAsDouble(
    double* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    fillDistribution(ar, nbElements, _type);
}
//=============================================================================
void
RandomMRG32k3a::getValuesAsSingle(
    single* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    fillDistribution(ar, nbElements, _type);
}
//=============================================================================
std::vector<uint32_t>
RandomMRG32k3a::getState()
{
    return { static_cast<uint32_t>(st[0]), static_cast<uint32_t>(st[1]),
        static_cast<uint32_t>(st[2]), static_cast<uint32_t>(st[3]), static_cast<uint32_t>(st[4]),
        static_cast<uint32_t>(st[5]), initialState[0], initialState[1], initialState[2],
        initialState[3], initialState[4], initialState[5] };
}
//=============================================================================
void
RandomMRG32k3a::setState(const uint32* _state, size_t len)
{
    if (len >= 6) {
        for (int i = 0; i < 6; ++i) {
            st[i] = static_cast<int64_t>(_state[i]);
            initialState[i] = (len >= 12) ? _state[6 + i] : _state[i];
        }
    }
}
//=============================================================================
size_t
RandomMRG32k3a::getStateSize()
{
    return 12;
}
//=============================================================================
void
RandomMRG32k3a::setMinMaxUniformIntDistribution(int64 min, int64 max)
{
    minInt = min;
    maxInt = max;
}
//=============================================================================
void
RandomMRG32k3a::getMinMaxUniformIntDistribution(int64& min, int64& max)
{
    min = minInt;
    max = maxInt;
}
//=============================================================================
// One step of both components; returns the combined output in [1, m1].
double
mrgStepWords(int64_t* st)
{
    int64_t p1 = (a12 * st[1] - a13n * st[0]) % m1;
    if (p1 < 0) {
        p1 += m1;
    }
    st[0] = st[1];
    st[1] = st[2];
    st[2] = p1;

    int64_t p2 = (a21 * st[5] - a23n * st[3]) % m2;
    if (p2 < 0) {
        p2 += m2;
    }
    st[3] = st[4];
    st[4] = st[5];
    st[5] = p2;

    return static_cast<double>((p1 <= p2) ? (p1 - p2 + m1) : (p1 - p2));
}
//=============================================================================
// Two successive outputs are combined into a single 53-bit double.
double
mrgUniformWords(int64_t* st)
{
    double z1 = mrgStepWords(st);
    double z2 = mrgStepWords(st);
    return z1 * norm + z2 * norm2;
}
//=============================================================================
// 3x3 matrix product modulo m (entries below 2^32, so each product fits).
static void
matrixProductModulo(const uint64_t a[3][3], const uint64_t b[3][3], uint64_t m, uint64_t c[3][3])
{
    uint64_t r[3][3];
    for (int i = 0; i < 3; ++i) {
        for (int j = 0; j < 3; ++j) {
            uint64_t s = 0;
            for (int k = 0; k < 3; ++k) {
                s = (s + (a[i][k] * b[k][j]) % m) % m;
            }
            r[i][j] = s;
        }
    }
    for (int i = 0; i < 3; ++i) {
        for (int j = 0; j < 3; ++j) {
            c[i][j] = r[i][j];
        }
    }
}
//=============================================================================
// Moves one component count * 2^log2Step steps ahead: the transition matrix
// is squared log2Step times, then raised to the power count.
static void
componentJump(
    const uint64_t step[3][3], uint64_t m, uint64_t count, unsigned int log2Step, int64_t* x)
{
    uint64_t power[3][3];
    uint64_t result[3][3] = { { 1, 0, 0 }, { 0, 1, 0 }, { 0, 0, 1 } };
    for (int i = 0; i < 3; ++i) {
        for (int j = 0; j < 3; ++j) {
            power[i][j] = step[i][j];
        }
    }
    for (unsigned int k = 0; k < log2Step; ++k) {
        matrixProductModulo(power, power, m, power);
    }
    while (count != 0) {
        if (count & 1) {
            matrixProductModulo(power, result, m, result);
        }
        matrixProductModulo(power, power, m, power);
        count >>= 1;
    }
    uint64_t y[3];
    for (int i = 0; i < 3; ++i) {
        uint64_t s = 0;
        for (int k = 0; k < 3; ++k) {
            s = (s + (result[i][k] * static_cast<uint64_t>(x[k])) % m) % m;
        }
        y[i] = s;
    }
    for (int i = 0; i < 3; ++i) {
        x[i] = static_cast<int64_t>(y[i]);
    }
}
//=============================================================================
// Moves the state count * 2^log2Step steps ahead without generating the outputs.
void
mrgJump(int64_t* st, uint64_t count, unsigned int log2Step)
{
    static const uint64_t step1[3][3]
        = { { 0, 1, 0 }, { 0, 0, 1 }, { static_cast<uint64_t>(m1 - a13n), a12, 0 } };
    static const uint64_t step2[3][3]
        = { { 0, 1, 0 }, { 0, 0, 1 }, { static_cast<uint64_t>(m2 - a23n), 0, a21 } };
    if (count == 0) {
        return;
    }
    componentJump(step1, static_cast<uint64_t>(m1), count, log2Step, st);
    componentJump(step2, static_cast<uint64_t>(m2), count, log2Step, st + 3);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
