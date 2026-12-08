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
#include "nlsBuildConfig.h"
#include "RandomInterface.hpp"
#include "RandomTransforms.hpp"
#include <string>
#include <vector>
#include <cstdint>
#include <cmath>
#include "threefry.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Threefry 4x64-20 counter-based generator. A seed s sets the eight 32-bit
// halves of the 256-bit counter to s, s+1, ..., s+7 (low half first) and the
// key to zero. Each 64-bit output w gives one value: w >> 11 mapped into
// (0, 1). Normal values invert the normal CDF unless the stream chooses
// another method.
// State layout: key then counter as (high, low) 32-bit pairs, then the
// position = values already taken from the block of the current counter.
class RandomThreefry : public RandomTransformEngine
{
public:
    //=============================================================================
    RandomThreefry(uint32_t seed = 0) : RandomTransformEngine(RNG_NORMAL_INVERSION)
    {
        setSeed(seed);
        setMinMaxUniformIntDistribution(0, 1);
    }
    //=============================================================================
    virtual ~RandomThreefry() { }
    //=============================================================================
    std::wstring
    getGeneratorName() override
    {
        return L"threefry";
    }
    //=============================================================================
    uint32_t
    getSeed() override
    {
        return seed_value;
    }
    //=============================================================================
    std::vector<uint32_t>
    getState()
    {
        std::vector<uint32_t> state(17);
        for (int i = 0; i < 4; ++i) {
            state[2 * i] = static_cast<uint32_t>(key.v[i] >> 32);
            state[2 * i + 1] = static_cast<uint32_t>(key.v[i]);
            state[8 + 2 * i] = static_cast<uint32_t>(ctr.v[i] >> 32);
            state[8 + 2 * i + 1] = static_cast<uint32_t>(ctr.v[i]);
        }
        state[16] = position;
        return state;
    }
    //=============================================================================
    void
    setState(const uint32_t* _state, size_t len) override
    {
        if (!_state || len < 17) {
            return;
        }
        for (int i = 0; i < 4; ++i) {
            key.v[i] = (static_cast<uint64_t>(_state[2 * i]) << 32) | _state[2 * i + 1];
            ctr.v[i] = (static_cast<uint64_t>(_state[8 + 2 * i]) << 32) | _state[8 + 2 * i + 1];
        }
        position = (_state[16] < 4) ? _state[16] : 0;
        block_valid = false;
    }
    //=============================================================================
    void
    setSeed(uint32_t seed) override
    {
        seed_value = seed;
        for (int i = 0; i < 4; ++i) {
            const uint32_t low = seed + static_cast<uint32_t>(2 * i);
            const uint32_t high = seed + static_cast<uint32_t>(2 * i + 1);
            ctr.v[i] = (static_cast<uint64_t>(high) << 32) | low;
            key.v[i] = 0;
        }
        position = 0;
        block_valid = false;
        resetNormalTransform();
    }
    //=============================================================================
    // Stream i uses key word 0 = i - 1; substream k adds k - 1 to counter
    // word 2.
    bool
    setStreamPosition(uint64 streamIndex, uint64 substream) override
    {
        key.v[0] = static_cast<uint64_t>(streamIndex) - 1;
        const uint64_t step = static_cast<uint64_t>(substream) - 1;
        ctr.v[2] += step;
        if (ctr.v[2] < step) {
            ++ctr.v[3];
        }
        position = 0;
        block_valid = false;
        return true;
    }
    //=============================================================================
    void
    getValuesAsDouble(double* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL) override
    {
        fillDistribution(ar, nbElements, _type);
    }
    //=============================================================================
    void
    getValuesAsSingle(single* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL) override
    {
        fillDistribution(ar, nbElements, _type);
    }
    //=============================================================================
    void
    setMinMaxUniformIntDistribution(int64 min, int64 max) override
    {
        _min = min;
        _max = max;
    }
    //=============================================================================
    void
    getMinMaxUniformIntDistribution(int64& min, int64& max) override
    {
        min = _min;
        max = _max;
    }
    //=============================================================================
    size_t
    getStateSize() override
    {
        return 17;
    }
    //=============================================================================
private:
    threefry4x64_key_t key;
    threefry4x64_ctr_t ctr;
    threefry4x64_ctr_t block;
    uint32_t position = 0;
    bool block_valid = false;
    uint32_t seed_value = 0;
    int64 _min = 0;
    int64 _max = 1;
    //=============================================================================
    // Threefry 4x64 with 20 rounds: key injection every 4 rounds.
    static inline threefry4x64_ctr_t
    threefryBlock(const threefry4x64_ctr_t& in, const threefry4x64_key_t& k)
    {
        static const unsigned int rotations[8][2] = { { 14, 16 }, { 52, 57 }, { 23, 40 }, { 5, 37 },
            { 25, 33 }, { 46, 12 }, { 58, 22 }, { 32, 32 } };
        uint64_t ks[5];
        ks[4] = 0x1BD11BDAA9FC1A22ULL ^ k.v[0] ^ k.v[1] ^ k.v[2] ^ k.v[3];
        ks[0] = k.v[0];
        ks[1] = k.v[1];
        ks[2] = k.v[2];
        ks[3] = k.v[3];
        uint64_t x0 = in.v[0] + ks[0];
        uint64_t x1 = in.v[1] + ks[1];
        uint64_t x2 = in.v[2] + ks[2];
        uint64_t x3 = in.v[3] + ks[3];
        for (unsigned int injection = 1; injection <= 5; ++injection) {
            for (unsigned int r = 0; r < 4; r += 2) {
                const unsigned int* even = rotations[((injection - 1) * 4 + r) % 8];
                const unsigned int* odd = rotations[((injection - 1) * 4 + r + 1) % 8];
                x0 += x1;
                x1 = rotateLeft(x1, even[0]) ^ x0;
                x2 += x3;
                x3 = rotateLeft(x3, even[1]) ^ x2;
                x0 += x3;
                x3 = rotateLeft(x3, odd[0]) ^ x0;
                x2 += x1;
                x1 = rotateLeft(x1, odd[1]) ^ x2;
            }
            x0 += ks[injection % 5];
            x1 += ks[(injection + 1) % 5];
            x2 += ks[(injection + 2) % 5];
            x3 += ks[(injection + 3) % 5] + injection;
        }
        threefry4x64_ctr_t out;
        out.v[0] = x0;
        out.v[1] = x1;
        out.v[2] = x2;
        out.v[3] = x3;
        return out;
    }
    //=============================================================================
    static inline uint64_t
    rotateLeft(uint64_t x, unsigned int n)
    {
        return (x << n) | (x >> (64 - n));
    }
    //=============================================================================
    threefry4x64_ctr_t
    addToCounter(uint64_t blocks) const
    {
        threefry4x64_ctr_t out = ctr;
        out.v[0] += blocks;
        uint64_t carry = (out.v[0] < blocks) ? 1 : 0;
        for (int i = 1; i < 4 && carry != 0; ++i) {
            out.v[i] += carry;
            carry = (out.v[i] == 0) ? 1 : 0;
        }
        return out;
    }
    //=============================================================================
    template <typename T>
    void
    fillDistribution(T* ar, indexType n, RNG_DISTRIBUTION_TYPE type)
    {
        switch (type) {
        case RNG_DISTRIBUTION_UNIFORM_REAL: {
            fillValues(ar, n, [](double u) { return u; });
        } break;
        case RNG_DISTRIBUTION_NORMAL: {
            if (invertsEachUniform()) {
                fillValues(ar, n, [](double u) { return normalInverse(u); });
            } else {
                for (indexType i = 0; i < n; ++i) {
                    ar[i] = static_cast<T>(nextNormalValue([this]() { return nextUniform(); }));
                }
            }
        } break;
        case RNG_DISTRIBUTION_UNIFORM_INT: {
            const int64 imin = _min;
            const double range = static_cast<double>(_max - _min + 1);
            fillValues(ar, n, [imin, range](double u) {
                return static_cast<double>(imin + static_cast<int64>(u * range));
            });
        } break;
        default: {
            for (indexType i = 0; i < n; ++i) {
                ar[i] = static_cast<T>(std::nan(""));
            }
        } break;
        }
    }
    //=============================================================================
    // Value k of the request is value (position + k) counted from the block of
    // the current counter: blocks are independent, so a large request is
    // computed in parallel, then the counter moves past the values taken.
    template <typename T, typename Transform>
    void
    fillValues(T* ar, indexType n, Transform transform)
    {
        if (static_cast<int64_t>(n) < randomParallelThreshold) {
            for (indexType i = 0; i < n; ++i) {
                ar[i] = static_cast<T>(transform(nextUniform()));
            }
            return;
        }
        const int64_t start = static_cast<int64_t>(position);
        const int64_t total = start + static_cast<int64_t>(n);
        const int64_t nbBlocks = (total + 3) / 4;
        const int64_t count = static_cast<int64_t>(n);
#if WITH_OPENMP
#pragma omp parallel for
#endif
        for (ompIndexType b = 0; b < (ompIndexType)nbBlocks; ++b) {
            const threefry4x64_ctr_t words
                = threefryBlock(addToCounter(static_cast<uint64_t>(b)), key);
            const int64_t first = 4 * static_cast<int64_t>(b) - start;
            for (int j = 0; j < 4; ++j) {
                const int64_t k = first + j;
                if (k >= 0 && k < count) {
                    ar[k] = static_cast<T>(transform(openUnitFromMantissa53(words.v[j] >> 11)));
                }
            }
        }
        ctr = addToCounter(static_cast<uint64_t>(total / 4));
        position = static_cast<uint32_t>(total % 4);
        block_valid = false;
    }
    //=============================================================================
    void
    incrementCounter()
    {
        for (int i = 0; i < 4; ++i) {
            if (++ctr.v[i] != 0) {
                break;
            }
        }
    }
    //=============================================================================
    double
    nextUniform()
    {
        if (!block_valid) {
            block = threefryBlock(ctr, key);
            block_valid = true;
        }
        const uint64_t w = block.v[position];
        if (++position == 4) {
            position = 0;
            block_valid = false;
            incrementCounter();
        }
        return openUnitFromMantissa53(w >> 11);
    }
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
