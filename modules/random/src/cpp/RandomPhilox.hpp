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
#include <philox4x32_10.h>
//=============================================================================
namespace Nelson {
//=============================================================================
// Philox 4x32-10 counter-based generator. A seed s sets the 128-bit counter
// words to s, s+1, s+2, s+3 and the key to zero. Each block gives two values:
// the 32-bit words (hi, lo) of a half block form the 53-bit integer
// (hi << 21) ^ lo, mapped into (0, 1). Normal values invert the normal CDF
// unless the stream chooses another method.
// State layout: [key0 key1 counter0..3 position], position = values already
// taken from the block of the current counter (0 or 1).
class RandomPhilox : public RandomTransformEngine
{
public:
    //=============================================================================
    RandomPhilox(uint32_t seed = 0) : RandomTransformEngine(RNG_NORMAL_INVERSION)
    {
        setSeed(seed);
        setMinMaxUniformIntDistribution(0, 0xFFFFFFFF);
    }
    //=============================================================================
    virtual ~RandomPhilox() { }
    //=============================================================================
    std::wstring
    getGeneratorName() override
    {
        return L"philox";
    }
    //=============================================================================
    uint32_t
    getSeed() override
    {
        return seed_value;
    }
    //=============================================================================
    std::vector<uint32_t>
    getState() const
    {
        return { key[0], key[1], counter[0], counter[1], counter[2], counter[3], position };
    }
    //=============================================================================
    void
    setState(const uint32_t* _state, size_t len) override
    {
        if (len >= 7) {
            key[0] = _state[0];
            key[1] = _state[1];
            counter[0] = _state[2];
            counter[1] = _state[3];
            counter[2] = _state[4];
            counter[3] = _state[5];
            position = (_state[6] != 0) ? 1 : 0;
            block_valid = false;
        }
    }
    //=============================================================================
    void
    setSeed(uint32_t seed) override
    {
        seed_value = seed;
        key[0] = 0;
        key[1] = 0;
        counter[0] = seed;
        counter[1] = seed + 1;
        counter[2] = seed + 2;
        counter[3] = seed + 3;
        position = 0;
        block_valid = false;
        resetNormalTransform();
    }
    //=============================================================================
    // Stream i uses key word 0 = i - 1; substream k adds k - 1 to the upper
    // 64 bits of the counter.
    bool
    setStreamPosition(uint64 streamIndex, uint64 substream) override
    {
        const uint64_t keyValue = static_cast<uint64_t>(streamIndex) - 1;
        key[0] = static_cast<uint32_t>(keyValue);
        key[1] = static_cast<uint32_t>(keyValue >> 32);
        const uint64_t high = ((static_cast<uint64_t>(counter[3]) << 32) | counter[2])
            + (static_cast<uint64_t>(substream) - 1);
        counter[2] = static_cast<uint32_t>(high);
        counter[3] = static_cast<uint32_t>(high >> 32);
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
        return 7;
    }
    //=============================================================================
private:
    uint32_t counter[4] = { 0, 1, 2, 3 };
    uint32_t key[2] = { 0, 0 };
    uint32_t block[4] = { 0, 0, 0, 0 };
    uint32_t position = 0;
    bool block_valid = false;
    uint32_t seed_value = 0;
    int64 _min = 0;
    int64 _max = 0xFFFFFFFF;
    //=============================================================================
    void
    computeBlock()
    {
        block[0] = counter[0];
        block[1] = counter[1];
        block[2] = counter[2];
        block[3] = counter[3];
        uint32_t working_key[2] = { key[0], key[1] };
        philox4x32_10_alt(block, working_key);
        block_valid = true;
    }
    //=============================================================================
    void
    incrementCounter()
    {
        if (++counter[0] == 0) {
            if (++counter[1] == 0) {
                if (++counter[2] == 0) {
                    ++counter[3];
                }
            }
        }
    }
    //=============================================================================
    static inline double
    uniformFromWords(uint32_t hi, uint32_t lo)
    {
        return openUnitFromMantissa53((static_cast<uint64_t>(hi) << 21) ^ lo);
    }
    //=============================================================================
    void
    addToCounter(uint64_t blocks, uint32_t* out) const
    {
        uint64_t sum = static_cast<uint64_t>(counter[0]) + (blocks & 0xFFFFFFFFULL);
        out[0] = static_cast<uint32_t>(sum);
        sum = static_cast<uint64_t>(counter[1]) + (blocks >> 32) + (sum >> 32);
        out[1] = static_cast<uint32_t>(sum);
        sum = static_cast<uint64_t>(counter[2]) + (sum >> 32);
        out[2] = static_cast<uint32_t>(sum);
        out[3] = counter[3] + static_cast<uint32_t>(sum >> 32);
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
        const int64_t nbBlocks = (total + 1) / 2;
        const int64_t count = static_cast<int64_t>(n);
#if WITH_OPENMP
#pragma omp parallel for
#endif
        for (ompIndexType b = 0; b < (ompIndexType)nbBlocks; ++b) {
            uint32_t words[4];
            addToCounter(static_cast<uint64_t>(b), words);
            uint32_t working_key[2] = { key[0], key[1] };
            philox4x32_10_alt(words, working_key);
            const int64_t first = 2 * static_cast<int64_t>(b) - start;
            if (first >= 0) {
                ar[first] = static_cast<T>(transform(uniformFromWords(words[0], words[1])));
            }
            if (first + 1 < count) {
                ar[first + 1] = static_cast<T>(transform(uniformFromWords(words[2], words[3])));
            }
        }
        uint32_t next[4];
        addToCounter(static_cast<uint64_t>(total / 2), next);
        counter[0] = next[0];
        counter[1] = next[1];
        counter[2] = next[2];
        counter[3] = next[3];
        position = static_cast<uint32_t>(total % 2);
        block_valid = false;
    }
    //=============================================================================
    double
    nextUniform()
    {
        uint32_t hi, lo;
        if (position == 0) {
            computeBlock();
            hi = block[0];
            lo = block[1];
            position = 1;
        } else {
            if (!block_valid) {
                computeBlock();
            }
            hi = block[2];
            lo = block[3];
            position = 0;
            block_valid = false;
            incrementCounter();
        }
        return uniformFromWords(hi, lo);
    }
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
