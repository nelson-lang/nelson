//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cstring>
#include <cmath>
#include <randomkit.h>
#include <distributions.h>
#include "RandomMersenneTwister.hpp"
#include "ZigguratNormal.hpp"
//=============================================================================
#define MAGIC_SEED 5489
//=============================================================================
namespace {
// Reads the stream word by word straight from the state array, with a local
// position: the state reloads its array when it is used up. sync() stores the
// position back. nextDouble() is rk_double: 53 bits from two words.
class TwisterWords
{
public:
    explicit TwisterWords(rk_state* engineState)
        : state(engineState), key(engineState->key), pos(engineState->pos)
    {
    }

    uint32_t
    next()
    {
        if (pos >= RK_STATE_LEN) {
            state->pos = pos;
            const auto word = static_cast<uint32_t>(rk_random(state));
            pos = state->pos;
            return word;
        }
        auto y = static_cast<uint32_t>(key[pos++]);
        y ^= (y >> 11);
        y ^= (y << 7) & 0x9d2c5680U;
        y ^= (y << 15) & 0xefc60000U;
        y ^= (y >> 18);
        return y;
    }

    double
    nextDouble()
    {
        const uint64_t a = next() >> 5;
        const uint64_t b = next() >> 6;
        return static_cast<double>((a << 26) | b) * (1.0 / 9007199254740992.0);
    }

    void
    sync()
    {
        state->pos = pos;
    }

private:
    rk_state* state;
    const unsigned long* key;
    int pos;
};
//=============================================================================
} // namespace
//=============================================================================
namespace Nelson {
//=============================================================================
// count values of the distribution, in stream order.
template <typename T>
static void
fillValues(rk_state* state, T* values, indexType count, RNG_DISTRIBUTION_TYPE type, int64 intMin,
    int64 intMax);
//=============================================================================
// Standard normal deviates: the ziggurat consumes the Mersenne-Twister stream in
// a fixed order and amount, so the 'twister' stream is reproduced bit-for-bit.
template <typename T>
static void
fillNormal(TwisterWords& words, T* values, indexType count);
//=============================================================================
RandomMersenneTwister::RandomMersenneTwister() : pImpl(new Impl())
{
    uint32 initial_seed = 0;
    rk_seed((initial_seed == 0 ? MAGIC_SEED : initial_seed), &pImpl->state);
    seed = initial_seed;
}
//=============================================================================
RandomMersenneTwister::~RandomMersenneTwister() { delete pImpl; }
//=============================================================================
std::wstring
RandomMersenneTwister::getGeneratorName()
{
    return std::wstring(L"twister");
}
//=============================================================================
void
RandomMersenneTwister::setSeed(uint32 _seed)
{
    std::lock_guard<std::mutex> lock(mtx);
    seed = _seed;
    rk_seed((seed == 0 ? MAGIC_SEED : seed), &pImpl->state);
}
//=============================================================================
uint32
RandomMersenneTwister::getSeed()
{
    std::lock_guard<std::mutex> lock(mtx);
    return seed;
}
//=============================================================================
void
RandomMersenneTwister::getValuesAsDouble(
    double* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    // The draws advance the engine state in place, one call at a time.
    std::lock_guard<std::mutex> lock(mtx);
    fillValues(
        &pImpl->state, ar, (nbElements / lastDim) * lastDim, _type, pImpl->int_min, pImpl->int_max);
}
//=============================================================================
void
RandomMersenneTwister::getValuesAsSingle(
    single* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    // The draws advance the engine state in place, one call at a time.
    std::lock_guard<std::mutex> lock(mtx);
    fillValues(
        &pImpl->state, ar, (nbElements / lastDim) * lastDim, _type, pImpl->int_min, pImpl->int_max);
}
//=============================================================================
std::vector<uint32>
RandomMersenneTwister::getState()
{
    std::lock_guard<std::mutex> lock(mtx);
    std::vector<uint32> state(RK_STATE_LEN + 1);
    std::memcpy(state.data(), pImpl->state.key, RK_STATE_LEN * sizeof(uint32));
    state[RK_STATE_LEN] = pImpl->state.pos;
    return state;
}
//=============================================================================
void
RandomMersenneTwister::setState(const uint32* _state, size_t len)
{
    std::lock_guard<std::mutex> lock(mtx);
    if (len == RK_STATE_LEN + 1) {
        std::memcpy(pImpl->state.key, _state, RK_STATE_LEN * sizeof(uint32));
        pImpl->state.pos = _state[RK_STATE_LEN];
    }
}
//=============================================================================
size_t
RandomMersenneTwister::getStateSize()
{
    return RK_STATE_LEN + 1;
}
//=============================================================================
void
RandomMersenneTwister::setMinMaxUniformIntDistribution(int64 _min, int64 _max)
{
    std::lock_guard<std::mutex> lock(mtx);
    pImpl->int_min = _min;
    pImpl->int_max = _max;
}
//=============================================================================
void
RandomMersenneTwister::getMinMaxUniformIntDistribution(int64& _min, int64& _max)
{
    std::lock_guard<std::mutex> lock(mtx);
    _min = pImpl->int_min;
    _max = pImpl->int_max;
}
//=============================================================================
template <typename T>
void
fillValues(rk_state* state, T* values, indexType count, RNG_DISTRIBUTION_TYPE type, int64 intMin,
    int64 intMax)
{
    TwisterWords words(state);
    switch (type) {
    case RNG_DISTRIBUTION_UNIFORM_REAL:
        for (indexType i = 0; i < count; ++i) {
            values[i] = static_cast<T>(words.nextDouble());
        }
        break;
    case RNG_DISTRIBUTION_UNIFORM_INT: {
        const auto range = static_cast<double>(intMax - intMin + 1);
        for (indexType i = 0; i < count; ++i) {
            values[i] = static_cast<T>(intMin + static_cast<int64>(words.nextDouble() * range));
        }
    } break;
    case RNG_DISTRIBUTION_NORMAL:
        fillNormal(words, values, count);
        break;
    default:
        break;
    }
    words.sync();
}
//=============================================================================
template <typename T>
void
fillNormal(TwisterWords& words, T* values, indexType count)
{
    auto uniform = [&words]() { return words.nextDouble(); };
    for (indexType i = 0; i < count; ++i) {
        double value = 0.0;
        for (;;) {
            const uint32_t w0 = words.next();
            const uint32_t w1 = words.next();
            const uint32_t iz = w1 >> 24;
            // 53-bit value from w0 and the low bits of w1, centered, times 2^-21
            const auto m53 = static_cast<int64_t>(
                (static_cast<uint64_t>(w0 >> 3) << 24) | static_cast<uint64_t>(w1 & 0xFFFFFF));
            const double x = static_cast<double>(m53 - 4503599627370496LL) * (1.0 / 2097152.0);
            if (std::fabs(x) < static_cast<double>(ZIG_NORM_KN[iz])) {
                value = x * ZIG_NORM_WN[iz];
                break;
            }
            if (zigguratEdge(iz, x, uniform, value)) {
                break;
            }
        }
        values[i] = static_cast<T>(value);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
