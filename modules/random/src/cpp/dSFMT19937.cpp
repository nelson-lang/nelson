//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _SCL_SECURE_NO_WARNINGS
//=============================================================================
#include "dSFMT19937.hpp"
#include "ZigguratNormal.hpp"
#include <cstring>
//=============================================================================
namespace Nelson {
//=============================================================================
// Uniform values are 1 + draw with the lowest mantissa bit set, minus 1: they
// lie in (0, 1). Integers use the draw itself.
// Standard normal deviates: the ziggurat of the 'twister' engine, fed by two
// draws of the stream per try: bits 24 to 31 of the first one pick the layer,
// the second one, mapped to (-1, 1), is the abscissa.
template <typename T>
static void
fillNormal(dsfmt_t* state, T* values, indexType count);
//=============================================================================
dSFMT19937::dSFMT19937() : pImpl(new Impl())
{
    seed = 0;
    setSeed(seed);
}
//=============================================================================
dSFMT19937::~dSFMT19937() { delete pImpl; }
//=============================================================================
std::wstring
dSFMT19937::getGeneratorName()
{
    return std::wstring(L"simdTwister");
}
//=============================================================================
void
dSFMT19937::setSeed(uint32 _seed)
{
    seed = _seed;
    dsfmt_init_gen_rand(&pImpl->state, seed);
}
//=============================================================================
uint32
dSFMT19937::getSeed()
{
    return seed;
}
//=============================================================================
void
dSFMT19937::getValuesAsDouble(
    double* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    size_t p = (nbElements / lastDim);
    if (_type == RNG_DISTRIBUTION_NORMAL) {
        fillNormal(&pImpl->state, ar, static_cast<indexType>(p) * lastDim);
        return;
    }
    for (size_t k = 0; k < p; k++) {
        for (indexType l = 0; l < lastDim; l++) {
            switch (_type) {
            case RNG_DISTRIBUTION_UNIFORM_REAL:
                ar[k * lastDim + l] = dsfmt_genrand_open_open(&pImpl->state);
                break;
            case RNG_DISTRIBUTION_UNIFORM_INT:
                ar[k * lastDim + l] = static_cast<double>(pImpl->int_min
                    + static_cast<int64>(dsfmt_genrand_close_open(&pImpl->state)
                        * static_cast<double>(pImpl->int_max - pImpl->int_min + 1)));
                break;
            default:
                break;
            }
        }
    }
}
//=============================================================================
void
dSFMT19937::getValuesAsSingle(
    single* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    size_t p = (nbElements / lastDim);
    if (_type == RNG_DISTRIBUTION_NORMAL) {
        fillNormal(&pImpl->state, ar, static_cast<indexType>(p) * lastDim);
        return;
    }
    for (size_t k = 0; k < p; k++) {
        for (indexType l = 0; l < lastDim; l++) {
            switch (_type) {
            case RNG_DISTRIBUTION_UNIFORM_REAL:
                ar[k * lastDim + l] = static_cast<single>(dsfmt_genrand_open_open(&pImpl->state));
                break;
            case RNG_DISTRIBUTION_UNIFORM_INT:
                ar[k * lastDim + l] = static_cast<single>(pImpl->int_min
                    + static_cast<int64>(dsfmt_genrand_close_open(&pImpl->state)
                        * static_cast<double>(pImpl->int_max - pImpl->int_min + 1)));
                break;
            default:
                break;
            }
        }
    }
}
//=============================================================================
std::vector<uint32>
dSFMT19937::getState()
{
    std::vector<uint32> state(sizeof(pImpl->state) / sizeof(uint32), 0);
    std::memcpy(state.data(), &pImpl->state, sizeof(pImpl->state));
    return state;
}
//=============================================================================
void
dSFMT19937::setState(const uint32* _state, size_t len)
{
    if (len == sizeof(pImpl->state) / sizeof(uint32)) {
        std::memcpy(&pImpl->state, _state, sizeof(pImpl->state));
    }
}
//=============================================================================
size_t
dSFMT19937::getStateSize()
{
    return sizeof(pImpl->state) / sizeof(uint32);
}
//=============================================================================
void
dSFMT19937::setMinMaxUniformIntDistribution(int64 _min, int64 _max)
{
    pImpl->int_min = _min;
    pImpl->int_max = _max;
}
//=============================================================================
void
dSFMT19937::getMinMaxUniformIntDistribution(int64& _min, int64& _max)
{
    _min = pImpl->int_min;
    _max = pImpl->int_max;
}
//=============================================================================
// The next draw of the stream as its 52 mantissa bits: the stream stores 1 + draw, so
// these bits are draw * 2^52 exactly, read without a floating-point conversion.
static inline uint64_t
nextDrawBits(dsfmt_t* state)
{
    if (state->idx >= DSFMT_N64) {
        dsfmt_gen_rand_all(state);
        state->idx = 0;
    }
    const uint64_t* words = &state->status[0].u[0];
    return words[state->idx++] & 0x000FFFFFFFFFFFFFULL;
}
//=============================================================================
// The draws are read straight from the state array; the slower edge of a try
// takes its uniform values through the state.
template <typename T>
void
fillNormal(dsfmt_t* state, T* values, indexType count)
{
    const uint64_t* words = &state->status[0].u[0];
    auto uniform = [state]() { return dsfmt_genrand_open_open(state); };
    int idx = state->idx;
    for (indexType i = 0; i < count; ++i) {
        double value = 0.0;
        for (;;) {
            uint64_t layerBits = 0;
            uint64_t valueBits = 0;
            if (idx <= DSFMT_N64 - 2) {
                layerBits = words[idx] & 0x000FFFFFFFFFFFFFULL;
                valueBits = words[idx + 1] & 0x000FFFFFFFFFFFFFULL;
                idx += 2;
            } else {
                state->idx = idx;
                layerBits = nextDrawBits(state);
                valueBits = nextDrawBits(state);
                idx = state->idx;
            }
            const auto iz = static_cast<uint32_t>((layerBits >> 24) & 0xFF);
            // 2 * draw - 1 on the 53-bit grid, times 2^31
            const double x
                = static_cast<double>(static_cast<int64_t>(valueBits << 1) - 4503599627370496LL)
                * (1.0 / 2097152.0);
            if (std::fabs(x) < static_cast<double>(ZIG_NORM_KN[iz])) {
                value = x * ZIG_NORM_WN[iz];
                break;
            }
            state->idx = idx;
            const bool accepted = zigguratEdge(iz, x, uniform, value);
            idx = state->idx;
            if (accepted) {
                break;
            }
        }
        values[i] = static_cast<T>(value);
    }
    state->idx = idx;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
