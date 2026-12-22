//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include <cstring>
#include "RandomLegacy.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Default seeds, also used for a seed equal to 0.
constexpr uint32 DEFAULT_CONGRUENTIAL_SEED = 931316785U;
constexpr uint32 DEFAULT_SHIFT_REGISTER = 0x80000000U;
constexpr uint32 DEFAULT_NORMAL_CONGRUENTIAL = 362436069U;
constexpr uint32 DEFAULT_NORMAL_SHIFT_REGISTER = 521288629U;
constexpr uint32 DEFAULT_TWISTER_SEED = 5489U;
//=============================================================================
constexpr uint32 CONGRUENTIAL_MODULUS = 2147483647U;
constexpr double BORROW_ULP = 1.0 / 9007199254740992.0; // 2^-53
constexpr double INDEX_ULP = 1.0 / 4503599627370496.0; // 2^-52
//=============================================================================
static uint32
nextShiftRegister(uint32 value);
static uint32
congruentialFromSeed(uint32 seed);
static uint32
congruentialToSeed(uint32 value);
static double
congruentialUniform(uint32& value);
static double
polarNormal(uint32& value);
static double
borrowUniform(RandomLegacyState& state);
static double
fastNormal(RandomLegacyState& state);
static bool
isUint32Value(double value);
template <typename T, typename NextValue>
static void
fillValues(T* ar, indexType nbElements, NextValue nextValue);
template <typename Consumer>
static void
withUniform(RandomLegacyState& state, Consumer consumer);
//=============================================================================
RandomLegacyState::RandomLegacyState()
{
    setSeed(RngLegacyStream::Uniform, RngLegacyMethod::Seed, 0);
    setSeed(RngLegacyStream::Uniform, RngLegacyMethod::State, 0);
    setSeed(RngLegacyStream::Uniform, RngLegacyMethod::Twister, DEFAULT_TWISTER_SEED);
    setSeed(RngLegacyStream::Normal, RngLegacyMethod::Seed, 0);
    setSeed(RngLegacyStream::Normal, RngLegacyMethod::State, 0);
}
//=============================================================================
void
RandomLegacyState::setSeed(RngLegacyStream stream, RngLegacyMethod method, uint32 seed)
{
    if (stream == RngLegacyStream::Normal) {
        normalMethod = method;
        if (method == RngLegacyMethod::Seed) {
            normalSeed = congruentialFromSeed(seed);
        } else {
            normalCongruential = DEFAULT_NORMAL_CONGRUENTIAL;
            normalShiftRegister = (seed == 0) ? DEFAULT_NORMAL_SHIFT_REGISTER : seed;
        }
        return;
    }
    uniformMethod = method;
    switch (method) {
    case RngLegacyMethod::Seed: {
        uniformSeed = congruentialFromSeed(seed);
    } break;
    case RngLegacyMethod::State: {
        borrowShiftRegister = (seed == 0) ? DEFAULT_SHIFT_REGISTER : seed;
        borrowIndex = 0;
        borrow = 0.0;
        // The 53 bits of each value come from bit 19 of a shift register.
        uint32 bits = borrowShiftRegister;
        for (double& value : borrowValues) {
            uint64 mantissa = 0;
            for (int k = 0; k < 53; ++k) {
                bits = nextShiftRegister(bits);
                mantissa = (mantissa << 1) | ((bits >> 19) & 1U);
            }
            value = static_cast<double>(mantissa) * BORROW_ULP;
        }
    } break;
    case RngLegacyMethod::Twister: {
        rk_seed(seed, &twister);
    } break;
    }
}
//=============================================================================
std::vector<double>
RandomLegacyState::getValues(RngLegacyStream stream, RngLegacyMethod method) const
{
    if (stream == RngLegacyStream::Normal) {
        if (method == RngLegacyMethod::Seed) {
            return { static_cast<double>(congruentialToSeed(normalSeed)) };
        }
        return { static_cast<double>(normalCongruential),
            static_cast<double>(normalShiftRegister) };
    }
    if (method == RngLegacyMethod::Seed) {
        return { static_cast<double>(congruentialToSeed(uniformSeed)) };
    }
    std::vector<double> values(borrowValues.begin(), borrowValues.end());
    values.push_back(borrow);
    values.push_back(static_cast<double>(borrowIndex) * INDEX_ULP);
    values.push_back(static_cast<double>(borrowShiftRegister) * INDEX_ULP);
    return values;
}
//=============================================================================
bool
RandomLegacyState::setValues(
    RngLegacyStream stream, RngLegacyMethod method, const double* values, size_t len)
{
    if (method == RngLegacyMethod::Seed) {
        if (len != 1 || !isUint32Value(values[0])) {
            return false;
        }
        setSeed(stream, method, static_cast<uint32>(values[0]));
        return true;
    }
    if (stream == RngLegacyStream::Normal) {
        if (len != 2 || !isUint32Value(values[0]) || !isUint32Value(values[1])) {
            return false;
        }
        normalMethod = method;
        normalCongruential = static_cast<uint32>(values[0]);
        normalShiftRegister = static_cast<uint32>(values[1]);
        return true;
    }
    const size_t nbValues = borrowValues.size();
    if (len != nbValues + 3) {
        return false;
    }
    for (size_t k = 0; k < nbValues; ++k) {
        if (!(values[k] >= 0.0 && values[k] < 1.0)) {
            return false;
        }
    }
    const double index = values[nbValues + 1] / INDEX_ULP;
    const double shiftRegister = values[nbValues + 2] / INDEX_ULP;
    if ((values[nbValues] != 0.0 && values[nbValues] != BORROW_ULP) || !isUint32Value(index)
        || index >= static_cast<double>(nbValues) || !isUint32Value(shiftRegister)) {
        return false;
    }
    uniformMethod = method;
    std::copy(values, values + nbValues, borrowValues.begin());
    borrow = values[nbValues];
    borrowIndex = static_cast<uint32>(index);
    borrowShiftRegister = static_cast<uint32>(shiftRegister);
    return true;
}
//=============================================================================
std::vector<uint32>
RandomLegacyState::getTwisterValues() const
{
    std::vector<uint32> values(RK_STATE_LEN + 1);
    for (size_t k = 0; k < RK_STATE_LEN; ++k) {
        values[k] = static_cast<uint32>(twister.key[k]);
    }
    values[RK_STATE_LEN] = static_cast<uint32>(twister.pos);
    return values;
}
//=============================================================================
bool
RandomLegacyState::setTwisterValues(const uint32* values, size_t len)
{
    if (len != RK_STATE_LEN + 1 || values[RK_STATE_LEN] > RK_STATE_LEN) {
        return false;
    }
    uniformMethod = RngLegacyMethod::Twister;
    for (size_t k = 0; k < RK_STATE_LEN; ++k) {
        twister.key[k] = values[k];
    }
    twister.pos = static_cast<int>(values[RK_STATE_LEN]);
    return true;
}
//=============================================================================
RandomLegacy::RandomLegacy(const RandomLegacyState& initialState) : state(initialState) { }
//=============================================================================
RandomLegacyState
RandomLegacy::getLegacyState()
{
    std::lock_guard<std::mutex> lock(mtx);
    return state;
}
//=============================================================================
void
RandomLegacy::setLegacyState(const RandomLegacyState& newState)
{
    std::lock_guard<std::mutex> lock(mtx);
    state = newState;
}
//=============================================================================
std::wstring
RandomLegacy::getGeneratorName()
{
    return L"Legacy";
}
//=============================================================================
template <typename T>
void
RandomLegacy::fill(T* ar, indexType nbElements, RNG_DISTRIBUTION_TYPE _type)
{
    std::lock_guard<std::mutex> lock(mtx);
    switch (_type) {
    case RNG_DISTRIBUTION_UNIFORM_REAL: {
        withUniform(state, [&](auto uniform) { fillValues(ar, nbElements, uniform); });
    } break;
    case RNG_DISTRIBUTION_UNIFORM_INT: {
        const int64 first = intMin;
        const double range = static_cast<double>(intMax - intMin + 1);
        withUniform(state, [&](auto uniform) {
            fillValues(ar, nbElements, [&]() {
                return static_cast<double>(first + static_cast<int64>(uniform() * range));
            });
        });
    } break;
    case RNG_DISTRIBUTION_NORMAL: {
        if (state.normalMethod == RngLegacyMethod::Seed) {
            fillValues(ar, nbElements, [this]() { return polarNormal(state.normalSeed); });
        } else {
            fillValues(ar, nbElements, [this]() { return fastNormal(state); });
        }
    } break;
    default:
        break;
    }
}
//=============================================================================
void
RandomLegacy::getValuesAsDouble(
    double* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    fill(ar, nbElements, _type);
}
//=============================================================================
void
RandomLegacy::getValuesAsSingle(
    single* ar, indexType nbElements, indexType lastDim, RNG_DISTRIBUTION_TYPE _type)
{
    fill(ar, nbElements, _type);
}
//=============================================================================
void
RandomLegacy::setMinMaxUniformIntDistribution(int64 _min, int64 _max)
{
    std::lock_guard<std::mutex> lock(mtx);
    intMin = _min;
    intMax = _max;
}
//=============================================================================
void
RandomLegacy::getMinMaxUniformIntDistribution(int64& _min, int64& _max)
{
    std::lock_guard<std::mutex> lock(mtx);
    _min = intMin;
    _max = intMax;
}
//=============================================================================
size_t
RandomLegacy::getStateSize()
{
    return 0;
}
//=============================================================================
void
RandomLegacy::setState(const uint32* _state, size_t len)
{
}
//=============================================================================
void
RandomLegacy::setSeed(uint32 _seed)
{
}
//=============================================================================
uint32
RandomLegacy::getSeed()
{
    return 0;
}
//=============================================================================
// Marsaglia's 13, 17, 5 shift register.
uint32
nextShiftRegister(uint32 value)
{
    value ^= value << 13;
    value ^= value >> 17;
    value ^= value << 5;
    return value;
}
//=============================================================================
// The seed is the generator value with its two 16-bit halves exchanged.
uint32
congruentialFromSeed(uint32 seed)
{
    if (seed == 0) {
        seed = DEFAULT_CONGRUENTIAL_SEED;
    }
    const uint32 low = seed & 0xFFFFU;
    const uint32 high = seed >> 16;
    const uint64 value = (static_cast<uint64>(low & 0x7FFFU) << 16) + high + (low & 0x8000U);
    return (value >= CONGRUENTIAL_MODULUS) ? CONGRUENTIAL_MODULUS - 1 : static_cast<uint32>(value);
}
//=============================================================================
uint32
congruentialToSeed(uint32 value)
{
    return ((value & 0x7FFFU) << 16) | (value >> 16) | (value & 0x8000U);
}
//=============================================================================
// Park and Miller's minimal standard generator.
double
congruentialUniform(uint32& value)
{
    value = static_cast<uint32>((static_cast<uint64>(value) * 16807U) % CONGRUENTIAL_MODULUS);
    return value * (1.0 / static_cast<double>(CONGRUENTIAL_MODULUS));
}
//=============================================================================
// Polar method. The second value of each pair is not used.
double
polarNormal(uint32& value)
{
    for (;;) {
        const double x = 2.0 * congruentialUniform(value) - 1.0;
        const double y = 2.0 * congruentialUniform(value) - 1.0;
        const double r = x * x + y * y;
        if (r <= 1.0) {
            return x * std::sqrt(-2.0 * std::log(r) / r);
        }
    }
}
//=============================================================================
// Marsaglia and Zaman's subtract-with-borrow generator (lags 20 and 5), whose
// mantissa is combined with two consecutive values of a shift register.
double
borrowUniform(RandomLegacyState& state)
{
    const uint32 index = state.borrowIndex;
    double x = state.borrowValues[(index + 20) % 32] - state.borrowValues[(index + 5) % 32]
        - state.borrow;
    if (x < 0.0) {
        x += 1.0;
        state.borrow = BORROW_ULP;
    } else {
        state.borrow = 0.0;
    }
    state.borrowValues[index] = x;
    state.borrowIndex = (index + 1) % 32;
    const uint32 low = state.borrowShiftRegister;
    state.borrowShiftRegister = nextShiftRegister(low);
    const uint64 mask = (static_cast<uint64>(state.borrowShiftRegister & 0xFFFFFU) << 32) | low;
    uint64 bits = 0;
    std::memcpy(&bits, &x, sizeof(bits));
    bits ^= mask;
    std::memcpy(&x, &bits, sizeof(x));
    return x;
}
//=============================================================================
// Marsaglia and Tsang (1984), "A fast, easily implemented method for sampling
// from decreasing or symmetric unimodal density functions".
double
fastNormal(RandomLegacyState& state)
{
    static const double V[65] = { 0.3409450, 0.4573146, 0.5397793, 0.6062427, 0.6631691, 0.7136975,
        0.7596125, 0.8020356, 0.8417227, 0.8792102, 0.9148948, 0.9490791, 0.9820005, 1.0138492,
        1.0447810, 1.0749254, 1.1043917, 1.1332738, 1.1616530, 1.1896010, 1.2171815, 1.2444516,
        1.2714635, 1.2982650, 1.3249008, 1.3514125, 1.3778399, 1.4042211, 1.4305929, 1.4569915,
        1.4834527, 1.5100122, 1.5367061, 1.5635712, 1.5906454, 1.6179680, 1.6455802, 1.6735255,
        1.7018503, 1.7306045, 1.7598422, 1.7896223, 1.8200099, 1.8510770, 1.8829044, 1.9155831,
        1.9492166, 1.9839239, 2.0198431, 2.0571356, 2.0959930, 2.1366450, 2.1793713, 2.2245175,
        2.2725186, 2.3239338, 2.3795008, 2.4402218, 2.5075117, 2.5834658, 2.6713916, 2.7769942,
        2.7769942, 2.7769942, 2.7769942 };
    constexpr double AA = 12.37586;
    constexpr double B = 0.4878992;
    constexpr double C = 12.67706;
    constexpr double C1 = 0.9689279;
    constexpr double C2 = 1.301198;
    constexpr double PC = 0.01958303;
    constexpr double XN = 2.776994;

    auto nextWord = [&state]() {
        state.normalCongruential = 69069U * state.normalCongruential + 1234567U;
        state.normalShiftRegister = nextShiftRegister(state.normalShiftRegister);
        return static_cast<int32>(state.normalCongruential + state.normalShiftRegister);
    };
    // The constant is the double just below 2^-32.
    auto uniform = [&nextWord]() { return 0.5 + nextWord() * 2.328306436538696e-10; };

    const int32 word = nextWord();
    const size_t j = static_cast<size_t>(static_cast<uint32>(word) & 63U);
    const double value = (word * (1.0 / 2147483648.0)) * V[j + 1];
    const double magnitude = std::fabs(value);
    if (magnitude <= V[j]) {
        return value;
    }
    const double x = (magnitude - V[j]) / (V[j + 1] - V[j]);
    const double y = uniform();
    const double s = x + y;
    if (s <= C2) {
        if (s <= C1) {
            return value;
        }
        const double reflected = B - B * x;
        if (y <= C - AA * std::exp(-0.5 * reflected * reflected)) {
            if (std::exp(-0.5 * V[j + 1] * V[j + 1]) + y * PC / V[j + 1]
                <= std::exp(-0.5 * value * value)) {
                return value;
            }
            // Tail of the distribution, beyond XN.
            double tail = 0.0;
            do {
                tail = std::log(uniform()) / XN;
            } while (-2.0 * std::log(uniform()) <= tail * tail);
            return std::copysign(XN - tail, value);
        }
    }
    return std::copysign(B - B * x, value);
}
//=============================================================================
bool
isUint32Value(double value)
{
    return value >= 0.0 && value < 4294967296.0 && std::floor(value) == value;
}
//=============================================================================
template <typename T, typename NextValue>
void
fillValues(T* ar, indexType nbElements, NextValue nextValue)
{
    for (indexType k = 0; k < nbElements; ++k) {
        ar[k] = static_cast<T>(nextValue());
    }
}
//=============================================================================
// Calls consumer with the function drawing the next value of the rand state.
template <typename Consumer>
void
withUniform(RandomLegacyState& state, Consumer consumer)
{
    switch (state.uniformMethod) {
    case RngLegacyMethod::Seed: {
        consumer([&state]() { return congruentialUniform(state.uniformSeed); });
    } break;
    case RngLegacyMethod::State: {
        consumer([&state]() { return borrowUniform(state); });
    } break;
    case RngLegacyMethod::Twister: {
        consumer([&state]() { return rk_double(&state.twister); });
    } break;
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
