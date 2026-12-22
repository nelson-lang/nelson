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
#include "Rng.hpp"
#include "RandomLegacy.hpp"
#include "NelsonConfiguration.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// States to use when the older syntaxes are used while another engine is current.
static RandomLegacyState parkedState;
//=============================================================================
static RandomLegacyState
currentLegacyState();
static ArrayOf
methodStateToArrayOf(
    const RandomLegacyState& state, RngLegacyStream stream, RngLegacyMethod method);
static bool
methodStateFromArrayOf(
    const ArrayOf& value, RngLegacyStream stream, RngLegacyMethod method, RandomLegacyState& state);
static uint32
seedFromDouble(double value);
template <typename T>
static ArrayOf
toColumnVector(NelsonType type, const std::vector<T>& values);
//=============================================================================
ArrayOf
RngGetLegacyState(RngLegacyStream stream, RngLegacyMethod method)
{
    return methodStateToArrayOf(currentLegacyState(), stream, method);
}
//=============================================================================
bool
RngSetLegacyState(RngLegacyStream stream, RngLegacyMethod method, const ArrayOf& value)
{
    RandomLegacyState state = currentLegacyState();
    double seed = 0.0;
    if (value.realDoubleScalar(seed)) {
        state.setSeed(stream, method, seedFromDouble(seed));
    } else if (!methodStateFromArrayOf(value, stream, method, state)) {
        return false;
    }
    auto* engine
        = static_cast<RandomInterface*>(NelsonConfiguration::getInstance()->getRandomEngine());
    if (auto* legacyEngine = dynamic_cast<RandomLegacy*>(engine)) {
        legacyEngine->setLegacyState(state);
        return true;
    }
    auto* legacyEngine = new RandomLegacy(state);
    RngDelete();
    NelsonConfiguration::getInstance()->setRandomEngine(
        static_cast<void*>(static_cast<RandomInterface*>(legacyEngine)));
    return true;
}
//=============================================================================
void
parkLegacyState(RandomInterface* engine)
{
    if (auto* legacyEngine = dynamic_cast<RandomLegacy*>(engine)) {
        parkedState = legacyEngine->getLegacyState();
    }
}
//=============================================================================
ArrayOf
legacyStateToArrayOf(const RandomLegacyState& state)
{
    constexpr size_t nbElements = 6;
    auto* elements = static_cast<ArrayOf*>(
        ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, nbElements, stringVector(), true));
    const Dimensions dims(1, nbElements);
    ArrayOf cell = ArrayOf(NLS_CELL_ARRAY, dims, elements);
    elements[0] = toColumnVector<uint32>(NLS_UINT32,
        { static_cast<uint32>(state.uniformMethod), static_cast<uint32>(state.normalMethod) });
    elements[1] = methodStateToArrayOf(state, RngLegacyStream::Uniform, RngLegacyMethod::Seed);
    elements[2] = methodStateToArrayOf(state, RngLegacyStream::Uniform, RngLegacyMethod::State);
    elements[3] = methodStateToArrayOf(state, RngLegacyStream::Uniform, RngLegacyMethod::Twister);
    elements[4] = methodStateToArrayOf(state, RngLegacyStream::Normal, RngLegacyMethod::Seed);
    elements[5] = methodStateToArrayOf(state, RngLegacyStream::Normal, RngLegacyMethod::State);
    return cell;
}
//=============================================================================
bool
legacyStateFromArrayOf(const ArrayOf& value, RandomLegacyState& state)
{
    if (!value.isCell() || value.elementCount() != 6) {
        return false;
    }
    const auto* elements = static_cast<const ArrayOf*>(value.dataPointer());
    const ArrayOf& methods = elements[0];
    if (methods.dataClass() != NLS_UINT32 || methods.isSparse() || methods.elementCount() != 2) {
        return false;
    }
    const auto* methodValues = static_cast<const uint32*>(methods.dataPointer());
    if (methodValues[0] < static_cast<uint32>(RngLegacyMethod::Seed)
        || methodValues[0] > static_cast<uint32>(RngLegacyMethod::Twister)
        || methodValues[1] < static_cast<uint32>(RngLegacyMethod::Seed)
        || methodValues[1] > static_cast<uint32>(RngLegacyMethod::State)) {
        return false;
    }
    RandomLegacyState newState;
    if (!methodStateFromArrayOf(
            elements[1], RngLegacyStream::Uniform, RngLegacyMethod::Seed, newState)
        || !methodStateFromArrayOf(
            elements[2], RngLegacyStream::Uniform, RngLegacyMethod::State, newState)
        || !methodStateFromArrayOf(
            elements[3], RngLegacyStream::Uniform, RngLegacyMethod::Twister, newState)
        || !methodStateFromArrayOf(
            elements[4], RngLegacyStream::Normal, RngLegacyMethod::Seed, newState)
        || !methodStateFromArrayOf(
            elements[5], RngLegacyStream::Normal, RngLegacyMethod::State, newState)) {
        return false;
    }
    newState.uniformMethod = static_cast<RngLegacyMethod>(methodValues[0]);
    newState.normalMethod = static_cast<RngLegacyMethod>(methodValues[1]);
    state = newState;
    return true;
}
//=============================================================================
RandomLegacyState
currentLegacyState()
{
    auto* engine
        = static_cast<RandomInterface*>(NelsonConfiguration::getInstance()->getRandomEngine());
    auto* legacyEngine = dynamic_cast<RandomLegacy*>(engine);
    return (legacyEngine != nullptr) ? legacyEngine->getLegacyState() : parkedState;
}
//=============================================================================
ArrayOf
methodStateToArrayOf(const RandomLegacyState& state, RngLegacyStream stream, RngLegacyMethod method)
{
    if (method == RngLegacyMethod::Twister) {
        return toColumnVector(NLS_UINT32, state.getTwisterValues());
    }
    return toColumnVector(NLS_DOUBLE, state.getValues(stream, method));
}
//=============================================================================
bool
methodStateFromArrayOf(
    const ArrayOf& value, RngLegacyStream stream, RngLegacyMethod method, RandomLegacyState& state)
{
    if (value.isSparse() || !(value.isColumnVector() || value.isScalar())) {
        return false;
    }
    const size_t len = static_cast<size_t>(value.elementCount());
    if (method == RngLegacyMethod::Twister) {
        return value.dataClass() == NLS_UINT32
            && state.setTwisterValues(static_cast<const uint32*>(value.dataPointer()), len);
    }
    return value.dataClass() == NLS_DOUBLE
        && state.setValues(stream, method, static_cast<const double*>(value.dataPointer()), len);
}
//=============================================================================
// Truncated value modulo 2^32. NaN and too large values give the largest seed.
uint32
seedFromDouble(double value)
{
    if (std::isnan(value) || value >= 4294967296.0) {
        return 0xFFFFFFFFU;
    }
    const double truncated = std::fmod(std::trunc(value), 4294967296.0);
    return std::isfinite(truncated) ? static_cast<uint32>(static_cast<int64>(truncated)) : 0U;
}
//=============================================================================
template <typename T>
ArrayOf
toColumnVector(NelsonType type, const std::vector<T>& values)
{
    T* ptr = static_cast<T*>(ArrayOf::allocateArrayOf(type, values.size(), stringVector(), false));
    std::copy(values.begin(), values.end(), ptr);
    return ArrayOf(type, Dimensions(values.size(), 1), ptr);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
