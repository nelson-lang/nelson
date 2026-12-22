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
#include <array>
#include <mutex>
#include <string>
#include <vector>
#include <randomkit.h>
#include "ArrayOf.hpp"
#include "RandomInterface.hpp"
#include "Rng.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// States of the older rand and randn generators. Each function has its own
// states, and a state is kept when another method is selected.
struct RandomLegacyState
{
    RandomLegacyState();

    RngLegacyMethod uniformMethod = RngLegacyMethod::Twister;
    RngLegacyMethod normalMethod = RngLegacyMethod::State;
    // 'seed': multiplicative congruential generators.
    uint32 uniformSeed = 0;
    uint32 normalSeed = 0;
    // rand('state'): subtract-with-borrow generator combined with a shift register.
    std::array<double, 32> borrowValues = {};
    double borrow = 0.0;
    uint32 borrowIndex = 0;
    uint32 borrowShiftRegister = 0;
    // rand('twister').
    rk_state twister;
    // randn('state'): congruential generator plus shift register.
    uint32 normalCongruential = 0;
    uint32 normalShiftRegister = 0;

    void
    setSeed(RngLegacyStream stream, RngLegacyMethod method, uint32 seed);
    // Values returned by rand(option) and randn(option), except for 'twister'.
    std::vector<double>
    getValues(RngLegacyStream stream, RngLegacyMethod method) const;
    // Returns false when the values are not a state of this method.
    bool
    setValues(RngLegacyStream stream, RngLegacyMethod method, const double* values, size_t len);
    std::vector<uint32>
    getTwisterValues() const;
    bool
    setTwisterValues(const uint32* values, size_t len);
};
//=============================================================================
// Engine used once rand or randn was called with 'state', 'seed' or 'twister':
// uniform and integer values use the rand state, normal values the randn state.
class RandomLegacy : public RandomInterface
{
private:
    RandomLegacyState state;
    int64 intMin = 1;
    int64 intMax = 1000;
    std::mutex mtx;

    template <typename T>
    void
    fill(T* ar, indexType nbElements, RNG_DISTRIBUTION_TYPE _type);

public:
    explicit RandomLegacy(const RandomLegacyState& initialState);

    RandomLegacyState
    getLegacyState();
    void
    setLegacyState(const RandomLegacyState& newState);

    std::wstring
    getGeneratorName() override;
    void
    getValuesAsDouble(double* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL) override;
    void
    getValuesAsSingle(single* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL) override;
    void
    setMinMaxUniformIntDistribution(int64 _min, int64 _max) override;
    void
    getMinMaxUniformIntDistribution(int64& _min, int64& _max) override;

    // The state is not a uint32 vector and has no single seed: see setLegacyState.
    size_t
    getStateSize() override;
    void
    setState(const uint32* _state, size_t len) override;
    void
    setSeed(uint32 _seed) override;
    uint32
    getSeed() override;
};
//=============================================================================
// Conversions to and from the State field of the settings returned by rng.
ArrayOf
legacyStateToArrayOf(const RandomLegacyState& state);
bool
legacyStateFromArrayOf(const ArrayOf& value, RandomLegacyState& state);
//=============================================================================
// Keeps the states of a legacy engine about to be replaced for the next use of
// the older syntaxes. Does nothing for the other engines.
void
parkLegacyState(RandomInterface* engine);
//=============================================================================
} // namespace Nelson
//=============================================================================
