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
#include <string>
#include <stdint.h>
#include <vector>
#include "RandomTransforms.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class RandomMRG32k3a : public RandomTransformEngine
{
public:
    RandomMRG32k3a();
    ~RandomMRG32k3a() override;

    std::wstring
    getGeneratorName() override;

    void
    getValuesAsDouble(double* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL) override;

    void
    getValuesAsSingle(single* ar, indexType nbElements, indexType lastDim,
        RNG_DISTRIBUTION_TYPE _type = RNG_DISTRIBUTION_UNIFORM_REAL) override;

    void
    setMinMaxUniformIntDistribution(int64 min, int64 max) override;

    void
    getMinMaxUniformIntDistribution(int64& min, int64& max) override;

    size_t
    getStateSize() override;

    void
    setSeed(uint32_t _seed) override;
    uint32_t
    getSeed() override;
    double
    nextUniform();
    int64
    nextInt(int64 min, int64 max);
    double
    nextNormal();
    std::vector<uint32_t>
    getState();
    void
    setState(const uint32* _state, size_t len) override;
    bool
    setStreamPosition(uint64 streamIndex, uint64 substream) override;

private:
    template <typename T>
    void
    fillDistribution(T* ar, indexType n, RNG_DISTRIBUTION_TYPE type);
    template <typename T, typename Transform>
    void
    fillUniform(T* ar, indexType n, Transform transform);

    // Current words: three for the first component, three for the second.
    int64_t st[6] = { 0, 0, 0, 0, 0, 0 };
    uint32_t seed;
    int64 minInt = 1;
    int64 maxInt = 1000;
    // State words at the start of the substream, reported after the current words.
    uint32_t initialState[6] = { 0, 0, 0, 0, 0, 0 };
};
//=============================================================================
} // namespace Nelson
//=============================================================================
