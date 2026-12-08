//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimdTwisterDraws.hpp"
#include "dSFMT19937.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
std::vector<std::vector<double>>
simdTwisterDraws(uint32_t seed, const std::vector<SimdTwisterBlock>& blocks)
{
    std::vector<std::vector<double>> draws(blocks.size());
    dSFMT19937 engine;
    engine.setSeed(static_cast<uint32>(seed));
    for (size_t k = 0; k < blocks.size(); k++) {
        draws[k].assign(blocks[k].count, 0.);
        if (blocks[k].count == 0) {
            continue;
        }
        const indexType n = static_cast<indexType>(blocks[k].count);
        engine.getValuesAsDouble(draws[k].data(), n, n,
            blocks[k].normal ? RNG_DISTRIBUTION_NORMAL : RNG_DISTRIBUTION_UNIFORM_REAL);
    }
    return draws;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
