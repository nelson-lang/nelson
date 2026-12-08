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
#include <cstddef>
#include <cstdint>
#include <vector>
#include "nlsRandom_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
struct SimdTwisterBlock
{
    size_t count = 0;
    bool normal = false;
};
//=============================================================================
// Successive blocks of one 'simdTwister' stream started from seed, apart from the
// global generator: each block holds count uniform values, or normal ones.
NLSRANDOM_IMPEXP std::vector<std::vector<double>>
simdTwisterDraws(uint32_t seed, const std::vector<SimdTwisterBlock>& blocks);
//=============================================================================
} // namespace Nelson
//=============================================================================
