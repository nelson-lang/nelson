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
#include <cstdint>
#include "ArrayOf.hpp"
#include "nlsRandom_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Random permutation of 1:n as a 1 x n row (1 x 0 when n <= 0), drawn from the
// current engine.
NLSRANDOM_IMPEXP ArrayOf
RandPerm(int64_t n);
//=============================================================================
// k unique values taken at random from 1:n (0 <= k <= n), in random order.
NLSRANDOM_IMPEXP ArrayOf
RandPerm(int64_t n, int64_t k);
//=============================================================================
} // namespace Nelson
//=============================================================================
