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
#include <vector>
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Column indices of the nonzero elements of each row, in ascending order.
// Raises an error if the value is not a floating-point or logical matrix.
std::vector<std::vector<signedIndexType>>
sparsityPattern(const ArrayOf& value, const std::string& functionName);
//=============================================================================
} // namespace Nelson
//=============================================================================
