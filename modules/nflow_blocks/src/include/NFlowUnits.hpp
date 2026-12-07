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
#include "nlsNflow_blocks_exports.h"
#include <string>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// Conversion between two units of the built-in table used by the Unit
// Conversion block: value_to = gain * value_from + bias. Returns false, with a
// message, when a unit is unknown or the units are not compatible.
NLSNFLOW_BLOCKS_IMPEXP bool
unitConversionFactors(const std::string& from, const std::string& to, double& gain, double& bias,
    std::string& message);
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
