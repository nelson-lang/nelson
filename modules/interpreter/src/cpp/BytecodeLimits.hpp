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
#include "BytecodeChunk.hpp"
#include <cstdint>
#include <unordered_map>
//=============================================================================
namespace Nelson {
//=============================================================================
// A name, slot, constant or stack count does not fit in a 16-bit operand.
[[noreturn]] void
raiseCodeTooLarge();
//=============================================================================
// Jump operands hold 16 bits. When the code is longer, a table of JUMP_FAR placed at its start
// relays the jumps whose target is out of reach. farTargets: real target by instruction index.
void
relayFarJumps(BytecodeChunk& chunk, const std::unordered_map<uint32_t, uint32_t>& farTargets);
//=============================================================================
} // namespace Nelson
//=============================================================================
