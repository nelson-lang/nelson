//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "BytecodeLimits.hpp"
#include "BytecodeIO.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include <algorithm>
#include <limits>
#include <stdexcept>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
static constexpr size_t maxOperand = std::numeric_limits<uint16_t>::max();
//=============================================================================
void
raiseCodeTooLarge()
{
    const std::string message = Nelson::resolveMessageTemplate(
        "Nelson:bytecode:codeTooLarge", "Code block too large: split it into smaller functions.");
    Error("Nelson:bytecode:codeTooLarge", message);
    // Error() returns instead of throwing when no evaluator is registered.
    throw std::runtime_error(message);
}
//=============================================================================
void
relayFarJumps(BytecodeChunk& chunk, const std::unordered_map<uint32_t, uint32_t>& farTargets)
{
    if (chunk.code.size() <= maxOperand) {
        return;
    }
    struct Jump
    {
        size_t instruction;
        uint32_t target;
    };
    std::vector<Jump> jumps;
    std::vector<uint32_t> targets;
    for (size_t k = 0; k < chunk.code.size(); ++k) {
        const uint16_t* operand = BytecodeIO::jumpOperand(chunk.code[k]);
        if (operand == nullptr) {
            continue;
        }
        const auto found = farTargets.find(static_cast<uint32_t>(k));
        const uint32_t target = found != farTargets.end() ? found->second : *operand;
        jumps.push_back({ k, target });
        targets.push_back(target);
    }
    std::sort(targets.begin(), targets.end());
    targets.erase(std::unique(targets.begin(), targets.end()), targets.end());
    // The table moves the code forward, which can put more targets out of reach.
    size_t firstFar = targets.size();
    size_t shift = 1;
    while (firstFar > 0 && targets[firstFar - 1] + shift > maxOperand) {
        --firstFar;
        ++shift;
    }
    if (shift > maxOperand) {
        raiseCodeTooLarge();
    }
    auto farJump = [](size_t target) {
        return Instruction { OpCode::JUMP_FAR, 0, static_cast<uint16_t>(target & maxOperand),
            static_cast<uint16_t>(target >> 16), 0 };
    };
    std::vector<Instruction> relays;
    relays.reserve(shift + chunk.code.size());
    relays.push_back(farJump(shift));
    for (size_t k = firstFar; k < targets.size(); ++k) {
        relays.push_back(farJump(targets[k] + shift));
    }
    for (const Jump& jump : jumps) {
        const size_t rank = static_cast<size_t>(
            std::lower_bound(targets.begin(), targets.end(), jump.target) - targets.begin());
        const size_t operand = rank >= firstFar ? rank - firstFar + 1 : jump.target + shift;
        *BytecodeIO::jumpOperand(chunk.code[jump.instruction]) = static_cast<uint16_t>(operand);
    }
    relays.insert(relays.end(), chunk.code.begin(), chunk.code.end());
    chunk.code = std::move(relays);
    for (SourceSpan& span : chunk.spans) {
        span.instrIndex += static_cast<uint32_t>(shift);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
