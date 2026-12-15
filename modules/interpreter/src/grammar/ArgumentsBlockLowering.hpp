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
#include <string>
#include <vector>
#include "ArgumentsSignature.hpp"
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
// Result of lowering a function's arguments validation blocks to plain Nelson
// statements. The generated statements execute at function call time.
struct ArgumentsLoweringResult
{
    // Input and structural validation statements inserted at the top of the body.
    std::string generatedCode;
    // Output validation statements appended after the body assigns its outputs.
    std::string outputValidationCode;
    // Input parameter list after a varargin signature patch.
    std::vector<std::string> patchedParams;
    bool paramsPatched = false;
    ArgumentsFunctionSignature signature;
};
//=============================================================================
// Lower the arguments blocks of a single function. Each block string starts
// with "arguments" and ends with the block's "end". Structural errors are
// preserved for call time, matching the historical rewrite behavior.
//=============================================================================
NLSINTERPRETER_IMPEXP ArgumentsLoweringResult
lowerArgumentsBlocks(const std::vector<std::string>& blockTexts,
    const std::vector<std::string>& signatureParams,
    const std::vector<uint32>& blockStartLines = {}, const std::string& ownerClassName = {},
    bool isClassConstructor = false);
//=============================================================================
} // namespace Nelson
//=============================================================================
