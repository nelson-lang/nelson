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
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
//=============================================================================
namespace Nelson {
namespace NFlow {
    //=============================================================================
    bool
    handleStringConstant(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleStringCompare(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleStringConcatenate(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleStringLength(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleToString(SimCtx& ctx, const Block& b, Phase phase);
    bool
    handleStringToDouble(SimCtx& ctx, const Block& b, Phase phase);
    //=============================================================================
} // namespace NFlow
} // namespace Nelson
//=============================================================================
