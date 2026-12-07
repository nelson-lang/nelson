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
    // Formats a number with a single numeric conversion (%d %i %u %x %X %o
    // %f %F %e %E %g %G, with flags, width and precision). Returns false when
    // `format` is not such a format.
    bool
    formatNumber(const std::string& format, double value, std::string& out);
    //=============================================================================
} // namespace NFlow
} // namespace Nelson
//=============================================================================
