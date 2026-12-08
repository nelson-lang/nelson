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
#include <string>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // Lookup_n-D: dispatches on NumberOfTableDimensions (see Lookup_n-D.cpp).
    bool
    handleLookupTable(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolveLookupTableDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err);
    BlockCodegenTemplate
    getCodeGenCLookupTable();
    BlockCodegenTemplate
    getCodeGenRustLookupTable();
    //=============================================================================
    // Lookup_n-D, 1-D path (see LookupTable1D.cpp).
    bool
    handleLookup1D(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolveLookup1DDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err);
    BlockCodegenTemplate
    getCodeGenCLookup1D();
    BlockCodegenTemplate
    getCodeGenRustLookup1D();
    //=============================================================================
    // Lookup_n-D, 2-D path (see LookupTable2D.cpp).
    bool
    handleLookup2D(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolveLookup2DDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err);
    BlockCodegenTemplate
    getCodeGenCLookup2D();
    BlockCodegenTemplate
    getCodeGenRustLookup2D();
    //=============================================================================
    // Lookup_n-D, n-D path (see LookupTableND.cpp).
    bool
    handleLookupND(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolveLookupNDDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err);
    BlockCodegenTemplate
    getCodeGenCLookupND();
    BlockCodegenTemplate
    getCodeGenRustLookupND();
    //=============================================================================
    // LookupNDDirect: Direct Lookup Table (n-D), Element mode (see LookupNDDirect.cpp).
    bool
    handleDirectLookup(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolveDirectLookupDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err);
    BlockCodegenTemplate
    getCodeGenCDirectLookup();
    BlockCodegenTemplate
    getCodeGenRustDirectLookup();
    //=============================================================================
    // prelookup: interval index + fraction for a shared breakpoint search
    // (see PreLookup.cpp). Native only.
    bool
    handlePrelookup(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolvePrelookupDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err);
    //=============================================================================
    // Interpolation_n-D: interpolate a static Table from a prelookup
    // [k, f] pair (see Interpolation_n-D.cpp). Native only.
    bool
    handleInterpolationPrelookup(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolveInterpolationPrelookupDims(const Block& b, const ValMap& vars,
        const std::vector<PortSig>& inSigs, std::vector<PortSig>& outSigs, std::string& err);
    //=============================================================================
    // LookupTableDynamic: 1-D interpolated lookup with breakpoints/table from input
    // ports (see LookupTableDynamic.cpp). Native only.
    bool
    handleLookupDynamic(SimCtx& ctx, const Block& b, Phase phase);
    bool
    resolveLookupDynamicDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err);
    //=============================================================================
    // luScalar: code-generation-only scalar helper the vector-expansion pass
    // lowers prelookup / Interpolation_n-D / LookupTableDynamic into (see
    // luScalar.cpp). No interpreter handler.
    BlockCodegenTemplate
    getCodeGenCLuScalar();
    BlockCodegenTemplate
    getCodeGenRustLuScalar();
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
