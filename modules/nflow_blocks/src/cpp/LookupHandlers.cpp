//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "lookup/lookup_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    void
    registerLookupHandlers(BlockRegistry& reg)
    {
        BlockMetadata ft;
        ft.directFeedthrough = true;
        ft.acceptsVectorInputs = true;
        ft.requiresDoubleInputs = true;

        reg.registerHandler(
            "Lookup_n-D", handleLookupTable, { Phase::ALGEBRAIC }, "builtin.lookup", ft);
        reg.setDimsMetadata("Lookup_n-D", true, resolveLookupTableDims);
        reg.registerCodegen("Lookup_n-D", "c", getCodeGenCLookupTable());
        reg.registerCodegen("Lookup_n-D", "rust", getCodeGenRustLookupTable());

        reg.registerHandler(
            "LookupNDDirect", handleDirectLookup, { Phase::ALGEBRAIC }, "builtin.lookup", ft);
        reg.setDimsMetadata("LookupNDDirect", true, resolveDirectLookupDims);
        reg.registerCodegen("LookupNDDirect", "c", getCodeGenCDirectLookup());
        reg.registerCodegen("LookupNDDirect", "rust", getCodeGenRustDirectLookup());

        // Prelookup family + dynamic lookup (native only, no code generation).
        reg.registerHandler(
            "PreLookup", handlePrelookup, { Phase::ALGEBRAIC }, "builtin.lookup", ft);
        reg.setDimsMetadata("PreLookup", true, resolvePrelookupDims);
        reg.registerHandler("Interpolation_n-D", handleInterpolationPrelookup, { Phase::ALGEBRAIC },
            "builtin.lookup", ft);
        reg.setDimsMetadata("Interpolation_n-D", true, resolveInterpolationPrelookupDims);
        reg.registerHandler(
            "LookupTableDynamic", handleLookupDynamic, { Phase::ALGEBRAIC }, "builtin.lookup", ft);
        reg.setDimsMetadata("LookupTableDynamic", true, resolveLookupDynamicDims);

        // luScalar is code-generation-only (produced by the vector-expansion
        // pass); it has no interpreter handler, only C / Rust templates.
        reg.registerCodegen("luScalar", "c", getCodeGenCLuScalar());
        reg.registerCodegen("luScalar", "rust", getCodeGenRustLuScalar());
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
