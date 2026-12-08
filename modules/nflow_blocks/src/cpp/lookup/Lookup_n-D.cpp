//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Lookup_n-D: the n-D Lookup Table block. NumberOfTableDimensions selects the
// path that interpolates the table (default 2, as in the de facto standard):
//   1  -> LookupTable1D.cpp (one input, element-wise);
//   2  -> LookupTable2D.cpp (row and column coordinates);
//   3+ -> LookupTableND.cpp (one coordinate per dimension, up to 4).
// The three paths share the parameters BreakpointsForDimension1..N, Table,
// InterpMethod and ExtrapMethod.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "lookup_blocks.hpp"
#include <string>
#include <vector>
//=============================================================================
namespace Nelson {
namespace NFlow {
    //=============================================================================
    static int
    lookupDimensions(const nflow::BlockDescriptor& bd)
    {
        return (int)bd.paramDouble("NumberOfTableDimensions", 2.0);
    }
    //=============================================================================
    bool
    handleLookupTable(SimCtx& ctx, const Block& b, Phase phase)
    {
        nflow::BlockDescriptor bd(b, ctx.variables);
        const int n = lookupDimensions(bd);
        if (n == 1) {
            return handleLookup1D(ctx, b, phase);
        }
        if (n == 2) {
            return handleLookup2D(ctx, b, phase);
        }
        return handleLookupND(ctx, b, phase);
    }
    //=============================================================================
    bool
    resolveLookupTableDims(const Block& b, const ValMap& vars, const std::vector<PortSig>& inSigs,
        std::vector<PortSig>& outSigs, std::string& err)
    {
        nflow::BlockDescriptor bd(b, vars);
        const int n = lookupDimensions(bd);
        if (n == 1) {
            return resolveLookup1DDims(b, vars, inSigs, outSigs, err);
        }
        if (n == 2) {
            return resolveLookup2DDims(b, vars, inSigs, outSigs, err);
        }
        return resolveLookupNDDims(b, vars, inSigs, outSigs, err);
    }
    //=============================================================================
    static BlockCodegenTemplate
    lookupTableTemplate(BlockCodegenTemplate t1, BlockCodegenTemplate t2, BlockCodegenTemplate tn)
    {
        BlockCodegenTemplate t;
        t.emitStep = [t1, t2, tn](const BlockCodegenArgs& a) {
            nflow::BlockDescriptor bd(*a.block, *a.variables);
            const int n = lookupDimensions(bd);
            const BlockCodegenTemplate& path = (n == 1) ? t1 : (n == 2) ? t2 : tn;
            path.emitStep(a);
        };
        t.emitShared = [t1, t2, tn](const BlockCodegenStateArgs& a) {
            nflow::BlockDescriptor bd(*a.block, *a.variables);
            const int n = lookupDimensions(bd);
            const BlockCodegenTemplate& path = (n == 1) ? t1 : (n == 2) ? t2 : tn;
            if (path.emitShared) {
                path.emitShared(a);
            }
        };
        return t;
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenCLookupTable()
    {
        return lookupTableTemplate(
            getCodeGenCLookup1D(), getCodeGenCLookup2D(), getCodeGenCLookupND());
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenRustLookupTable()
    {
        return lookupTableTemplate(
            getCodeGenRustLookup1D(), getCodeGenRustLookup2D(), getCodeGenRustLookupND());
    }
    //=============================================================================
} // namespace NFlow
} // namespace Nelson
//=============================================================================
