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
#include "logic/logic_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    void
    registerLogicHandlers(BlockRegistry& reg)
    {
        reg.registerHandler(
            "CompareToConstant", handleCompareToConstant, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler(
            "CompareToZero", handleCompareToZero, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler(
            "IntervalTest", handleIntervalTest, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler("IntervalTestDynamic", handleIntervalTestDynamic, { Phase::ALGEBRAIC },
            "builtin.logic");
        reg.registerHandler(
            "BitwiseOperator", handleBitwiseOperator, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler("BitSet", handleBitSet, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler("BitClear", handleBitClear, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler(
            "ExtractBits", handleExtractBits, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler(
            "ArithShift", handleShiftArithmetic, { Phase::ALGEBRAIC }, "builtin.logic");
        BlockMetadata combLogicMeta;
        combLogicMeta.directFeedthrough = true;
        combLogicMeta.acceptsVectorInputs = true; // the N-bit index is a vector input
        combLogicMeta.resolveDims = [](const Block&, const ValMap&, const std::vector<PortSig>&,
                                        std::vector<PortSig>& outSigs, std::string&) -> bool {
            outSigs[0].setVector(1);
            outSigs[0].type = SigType::Double;
            return true;
        };
        reg.registerHandler("CombinatorialLogic", handleCombinatorialLogic, { Phase::ALGEBRAIC },
            "builtin.logic", combLogicMeta);
        reg.registerCodegen("CombinatorialLogic",
            BlockRegistry::BlockCodegenPair {
                getCodeGenCCombinatorialLogic(), getCodeGenRustCombinatorialLogic() });
        BlockMetadata relMeta;
        relMeta.numZeroCrossings = 1; // operand-difference crossing surface (lhs - rhs)
        reg.registerHandler("RelationalOperator", handleRelationalOperator,
            { Phase::ALGEBRAIC, Phase::ZERO_CROSSING }, "builtin.logic", relMeta);
        reg.registerHandler("Logic", handleLogicalOperator, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler("SwitchCase", handleSwitchCase, { Phase::ALGEBRAIC }, "builtin.logic");
        reg.registerHandler("If", handleIf, { Phase::ALGEBRAIC }, "builtin.logic");

        // Code-generation templates (other blocks keep native emission paths).
        reg.registerCodegen("CompareToConstant", "c", getCodeGenCCompareToConstant());
        reg.registerCodegen("CompareToConstant", "rust", getCodeGenRustCompareToConstant());
        reg.registerCodegen("CompareToZero", "c", getCodeGenCCompareToZero());
        reg.registerCodegen("CompareToZero", "rust", getCodeGenRustCompareToZero());
        reg.registerCodegen("IntervalTest", "c", getCodeGenCIntervalTest());
        reg.registerCodegen("IntervalTest", "rust", getCodeGenRustIntervalTest());
        reg.registerCodegen("IntervalTestDynamic", "c", getCodeGenCIntervalTestDynamic());
        reg.registerCodegen("IntervalTestDynamic", "rust", getCodeGenRustIntervalTestDynamic());
        reg.registerCodegen("BitwiseOperator", "c", getCodeGenCBitwiseOperator());
        reg.registerCodegen("BitwiseOperator", "rust", getCodeGenRustBitwiseOperator());
        reg.registerCodegen("BitSet", "c", getCodeGenCBitSet());
        reg.registerCodegen("BitSet", "rust", getCodeGenRustBitSet());
        reg.registerCodegen("BitClear", "c", getCodeGenCBitClear());
        reg.registerCodegen("BitClear", "rust", getCodeGenRustBitClear());
        reg.registerCodegen("SwitchCase", "c", getCodeGenCSwitchCase());
        reg.registerCodegen("SwitchCase", "rust", getCodeGenRustSwitchCase());
        reg.registerCodegen("If", "c", getCodeGenCIf());
        reg.registerCodegen("If", "rust", getCodeGenRustIf());
        reg.registerCodegen("ExtractBits", "c", getCodeGenCExtractBits());
        reg.registerCodegen("ExtractBits", "rust", getCodeGenRustExtractBits());
        reg.registerCodegen("ArithShift", "c", getCodeGenCShiftArithmetic());
        reg.registerCodegen("ArithShift", "rust", getCodeGenRustShiftArithmetic());
        reg.registerCodegen("RelationalOperator", "c", getCodeGenCRelationalOperator());
        reg.registerCodegen("RelationalOperator", "rust", getCodeGenRustRelationalOperator());
        reg.registerCodegen("Logic", "c", getCodeGenCLogicalOperator());
        reg.registerCodegen("Logic", "rust", getCodeGenRustLogicalOperator());
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
