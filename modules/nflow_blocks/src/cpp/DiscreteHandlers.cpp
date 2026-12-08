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
#include "StateSpaceMatrices.hpp"
#include "FieldNames.hpp"
#include "NFlowCodegenHelpers.hpp"
#include "discrete/discrete_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    void
    registerDiscreteHandlers(BlockRegistry& reg)
    {
        // ZeroOrderHold answers the CURRENT input at a hit instant (direct feedthrough,
        // like the emitted step) and commits the held value in UPDATE; reading
        // the committed value back as the output delayed it by a sample period.
        {
            BlockMetadata zohMeta;
            zohMeta.directFeedthrough = true;
            reg.registerHandler("ZeroOrderHold", handleZoh,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete", zohMeta);
        }
        // foh answers the CURRENT input at a hit instant (direct feedthrough,
        // like the emitted step) and commits its samples in UPDATE; reading the
        // committed value back delayed it by a whole sample period.
        {
            BlockMetadata fohMeta;
            fohMeta.acceptsVectorInputs = true;
            fohMeta.directFeedthrough = true;
            reg.registerHandler("foh", handleFoh, { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE },
                "builtin.discrete", fohMeta);
        }
        {
            BlockMetadata m;
            m.acceptsVectorInputs = true;
            // The discrete transfer function reads its coefficients as polynomials
            // in z, so a biproper one feeds through and only a lower-degree
            // numerator delays: its output belongs to the topologically-ordered
            // ALGEBRAIC phase, like the discrete state space.
            BlockMetadata dtfMeta = m;
            dtfMeta.directFeedthrough = true;
            reg.registerHandler("DiscreteTransferFcn", handleDtf,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete", dtfMeta);
            // A Delay answers from its buffer (it breaks a loop) unless a length,
            // enable, reset or initial-condition port makes it read its current
            // inputs: such an instance also joins the ALGEBRAIC phase.
            BlockMetadata delayMeta = m;
            delayMeta.allowMixedInputTypes = true;
            delayMeta.algebraicInstance
                = [](const Block& blk) { return nflow::delayHasFeedthrough(asJson(blk.params)); };
            reg.registerHandler("Delay", handleDdelay,
                { Phase::INIT, Phase::OUTPUT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete",
                delayMeta);
            // y(k) = C x(k) + D u(k) reads the current input, so it belongs to the
            // topologically-ordered ALGEBRAIC phase.
            BlockMetadata dss = m;
            dss.directFeedthrough = true;
            // A MIMO form has as many outputs as C has rows; the scalar form is
            // element-wise and keeps the input width.
            dss.resolveDims
                = [](const Block& blk, const ValMap& vars, const std::vector<PortSig>& inSigs,
                      std::vector<PortSig>& outSigs, std::string&) {
                      if (outSigs.empty()) {
                          return true;
                      }
                      if (ssIsScalarForm(blk, vars)) {
                          outSigs[0].setVector(inSigs.empty() ? 1 : std::max(1, inSigs[0].width()));
                      } else {
                          outSigs[0].setVector(ssOutputWidthOf(blk, vars));
                      }
                      outSigs[0].type = SigType::Double;
                      return true;
                  };
            reg.registerHandler("DiscreteStateSpace", handleDstateSpace,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete", dss);
        }
        reg.registerHandler("UnitDelay", handleUnitDelay,
            { Phase::INIT, Phase::OUTPUT, Phase::UPDATE }, "builtin.discrete");
        {
            BlockMetadata rtMeta;
            rtMeta.acceptsVectorInputs = true;
            // The tick answers the input it samples, so the output belongs to the
            // topologically ordered phase.
            rtMeta.directFeedthrough = true;
            reg.registerHandler("RateTransition", handleRateTransition,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete", rtMeta);
        }
        // difference and the detect* family are direct-feedthrough: their output reads
        // the CURRENT input, so they run in the topologically-ordered ALGEBRAIC phase.
        // In the declaration-ordered OUTPUT phase a block declared ahead of its source
        // would sample an input not yet computed. They are also multirate-capable:
        // they recompute their output on every base step and gate only the state
        // advance on the sample hit. setAlgebraicOutputEveryStep exempts them from the
        // sub-rate sample-and-hold, as in codegen.
        reg.registerHandler("Difference", handleDifference,
            { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete");
        reg.registerHandler("DetectChange", handleDetectChange,
            { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete");
        reg.registerHandler("DetectRisePositive", handleRisingEdge,
            { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete");
        reg.registerHandler("DetectFallNegative", handleFallingEdge,
            { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete");
        reg.registerHandler("DetectIncrease", handleDetectIncrease,
            { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete");
        reg.registerHandler("DetectDecrease", handleDetectDecrease,
            { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete");
        for (const char* t : { "Difference", "DetectChange", "DetectRisePositive",
                 "DetectFallNegative", "DetectIncrease", "DetectDecrease" }) {
            reg.setAlgebraicOutputEveryStep(t);
        }

        // Code-generation templates (other blocks keep native emission paths).
        reg.registerCodegen("ZeroOrderHold", "c", getCodeGenCZoh());
        reg.registerCodegen("ZeroOrderHold", "rust", getCodeGenRustZoh());
        reg.registerCodegen("RateTransition",
            BlockRegistry::BlockCodegenPair {
                getCodeGenCRateTransition(), getCodeGenRustRateTransition() });
        reg.registerCodegen("foh", "c", getCodeGenCFoh());
        reg.registerCodegen("foh", "rust", getCodeGenRustFoh());
        reg.registerCodegen("DiscreteTransferFcn", "c", getCodeGenCDtf());
        reg.registerCodegen("DiscreteTransferFcn", "rust", getCodeGenRustDtf());
        reg.registerCodegen("Delay", "c", getCodeGenCDdelay());
        reg.registerCodegen("Delay", "rust", getCodeGenRustDdelay());
        reg.registerCodegen("DiscreteStateSpace", "c", getCodeGenCDstateSpace());
        reg.registerCodegen("DiscreteStateSpace", "rust", getCodeGenRustDstateSpace());
        // These emitters gate their state advance through codegenSampleRate,
        // so a slower per-block SampleTime is honored in generated code.
        auto multirate = [](BlockCodegenTemplate t) {
            t.multirateCapable = true;
            return t;
        };
        reg.registerCodegen("UnitDelay", "c", multirate(getCodeGenCUnitDelay()));
        reg.registerCodegen("UnitDelay", "rust", multirate(getCodeGenRustUnitDelay()));
        reg.registerCodegen("Difference", "c", multirate(getCodeGenCDifference()));
        reg.registerCodegen("Difference", "rust", multirate(getCodeGenRustDifference()));
        reg.registerCodegen("DetectChange", "c", multirate(getCodeGenCDetectChange()));
        reg.registerCodegen("DetectChange", "rust", multirate(getCodeGenRustDetectChange()));
        reg.registerCodegen("DetectRisePositive", "c", multirate(getCodeGenCRisingEdge()));
        reg.registerCodegen("DetectRisePositive", "rust", multirate(getCodeGenRustRisingEdge()));
        reg.registerCodegen("DetectFallNegative", "c", multirate(getCodeGenCFallingEdge()));
        reg.registerCodegen("DetectFallNegative", "rust", multirate(getCodeGenRustFallingEdge()));
        reg.registerCodegen("DetectIncrease", "c", multirate(getCodeGenCDetectIncrease()));
        reg.registerCodegen("DetectIncrease", "rust", multirate(getCodeGenRustDetectIncrease()));
        reg.registerCodegen("DetectDecrease", "c", multirate(getCodeGenCDetectDecrease()));
        reg.registerCodegen("DetectDecrease", "rust", multirate(getCodeGenRustDetectDecrease()));
        // Memory: the input of the previous major step (no direct feedthrough).
        {
            BlockMetadata memoryMeta;
            memoryMeta.acceptsVectorInputs = true;
            reg.registerHandler("Memory", handleMemory,
                { Phase::INIT, Phase::OUTPUT, Phase::UPDATE }, "builtin.discrete", memoryMeta);
        }
        // TappedDelayLine: self-scheduled history; with includeCurrent the block
        // reads its current input and joins the ALGEBRAIC phase.
        {
            BlockMetadata tdlMeta;
            tdlMeta.acceptsVectorInputs = true;
            tdlMeta.allowMixedInputTypes = true;
            tdlMeta.fixedOutSigType = static_cast<int>(SigType::Double);
            tdlMeta.resolveDims = resolveTappedDelayLineDims;
            tdlMeta.algebraicInstance = [](const Block& blk) {
                return nflow::tappedDelayLineHasFeedthrough(asJson(blk.params));
            };
            reg.registerHandler("TappedDelayLine", handleTappedDelayLine,
                { Phase::INIT, Phase::OUTPUT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete",
                tdlMeta);
        }
        reg.registerCodegen("TappedDelayLine", "c", getCodeGenCTappedDelayLine());
        reg.registerCodegen("TappedDelayLine", "rust", getCodeGenRustTappedDelayLine());
        reg.registerCodegen("Memory", "c", getCodeGenCMemory());
        reg.registerCodegen("Memory", "rust", getCodeGenRustMemory());
        // DiscreteIntegrator: a forward Euler method without reset or external
        // initial condition answers from its state; any other instance reads its
        // current inputs and joins the ALGEBRAIC phase.
        {
            BlockMetadata dtiMeta;
            dtiMeta.acceptsVectorInputs = true;
            dtiMeta.allowMixedInputTypes = true;
            dtiMeta.fixedOutSigType = static_cast<int>(SigType::Double);
            dtiMeta.algebraicInstance = [](const Block& blk) {
                return nflow::discreteIntegratorHasFeedthrough(asJson(blk.params));
            };
            reg.registerHandler("DiscreteIntegrator", handleDiscreteIntegrator,
                { Phase::INIT, Phase::OUTPUT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete",
                dtiMeta);
        }
        reg.registerCodegen("DiscreteIntegrator", "c", getCodeGenCDiscreteIntegrator());
        reg.registerCodegen("DiscreteIntegrator", "rust", getCodeGenRustDiscreteIntegrator());
        // DiscreteDerivative (new_block.m): y = K*u/Ts - K*u(k-1)/Ts
        // reads the current input.
        {
            BlockMetadata ddMeta;
            ddMeta.acceptsVectorInputs = true;
            ddMeta.directFeedthrough = true;
            ddMeta.requiresDoubleInputs = true;
            reg.registerHandler("DiscreteDerivative", handleDiscreteDerivative,
                { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE }, "builtin.discrete", ddMeta);
        }
        reg.registerCodegen("DiscreteDerivative", "c", getCodeGenCDiscreteDerivative());
        reg.registerCodegen("DiscreteDerivative", "rust", getCodeGenRustDiscreteDerivative());
        // DiscreteFilter, DiscreteFir and DiscreteZeroPole (new_block.m)
        // run the kernel of DiscreteTransferFcn: dtfKernelModel() turns their
        // parameters into its polynomials in z (see discrete_blocks.hpp).
        for (const char* t : { "DiscreteFilter", "DiscreteFir", "DiscreteZeroPole" }) {
            BlockMetadata familyMeta;
            familyMeta.acceptsVectorInputs = true;
            familyMeta.directFeedthrough = true;
            familyMeta.requiresDoubleInputs = true;
            reg.registerHandler(t, handleDtf, { Phase::INIT, Phase::ALGEBRAIC, Phase::UPDATE },
                "builtin.discrete", familyMeta);
            reg.registerCodegen(t, "c", getCodeGenCDtf());
            reg.registerCodegen(t, "rust", getCodeGenRustDtf());
        }
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
