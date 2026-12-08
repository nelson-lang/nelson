//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Relay (Coselica Blocks.Nonlinear.Hysteresis), with the parameters of the de
// facto standard: the output is OnOutputValue once the input reaches
// OnSwitchValue (u >= OnSwitchValue), OffOutputValue once it falls to
// OffSwitchValue (u <= OffSwitchValue), and holds in between. It starts off.
// OnSwitchValue and OffSwitchValue default to eps, OnOutputValue to 1,
// OffOutputValue to 0; OnSwitchValue must not be below OffSwitchValue.
// Stateful (INIT/OUTPUT/UPDATE, latched output), with C / Rust code generation.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include <cmath>
#include <limits>
#include "nonlinear_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    namespace {
        struct RelayParams
        {
            double onSwitch;
            double offSwitch;
            double onOutput;
            double offOutput;
        };
        //=============================================================================
        RelayParams
        relayParams(const nflow::BlockDescriptor& bd)
        {
            const double eps = std::numeric_limits<double>::epsilon();
            return { bd.paramDouble(nflow::kOnSwitchValue, eps),
                bd.paramDouble(nflow::kOffSwitchValue, eps),
                bd.paramDouble(nflow::kOnOutputValue, 1.0),
                bd.paramDouble(nflow::kOffOutputValue, 0.0) };
        }
    } // namespace
    //=============================================================================
    bool
    handleRelay(SimCtx& ctx, const Block& b, Phase phase)
    {
        auto& st = getState(ctx, b.nid);
        if (phase == Phase::INIT) {
            nflow::BlockDescriptor bd(b, ctx.variables);
            const RelayParams rp = relayParams(bd);
            if (rp.onSwitch < rp.offSwitch && ctx.diag) {
                SimDiagnostic d;
                d.code = "relay_switch_points";
                d.blockId = b.id;
                d.message = std::string("block '") + b.id
                    + "' (Relay): OnSwitchValue must be greater than or equal to OffSwitchValue.";
                d.time = ctx.t;
                ctx.diag->fail(d);
            }
            // The relay starts off.
            st.output = rp.offOutput;
            return false;
        }
        if (phase == Phase::ALGEBRAIC) {
            // Direct feedthrough, as the emitted C/Rust step: the relay answers
            // the current input and only holds the latched branch inside the
            // dead band. Pure: UPDATE owns the latch, so an RK stage or an
            // algebraic sweep may re-enter this.
            nflow::BlockDescriptor bd(b, ctx.variables);
            const RelayParams rp = relayParams(bd);
            const double u = getInput(ctx, b.nid, 0, 0.0);
            double y = st.output;
            if (u >= rp.onSwitch) {
                y = rp.onOutput;
            } else if (u <= rp.offSwitch) {
                y = rp.offOutput;
            }
            setOutput(ctx, b.nid, y);
            return false;
        }
        if (phase == Phase::UPDATE) {
            nflow::BlockDescriptor bd(b, ctx.variables);
            const RelayParams rp = relayParams(bd);
            const double u = getInput(ctx, b.nid, 0, 0.0);
            if (u >= rp.onSwitch) {
                st.output = rp.onOutput;
            } else if (u <= rp.offSwitch) {
                st.output = rp.offOutput;
            } // else: hold the latched output
            return false;
        }
        return false;
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenCRelay()
    {
        BlockCodegenTemplate t;
        t.emitState = [](const BlockCodegenStateArgs& a) {
            nflow::BlockDescriptor bd(*a.block, *a.variables);
            a.addState("hyst_" + a.id, a.fmt(relayParams(bd).offOutput), "");
        };
        t.emitStep = [](const BlockCodegenArgs& a) {
            nflow::BlockDescriptor bd(*a.block, *a.variables);
            const RelayParams rp = relayParams(bd);
            const std::string onSwitch = a.fmt(rp.onSwitch);
            const std::string offSwitch = a.fmt(rp.offSwitch);
            const std::string onOutput = a.fmt(rp.onOutput);
            const std::string offOutput = a.fmt(rp.offOutput);
            a.line("if (" + a.in[0] + " >= " + onSwitch + ") s->hyst_" + a.id + " = " + onOutput
                + ";");
            a.line("else if (" + a.in[0] + " <= " + offSwitch + ") s->hyst_" + a.id + " = "
                + offOutput + ";");
            a.line("out_" + a.id + " = s->hyst_" + a.id + ";");
        };
        return t;
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenRustRelay()
    {
        BlockCodegenTemplate t;
        t.emitState = [](const BlockCodegenStateArgs& a) {
            nflow::BlockDescriptor bd(*a.block, *a.variables);
            a.addState("hyst_" + a.id, a.fmt(relayParams(bd).offOutput), "");
        };
        t.emitStep = [](const BlockCodegenArgs& a) {
            nflow::BlockDescriptor bd(*a.block, *a.variables);
            const RelayParams rp = relayParams(bd);
            const std::string onSwitch = a.fmt(rp.onSwitch);
            const std::string offSwitch = a.fmt(rp.offSwitch);
            const std::string onOutput = a.fmt(rp.onOutput);
            const std::string offOutput = a.fmt(rp.offOutput);
            a.line("if " + a.in[0] + " >= " + onSwitch + " { s.hyst_" + a.id + " = " + onOutput
                + "; }");
            a.line("else if " + a.in[0] + " <= " + offSwitch + " { s.hyst_" + a.id + " = "
                + offOutput + "; }");
            a.line("out_" + a.id + " = s.hyst_" + a.id + ";");
        };
        return t;
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
