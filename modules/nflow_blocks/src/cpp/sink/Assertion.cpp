//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Assertion: a sink that checks, at the end of every step, that no element of
// its input is zero (false).
//   Enabled 'off': the block does nothing, as if it were absent;
//   StopWhenAssertionFail 'on' (default): a zero input stops the run with an
//     error naming the block and the time;
//   StopWhenAssertionFail 'off': a zero input is a warning of the run (listed
//     in the result, once per block with the first time and the count) and the
//     run goes on.
// AssertionFailFcn (a callback of the de facto standard) is not supported: a
// nonempty text is an error. SampleTime must be -1 (inherited) when given.
//
// Generated code: a zero input raises the shared state flag
// nflow_assertion_failed and, with StopWhenAssertionFail on, the shared
// nflow_stop_requested flag of the Stop block (the generated run stops after
// the step).
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "NFlowCodegenLang.hpp"
#include "sink_blocks.hpp"
#include <cstdio>
#include <string>
//=============================================================================
namespace {
//=============================================================================
struct AssertionConfig
{
    bool enabled = true;
    bool stop = true;
};
//=============================================================================
// A checkbox: true / false, 1 / 0 or 'on' / 'off'; anything else sets `error`.
bool
assertionCheckbox(const nflow::json& params, const char* key, bool fallback, std::string& error)
{
    if (!params.is_object() || !params.contains(key) || params[key].is_null()) {
        return fallback;
    }
    const nflow::json& v = params[key];
    if (v.is_boolean()) {
        return v.get<bool>();
    }
    if (v.is_number() && (v.get<double>() == 0.0 || v.get<double>() == 1.0)) {
        return v.get<double>() != 0.0;
    }
    if (v.is_string()) {
        const std::string s = v.get<std::string>();
        if (s == "on" || s == "true") {
            return true;
        }
        if (s == "off" || s == "false") {
            return false;
        }
    }
    if (error.empty()) {
        error = std::string("parameter '") + key + "' is " + v.dump() + "; expected 'on' or 'off'";
    }
    return fallback;
}
//=============================================================================
AssertionConfig
readAssertionConfig(const nflow::BlockDescriptor& bd, std::string& error)
{
    AssertionConfig c;
    const nflow::json& params = bd.raw()[nflow::kParams];
    c.enabled = assertionCheckbox(params, "Enabled", true, error);
    c.stop = assertionCheckbox(params, "StopWhenAssertionFail", true, error);
    if (error.empty() && params.is_object() && params.contains("AssertionFailFcn")) {
        const nflow::json& f = params["AssertionFailFcn"];
        if (!(f.is_null() || (f.is_string() && f.get<std::string>().empty()))) {
            error = "AssertionFailFcn is not supported; leave it empty";
        }
    }
    if (error.empty() && params.is_object() && params.contains(nflow::kTs)) {
        const double ts = bd.paramDouble(nflow::kTs, -1.0);
        if (ts != -1.0) {
            error = "SampleTime " + params[nflow::kTs].dump()
                + " is not supported; the block checks its input at every step (-1)";
        }
    }
    return c;
}
//=============================================================================
std::string
timeText(double t)
{
    char buffer[32];
    std::snprintf(buffer, sizeof(buffer), "%.10g", t);
    return buffer;
}
//=============================================================================
} // namespace
//=============================================================================
bool
Nelson::NFlow::handleAssertion(SimCtx& ctx, const Block& b, Phase phase)
{
    if (phase != Phase::INIT && phase != Phase::AFTER_STEP) {
        return false;
    }
    nflow::BlockDescriptor bd(b, ctx.variables);
    std::string error;
    const AssertionConfig c = readAssertionConfig(bd, error);
    if (phase == Phase::INIT) {
        if (!error.empty() && ctx.diag != nullptr) {
            SimDiagnostic d;
            d.code = "invalid_parameter";
            d.blockId = b.id;
            d.message = "block '" + b.id + "' (" + b.type + "): " + error;
            d.time = ctx.t;
            ctx.diag->fail(d);
        }
        return false;
    }
    if (!error.empty() || !c.enabled || !hasInput(ctx, b.nid, 0)) {
        return false;
    }
    SigView u = getInputSig(ctx, b.nid, 0);
    const int w = u.width > 0 ? u.width : 1;
    bool failed = false;
    for (int i = 0; i < w; ++i) {
        if (sigAt(u, i, 0.0) == 0.0) {
            failed = true;
            break;
        }
    }
    if (!failed || ctx.diag == nullptr) {
        return false;
    }
    SimDiagnostic d;
    d.code = "assertionFailed";
    d.blockId = b.id;
    d.time = ctx.t;
    d.message = "block '" + b.id + "' (Assertion): assertion failed at t = " + timeText(ctx.t);
    if (c.stop) {
        ctx.diag->fail(d);
        ctx.stopRequested = true;
    } else {
        ctx.diag->warn(d);
    }
    return false;
}
//=============================================================================
namespace {
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
assertionTemplate(Nelson::NFlow::CodegenLang L)
{
    using namespace Nelson::NFlow;
    BlockCodegenTemplate t;
    t.emitState = [L](const BlockCodegenStateArgs& a) {
        // Shared with the Stop block: one declaration however many blocks raise
        // it. Declared for every Assertion (the generated main() reads the stop
        // flag whenever the model holds one).
        const char* flags[] = { "nflow_assertion_failed", "nflow_stop_requested" };
        for (const char* flag : flags) {
            if (!a.once(flag)) {
                continue;
            }
            if (L.rust) {
                a.declState(std::string("    pub ") + flag + ": f64,");
                a.addInit(std::string("    s.") + flag + " = 0.0;");
            } else {
                a.declState(std::string("double ") + flag + ";");
                a.addInit(std::string("  s->") + flag + " = 0.0;");
            }
        }
    };
    t.emitStep = [L](const BlockCodegenArgs& a) {
        nflow::BlockDescriptor bd(*a.block, *a.variables);
        std::string error;
        const AssertionConfig c = readAssertionConfig(bd, error);
        if (!error.empty()) {
            std::string text = "block '" + a.id + "': " + error;
            std::string escaped;
            for (char ch : text) {
                if (ch == '"' || ch == '\\') {
                    escaped += '\\';
                }
                escaped += ch;
            }
            a.line(L.rust ? "compile_error!(\"" + escaped + "\");" : "#error \"" + escaped + "\"");
            return;
        }
        a.line("out_" + a.id + " = " + a.in[0] + ";");
        if (!c.enabled) {
            return;
        }
        std::string raise = L.sref("nflow_assertion_failed") + " = 1.0;";
        if (c.stop) {
            raise += " " + L.sref("nflow_stop_requested") + " = 1.0;";
        }
        a.line(L.rust ? "if " + a.in[0] + " == 0.0 { " + raise + " }"
                      : "if (" + a.in[0] + " == 0.0) { " + raise + " }");
    };
    return t;
}
//=============================================================================
} // namespace
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenCAssertion()
{
    return assertionTemplate({ false });
}
//=============================================================================
Nelson::NFlow::BlockCodegenTemplate
Nelson::NFlow::getCodeGenRustAssertion()
{
    return assertionTemplate({ true });
}
//=============================================================================
