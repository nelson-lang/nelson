//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "FmuComponent.hpp"
#include "AssetPath.hpp"
#include "SimEngineStrings.hpp"
#include <algorithm>
#include <cctype>
#include <cmath>
#include <filesystem>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // FMU (FMI 3.0 Co-Simulation) block.
    //
    //   INIT   : resolve the FMU path (relative paths are taken against the
    //            diagram baseDir), build the component through the registered
    //            factory, initialize it, and store it in BlockState::external.
    //            The FMU is left in initialization mode (coordinated init).
    //   OUTPUT : copy the FMU's current Float64 outputs to the block output ports
    //            (in initialization mode the wired inputs are set first, so the
    //            engine's initialization passes settle connected FMUs).
    //   UPDATE : set the wired inputs and advance the FMU by one communication
    //            step (dt, or the block's slower SampleTime).
    //=============================================================================
    static std::string
    fmuPathParam(const Block& b)
    {
        for (const char* key : { "path", "fmu", "file" }) {
            if (asJson(b.params).contains(key) && asJson(b.params)[key].is_string()) {
                std::string p = asJson(b.params)[key].get<std::string>();
                if (!p.empty()) {
                    return p;
                }
            }
        }
        return std::string {};
    }
    //=============================================================================
    static SigType
    exactSigType(int kind)
    {
        return kind == 2 ? SigType::UInt64 : SigType::Int64;
    }
    //=============================================================================
    // Copy the wired input signals into the FMU inputs (flat element buffer over
    // every input port). Returns false after reporting a failure.
    static bool
    pushFmuInputs(SimCtx& ctx, const Block& b, IFmuComponent* comp)
    {
        const int nElem = comp->totalInputElements();
        if (nElem <= 0) {
            return true;
        }
        std::vector<double> inVals(static_cast<size_t>(nElem), 0.0);
        int at = 0;
        for (int p = 0; p < comp->numInputs(); ++p) {
            const int cw = comp->inputPortWidth(p);
            if (p < b.inputs) {
                SigView u = getInputSig(ctx, b.nid, p);
                const int w = std::min(cw, std::max(1, u.width));
                for (int k = 0; k < w && at + k < nElem; ++k) {
                    inVals[at + k] = sigAt(u, k);
                }
            }
            at += cw;
        }
        SimDiagnostic diag;
        bool ok = comp->setInputs(inVals.data(), nElem, diag);
        // Int64 / UInt64 ports again, exactly, from the 64-bit lane; text
        // ports (String / Binary variables) from the string signal.
        for (int p = 0; ok && p < comp->numInputs() && p < b.inputs; ++p) {
            const int kind = comp->inputPortExactKind(p);
            if (kind == 0) {
                continue;
            }
            SigView u = getInputSig(ctx, b.nid, p);
            const int cw = comp->inputPortWidth(p);
            if (kind == 3) {
                std::vector<std::string> texts(static_cast<size_t>(cw));
                if (u.width > 0 && !sigTypeIsString(u.type)) {
                    diag.code = "fmu_input_type";
                    diag.message = "FMU input " + std::to_string(p + 1)
                        + " is a text variable: it needs a string signal, not "
                        + sigTypeName(u.type);
                    ok = false;
                    break;
                }
                const int w = std::min(cw, u.width);
                for (int k = 0; k < w; ++k) {
                    texts[k] = stringOf(sigAt(u, k));
                }
                ok = comp->setInputString(p, texts, diag);
                continue;
            }
            std::vector<long long> iv(static_cast<size_t>(cw), 0);
            const int w = std::min(cw, std::max(1, u.width));
            for (int k = 0; k < w; ++k) {
                iv[k] = sigAtI64(u, k, exactSigType(kind));
            }
            ok = comp->setInputI64(p, iv.data(), cw, diag);
        }
        if (!ok) {
            diag.blockId = b.id;
            diag.time = ctx.t;
            if (ctx.diag) {
                ctx.diag->fail(diag);
            }
            return false;
        }
        return true;
    }
    //=============================================================================
    // Calculated-parameter links: params.parameterSources lists
    // { "parameter": p, "block": id, "variable": v } entries; each sets this
    // FMU's parameter p to variable v of the FMU block id (same model level)
    // while both are in initialization mode. Returns false after reporting.
    static bool
    pullParameterSources(SimCtx& ctx, const Block& b, IFmuComponent* comp)
    {
        if (!asJson(b.params).contains("parameterSources")) {
            return true;
        }
        const auto& srcs = asJson(b.params)["parameterSources"];
        auto fail = [&](SimDiagnostic& d) {
            d.blockId = b.id;
            d.time = ctx.t;
            d.fatal = true;
            if (ctx.diag) {
                ctx.diag->fail(d);
            }
            return false;
        };
        auto one = [&](const nlohmann::json& e) -> bool {
            if (!e.is_object() || !e.contains("parameter") || !e.contains("block")
                || !e.contains("variable") || !e["parameter"].is_string()
                || !e["block"].is_string() || !e["variable"].is_string()) {
                return true;
            }
            const std::string srcId = e["block"].get<std::string>();
            IFmuComponent* src = nullptr;
            for (const Block& ob : ctx.blocks) {
                if (ob.id == srcId && ob.nid >= 0 && ob.nid < (int)ctx.blockState.size()) {
                    src = dynamic_cast<IFmuComponent*>(ctx.blockState[ob.nid].external.get());
                    break;
                }
            }
            SimDiagnostic d;
            if (src == nullptr) {
                d.code = "fmu_parameter_source";
                d.message = "parameter source block '" + srcId + "' is not a loaded FMU block";
                return fail(d);
            }
            double v = 0.0;
            if (!src->getVariableByName(e["variable"].get<std::string>(), v, d)
                || !comp->setParameterByName(e["parameter"].get<std::string>(), v, d)) {
                return fail(d);
            }
            return true;
        };
        if (srcs.is_array()) {
            for (const auto& e : srcs) {
                if (!one(e)) {
                    return false;
                }
            }
            return true;
        }
        return one(srcs); // a single entry (host JSON encoders collapse 1-element arrays)
    }
    //=============================================================================
    bool
    handleFmu(SimCtx& ctx, const Block& b, Phase phase)
    {
        BlockState& st = getState(ctx, b.nid);

        if (phase == Phase::INIT) {
            std::string path = fmuPathParam(b);
            if (path.empty()) {
                if (ctx.diag) {
                    SimDiagnostic d;
                    d.code = "fmu_no_path";
                    d.blockId = b.id;
                    d.message = "FMU block has no 'path' parameter.";
                    d.time = ctx.t;
                    ctx.diag->fail(d);
                }
                return false;
            }
            const std::filesystem::path fmuPath = resolveAssetPath(ctx, path);

            SimDiagnostic diag;
            std::unique_ptr<IFmuComponent> comp = makeFmuComponent(fmuPath.u8string(), diag);
            if (!comp) {
                diag.blockId = b.id;
                diag.time = ctx.t;
                if (ctx.diag) {
                    ctx.diag->fail(diag);
                }
                return false;
            }
            // Map FMU ports to the block's declared input/output variable names.
            // Empty lists keep the full enumeration in modelDescription order.
            {
                std::vector<std::string> inNames, outNames;
                if (asJson(b.params).contains("inputNames")
                    && asJson(b.params)["inputNames"].is_array()) {
                    for (const auto& e : asJson(b.params)["inputNames"]) {
                        if (e.is_string()) {
                            inNames.push_back(e.get<std::string>());
                        }
                    }
                }
                if (asJson(b.params).contains("outputNames")
                    && asJson(b.params)["outputNames"].is_array()) {
                    for (const auto& e : asJson(b.params)["outputNames"]) {
                        if (e.is_string()) {
                            outNames.push_back(e.get<std::string>());
                        }
                    }
                }
                if (!comp->configurePorts(inNames, outNames, diag)) {
                    diag.blockId = b.id;
                    diag.time = ctx.t;
                    if (ctx.diag) {
                        ctx.diag->fail(diag);
                    }
                    return false;
                }
            }
            // params.parameterValues maps FMU parameter name -> value.
            std::vector<std::string> paramNames;
            std::vector<double> paramValues;
            if (asJson(b.params).contains("parameterValues")
                && asJson(b.params)["parameterValues"].is_object()) {
                for (const auto& item : asJson(b.params)["parameterValues"].items()) {
                    if (item.value().is_number()) {
                        paramNames.push_back(item.key());
                        paramValues.push_back(item.value().get<double>());
                    }
                }
            }
            comp->setSolverTolerance(ctx.relTol);
            // params.interfaceType = "scheduledExecution" drives the FMU's
            // model partitions through its clocks (FMI 3.0) instead of doStep.
            if (asJson(b.params).contains("interfaceType")
                && asJson(b.params)["interfaceType"].is_string()) {
                std::string it = asJson(b.params)["interfaceType"].get<std::string>();
                std::transform(it.begin(), it.end(), it.begin(),
                    [](unsigned char ch) { return (char)std::tolower(ch); });
                comp->setScheduledExecution(it == "scheduledexecution");
            }
            // Coordinated initialization: the FMU stays in initialization mode
            // until the engine has settled the connected initial values.
            comp->setDeferredInitialization(true);
            if (!comp->initialize(ctx.tStart, ctx.tEnd, paramNames, paramValues, diag)) {
                diag.blockId = b.id;
                diag.time = ctx.t;
                if (ctx.diag) {
                    ctx.diag->fail(diag);
                }
                return false;
            }
            st.external = std::move(comp);
            return false;
        }

        IFmuComponent* comp = dynamic_cast<IFmuComponent*>(st.external.get());
        if (comp == nullptr) {
            // Not loaded (INIT failed): emit zeros so the graph stays well-defined.
            for (int p = 0; p < b.outputs; ++p) {
                setOutput(ctx, b.nid, 0.0, p);
            }
            return false;
        }

        if (phase == Phase::OUTPUT) {
            // In initialization mode the outputs depend on the current inputs:
            // pass the wired values first so connected FMUs start consistent.
            if (comp->inInitialization()
                && (!pullParameterSources(ctx, b, comp) || !pushFmuInputs(ctx, b, comp))) {
                return false;
            }
            // Flat element buffer spanning every output port (array ports occupy
            // outputPortWidth() slots); scatter each port's slice into its signal.
            const int nElem = comp->totalOutputElements();
            std::vector<double> out(nElem > 0 ? nElem : 1, 0.0);
            SimDiagnostic diag;
            if (!comp->getOutputs(out.data(), nElem, diag)) {
                diag.blockId = b.id;
                diag.time = ctx.t;
                if (ctx.diag) {
                    ctx.diag->fail(diag);
                }
                return false;
            }
            int at = 0;
            for (int p = 0; p < comp->numOutputs(); ++p) {
                const int cw = comp->outputPortWidth(p);
                if (p < b.outputs) {
                    const int w = std::min(cw, outputWidth(ctx, b.nid, p));
                    double* y = outputSlice(ctx, b.nid, p);
                    for (int k = 0; k < w; ++k) {
                        y[k] = (at + k < nElem) ? out[at + k] : 0.0;
                    }
                    // An Int64 / UInt64 port typed as such in the model reads
                    // the exact value into the 64-bit lane (the double lane
                    // keeps its projection).
                    const int kind = comp->outputPortExactKind(p);
                    const PortSig* ps = portSigOf(ctx, b.nid, p);
                    if (kind == 3) {
                        // Text output: interned into the string signal.
                        if (ps == nullptr || !sigTypeIsString(ps->type)) {
                            diag.code = "fmu_output_type";
                            diag.message = "FMU output " + std::to_string(p + 1)
                                + " is a text variable: declare it 'string' in outputDataTypes";
                            diag.blockId = b.id;
                            diag.time = ctx.t;
                            if (ctx.diag) {
                                ctx.diag->fail(diag);
                            }
                            return false;
                        }
                        std::vector<std::string> texts;
                        if (!comp->getOutputString(p, texts, diag)) {
                            diag.blockId = b.id;
                            diag.time = ctx.t;
                            if (ctx.diag) {
                                ctx.diag->fail(diag);
                            }
                            return false;
                        }
                        for (int k = 0; k < w; ++k) {
                            y[k] = internString(k < (int)texts.size() ? texts[k] : std::string());
                        }
                        at += cw;
                        continue;
                    }
                    long long* yi = outputSliceI64(ctx, b.nid, p);
                    if (kind != 0 && yi != nullptr && ps != nullptr && portUsesI64(*ps)) {
                        std::vector<long long> iv(static_cast<size_t>(std::max(1, cw)), 0);
                        if (!comp->getOutputI64(p, iv.data(), cw, diag)) {
                            diag.blockId = b.id;
                            diag.time = ctx.t;
                            if (ctx.diag) {
                                ctx.diag->fail(diag);
                            }
                            return false;
                        }
                        for (int k = 0; k < w; ++k) {
                            yi[k] = iv[k];
                            y[k] = i64ToDouble(iv[k], ps->type);
                        }
                    }
                }
                at += cw;
            }
            return false;
        }

        if (phase == Phase::UPDATE) {
            SimDiagnostic diag;
            if (!pushFmuInputs(ctx, b, comp)) {
                return false;
            }
            // The update at the stop time (variable-step solvers run one there)
            // would step the FMU past the stop time it was initialized with, which
            // an FMU may refuse; no later output reads it, so it is skipped.
            if (ctx.tEnd > ctx.tStart
                && ctx.t >= ctx.tEnd - 1e-9 * std::max(1.0, std::fabs(ctx.tEnd))) {
                return false;
            }
            // Communication step: the block's own 'SampleTime' when it is slower
            // than the base step (the engine then runs this update once per
            // sample hit), else the base step. The last step ends at the stop time.
            double h = ctx.dt;
            if (asJson(b.params).contains("SampleTime")
                && asJson(b.params)["SampleTime"].is_number()) {
                const double ts = asJson(b.params)["SampleTime"].get<double>();
                if (ts > ctx.dt * (1.0 + 1e-9)) {
                    h = ts;
                }
            }
            if (ctx.tEnd > ctx.tStart && ctx.t + h > ctx.tEnd) {
                h = ctx.tEnd - ctx.t;
            }
            if (!comp->doStep(ctx.t, h, diag)) {
                diag.blockId = b.id;
                diag.time = ctx.t;
                if (ctx.diag) {
                    ctx.diag->fail(diag);
                }
            } else if (diag.requestStop) {
                // The FMU asked to terminate: end the run cleanly after this step.
                ctx.stopRequested = true;
            }
            return false;
        }

        return false;
    }
    //=============================================================================
    void
    registerFmuBlock(BlockRegistry& reg)
    {
        BlockMetadata meta;
        meta.acceptsVectorInputs = true;
        // Int64 / UInt64 inputs reach the FMU exactly (setInputI64); string
        // signals feed String / Binary inputs (setInputString).
        meta.supportsExact64 = true;
        meta.supportsString = true;
        // Output-port widths come from the block's "outputWidths" param (an array
        // of element counts, written by the FMU inspection step from each output
        // variable's FMI3 array size). Absent -> scalar ports (width 1).
        meta.resolveDims = [](const Block& b, const ValMap&, const std::vector<PortSig>&,
                               std::vector<PortSig>& outSigs, std::string&) {
            auto setW = [&](int p, int w) {
                if (p >= 0 && p < (int)outSigs.size()) {
                    outSigs[p].setVector(std::max(1, w));
                }
            };
            // "outputDataTypes": per output port, "int64" / "uint64" carry the
            // FMU's Int64 / UInt64 values exactly (64-bit lane), "string" a
            // String / Binary variable as a string signal; anything else keeps
            // the double-backed port.
            if (asJson(b.params).contains("outputDataTypes")) {
                const auto& ts = asJson(b.params)["outputDataTypes"];
                auto setT = [&](int p, const nlohmann::json& t) {
                    if (p < 0 || p >= (int)outSigs.size() || !t.is_string()) {
                        return;
                    }
                    std::string n = t.get<std::string>();
                    std::transform(n.begin(), n.end(), n.begin(),
                        [](unsigned char ch) { return (char)std::tolower(ch); });
                    if (n == "int64") {
                        outSigs[p].type = SigType::Int64;
                    } else if (n == "uint64") {
                        outSigs[p].type = SigType::UInt64;
                    } else if (n == "string") {
                        outSigs[p].type = SigType::String;
                    }
                };
                if (ts.is_array()) {
                    for (int p = 0; p < (int)ts.size(); ++p) {
                        setT(p, ts[p]);
                    }
                } else {
                    setT(0, ts);
                }
            }
            if (asJson(b.params).contains("outputWidths")) {
                const auto& ws = asJson(b.params)["outputWidths"];
                if (ws.is_array()) {
                    for (int p = 0; p < (int)ws.size(); ++p) {
                        if (ws[p].is_number()) {
                            setW(p, ws[p].get<int>());
                        }
                    }
                } else if (ws.is_number()) {
                    // A single-output-array FMU: one width value (host JSON
                    // encoders often collapse a 1-element array to a scalar).
                    setW(0, ws.get<int>());
                }
            }
            return true;
        };
        reg.registerHandler(nflow::kFmu, handleFmu, { Phase::INIT, Phase::OUTPUT, Phase::UPDATE },
            "builtin.fmu", meta);
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
