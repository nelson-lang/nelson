//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Data Store Memory / Read / Write: a named memory shared between blocks of a
// model without a wire. A DataStoreMemory declares it with its initial value
// (InitialValue: a scalar or a vector, which sets the width of the store); a
// DataStoreWrite replaces it with its input; a DataStoreRead outputs it.
//
// Scope: a memory is visible in its level and in the levels below it; a read
// or a write uses the nearest memory of its name up its hierarchy. The
// structural pass of the engine (resolveDiagramStructure) resolves it before
// the run: it reports two memories of one name at one level and a read or a
// write without a memory, and gives each block the hidden parameters __dsKey
// (the identity of its memory), __dsInit (its initial value as a list) and
// __dsField (the base name of its generated state field). Without them (a
// block run outside the engine) the name and InitialValue are used.
//
// Every write of a store runs before every read of it within a level (the
// schedules add the ordering edges), so a read answers with the value written
// in the same step. The store is a per-thread map, re-seeded at each run by
// the INIT of its memory.
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "NFlowCodegenHelpers.hpp"
#include "NFlowCodegenLang.hpp"
#include <algorithm>
#include <cctype>
#include <string>
#include <unordered_map>
#include <vector>
#include "routing_blocks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    // Per-thread store. A sim run is synchronous on one thread, so this persists
    // across that run's steps; concurrent runs on other threads get their own
    // map. Each entry is (re)seeded by the INIT of its memory.
    static std::unordered_map<std::string, std::vector<double>>&
    dataStoreMap()
    {
        static thread_local std::unordered_map<std::string, std::vector<double>> store;
        return store;
    }
    //=============================================================================
    // The key of the store a block uses: __dsKey when the structural pass
    // resolved it, else its DataStoreName.
    static std::string
    dataStoreKey(const nlohmann::json& params)
    {
        if (params.is_object()) {
            auto it = params.find("__dsKey");
            if (it != params.end() && it->is_string()) {
                return it->get<std::string>();
            }
            it = params.find("DataStoreName");
            if (it != params.end() && it->is_string()) {
                return it->get<std::string>();
            }
        }
        return "A";
    }
    //=============================================================================
    // The initial value of the memory a block uses: __dsInit when the
    // structural pass resolved it, else the block's own InitialValue (scalar).
    static std::vector<double>
    dataStoreInitial(const Block& b, const SimCtx& ctx)
    {
        const nlohmann::json& params = asJson(b.params);
        if (params.is_object()) {
            auto it = params.find("__dsInit");
            if (it != params.end() && it->is_array() && !it->empty()) {
                std::vector<double> values;
                for (const auto& v : *it) {
                    values.push_back(v.is_number() ? v.get<double>() : 0.0);
                }
                return values;
            }
        }
        nflow::BlockDescriptor bd(b, ctx.variables);
        std::vector<double> list = bd.paramList("InitialValue");
        if (list.empty()) {
            list.push_back(bd.paramDouble("InitialValue", 0.0));
        }
        return list;
    }
    //=============================================================================
    // Width of the store a block uses (1 when unresolved).
    static int
    dataStoreWidth(const Block& b)
    {
        const nlohmann::json& params = asJson(b.params);
        if (params.is_object()) {
            auto it = params.find("__dsInit");
            if (it != params.end() && it->is_array() && !it->empty()) {
                return static_cast<int>(it->size());
            }
        }
        return 1;
    }
    //=============================================================================
    bool
    resolveDataStoreReadDims(const Block& b, const ValMap&, const std::vector<PortSig>&,
        std::vector<PortSig>& outSigs, std::string&)
    {
        outSigs[0].setVector(dataStoreWidth(b));
        outSigs[0].type = SigType::Double;
        return true;
    }
    //=============================================================================
    bool
    handleDataStoreMemory(SimCtx& ctx, const Block& b, Phase phase)
    {
        if (phase != Phase::INIT) {
            return false;
        }
        dataStoreMap()[dataStoreKey(asJson(b.params))] = dataStoreInitial(b, ctx);
        return false;
    }
    //=============================================================================
    bool
    handleDataStoreWrite(SimCtx& ctx, const Block& b, Phase phase)
    {
        const std::string key = dataStoreKey(asJson(b.params));
        if (phase == Phase::INIT) {
            // A store the structural pass did not resolve (a block run outside
            // the engine) starts from its defined value.
            dataStoreMap().emplace(key, dataStoreInitial(b, ctx));
            // The input replaces the whole store: same width.
            const int w = dataStoreWidth(b);
            if (hasInput(ctx, b.nid, 0) && ctx.diag != nullptr) {
                const SigView u = getInputSig(ctx, b.nid, 0);
                if (u.width > 0 && u.width != w) {
                    SimDiagnostic d;
                    d.code = "dataStoreWidth";
                    d.blockId = b.id;
                    d.time = ctx.t;
                    d.message = "block '" + b.id + "' (DataStoreWrite): the input has "
                        + std::to_string(u.width) + " element(s); the data store '"
                        + nflow::BlockDescriptor(b, ctx.variables).paramStr("DataStoreName", "A")
                        + "' has " + std::to_string(w);
                    ctx.diag->fail(d);
                }
            }
            return false;
        }
        // The write lands in the topologically ordered phase, not at the end
        // of the step: a read placed after it then sees the value written this
        // step, which is what an execution order means.
        if (phase != Phase::ALGEBRAIC) {
            return false;
        }
        if (!hasInput(ctx, b.nid, 0)) {
            return false;
        }
        std::vector<double>& value = dataStoreMap()[key];
        const SigView u = getInputSig(ctx, b.nid, 0);
        const int w = std::max(1, u.width);
        value.resize(w);
        for (int i = 0; i < w; ++i) {
            value[i] = sigAt(u, i);
        }
        return false;
    }
    //=============================================================================
    bool
    handleDataStoreRead(SimCtx& ctx, const Block& b, Phase phase)
    {
        if (phase != Phase::ALGEBRAIC) {
            return false;
        }
        const auto& store = dataStoreMap();
        auto it = store.find(dataStoreKey(asJson(b.params)));
        const int w = std::max(1, outputWidth(ctx, b.nid, 0));
        if (w == 1) {
            setOutput(ctx, b.nid, (it != store.end() && !it->second.empty()) ? it->second[0] : 0.0);
            return false;
        }
        double* y = outputSlice(ctx, b.nid, 0);
        for (int i = 0; i < w; ++i) {
            y[i] = (it != store.end() && i < (int)it->second.size()) ? it->second[i] : 0.0;
        }
        return false;
    }
    //=============================================================================
    // Generated code: the store is ONE shared ModelState field per memory,
    // __dsField (ds_<name> for a memory of the model level). A vector store has
    // been split per element by NFlowVectorExpand (__dsField <field>__e<k>,
    // __dsInit a scalar). The field is declared once (seeded 0.0); the memory
    // appends its initial value after the seed, so it wins whatever the block
    // order. Every write of a store is emitted before every read of it.
    //=============================================================================
    static std::string
    dataStoreFieldOf(const nlohmann::json& block, const nflow::VarMap& vars)
    {
        const nlohmann::json params = nflow::jval(block, nflow::kParams);
        if (params.is_object() && params.contains("__dsField") && params["__dsField"].is_string()) {
            return params["__dsField"].get<std::string>();
        }
        nflow::BlockDescriptor bd(block, vars);
        const std::string name = bd.paramStr("DataStoreName", "A");
        std::string field = "ds_";
        for (char c : name) {
            field += (std::isalnum(static_cast<unsigned char>(c)) != 0) ? c : '_';
        }
        return field;
    }
    //=============================================================================
    static void
    ensureDataStoreField(const BlockCodegenStateArgs& a, CodegenLang L)
    {
        const std::string field = dataStoreFieldOf(*a.block, *a.variables);
        if (!a.once("dsdecl:" + field)) {
            return;
        }
        if (L.rust) {
            a.declState("    pub " + field + ": f64,");
            a.addInit("    s." + field + " = 0.0;");
        } else {
            a.declState("double " + field + ";");
            a.addInit("  s->" + field + " = 0.0;");
        }
    }
    //=============================================================================
    static BlockCodegenTemplate
    makeDataStoreMemoryCodegen(CodegenLang L)
    {
        BlockCodegenTemplate t;
        t.emitState = [L](const BlockCodegenStateArgs& a) {
            ensureDataStoreField(a, L);
            const std::string field = dataStoreFieldOf(*a.block, *a.variables);
            const nlohmann::json params = nflow::jval(*a.block, nflow::kParams);
            double initial = 0.0;
            if (params.is_object() && params.contains("__dsInit")) {
                const nlohmann::json& v = params["__dsInit"];
                if (v.is_number()) {
                    initial = v.get<double>();
                } else if (v.is_array() && !v.empty() && v[0].is_number()) {
                    initial = v[0].get<double>();
                }
            } else {
                nflow::BlockDescriptor bd(*a.block, *a.variables);
                initial = bd.paramDouble("InitialValue", 0.0);
            }
            const std::string init = a.fmt(initial);
            if (L.rust) {
                a.addInit("    s." + field + " = " + init + ";");
            } else {
                a.addInit("  s->" + field + " = " + init + ";");
            }
        };
        t.emitStep = [L](const BlockCodegenArgs& a) {
            a.line("out_" + a.id + " = " + L.sref(dataStoreFieldOf(*a.block, *a.variables)) + ";");
        };
        return t;
    }
    //=============================================================================
    static BlockCodegenTemplate
    makeDataStoreWriteCodegen(CodegenLang L)
    {
        BlockCodegenTemplate t;
        t.emitState = [L](const BlockCodegenStateArgs& a) { ensureDataStoreField(a, L); };
        t.emitStep = [L](const BlockCodegenArgs& a) {
            a.line("out_" + a.id + " = " + a.in[0] + ";");
            a.line(L.sref(dataStoreFieldOf(*a.block, *a.variables)) + " = out_" + a.id + ";");
        };
        return t;
    }
    //=============================================================================
    static BlockCodegenTemplate
    makeDataStoreReadCodegen(CodegenLang L)
    {
        BlockCodegenTemplate t;
        t.emitState = [L](const BlockCodegenStateArgs& a) { ensureDataStoreField(a, L); };
        t.emitStep = [L](const BlockCodegenArgs& a) {
            a.line("out_" + a.id + " = " + L.sref(dataStoreFieldOf(*a.block, *a.variables)) + ";");
        };
        return t;
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenCDataStoreMemory()
    {
        return makeDataStoreMemoryCodegen({ false });
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenRustDataStoreMemory()
    {
        return makeDataStoreMemoryCodegen({ true });
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenCDataStoreWrite()
    {
        return makeDataStoreWriteCodegen({ false });
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenRustDataStoreWrite()
    {
        return makeDataStoreWriteCodegen({ true });
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenCDataStoreRead()
    {
        return makeDataStoreReadCodegen({ false });
    }
    //=============================================================================
    BlockCodegenTemplate
    getCodeGenRustDataStoreRead()
    {
        return makeDataStoreReadCodegen({ true });
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
