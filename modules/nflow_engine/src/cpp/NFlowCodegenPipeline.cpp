//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimEngineStructural.hpp"
#include "NFlowCodegenPipeline.hpp"
#include "NFlowBusSignalNames.hpp"
#include "BlockRegistry.hpp"
#include "DashboardTypes.hpp"
#include "FieldNames.hpp"
#include "NFlowCodegenFlatten.hpp"
#include "NFlowCodegenHelpers.hpp"
#include "SimEngine.hpp"
#include "NFlowSolverNames.hpp"
#include "NFlowBlockCatalog.hpp"
#include "NFlowStandardSpelling.hpp"
#include "NFlowParamShape.hpp"
#include "NFlowMask.hpp"
#include "DashboardBindingManager.hpp"
#include "ExprEngine.hpp"
#include <cmath>
#include <functional>
#include <cstdio>
#include <set>
#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif
#ifndef M_E
#define M_E 2.71828182845904523536
#endif
//=============================================================================
namespace nflow {
//=============================================================================
namespace {
    //=============================================================================
    CodegenDiagnostic
    makeError(const std::string& gate)
    {
        CodegenDiagnostic d;
        d.severity = CodegenDiagnostic::Severity::Error;
        d.gate = gate;
        return d;
    }
    //=============================================================================
    // A Memory with InheritSampleTime 'on' takes the sample time of the block
    // driving its input, as in the simulation (handleMemory): the positive
    // SampleTime of that block, on the same level of the diagram. The value is
    // written as the hidden parameter __nfInheritedSampleTime before the levels
    // are flattened, so the emitter reads the same period the simulator uses.
    void
    annotateInheritedSampleTimes(json& level, const VarMap& vars)
    {
        if (!level.is_object() || !level.contains("blocks") || !level["blocks"].is_array()) {
            return;
        }
        json& blocks = level["blocks"];
        for (auto& b : blocks) {
            if (!b.is_object() || !b.contains("params") || !b["params"].is_object()) {
                continue;
            }
            json& params = b["params"];
            if (params.contains("subsystem")) {
                annotateInheritedSampleTimes(params["subsystem"], vars);
            }
            if (b.value("type", std::string()) != "Memory"
                || !params.contains("InheritSampleTime")) {
                continue;
            }
            const json& inherit = params["InheritSampleTime"];
            const bool on = (inherit.is_boolean() && inherit.get<bool>())
                || (inherit.is_number() && inherit.get<double>() == 1.0)
                || (inherit.is_string()
                    && (inherit.get<std::string>() == "on"
                        || inherit.get<std::string>() == "true"));
            if (!on || !level.contains("connections") || !level["connections"].is_array()) {
                continue;
            }
            const std::string id = b.value("id", std::string());
            std::string driver;
            for (const auto& c : level["connections"]) {
                if (c.is_object() && c.value("to", std::string()) == id
                    && c.value("toIndex", 0) == 0) {
                    driver = c.value("from", std::string());
                    break;
                }
            }
            for (const auto& src : blocks) {
                if (driver.empty() || src.value("id", std::string()) != driver
                    || !src.contains("params") || !src["params"].is_object()
                    || !src["params"].contains("SampleTime")) {
                    continue;
                }
                const double ts = resolveNumeric(src["params"]["SampleTime"], vars);
                if (ts > 0.0) {
                    params["__nfInheritedSampleTime"] = ts;
                }
                break;
            }
        }
    }
    //=============================================================================
    // Block parameters over the variables the simulator gives them. The
    // generators read a parameter after the subsystems are flattened, against
    // the scalar model variables only: an array variable ("N", "2 * N",
    // "N(2)"), a vector text ("[1 2 3]") or a mask parameter mixed with a
    // model variable read as 0 there while the simulation read its value. So
    // each expression parameter of each level is evaluated here on the scope
    // the simulator uses for that level (the model variables, arrays element by
    // element, then the mask parameters of every enclosing subsystem or model
    // reference), and written as the numbers it denotes when the generators
    // would not read it the same way: a number, a list (a vector) or rows (a
    // matrix), the notations the vector expansion slices per element. A text
    // that resolves the same on the scalar model variables is kept, so a
    // dashboard-tuned variable stays tunable. A text that resolves to nothing
    // is an error naming the block and the parameter, as before a simulation.
    using ScopeVars = std::unordered_map<std::string, double>;
    //=============================================================================
    json
    arrayParameterValue(const Nelson::NFlow::ExprArray& a)
    {
        if (a.data.size() == 1) {
            return a.data[0];
        }
        json out = json::array();
        if (a.rows == 1 || a.cols == 1) {
            for (double v : a.data) {
                out.push_back(v);
            }
            return out;
        }
        for (size_t r = 0; r < a.rows; ++r) {
            json row = json::array();
            for (size_t c = 0; c < a.cols; ++c) {
                row.push_back(a.data[r + c * a.rows]);
            }
            out.push_back(std::move(row));
        }
        return out;
    }
    //=============================================================================
    bool
    sameArray(const Nelson::NFlow::ExprArray& a, const Nelson::NFlow::ExprArray& b)
    {
        return a.rows == b.rows && a.cols == b.cols && a.data == b.data;
    }
    //=============================================================================
    // The value to write for an expression text, or null to keep the text.
    json
    resolvedParameterText(
        const std::string& text, const ScopeVars& scope, const ScopeVars& generatorScope)
    {
        Nelson::NFlow::ExprArray a;
        try {
            a = Nelson::NFlow::evalExpressionArray(text, scope);
        } catch (const std::exception&) {
            return json(); // a scalar notation the generators read themselves
        }
        if (a.data.size() != 1) {
            return arrayParameterValue(a);
        }
        try {
            if (sameArray(a, Nelson::NFlow::evalExpressionArray(text, generatorScope))) {
                return json();
            }
        } catch (const std::exception&) {
        }
        return a.data[0];
    }
    //=============================================================================
    std::string
    unresolvedParameterMessage(const std::string& id, const std::string& type,
        const std::string& name, const std::string& text)
    {
        return "parameter '" + name + "' of block '" + id + "' (" + type + ") is '" + text
            + "', which is neither a number nor an expression over the variables of this model; "
              "generated code would read it as its default and differ from the simulation.";
    }
    //=============================================================================
    bool
    resolveLevelParameters(json& level, const ScopeVars& scope, const ScopeVars& generatorScope,
        const std::string& path, CodegenDiagnostic& error)
    {
        if (!level.is_object() || !level.contains("blocks") || !level["blocks"].is_array()) {
            return true;
        }
        for (json& block : level["blocks"]) {
            if (!block.is_object() || !block.contains("params") || !block["params"].is_object()) {
                continue;
            }
            const std::string type = block.value("type", std::string());
            const std::string leaf = block.value("id", std::string());
            const std::string id = path.empty() ? leaf : path + "/" + leaf;
            json& params = block["params"];
            for (auto it = params.begin(); it != params.end(); ++it) {
                if (!Nelson::NFlow::isExpressionParam(type, it.key())) {
                    continue;
                }
                // Complex roots (0.3+0.4i): the block reads them itself.
                if (type == "DiscreteZeroPole" && (it.key() == "Zeros" || it.key() == "Poles")) {
                    continue;
                }
                json& value = it.value();
                auto resolveText = [&](json& v) -> bool {
                    const std::string text = v.get<std::string>();
                    if (Nelson::NFlow::isAutomaticParamText(text)) {
                        return true; // "automatic": blank or "[]"
                    }
                    if (!Nelson::NFlow::expressionResolves(text, scope)) {
                        error.gate = "parameter";
                        error.blockId = id;
                        error.blockType = type;
                        error.detail = it.key();
                        error.message = unresolvedParameterMessage(id, type, it.key(), text);
                        return false;
                    }
                    const json resolved = resolvedParameterText(text, scope, generatorScope);
                    if (!resolved.is_null()) {
                        v = resolved;
                    }
                    return true;
                };
                if (value.is_string()) {
                    if (!resolveText(value)) {
                        return false;
                    }
                } else if (value.is_array()) {
                    // A list of texts ("K", 2): each element as a number.
                    std::function<bool(json&)> visit = [&](json& v) -> bool {
                        if (v.is_array()) {
                            for (json& e : v) {
                                if (!visit(e)) {
                                    return false;
                                }
                            }
                            return true;
                        }
                        if (!v.is_string()) {
                            return true;
                        }
                        const json before = v;
                        if (!resolveText(v)) {
                            return false;
                        }
                        if (!v.is_number() && !v.is_string()) {
                            v = before; // an element stays one element
                        }
                        return true;
                    };
                    if (!visit(value)) {
                        return false;
                    }
                }
            }
            if (params.contains("subsystem") && params["subsystem"].is_object()) {
                ScopeVars inner = scope;
                for (const auto& [name, v] : nflow::maskValues(params)) {
                    inner[name] = v;
                }
                if (!resolveLevelParameters(
                        params["subsystem"], inner, generatorScope, id, error)) {
                    return false;
                }
            }
        }
        return true;
    }
    //=============================================================================
    bool
    resolveBlockParameters(json& diagram, CodegenDiagnostic& error)
    {
        // The simulator's scope of the model level (SimEngineTopology).
        ScopeVars scope;
        scope[nflow::kPi] = M_PI;
        scope[nflow::kE] = M_E;
        if (diagram.contains(nflow::kVariables) && diagram[nflow::kVariables].is_object()) {
            for (const auto& [name, value] : diagram[nflow::kVariables].items()) {
                Nelson::NFlow::flattenDashboardVariable(name, value, scope);
            }
        }
        // What the generators resolve a kept text on: the scalar variables.
        ScopeVars generatorScope;
        for (const auto& [name, value] : scope) {
            if (name.find('(') == std::string::npos) {
                generatorScope[name] = value;
            }
        }
        Nelson::NFlow::NFlowBlockCatalog::instance().ensureLoaded();
        return resolveLevelParameters(diagram, scope, generatorScope, std::string(), error);
    }
    //=============================================================================
} // namespace
//=============================================================================
CodegenPipelineResult
runCodegenPipeline(const CodegenPipelineRequest& request, const CodegenPipelineHooks& hooks)
{
    CodegenPipelineResult result;
    CodegenOptions opts = request.options;
    std::string diagramStr = request.diagramJson;

    // The dimension/type propagation and the generators need every block's
    // dims/type rules registered.
    Nelson::NFlow::ensureBuiltinsRegistered();

    auto fail = [&result](CodegenDiagnostic d) -> CodegenPipelineResult& {
        result.diagnostics.push_back(std::move(d));
        result.ok = false;
        return result;
    };

    // Workspace baking: failures are deliberately non-fatal (an unresolvable
    // variable leaves the diagram unbaked and the block emits its marker).
    if (hooks.resolveWorkspaceInputs) {
        std::string wsErr;
        (void)hooks.resolveWorkspaceInputs(diagramStr, wsErr);
    }

    // Early modelica reject: detected on the ORIGINAL diagram, before the FMU
    // expansion rewrites the block away.
    if (diagramStr.find("modelica") != std::string::npos) {
        try {
            json originalDiagram = json::parse(diagramStr);
            std::string badType;
            if (!firstNonGeneratableBlockId(originalDiagram, &badType).empty()
                && badType == "modelica") {
                CodegenDiagnostic d = makeError("modelica");
                d.blockType = "modelica";
                return fail(std::move(d));
            }
        } catch (const nlohmann::json::exception&) {
            // The parse stage below reports malformed model JSON.
        }
    }

    if (hooks.expandModelica) {
        std::string expandErr;
        std::string expanded = hooks.expandModelica(diagramStr, expandErr);
        if (!expandErr.empty()) {
            CodegenDiagnostic d = makeError("expandModelica");
            d.message = expandErr;
            return fail(std::move(d));
        }
        diagramStr = std::move(expanded);
    } else if (diagramStr.find("\"modelica\"") != std::string::npos) {
        CodegenDiagnostic d = makeError("hookMissing");
        d.detail = "modelica";
        return fail(std::move(d));
    }

    if (hooks.expandAcausal) {
        std::string expandErr;
        std::string expanded = hooks.expandAcausal(diagramStr, expandErr);
        if (!expandErr.empty()) {
            CodegenDiagnostic d = makeError("expandAcausal");
            d.message = expandErr;
            return fail(std::move(d));
        }
        diagramStr = std::move(expanded);
    } else if (diagramStr.find("physicalWires") != std::string::npos) {
        CodegenDiagnostic d = makeError("hookMissing");
        d.detail = "acausal";
        return fail(std::move(d));
    }

    // Opportunistic: without the hook, or after a failed reduction, the raw diagram
    // stays. A non-reducible island is then either generatable on its own (embedded
    // Newton) or rejected by the non-generatable gate.
    if (hooks.reduceLinearIslands && diagramStr.find("physicalIsland") != std::string::npos) {
        std::string reduceErr;
        std::string reduced = hooks.reduceLinearIslands(diagramStr, reduceErr);
        if (reduceErr.empty() && !reduced.empty()) {
            diagramStr = std::move(reduced);
        }
    }

    json diagram;
    try {
        diagram = json::parse(diagramStr);
    } catch (const nlohmann::json::exception&) {
        CodegenDiagnostic d = makeError("parse");
        d.message = "invalid .nflow model JSON";
        return fail(std::move(d));
    }

    // Variant subsystems and model references become plain subsystems; commented
    // blocks are removed or bypassed, as for a simulation.
    {
        const std::string structuralError = Nelson::NFlow::resolveDiagramStructure(diagram);
        if (!structuralError.empty()) {
            CodegenDiagnostic d = makeError("structure");
            d.message = structuralError;
            return fail(std::move(d));
        }
    }

    // One spelling only: a parameter name or value that is not the de facto
    // standard's is refused with the expected one, as before a simulation.
    {
        std::string spellingError;
        std::string spellingBlock;
        std::function<void(const json&)> visit = [&](const json& level) {
            if (!level.is_object() || !level.contains("blocks") || !level["blocks"].is_array()) {
                return;
            }
            for (const auto& block : level["blocks"]) {
                if (!spellingError.empty()) {
                    return;
                }
                if (!block.is_object()) {
                    continue;
                }
                const std::string type = block.value("type", std::string());
                const std::string id = block.value("id", std::string());
                const json params = block.value("params", json::object());
                const Nelson::NFlow::BlockCatalogEntry* entry
                    = Nelson::NFlow::NFlowBlockCatalog::instance().find(type);
                spellingError = nflow::standardSpellingError(
                    id, type, params, entry != nullptr ? entry->paramSpecs : json());
                if (!spellingError.empty()) {
                    spellingBlock = id;
                    return;
                }
                if (params.contains("subsystem")) {
                    visit(params["subsystem"]);
                }
            }
        };
        Nelson::NFlow::NFlowBlockCatalog::instance().ensureLoaded();
        visit(diagram);
        if (!spellingError.empty()) {
            CodegenDiagnostic d = makeError("parameter");
            d.message = spellingError;
            d.blockId = spellingBlock;
            return fail(std::move(d));
        }
    }

    // Every expression parameter resolved as the simulator resolves it, before
    // the levels are flattened (each level keeps its own scope until then).
    {
        CodegenDiagnostic parameterError = makeError("parameter");
        if (!resolveBlockParameters(diagram, parameterError)) {
            return fail(std::move(parameterError));
        }
    }

    // Generated code (and an exported FMU) always starts at t = 0.
    if (diagram.contains("startTime") && diagram["startTime"].is_number()
        && diagram["startTime"].get<double>() != 0.0) {
        CodegenDiagnostic d = makeError("startTime");
        d.detail = diagram["startTime"].dump();
        return fail(std::move(d));
    }

    Nelson::NFlow::inferBusSignalNames(diagram);

    if (request.useModelSampleTime && diagram.contains("sampleTime")
        && diagram["sampleTime"].is_number()) {
        const double dt = diagram["sampleTime"].get<double>();
        if (std::isfinite(dt) && dt > 0.0) {
            opts.sampleTime = dt;
        }
    }

    // The solver name goes through the single solver-name table: an unknown name is
    // an error, a substituted de facto standard name a 'solverSubstituted' warning,
    // and the generators below read the canonical NFlow name.
    if (diagram.contains("solver") && diagram["solver"].is_string()) {
        const std::string requested = diagram["solver"].get<std::string>();
        const Nelson::NFlow::SolverNameInfo info = Nelson::NFlow::resolveSolverName(requested);
        if (!info.known) {
            CodegenDiagnostic d = makeError("solverUnknown");
            d.detail = requested;
            d.message = "unknown solver '" + requested + "'; expected one of "
                + Nelson::NFlow::acceptedSolverNamesText();
            return fail(std::move(d));
        }
        if (info.substituted) {
            CodegenDiagnostic w;
            w.severity = CodegenDiagnostic::Severity::Warning;
            w.gate = "solverSubstituted";
            w.detail = requested;
            w.message = Nelson::NFlow::solverSubstitutionMessage(info) + ".";
            result.diagnostics.push_back(std::move(w));
        }
        const std::string& solverName = info.canonical;
        if (Nelson::NFlow::isCvodesSolver(solverName) || Nelson::NFlow::isDaeSolver(solverName)) {
            CodegenDiagnostic d = makeError("solver");
            d.detail = requested;
            return fail(std::move(d));
        }
        // The implicit variable-step solvers run in the simulation only: the
        // generators implement ode1 (fused Euler), the explicit fixed-step ode2
        // to ode5 and ode8, the implicit ode1be (embedded Newton), and the
        // embedded pairs ode23 / ode45. Generating another scheme would not be
        // this model.
        if (solverName == "ode23s" || solverName == "ode23t" || solverName == "ode23tb") {
            CodegenDiagnostic d = makeError("solverNoLowering");
            d.detail = requested;
            d.message = "the solver '" + requested
                + "' has no code generation lowering: the generated code implements 'ode1' "
                  "(forward Euler), 'ode2' to 'ode5' and 'ode8' (explicit Runge-Kutta), "
                  "'ode1be' (backward Euler), 'ode23' and 'ode45' (embedded Runge-Kutta pairs) "
                  "only, and another scheme would differ from the simulation. Select one of "
                  "these solvers, or simulate this model.";
            return fail(std::move(d));
        }
        diagram["solver"] = solverName;
    }

    // Conditional gate runs on the original diagram: flattening drops the control port.
    {
        std::string condType;
        std::string condId = firstConditionalBlockId(diagram, &condType);
        if (!condId.empty()) {
            CodegenDiagnostic d = makeError("conditional");
            d.blockId = condId;
            d.blockType = condType;
            return fail(std::move(d));
        }
    }

    {
        VarMap vars;
        if (diagram.contains("variables") && diagram["variables"].is_object()) {
            for (const auto& [name, value] : diagram["variables"].items()) {
                if (value.is_number()) {
                    vars[name] = value.get<double>();
                }
            }
        }
        annotateInheritedSampleTimes(diagram, vars);
    }

    std::string flattenError;
    diagram = DiagramFlattener().flatten(diagram, &flattenError);
    if (!flattenError.empty()) {
        CodegenDiagnostic d = makeError("flatten");
        d.message = flattenError;
        return fail(std::move(d));
    }

    // The simulation streams its CSV itself; generated code has no file I/O. Each
    // ToFile becomes an Outport, a model-output field that the generated runner's
    // CSV writes as its own column (named by the block id). Runs after
    // flatten so fileSinks nested in subsystems are covered.
    if (diagram.contains("blocks") && diagram["blocks"].is_array()) {
        for (auto& b : diagram["blocks"]) {
            if (b.is_object() && b.contains("type") && b["type"].is_string()
                && b["type"].get<std::string>() == "ToFile") {
                b["type"] = nflow::kOutport;
                if (!b.contains("params") || !b["params"].is_object()) {
                    b["params"] = json::object();
                }
                const std::string bid = (b.contains("id") && b["id"].is_string())
                    ? b["id"].get<std::string>()
                    : std::string("ToFile");
                b["params"][nflow::kName] = bid;
            }
        }
    }

    {
        std::string badType;
        std::string badDetail;
        std::string badId = firstNonGeneratableBlockId(diagram, &badType, &badDetail);
        if (!badId.empty()) {
            CodegenDiagnostic d = makeError("nonGeneratable");
            d.blockId = badId;
            d.blockType = badType;
            d.detail = badDetail;
            return fail(std::move(d));
        }
    }

    // Same rules as the simulator (SimEngineMultirate): integer sub-rates only,
    // self-scheduled block types keep their own Ts parameter, and the blocks whose
    // emitters honor a slower SampleTime come from the registry
    // (BlockCodegenTemplate::multirateCapable), not a hardcoded list.
    {
        double baseDt = 0.01;
        if (diagram.contains("sampleTime") && diagram["sampleTime"].is_number()) {
            baseDt = diagram["sampleTime"].get<double>();
        }
        if (baseDt <= 0.0) {
            baseDt = 0.01;
        }
        if (diagram.contains("blocks") && diagram["blocks"].is_array()) {
            const std::string tplLang = (opts.target == "rust") ? "rust" : "c";
            for (const auto& b : diagram["blocks"]) {
                if (!b.contains("params") || !b["params"].is_object()) {
                    continue;
                }
                const auto& p = b["params"];
                if (!p.contains("SampleTime")) {
                    continue;
                }
                const std::string bt = b.value("type", std::string());
                const std::string bid = b.value("id", std::string());
                // The structural pass has resolved every SampleTime to a number
                // (or stopped on a text that does not resolve).
                if (!p["SampleTime"].is_number()) {
                    continue;
                }
                const double ts = p["SampleTime"].get<double>();
                if (ts <= baseDt * (1.0 + 1e-9)) {
                    continue;
                }
                // These blocks gate their own advance on their own sample time,
                // so they need no generic multi-rate schedule; see
                // computeUpdateRates() and blockSelfSchedulesRate().
                if (nflow::blockSelfSchedulesRate(bt)) {
                    continue;
                }
                const double ratio = ts / baseDt;
                const double rounded = std::floor(ratio + 0.5);
                if (std::isfinite(ts) && std::abs(ratio - rounded) > 1e-6 * rounded) {
                    char tsBuf[32];
                    char dtBuf[32];
                    std::snprintf(tsBuf, sizeof(tsBuf), "%g", ts);
                    std::snprintf(dtBuf, sizeof(dtBuf), "%g", baseDt);
                    CodegenDiagnostic d = makeError("multirateNonInteger");
                    d.blockId = bid;
                    d.blockType = bt;
                    d.message = std::string("block '") + bid + "' SampleTime " + tsBuf
                        + " is not an integer multiple of the base step " + dtBuf
                        + " (multi-rate requires integer sub-rates).";
                    return fail(std::move(d));
                }
                Nelson::NFlow::BlockCodegenTemplate tpl;
                const bool capable
                    = Nelson::NFlow::BlockRegistry::instance().getCodegen(bt, tplLang, tpl)
                    && tpl.multirateCapable;
                if (!capable) {
                    CodegenDiagnostic d = makeError("multirate");
                    d.blockId = bid;
                    d.blockType = bt;
                    return fail(std::move(d));
                }
            }
        }
    }

    // Matrix products must be lowered to scalar operations before splitting
    // complex lanes, so their dimensions remain available during expansion.
    {
        std::vector<std::string> matrixProducts;
        for (const auto& block : diagram.value("blocks", json::array())) {
            if (block.value("type", std::string()) == "Product") {
                const auto params = block.value("params", json::object());
                if (params.value("Multiplication", std::string()) == "Matrix(*)"
                    || params.value("Multiplication", std::string()) == "matrix") {
                    matrixProducts.push_back(block.value("id", std::string()));
                }
            }
        }
        if (!matrixProducts.empty()) {
            const CodegenWidths widths = computeCodegenWidths(diagram);
            const bool complexProduct = std::any_of(
                matrixProducts.begin(), matrixProducts.end(), [&](const std::string& id) {
                    const auto it = widths.outComplex.find(id);
                    return it != widths.outComplex.end() && !it->second.empty() && it->second[0];
                });
            if (complexProduct) {
                VectorExpandResult xr = expandVectorDiagram(diagram);
                if (!xr.ok) {
                    CodegenDiagnostic d = makeError("vectorExpand");
                    d.message = xr.error;
                    d.blockId = xr.errorBlockId;
                    return fail(std::move(d));
                }
                diagram = std::move(xr.diagram);
            }
        }
    }
    {
        json lowered = lowerComplexDiagram(diagram);
        if (lowered.is_object() && lowered.contains("error")) {
            CodegenDiagnostic d = makeError("complexLower");
            d.message = lowered["error"].get<std::string>();
            return fail(std::move(d));
        }
        diagram = std::move(lowered);
    }

    {
        VectorExpandResult xr = expandVectorDiagram(diagram);
        if (!xr.ok) {
            CodegenDiagnostic d = makeError("vectorExpand");
            d.message = xr.error;
            d.blockId = xr.errorBlockId;
            return fail(std::move(d));
        }
        diagram = std::move(xr.diagram);
    }

    std::vector<std::string> unknownTypes;
    if (opts.target == "rust") {
        result.rust = generateRust(diagram, opts);
        for (const auto& d : result.rust.diagnostics) {
            result.diagnostics.push_back(d);
        }
        unknownTypes = result.rust.unknownTypes;
    } else {
        result.c = generateC(diagram, opts);
        for (const auto& d : result.c.diagnostics) {
            result.diagnostics.push_back(d);
        }
        unknownTypes = result.c.unknownTypes;
    }
    if (!unknownTypes.empty()) {
        std::string list;
        for (const auto& t : unknownTypes) {
            if (!list.empty()) {
                list += ", ";
            }
            list += t;
        }
        CodegenDiagnostic d = makeError("unknownTypes");
        d.detail = list;
        result.diagnostics.push_back(std::move(d));
    }

    if (request.failOnWarning) {
        for (auto& d : result.diagnostics) {
            if (d.severity == CodegenDiagnostic::Severity::Warning) {
                d.severity = CodegenDiagnostic::Severity::Error;
            }
        }
    }
    result.ok = !result.hasError();
    return result;
}
//=============================================================================
std::string
composeCodegenMessageEnglish(const CodegenDiagnostic& d)
{
    if (d.gate == "modelica" || (d.gate == "nonGeneratable" && d.blockType == "modelica")) {
        return "Code generation is not supported for Modelica blocks; they are compiled to "
               "FMUs for simulation, and generated standalone code cannot embed the FMU "
               "runtime. Remove Modelica blocks before generating code.";
    }
    if (d.gate == "hookMissing") {
        return "Code generation: this model requires an interpreter pass (" + d.detail
            + " expansion) that is not available on this path. Generate it with "
              "nflow_codegenerate from the Nelson command line instead.";
    }
    if (d.gate == "parse" || d.gate == "parameter") {
        return "Code generation: " + d.message;
    }
    if (d.gate == "startTime") {
        return "Code generation requires a model StartTime of 0 (the model StartTime is " + d.detail
            + "): generated code starts at t = 0. Set StartTime to 0 or simulate "
              "this model instead.";
    }
    if (d.gate == "solver") {
        return "Code generation is not supported for the variable-step solver '" + d.detail
            + "': it has no embedded lowering, so the generated fixed-step code would "
              "differ from the simulation. Select the fixed-step 'ode4' (RK4) / 'ode1' or "
              "the adaptive 'ode45' solver for code generation, or simulate this model.";
    }
    if (d.gate == "conditional") {
        return "Code generation is not yet supported for conditional execution (" + d.blockType
            + ", block '" + d.blockId
            + "'): the control-port gate and If/SwitchCase/Merge action selection "
              "have no C/Rust lowering. Simulate these models with the solver instead.";
    }
    if (d.gate == "nonGeneratable") {
        if (d.blockType == "nelsonFunction") {
            return "Code generation is not supported for nelsonFunction blocks "
                   "(they run interpreted Nelson code). Replace them with the "
                   "expression block or an equivalent subsystem.";
        }
        if (d.blockType == "Integrator") {
            return "Code generation is not supported for an integrator with an external "
                   "reset or an external initial condition ('"
                + d.detail
                + "'): a discrete event on a continuous state has no C / Rust lowering, and "
                  "emitting an integrator that never resets would not be this model. "
                  "Simulate it, or reset through a resettable subsystem.";
        }
        if (d.blockType == "constraint") {
            return "Code generation is not supported for constraint (differential-"
                   "algebraic) blocks; they are solved by the IDAS runtime. Simulate "
                   "these models with the 'dae' solver instead.";
        }
        if (d.blockType == "physicalIsland") {
            return "Code generation for this physical (acausal) island is not supported: "
                   "the embedded-Newton lowering (C and Rust) covers resistor/conductor/"
                   "capacitor/inductor/source/sensor/diode/radiation islands, but this one "
                   "uses a component kind outside that set. Simulate these models with the "
                   "'dae' solver instead.";
        }
        if (d.blockType == "planarMechanicalIsland") {
            return "Code generation for this planar mechanical island is not supported: "
                   "the joint-free lowering (C and Rust) covers bodies, loads, "
                   "spring-dampers and position/speed/frame sensors, but this island uses "
                   "the component kind '"
                + d.detail
                + "', which needs the runtime DAE solver. Simulate these models with the "
                  "'dae' solver instead.";
        }
        return "Code generation is not supported for FMU (FMI Co-Simulation) "
               "blocks; the generated program cannot embed the FMU runtime. "
               "Remove FMU blocks before generating code.";
    }
    if (d.gate == "multirate") {
        return "Code generation is not yet supported for a multi-rate SampleTime "
               "on this block type (block '"
            + d.blockId
            + "'). It is supported on discrete state-holding blocks (unit delay, "
              "difference, counters, edge and change detectors); for other blocks "
              "remove the per-block SampleTime or simulate with the solver "
              "instead.";
    }
    if (d.gate == "unknownTypes") {
        return "Code generation is not implemented for these block types: " + d.detail;
    }
    if (d.gate == "workspace" || d.gate == "expandModelica" || d.gate == "expandAcausal"
        || d.gate == "flatten" || d.gate == "complexLower" || d.gate == "vectorExpand") {
        std::string suffix;
        if ((d.gate == "vectorExpand" || d.gate == "complexLower") && !d.blockId.empty()) {
            suffix = " (block '" + d.blockId + "')";
        }
        return "Code generation: " + d.message + suffix;
    }
    // Generator-produced findings (algebraicLoop, typedPort, expressionRejected
    // as errors; solverDowngrade and friends as warnings): errors carry the
    // builtin's "Code generation: " prefix, warnings surface verbatim.
    if (d.severity == CodegenDiagnostic::Severity::Error) {
        return "Code generation: " + d.message;
    }
    return d.message;
}
//=============================================================================
bool
hasNativeCodegenPath(const std::string& type)
{
    static const std::set<std::string> kNative = {
        // flattened away before emission
        "SubSystem",
        // native emitter branches in both generators
        nflow::kLabelSource,
        nflow::kLabelSink,
        nflow::kInport,
        nflow::kOutport,
        // rewritten by the pipeline into an Outport
        "ToFile",
        "Fcn",
        "Mux",
        "Demux",
        "Terminator",
        "comment",
        // erased by the vector expansion (element rewiring)
        "Selector",
        "Reshape",
        "Concatenate",
        "BusCreator",
        "BusSelector",
        "BusAssignment",
        "Assignment",
        // lowered by the vector expansion (scalar blocks / a width constant)
        "Width",
        // expanded into a TransferFcn by the structural pass
        "ZeroPole",
        // erased by the complex lowering (re/im rewiring)
        "RealImagToComplex",
        "ComplexToRealImag",
        "MagnitudeAngleToComplex",
        "ComplexToMagnitudeAngle",
    };
    if (kNative.count(type) > 0) {
        return true;
    }
    // Dashboard blocks are stripped (observers) or become tunable state
    // fields with a generated setter.
    return Nelson::NFlow::isDashboardType(type);
}
//=============================================================================
} // namespace nflow
//=============================================================================
