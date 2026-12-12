//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <set>
#include <limits>
#include <string>
#include <unordered_map>
#include <vector>
#include <functional>
#include <nlohmann/json.hpp>
#include <string_view>
#include "nlsNflow_blocks_exports.h"
//=============================================================================
namespace nflow {
using json = nlohmann::json;
using VarMap = std::unordered_map<std::string, double>;
NLSNFLOW_BLOCKS_IMPEXP std::string
sanitizeId(const std::string& id);
NLSNFLOW_BLOCKS_IMPEXP std::string
replaceLatexVars(const std::string& expr);
NLSNFLOW_BLOCKS_IMPEXP std::string
sanitizeExpression(const std::string& expr);
NLSNFLOW_BLOCKS_IMPEXP std::string
replaceWord(const std::string& text, const std::string& word, const std::string& replacement);
NLSNFLOW_BLOCKS_IMPEXP double
evalExpression(const std::string& expr, const VarMap& vars);
// Security gate for code generation: is `expr` (already latex/abs-sanitized)
// safe to emit verbatim into generated C/Rust as a scalar math expression?
// Rejects anything that could break out of `out = <expr>;` - statement
// separators, braces, string/char literals, comments, and the top-level comma
// operator - and requires it to parse as a well-formed math expression via the
// shared ExprEngine. `vars` are the diagram variables (u/t/dt are probed too).
NLSNFLOW_BLOCKS_IMPEXP bool
isSafeUserExpression(const std::string& expr, const VarMap& vars);
NLSNFLOW_BLOCKS_IMPEXP std::string
getLabelName(const json& block);
struct LabelList
{
    std::vector<std::string> list;
    std::unordered_map<std::string, int> map;
};
//=============================================================================
// The update rate of a block whose SampleTime is inf (a constant sample time):
// it is sampled at the first step, then holds its value.
inline constexpr int kConstantSampleRate = (std::numeric_limits<int>::max)();
//=============================================================================
NLSNFLOW_BLOCKS_IMPEXP LabelList
buildUniqueLabelList(const std::vector<json>& blocks);
// True for the blocks that name their own sample time 'SampleTime' (samptime
// for TappedDelayLine, as the de facto standard names it) and gate
// their own advance on it (zoh_next_<id> and friends), in the runtime and in
// the emitted code alike. They need no schedule from the engine, which is why
// they also work at a slower rate INSIDE a subsystem, where the generic
// multi-rate schedule does not reach. Step is stateless: a discrete step
// changes at the first of its sample hits at or after its Time. Sin and
// DiscretePulseGenerator are stateless too: a sampled sine or pulse holds the
// value of its last sample hit, computed from the time.
inline bool
blockSelfSchedulesRate(const std::string& type)
{
    return type == "ZeroOrderHold" || type == "Delay" || type == "foh"
        || type == "DiscreteTransferFcn" || type == "DiscreteStateSpace" || type == "Memory"
        || type == "DiscreteIntegrator" || type == "Step" || type == "DiscreteDerivative"
        || type == "DiscreteFilter" || type == "DiscreteFir" || type == "DiscreteZeroPole"
        || type == "Sin" || type == "DiscretePulseGenerator" || type == "PID1dof"
        || type == "TappedDelayLine";
}
//=============================================================================
// Text parameter of a block's params object, or `fallback` when absent.
inline std::string
paramText(const json& params, const char* key, const char* fallback)
{
    if (params.is_object()) {
        auto it = params.find(key);
        if (it != params.end() && it->is_string()) {
            return it->get<std::string>();
        }
    }
    return fallback;
}
//=============================================================================
// A Delay feeds its current inputs through when its output at a step depends
// on them: an external reset, an enable port, an initial condition or a delay
// length read from an input port. Otherwise it answers from its buffer.
inline bool
delayHasFeedthrough(const json& params)
{
    bool enable = false;
    if (params.is_object() && params.contains("ShowEnablePort")) {
        const json& e = params["ShowEnablePort"];
        enable = (e.is_boolean() && e.get<bool>()) || (e.is_number() && e.get<double>() != 0.0)
            || (e.is_string() && (e.get<std::string>() == "on" || e.get<std::string>() == "true"));
    }
    return enable || paramText(params, "ExternalReset", "None") != "None"
        || paramText(params, "InitialConditionSource", "Dialog") == "Input port"
        || paramText(params, "DelayLengthSource", "Dialog") == "Input port";
}
//=============================================================================
// A TappedDelayLine reads its current input when includeCurrent is on (the
// current sample is an element of its output); otherwise it answers from its
// history.
inline bool
tappedDelayLineHasFeedthrough(const json& params)
{
    if (!params.is_object() || !params.contains("includeCurrent")) {
        return false;
    }
    const json& v = params["includeCurrent"];
    return (v.is_boolean() && v.get<bool>()) || (v.is_number() && v.get<double>() == 1.0)
        || (v.is_string() && (v.get<std::string>() == "on" || v.get<std::string>() == "true"));
}
//=============================================================================
// A DiscreteIntegrator answers from its state with a forward Euler method, no
// external reset and an internal initial condition; the backward and
// trapezoidal methods, a reset and an external initial condition read the
// current inputs.
inline bool
discreteIntegratorHasFeedthrough(const json& params)
{
    const std::string method = paramText(params, "IntegratorMethod", "Integration: Forward Euler");
    const bool forward
        = method == "Integration: Forward Euler" || method == "Accumulation: Forward Euler";
    return !forward || paramText(params, "ExternalReset", "none") != "none"
        || paramText(params, "InitialConditionSource", "internal") == "external";
}
//=============================================================================
// A PID1dof feeds its current input through with a proportional or a
// derivative term; a discrete-time one also with a Backward Euler or
// trapezoidal integrator. A continuous-time integral is a state, and a
// discrete-time forward Euler integral reads only its state. nonZero(name,
// fallback) tells whether a gain is nonzero (fallback when absent).
inline bool
pidHasFeedthrough(const json& params, const std::function<bool(const char*, double)>& nonZero)
{
    const std::string controller = paramText(params, "Controller", "PID");
    const bool p = controller.find('P') != std::string::npos && nonZero("P", 1.0);
    const bool d = controller.find('D') != std::string::npos && nonZero("D", 0.0);
    if (p || d) {
        return true;
    }
    if (paramText(params, "TimeDomain", "Continuous-time") != "Discrete-time") {
        return false;
    }
    return controller.find('I') != std::string::npos && nonZero("I", 1.0)
        && paramText(params, "IntegratorMethod", "Forward Euler") != "Forward Euler";
}
//=============================================================================
// Whether a gain is nonzero when only the parameters are known: a number is
// read, anything else (an expression of the model variables) counts as
// nonzero.
inline std::function<bool(const char*, double)>
literalNonZero(const json& params)
{
    return [&params](const char* name, double fallback) {
        if (!params.is_object() || !params.contains(name) || params[name].is_null()) {
            return fallback != 0.0;
        }
        const json& v = params[name];
        if (v.is_number()) {
            return v.get<double>() != 0.0;
        }
        if (v.is_string()) {
            const std::string text = v.get<std::string>();
            return !(text == "0" || text == "0.0");
        }
        return true;
    };
}
//=============================================================================
NLSNFLOW_BLOCKS_IMPEXP double
resolveNumeric(const json& value, const VarMap& vars);
// True when resolveNumeric found a value rather than falling back to 0.0: a
// number, or text that is a literal, a known variable or an expression over
// them. False says the parameter names nothing.
NLSNFLOW_BLOCKS_IMPEXP bool
resolvesNumeric(const json& value, const VarMap& vars);
NLSNFLOW_BLOCKS_IMPEXP std::string
formatNumber(double value);
NLSNFLOW_BLOCKS_IMPEXP std::string
numToStr(double value);
NLSNFLOW_BLOCKS_IMPEXP std::vector<double>
parseList(const json& value, const VarMap& vars);
// Kahn topological sort over the block graph. `latchedIds` names the
// non-feedthrough stateful blocks whose output does not depend on same-step
// inputs (integrator, unit delay, ...). When the plain sort leaves a cycle, the
// remainder is re-sorted with the latched blocks' outgoing edges dropped, so a
// feedback loop broken at a latched block is ordered correctly (the generators
// pre-load the latched outputs from state).
// Acyclic graphs are returned unchanged. Blocks still unresolved after both
// passes (a genuine algebraic loop, plus every block only reachable through it)
// are appended in diagram order. When `unresolvedCycleIds` is non-null it
// receives those ids, so callers can reject a loop the simulator iterates to a
// fixed point.
NLSNFLOW_BLOCKS_IMPEXP std::vector<std::string>
buildExecutionOrder(const std::vector<json>& blocks, const std::vector<json>& connections,
    const std::vector<json>& extraEdges = {}, const std::set<std::string>& latchedIds = {},
    std::vector<std::string>* unresolvedCycleIds = nullptr);
// True when the generated output of `block` for the current step depends on its
// current-step input. A feedback cycle may only be broken (latched) at a block
// with no real feedthrough: a latched output is emitted from state before its
// input is computed, so latching a feedthrough block reads a stale (zero) input.
//
// Refines the static BlockMetadata.directFeedthrough flag, which is coarse for
// a few stateful blocks whose feedthrough depends on parameters:
//   - tf: feeds through only when not strictly proper (numerator order equal to
//     denominator order, nonzero direct term D). The static flag marks every tf
//     as feedthrough to cover the pure-gain case.
//   - pid: proportional and derivative terms feed through. A pure integral
//     controller (P == 0 and D == 0) reads from state. The static flag marks
//     every pid as non-feedthrough.
//   - StateSpace: feeds through iff the D matrix is nonzero.
// Every other block type uses the static metadata flag.
NLSNFLOW_BLOCKS_IMPEXP bool
blockHasCodegenFeedthrough(const json& block, const VarMap& vars);
struct DiscreteTf
{
    std::vector<double> num;
    std::vector<double> den;
};
//=============================================================================
NLSNFLOW_BLOCKS_IMPEXP DiscreteTf
buildDiscreteTf(const std::vector<double>& numArr, const std::vector<double>& denArr);
// Zero-pole-gain form (ZeroPole, DiscreteZeroPole): num = Gain * prod(x - Zeros)
// and den = prod(x - Poles), in descending powers of x (s or z). Zeros and Poles
// are lists of real or complex values: a number, an array, or a text such as
// "[-1+2i, -1-2i]" (i or j, after a literal or alone); the complex values come
// in conjugate pairs. An absent parameter takes the default of the block
// (`discrete`: DiscreteZeroPole). Returns false with `error` set on an invalid
// value (and never fills num / den with something else).
NLSNFLOW_BLOCKS_IMPEXP bool
zeroPolePolynomials(const json& params, const VarMap& vars, bool discrete, std::vector<double>& num,
    std::vector<double>& den, std::string& error);
struct TustinResult
{
    std::vector<double> b;
    std::vector<double> a;
};
//=============================================================================
NLSNFLOW_BLOCKS_IMPEXP TustinResult
tustinDiscretize(const std::vector<double>& numArr, const std::vector<double>& denArr, double dt);
NLSNFLOW_BLOCKS_IMPEXP bool
buildTfState(const json& numJ, const json& denJ, std::vector<double>& A_last_row,
    std::vector<double>& C_vec, double& D, std::vector<double>& initState, int& n,
    const VarMap& vars);
NLSNFLOW_BLOCKS_IMPEXP double
tfOutput(const std::vector<double>& C, const std::vector<double>& state, double D, double input);
NLSNFLOW_BLOCKS_IMPEXP void
tfDerivative(const std::vector<double>& A_last, const std::vector<double>& state, double input,
    std::vector<double>& xdotOut);
NLSNFLOW_BLOCKS_IMPEXP std::vector<double>
tfRK4(const std::vector<double>& A_last, const std::vector<double>& state, double input, double dt);
NLSNFLOW_BLOCKS_IMPEXP double
evalDiscreteTf(const std::vector<double>& num, const std::vector<double>& den,
    const std::vector<double>& xHist, const std::vector<double>& yHist);
NLSNFLOW_BLOCKS_IMPEXP std::string
doubleToStr(double v);
// Per-port wire reference: source block id + source output port (fromIndex).
// An empty id means "unconnected".
struct CodegenPortRef
{
    std::string id;
    int port = 0;
};
//=============================================================================
// inputs[toBlockId][toIndex] = source (block id, output port)
using CodegenInputsMap = std::unordered_map<std::string, std::vector<CodegenPortRef>>;
// Name of the generated variable holding output `port` of `blockId`:
// "out_<id>" for port 0 (matches the {id} templates),
// "out_<id>_p<k>" for ports k >= 1.
NLSNFLOW_BLOCKS_IMPEXP std::string
codegenOutVar(const std::string& blockId, int port);
NLSNFLOW_BLOCKS_IMPEXP std::string
getInputExpr(const CodegenInputsMap& inputs, const std::string& blockId, int idx,
    const std::string& fallback = "0.0");
NLSNFLOW_BLOCKS_IMPEXP bool
isSimpleExpr(const std::string& expr);
NLSNFLOW_BLOCKS_IMPEXP std::string
wrapExpr(const std::string& expr);
// One diagram variable into the evaluator's map, as the simulator reads it: a
// number under its name, an array element by element under "K(i)" (a vector)
// or "K(i,j)" (a matrix), so the bare name K gives the whole array. Anything
// else (a text, a boolean) defines nothing.
NLSNFLOW_BLOCKS_IMPEXP void
addDiagramVariable(const std::string& name, const json& value, VarMap& vars);
// The diagram variables for the generators: the numbers and the arrays as
// addDiagramVariable reads them, and the texts that are numbers. A variable
// that is none of these defines nothing (an expression naming it fails
// instead of reading 0).
NLSNFLOW_BLOCKS_IMPEXP VarMap
buildVarMap(const json& variables);
// Replace every "{token}" in tpl with resolve(token). Unknown tokens should be
// returned unchanged by the resolver (as "{token}") so typos stay visible.
NLSNFLOW_BLOCKS_IMPEXP std::string
expandBlockTemplate(
    const std::string& tpl, const std::function<std::string(const std::string&)>& resolve);
NLSNFLOW_BLOCKS_IMPEXP std::string
jstr(const json& obj, std::string_view key, std::string_view def = "");
// The operator list of a Sum or Product block's 'Inputs' parameter ("+-",
// "|+-", "*/"). The spacer '|' and blanks only place the ports on the icon:
// they are dropped. A numeric 'Inputs' (a port count) gives an empty list,
// read as all '+' (Sum) or all '*' (Product).
NLSNFLOW_BLOCKS_IMPEXP std::string
operatorList(const json& params);
NLSNFLOW_BLOCKS_IMPEXP int
jint(const json& obj, std::string_view key, int def = 0);
NLSNFLOW_BLOCKS_IMPEXP json
jval(const json& obj, std::string_view key);
// Returns the id of the first block whose type cannot be lowered to standalone
// generated code (FMU / FMI Co-Simulation blocks, nelsonFunction blocks which
// run interpreted Nelson code, constraint / modelica blocks, and physicalIsland
// blocks using a component kind outside the embedded-Newton tier), or an empty
// string if the (already-flattened) diagram is fully generatable. When outType
// is non-null it receives the offending block type so callers can tailor their
// message. `outDetail` (when non-null) receives extra context for the rejection
// message (e.g. the joint kind of a planar mechanical island).
NLSNFLOW_BLOCKS_IMPEXP std::string
firstNonGeneratableBlockId(
    const json& diagram, std::string* outType = nullptr, std::string* outDetail = nullptr);
// Returns the id of the first conditional-execution construct that cannot yet be
// lowered to standalone generated code: a leaf if / SwitchCase / merge block, or
// a subsystem carrying a controlPort (enabled / triggered / action / reset). Runs
// on the ORIGINAL (unflattened) diagram (the flattener drops the control-port
// gate) and recurses into nested subsystem specs. Empty string when none.
NLSNFLOW_BLOCKS_IMPEXP std::string
firstConditionalBlockId(const json& diagram, std::string* outType = nullptr);
// Result of the engine's dimension-propagation pass over a flattened diagram.
// The generators use it to emit array-typed ports and per-element loops.
struct CodegenWidths
{
    // Per block id: resolved element count of each output port (index = port).
    std::unordered_map<std::string, std::vector<int>> outWidths;
    // Per block id: resolved element count of each input port.
    std::unordered_map<std::string, std::vector<int>> inWidths;
    // Per block id: signal type name of each output port ("double", "int8"...).
    std::unordered_map<std::string, std::vector<std::string>> outTypes;
    // Per block id: 2-D shape (rows, cols) of each output / input port. Used by
    // vector code generation to expand the matrix Product.
    std::unordered_map<std::string, std::vector<std::pair<int, int>>> outDims;
    std::unordered_map<std::string, std::vector<std::pair<int, int>>> inDims;
    // Full N-D shapes (outDims/inDims above stay the 2-D projection for the
    // matrix Product expansion): one dims vector per port.
    std::unordered_map<std::string, std::vector<std::vector<int>>> outDimsN;
    std::unordered_map<std::string, std::vector<std::vector<int>>> inDimsN;
    // Per-port complexity flags (char: 0 = real, 1 = complex), parallel to
    // outTypes. Consumed by the complex-lowering pass.
    std::unordered_map<std::string, std::vector<char>> outComplex;
    bool anyComplex = false;
    // Bus analysis: per-port bus ids (-1 = plain), the resolved packed
    // element offset of each BusSelector output port, and whether any
    // nonvirtual bus feeds a Goto / Outport (struct emission). Consumed by the
    // vector expansion (bus collapse) and the generators.
    std::unordered_map<std::string, std::vector<int>> outBusIds;
    std::unordered_map<std::string, std::vector<int>> busSelectorOffsets;
    // Per BusAssignment id: one (packed offset, member width) region per
    // assigned path; replacement port k+1 overwrites region k of the base
    // bus. Offset -1 marks an unresolved path (skipped, like the runtime).
    std::unordered_map<std::string, std::vector<std::pair<int, int>>> busAssignmentRegions;
    bool anyBus = false;
    bool allScalar = true; // no port wider than 1 anywhere
    bool ok = true; // false when propagation failed (error set)
    std::string error;
};
//=============================================================================
// Build Block structs from the diagram json and run buildSignalLayout. Types
// resolve too. Blocks whose handler is unknown are treated as width-1.
NLSNFLOW_BLOCKS_IMPEXP CodegenWidths
computeCodegenWidths(const json& diagram);
// Complex-lowering pass (code generation): rewrite a diagram carrying
// complex signals into an equivalent all-real diagram where every complex
// wire becomes a re/im pair. Runs BEFORE expandVectorDiagram; a diagram
// without complex ports is returned untouched. On failure returns an object
// with an "error" field.
NLSNFLOW_BLOCKS_IMPEXP json
lowerComplexDiagram(const json& diagram);
// Language-neutral plan rebuilt from the expanded diagram: the vector
// expansion records every label sink fed by a named nonvirtual bus under
// "nonvirtualBusOutputs" (sink tag, bus type name, per-element sink tags in
// packed order), and the model-level "busTypes" declarations survive the
// expansion. The generators emit one struct typedef per referenced bus type
// (dependencies first) and re-group the per-element output fields into a
// single struct-typed field.
struct BusStructMember
{
    std::string name; // sanitized member name
    bool isBus = false;
    std::string busName; // sanitized nested bus type name (isBus)
    std::string typeName; // "double" | "int64" | "uint64" (leaf)
    int width = 1; // packed element count of the member
    std::vector<int> dims; // declared dims (leaf; flattened to width)
};
//=============================================================================
struct BusStructType
{
    std::string name; // sanitized bus type name
    std::vector<BusStructMember> members;
};
//=============================================================================
struct BusStructOutput
{
    std::string name; // sanitized output field name (the sink tag)
    std::string busName; // sanitized bus type name
    // Parallel per packed element: flattened sink tag, member access path
    // (".pos[2]", ".sub.a"; identical syntax in C and Rust) and leaf type.
    std::vector<std::string> elements;
    std::vector<std::string> accesses;
    std::vector<std::string> leafTypes;
};
//=============================================================================
struct BusStructPlan
{
    std::vector<BusStructType> types; // dependencies before dependents
    std::vector<BusStructOutput> outputs;
    // Struct-typed external inputs (bus-typed label sources recorded by the
    // expansion under "nonvirtualBusInputs"); same shape as outputs, types
    // are shared/deduplicated in `types`.
    std::vector<BusStructOutput> inputs;
};
//=============================================================================
NLSNFLOW_BLOCKS_IMPEXP BusStructPlan
buildBusStructPlan(const json& diagram);
// Returns the id of the first block that carries a vector/matrix signal on any
// port (width > 1), or an empty string when the (flattened) diagram is
// all-scalar.
NLSNFLOW_BLOCKS_IMPEXP std::string
firstVectorSignalBlockId(const json& diagram);
// Vector -> scalar diagram expansion for code generation. Each element-wise or
// stateful block becomes one scalar copy per signal element, routing blocks
// collapse into direct element wires, and vector constants / labels split per
// element. An all-scalar input is returned unchanged.
struct VectorExpandResult
{
    json diagram; // the expanded (all-scalar) diagram
    bool ok = true;
    std::string error; // e.g. a dimension-propagation failure from buildSignalLayout
    std::string errorBlockId;
};
//=============================================================================
NLSNFLOW_BLOCKS_IMPEXP VectorExpandResult
expandVectorDiagram(const json& diagram);
// True when `type` has no codegen template of its own but expandVectorDiagram
// lowers it into scalar primitive blocks that the generator emits for `lang`
// ("c" or "rust"): the vector-math reductions (DotProduct /
// crossProduct). Used by nelson.nflow.internal.codegenSupport.
NLSNFLOW_BLOCKS_IMPEXP bool
expandsToGeneratableCode(const std::string& type, const std::string& lang);
//=============================================================================
} // namespace nflow
//=============================================================================
