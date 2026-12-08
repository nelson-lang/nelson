//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SimEngineStructural.hpp"
#include "DashboardBindingManager.hpp"
#include "ExprEngine.hpp"
#include "FieldNames.hpp"
#include "NFlowPortBlocks.hpp"
#include "NFlowMask.hpp"
#include "NFlowCodegenHelpers.hpp"
#include <algorithm>
#include <cmath>
#include <cctype>
#include <filesystem>
#include <limits>
#include <set>
#include <memory>
#include <fstream>
#include <sstream>
#include <stdexcept>
#include <unordered_map>
#include <vector>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
using json = nlohmann::json;
//=============================================================================
namespace {
    //=========================================================================
    std::string
    trim(const std::string& s)
    {
        size_t a = 0;
        size_t b = s.size();
        while (a < b && std::isspace(static_cast<unsigned char>(s[a]))) {
            ++a;
        }
        while (b > a && std::isspace(static_cast<unsigned char>(s[b - 1]))) {
            --b;
        }
        return s.substr(a, b - a);
    }
    //=========================================================================
    // Positions of `op` at parenthesis depth 0.
    std::vector<size_t>
    topLevel(const std::string& s, const std::string& op)
    {
        std::vector<size_t> at;
        int depth = 0;
        for (size_t i = 0; i < s.size(); ++i) {
            const char c = s[i];
            if (c == '(') {
                ++depth;
            } else if (c == ')') {
                --depth;
            } else if (depth == 0 && s.compare(i, op.size(), op) == 0) {
                at.push_back(i);
                i += op.size() - 1;
            }
        }
        return at;
    }
    //=========================================================================
    // True when s is "( ... )" with the outer parentheses matching each other.
    bool
    wrapped(const std::string& s)
    {
        if (s.size() < 2 || s.front() != '(' || s.back() != ')') {
            return false;
        }
        int depth = 0;
        for (size_t i = 0; i < s.size(); ++i) {
            if (s[i] == '(') {
                ++depth;
            } else if (s[i] == ')') {
                --depth;
                if (depth == 0 && i + 1 < s.size()) {
                    return false;
                }
            }
        }
        return depth == 0;
    }
    //=========================================================================
    using Vars = std::unordered_map<std::string, double>;
    bool
    evalOr(const std::string& s, const Vars& v);
    //=========================================================================
    double
    evalArith(const std::string& s, const Vars& v)
    {
        const std::string t = trim(s);
        if (t.empty()) {
            throw std::runtime_error("empty operand");
        }
        return evalExpressionValue(t, v);
    }
    //=========================================================================
    bool
    evalCompare(const std::string& s, const Vars& v)
    {
        // Two-character operators first, so "<=" is not read as "<".
        static const char* ops[] = { "==", "~=", "!=", "<=", ">=", "<", ">" };
        for (const char* op : ops) {
            const std::vector<size_t> at = topLevel(s, op);
            if (at.empty()) {
                continue;
            }
            const size_t k = at.front();
            const std::string o(op);
            const double a = evalArith(s.substr(0, k), v);
            const double b = evalArith(s.substr(k + o.size()), v);
            if (o == "==") {
                return a == b;
            }
            if (o == "~=" || o == "!=") {
                return a != b;
            }
            if (o == "<=") {
                return a <= b;
            }
            if (o == ">=") {
                return a >= b;
            }
            if (o == "<") {
                return a < b;
            }
            return a > b;
        }
        return evalArith(s, v) != 0.0;
    }
    //=========================================================================
    bool
    evalUnary(const std::string& s0, const Vars& v)
    {
        const std::string s = trim(s0);
        if (!s.empty() && (s[0] == '!' || s[0] == '~') && s.compare(0, 2, "~=") != 0
            && s.compare(0, 2, "!=") != 0) {
            return !evalUnary(s.substr(1), v);
        }
        if (wrapped(s)) {
            const std::string inner = s.substr(1, s.size() - 2);
            // A parenthesized logical or relational expression.
            for (const char* op : { "||", "&&", "==", "~=", "!=", "<", ">" }) {
                if (!topLevel(inner, op).empty()) {
                    return evalOr(inner, v);
                }
            }
        }
        return evalCompare(s, v);
    }
    //=========================================================================
    bool
    evalAnd(const std::string& s, const Vars& v)
    {
        const std::vector<size_t> at = topLevel(s, "&&");
        size_t from = 0;
        for (size_t k : at) {
            if (!evalUnary(s.substr(from, k - from), v)) {
                return false;
            }
            from = k + 2;
        }
        return evalUnary(s.substr(from), v);
    }
    //=========================================================================
    bool
    evalOr(const std::string& s, const Vars& v)
    {
        const std::vector<size_t> at = topLevel(s, "||");
        size_t from = 0;
        for (size_t k : at) {
            if (evalAnd(s.substr(from, k - from), v)) {
                return true;
            }
            from = k + 2;
        }
        return evalAnd(s.substr(from), v);
    }
    //=========================================================================
    Vars
    numericVariables(const json& diagram, const Vars& outer)
    {
        Vars vars = outer;
        if (diagram.contains(nflow::kVariables) && diagram[nflow::kVariables].is_object()) {
            for (const auto& [k, val] : diagram[nflow::kVariables].items()) {
                flattenDashboardVariable(k, val, vars);
            }
        }
        return vars;
    }
    //=========================================================================
    // Typed model parameters ("parameters": [{name, value}]) as variables.
    void
    addTypedParameters(const json& diagram, Vars& vars)
    {
        if (!diagram.contains("parameters") || !diagram["parameters"].is_array()) {
            return;
        }
        for (const auto& p : diagram["parameters"]) {
            if (p.is_object() && p.contains("name") && p["name"].is_string() && p.contains("value")
                && p["value"].is_number()) {
                vars[p["name"].get<std::string>()] = p["value"].get<double>();
            }
        }
    }
    //=========================================================================
    struct Pass
    {
        std::vector<std::string> chain; // model files being expanded (cycle check)
        std::string error;
    };
    //=========================================================================
    bool
    resolveLevel(json& diagram, const Vars& vars, const std::filesystem::path& baseDir, Pass& pass);
    //=========================================================================
    bool
    resolveVariant(json& b, const Vars& vars, Pass& pass)
    {
        const std::string id = b.value("id", std::string());
        json& params = b["params"];
        if (!params.contains("Variants") || !params["Variants"].is_array()
            || params["Variants"].empty()) {
            pass.error = "variant subsystem '" + id + "' has no variant choices (Variants)";
            return false;
        }
        const json& choices = params["Variants"];
        int active = -1;
        const std::string label = (params.contains("LabelModeActiveChoice")
                                      && params["LabelModeActiveChoice"].is_string())
            ? trim(params["LabelModeActiveChoice"].get<std::string>())
            : std::string();
        if (!label.empty()) {
            for (size_t k = 0; k < choices.size(); ++k) {
                if (choices[k].value("name", std::string()) == label) {
                    active = static_cast<int>(k);
                    break;
                }
            }
            if (active < 0) {
                pass.error
                    = "variant subsystem '" + id + "': no variant choice named '" + label + "'";
                return false;
            }
        } else {
            int fallback = -1;
            for (size_t k = 0; k < choices.size() && active < 0; ++k) {
                const std::string cond = trim(choices[k].value("condition", std::string()));
                if (cond == "(default)") {
                    fallback = static_cast<int>(k);
                    continue;
                }
                if (cond.empty()) {
                    continue;
                }
                try {
                    if (evalVariantCondition(cond, vars)) {
                        active = static_cast<int>(k);
                    }
                } catch (const std::exception& ex) {
                    pass.error = "variant subsystem '" + id + "': invalid condition '" + cond
                        + "' (" + ex.what() + ")";
                    return false;
                }
            }
            if (active < 0) {
                active = fallback;
            }
            if (active < 0) {
                pass.error = "variant subsystem '" + id
                    + "': no variant condition holds and there is no (default) choice";
                return false;
            }
        }
        const json& choice = choices[static_cast<size_t>(active)];
        if (!choice.contains("subsystem") || !choice["subsystem"].is_object()) {
            pass.error = "variant subsystem '" + id + "': the active choice has no subsystem";
            return false;
        }
        params["subsystem"] = choice["subsystem"];
        params["ActiveVariant"] = choice.value("name", std::string());
        params.erase("Variants");
        b["type"] = "SubSystem";
        return true;
    }
    //=========================================================================
    // A SampleTime as a number: -1 (inherited), 0 (continuous), inf (constant)
    // or a positive period. A number stays; [Ts, offset] is Ts when the offset
    // is 0, an error otherwise (no offset in this version); a text is
    // evaluated on the variables of its level ("inf" included), and an empty
    // text is -1. Returns the diagnostic, or an empty string.
    std::string
    resolveSampleTimeValue(json& value, const Vars& vars, const std::string& id)
    {
        std::vector<double> parts;
        std::string text;
        if (value.is_number()) {
            parts.push_back(value.get<double>());
        } else if (value.is_array()) {
            const json flat = (value.size() == 1 && value[0].is_array()) ? value[0] : value;
            for (const json& v : flat) {
                if (!v.is_number()) {
                    return "sampleTimeUnresolved: block '" + id + "': SampleTime " + value.dump()
                        + " is not a number.";
                }
                parts.push_back(v.get<double>());
            }
        } else if (value.is_string()) {
            text = value.get<std::string>();
            if (text.find_first_not_of(" \t") == std::string::npos) {
                value = -1.0;
                return std::string();
            }
            try {
                const Nelson::NFlow::ExprArray a = Nelson::NFlow::evalExpressionArray(text, vars);
                parts = a.data;
            } catch (const std::exception&) {
                return "sampleTimeUnresolved: block '" + id + "': SampleTime '" + text
                    + "' does not resolve on the model variables.";
            }
        } else {
            return "sampleTimeUnresolved: block '" + id + "': SampleTime " + value.dump()
                + " is not a number.";
        }
        const std::string shown = text.empty() ? value.dump() : "'" + text + "'";
        if (parts.empty() || parts.size() > 2) {
            return "invalidSampleTime: block '" + id + "': SampleTime " + shown
                + " is neither a period nor [period, offset].";
        }
        if (parts.size() == 2 && parts[1] != 0.0) {
            return "sampleTimeOffsetUnsupported: block '" + id + "': SampleTime " + shown
                + " has an offset; this version supports sample times without offset.";
        }
        const double ts = parts[0];
        if (std::isnan(ts) || (ts < 0.0 && ts != -1.0)
            || ts == -std::numeric_limits<double>::infinity()) {
            return "invalidSampleTime: block '" + id + "': SampleTime " + shown
                + " must be -1 (inherited), 0 (continuous), inf (constant) or a positive "
                  "period.";
        }
        value = ts;
        return std::string();
    }
    //=========================================================================
    // Every SampleTime of a level and of the levels below it (the variables of a
    // subsystem content are those of its parent and its mask parameters).
    std::string
    resolveSampleTimes(json& diagram, const Vars& vars, const std::string& path)
    {
        if (!diagram.is_object() || !diagram.contains("blocks") || !diagram["blocks"].is_array()) {
            return std::string();
        }
        for (json& b : diagram["blocks"]) {
            if (!b.is_object() || !b.contains("params") || !b["params"].is_object()) {
                continue;
            }
            json& params = b["params"];
            const std::string leaf = b.value("id", std::string());
            const std::string id = path.empty() ? leaf : path + "/" + leaf;
            if (params.contains(nflow::kTs)) {
                const std::string error = resolveSampleTimeValue(params[nflow::kTs], vars, id);
                if (!error.empty()) {
                    return error;
                }
            }
            if (params.contains("subsystem") && params["subsystem"].is_object()) {
                Vars inner = vars;
                for (const auto& [k, v] : nflow::maskValues(params)) {
                    inner[k] = v;
                }
                const std::string error = resolveSampleTimes(params["subsystem"], inner, id);
                if (!error.empty()) {
                    return error;
                }
            }
        }
        return std::string();
    }
    //=========================================================================
    // Every ZeroPole of a level and of the levels below it becomes the
    // TransferFcn of its polynomials, Gain * prod(s - Zeros) / prod(s - Poles)
    // (nflow::zeroPolePolynomials): the simulation, the linearization and the
    // code generators run the TransferFcn.
    std::string
    expandZeroPoles(json& diagram, const Vars& vars, const std::string& path)
    {
        if (!diagram.is_object() || !diagram.contains("blocks") || !diagram["blocks"].is_array()) {
            return std::string();
        }
        for (json& b : diagram["blocks"]) {
            if (!b.is_object()) {
                continue;
            }
            const std::string leaf = b.value("id", std::string());
            const std::string id = path.empty() ? leaf : path + "/" + leaf;
            if (b.value("type", std::string()) == "ZeroPole") {
                if (!b.contains("params") || !b["params"].is_object()) {
                    b["params"] = json::object();
                }
                json& params = b["params"];
                std::vector<double> num;
                std::vector<double> den;
                std::string error;
                if (!nflow::zeroPolePolynomials(params, vars, false, num, den, error)) {
                    return "invalidParameter: block '" + id + "' (ZeroPole): " + error;
                }
                params.erase("Zeros");
                params.erase("Poles");
                params.erase(nflow::kGain);
                params[nflow::kNum] = num;
                params[nflow::kDen] = den;
                b["type"] = "TransferFcn";
                continue;
            }
            if (b.contains("params") && b["params"].is_object() && b["params"].contains("subsystem")
                && b["params"]["subsystem"].is_object()) {
                Vars inner = vars;
                for (const auto& [k, v] : nflow::maskValues(b["params"])) {
                    inner[k] = v;
                }
                const std::string error = expandZeroPoles(b["params"]["subsystem"], inner, id);
                if (!error.empty()) {
                    return error;
                }
            }
        }
        return std::string();
    }
    //=========================================================================
    // The Port numbers of the Inport and Outport blocks of every level (the
    // model, each subsystem content) are integers from 1, each used once: the
    // ports of a level follow their Port order (nflow::portBlocks); and the
    // engine handles the mask of every block (nflow::maskUnsupported). Returns
    // the diagnostic of the first level where it is not so.
    std::string
    applyPortNumbers(const json& diagram, const std::string& path = std::string())
    {
        if (!diagram.is_object() || !diagram.contains("blocks") || !diagram["blocks"].is_array()) {
            return std::string();
        }
        const std::string where = path.empty() ? std::string() : " of the subsystem '" + path + "'";
        for (const bool inputs : { true, false }) {
            const std::string error = nflow::checkPortNumbers(diagram, inputs, where);
            if (!error.empty()) {
                return error;
            }
        }
        for (const json& b : diagram["blocks"]) {
            if (!b.is_object() || !b.contains("params") || !b["params"].is_object()) {
                continue;
            }
            const json& params = b["params"];
            const std::string id = b.value("id", std::string());
            const std::string maskError
                = nflow::maskUnsupported(params, path.empty() ? id : path + "/" + id);
            if (!maskError.empty()) {
                return maskError;
            }
            if (!params.contains("subsystem") || !params["subsystem"].is_object()) {
                continue;
            }
            const std::string error
                = applyPortNumbers(params["subsystem"], path.empty() ? id : path + "/" + id);
            if (!error.empty()) {
                return error;
            }
        }
        return std::string();
    }
    //=========================================================================
    bool
    resolveModelReference(json& b, const std::filesystem::path& baseDir, Pass& pass)
    {
        const std::string id = b.value("id", std::string());
        json& params = b["params"];
        const std::string name = (params.contains("ModelName") && params["ModelName"].is_string())
            ? trim(params["ModelName"].get<std::string>())
            : std::string();
        if (name.empty()) {
            pass.error = "model reference '" + id + "' names no model (ModelName)";
            return false;
        }
        std::filesystem::path file = std::filesystem::u8path(name);
        if (file.extension().empty()) {
            file += ".nflow";
        }
        if (file.is_relative() && !baseDir.empty()) {
            file = baseDir / file;
        }
        std::error_code ec;
        const std::filesystem::path canon = std::filesystem::weakly_canonical(file, ec);
        const std::string key = (ec ? file : canon).u8string();
        if (std::find(pass.chain.begin(), pass.chain.end(), key) != pass.chain.end()) {
            pass.error = "model reference '" + id + "': the model references itself ("
                + file.filename().u8string() + ")";
            return false;
        }
        std::ifstream in(file, std::ios::binary);
        if (!in) {
            pass.error = "model reference '" + id + "': model not found: " + file.u8string();
            return false;
        }
        std::stringstream text;
        text << in.rdbuf();
        json model;
        try {
            model = json::parse(text.str());
        } catch (const std::exception& ex) {
            pass.error = "model reference '" + id + "': invalid model file: " + ex.what();
            return false;
        }
        if (!model.is_object() || !model.contains("blocks")) {
            pass.error = "model reference '" + id + "': the file holds no model";
            return false;
        }
        std::string formatError;
        if (!migrateDiagram(model, formatError)) {
            pass.error = "model reference '" + id + "': " + formatError;
            return false;
        }
        // The referenced model's numeric variables are its own scope, with the
        // instance values of ParameterArguments.
        Vars own;
        addTypedParameters(model, own);
        if (model.contains(nflow::kVariables) && model[nflow::kVariables].is_object()) {
            for (const auto& [k, val] : model[nflow::kVariables].items()) {
                flattenDashboardVariable(k, val, own);
            }
        }
        if (params.contains("ParameterArguments") && params["ParameterArguments"].is_object()) {
            for (const auto& [k, val] : params["ParameterArguments"].items()) {
                if (val.is_number()) {
                    own[k] = val.get<double>();
                }
            }
        }
        json scope = json::object();
        for (const auto& [name, value] : nflow::maskValues(params)) {
            scope[name] = value;
        }
        for (const auto& [k, val] : own) {
            if (!scope.contains(k)) {
                scope[k] = val;
            }
        }
        json sub = json::object();
        sub["blocks"] = model["blocks"];
        sub["connections"] = model.contains("connections") ? model["connections"] : json::array();
        if (model.contains("busTypes")) {
            sub["busTypes"] = model["busTypes"];
        }
        // The block ports are the Inport / Outport blocks of the referenced
        // model, in Port order, as for every subsystem.
        // Nested structural blocks of the referenced model resolve against its
        // own folder and variables.
        Vars inner = own;
        pass.chain.push_back(key);
        const bool ok = resolveLevel(sub, inner, file.parent_path(), pass);
        pass.chain.pop_back();
        if (!ok) {
            return false;
        }
        params["subsystem"] = sub;
        if (!scope.empty()) {
            params[nflow::kMask] = nflow::makeEditMask(scope);
        }
        params["ReferencedModel"] = file.u8string();
        b["type"] = "SubSystem";
        return true;
    }
    //=========================================================================
    bool
    resolveLevel(json& diagram, const Vars& vars, const std::filesystem::path& baseDir, Pass& pass)
    {
        if (!diagram.contains("blocks") || !diagram["blocks"].is_array()) {
            return true;
        }
        for (json& b : diagram["blocks"]) {
            if (!b.is_object() || !b.contains("type") || !b["type"].is_string()) {
                continue;
            }
            if (!b.contains("params") || !b["params"].is_object()) {
                b["params"] = json::object();
            }
            const std::string type = b["type"].get<std::string>();
            if (type == "variantSubsystem" && !resolveVariant(b, vars, pass)) {
                return false;
            }
            if (type == "ModelReference") {
                if (!resolveModelReference(b, baseDir, pass)) {
                    return false;
                }
                continue; // already resolved at its own level
            }
            json& params = b["params"];
            if (params.contains("subsystem") && params["subsystem"].is_object()) {
                Vars inner = vars;
                for (const auto& [k, val] : nflow::maskValues(params)) {
                    inner[k] = val;
                }
                if (!resolveLevel(params["subsystem"], inner, baseDir, pass)) {
                    return false;
                }
            }
        }
        return true;
    }
    //=========================================================================
    // Data stores. A DataStoreMemory is visible in its level and in the levels
    // below it; a DataStoreRead or DataStoreWrite uses the nearest memory of its
    // name up its hierarchy. Each of the three blocks gets the hidden parameters
    //   __dsKey   the identity of its memory (its name at the model level,
    //             name@path below), the key of the simulation store;
    //   __dsInit  the initial value of the memory as a list (its width);
    //   __dsField the base name of the generated state field (ds_<name> at the
    //             model level), unique in the model.
    struct DataStoreMemoryInfo
    {
        std::string key;
        json init;
        int depth = 0;
        std::vector<json*> users; // the params of the memory and of its readers / writers
    };
    //=========================================================================
    struct DataStorePass
    {
        std::vector<std::unique_ptr<DataStoreMemoryInfo>> memories;
        std::vector<std::unordered_map<std::string, DataStoreMemoryInfo*>> scopes;
        std::string error;
    };
    //=========================================================================
    std::string
    dataStoreNameOf(const json& params)
    {
        if (params.is_object() && params.contains("DataStoreName")
            && params["DataStoreName"].is_string()) {
            return params["DataStoreName"].get<std::string>();
        }
        return "A";
    }
    //=========================================================================
    // InitialValue as a list of numbers: a number, a list, or a text evaluated
    // on the variables of the memory's level. Returns false when it is not one.
    bool
    dataStoreInitialValue(const json& params, const Vars& vars, json& out)
    {
        out = json::array();
        if (!params.is_object() || !params.contains("InitialValue")
            || params["InitialValue"].is_null()) {
            out.push_back(0.0);
            return true;
        }
        const json& v = params["InitialValue"];
        std::vector<double> values;
        if (v.is_number()) {
            values.push_back(v.get<double>());
        } else if (v.is_array()) {
            const json flat = (v.size() == 1 && v[0].is_array()) ? v[0] : v;
            for (const json& e : flat) {
                if (!e.is_number()) {
                    return false;
                }
                values.push_back(e.get<double>());
            }
        } else if (v.is_string()) {
            try {
                values = Nelson::NFlow::evalExpressionArray(v.get<std::string>(), vars).data;
            } catch (const std::exception&) {
                return false;
            }
        } else {
            return false;
        }
        if (values.empty()) {
            return false;
        }
        for (double x : values) {
            if (std::isnan(x)) {
                return false;
            }
            out.push_back(x);
        }
        return true;
    }
    //=========================================================================
    bool
    resolveDataStoreLevel(
        json& diagram, const Vars& vars, const std::string& path, int depth, DataStorePass& pass)
    {
        if (!diagram.is_object() || !diagram.contains("blocks") || !diagram["blocks"].is_array()) {
            return true;
        }
        // The memories of this level.
        std::unordered_map<std::string, DataStoreMemoryInfo*> scope;
        std::unordered_map<std::string, std::string> declaredBy;
        for (json& b : diagram["blocks"]) {
            if (!b.is_object() || b.value("type", std::string()) != "DataStoreMemory") {
                continue;
            }
            if (!b.contains("params") || !b["params"].is_object()) {
                b["params"] = json::object();
            }
            json& params = b["params"];
            const std::string leaf = b.value("id", std::string());
            const std::string id = path.empty() ? leaf : path + "/" + leaf;
            const std::string name = dataStoreNameOf(params);
            auto dup = declaredBy.find(name);
            if (dup != declaredBy.end()) {
                pass.error = "dataStoreDuplicate: block '" + id
                    + "' (DataStoreMemory): the data store '" + name
                    + "' is already declared at this level by '" + dup->second + "'";
                return false;
            }
            declaredBy.emplace(name, leaf);
            auto info = std::make_unique<DataStoreMemoryInfo>();
            info->key = path.empty() ? name : name + "@" + path;
            info->depth = depth;
            if (!dataStoreInitialValue(params, vars, info->init)) {
                pass.error = "invalidParameter: block '" + id + "' (DataStoreMemory): InitialValue "
                    + params["InitialValue"].dump() + " is not a number or a list of numbers";
                return false;
            }
            info->users.push_back(&params);
            scope.emplace(name, info.get());
            pass.memories.push_back(std::move(info));
        }
        pass.scopes.push_back(scope);
        // The readers and writers of this level, then the levels below.
        for (json& b : diagram["blocks"]) {
            if (!b.is_object()) {
                continue;
            }
            const std::string type = b.value("type", std::string());
            const std::string leaf = b.value("id", std::string());
            const std::string id = path.empty() ? leaf : path + "/" + leaf;
            if (type == "DataStoreRead" || type == "DataStoreWrite") {
                if (!b.contains("params") || !b["params"].is_object()) {
                    b["params"] = json::object();
                }
                json& params = b["params"];
                const std::string name = dataStoreNameOf(params);
                DataStoreMemoryInfo* found = nullptr;
                for (auto s = pass.scopes.rbegin(); s != pass.scopes.rend() && !found; ++s) {
                    auto it = s->find(name);
                    if (it != s->end()) {
                        found = it->second;
                    }
                }
                if (!found) {
                    pass.error = "dataStoreNotFound: block '" + id + "' (" + type
                        + "): no DataStoreMemory named '" + name
                        + "' in its level or in a level above it";
                    return false;
                }
                found->users.push_back(&params);
                continue;
            }
            if (b.contains("params") && b["params"].is_object() && b["params"].contains("subsystem")
                && b["params"]["subsystem"].is_object()) {
                Vars inner = vars;
                for (const auto& [k, v] : nflow::maskValues(b["params"])) {
                    inner[k] = v;
                }
                if (!resolveDataStoreLevel(b["params"]["subsystem"], inner, id, depth + 1, pass)) {
                    return false;
                }
            }
        }
        pass.scopes.pop_back();
        return true;
    }
    //=========================================================================
    std::string
    sanitizedField(const std::string& text)
    {
        std::string field;
        for (char c : text) {
            field += (std::isalnum(static_cast<unsigned char>(c)) != 0) ? c : '_';
        }
        return field;
    }
    //=========================================================================
    std::string
    resolveDataStores(json& diagram, const Vars& vars)
    {
        DataStorePass pass;
        if (!resolveDataStoreLevel(diagram, vars, std::string(), 0, pass)) {
            return pass.error;
        }
        // Generated field names: the model-level memories first, so that each
        // keeps ds_<name>; a name already taken gets a numbered suffix. A vector
        // memory uses <field>__e<k> per element (NFlowVectorExpand).
        std::vector<DataStoreMemoryInfo*> order;
        for (auto& m : pass.memories) {
            order.push_back(m.get());
        }
        std::stable_sort(order.begin(), order.end(),
            [](const DataStoreMemoryInfo* a, const DataStoreMemoryInfo* b) {
                return a->depth < b->depth;
            });
        std::set<std::string> taken;
        for (DataStoreMemoryInfo* m : order) {
            const std::string base = "ds_" + sanitizedField(m->key);
            const size_t width = m->init.size();
            auto names = [width](const std::string& f) {
                std::vector<std::string> list;
                if (width <= 1) {
                    list.push_back(f);
                } else {
                    for (size_t k = 0; k < width; ++k) {
                        list.push_back(f + "__e" + std::to_string(k));
                    }
                }
                return list;
            };
            std::string field = base;
            for (int n = 2;; ++n) {
                bool free = true;
                for (const auto& f : names(field)) {
                    free = free && taken.count(f) == 0;
                }
                if (free) {
                    break;
                }
                field = base + "_" + std::to_string(n);
            }
            for (const auto& f : names(field)) {
                taken.insert(f);
            }
            for (json* params : m->users) {
                (*params)["__dsKey"] = m->key;
                (*params)["__dsInit"] = m->init;
                (*params)["__dsField"] = field;
            }
        }
        return std::string();
    }
    //=========================================================================
    bool
    hasStructuralBlock(const json& diagram)
    {
        if (!diagram.contains("blocks") || !diagram["blocks"].is_array()) {
            return false;
        }
        for (const json& b : diagram["blocks"]) {
            if (!b.is_object()) {
                continue;
            }
            const std::string type = b.value("type", std::string());
            if (type == "variantSubsystem" || type == "ModelReference") {
                return true;
            }
            if (b.contains("params") && b["params"].is_object() && b["params"].contains("subsystem")
                && hasStructuralBlock(b["params"]["subsystem"])) {
                return true;
            }
        }
        return false;
    }
    //=========================================================================
} // namespace
//=============================================================================
bool
evalVariantCondition(const std::string& condition, const Vars& variables)
{
    Vars v = variables;
    v.emplace("true", 1.0);
    v.emplace("false", 0.0);
    return evalOr(condition, v);
}
//=============================================================================
std::string
applyStructuralBlocks(json& diagram)
{
    if (!diagram.is_object() || !hasStructuralBlock(diagram)) {
        return std::string();
    }
    Vars vars = numericVariables(diagram, Vars());
    addTypedParameters(diagram, vars);
    std::filesystem::path baseDir;
    if (diagram.contains("baseDir") && diagram["baseDir"].is_string()) {
        baseDir = std::filesystem::u8path(diagram["baseDir"].get<std::string>());
    }
    Pass pass;
    if (!resolveLevel(diagram, vars, baseDir, pass)) {
        return pass.error;
    }
    return std::string();
}
//=============================================================================
// "on": the block and every connection touching it are removed. "through": the block
// is bypassed (the source of its input port 0 feeds what its output port 0 drove),
// then removed. A missing or commented source drops the outgoing link.
void
applyCommentedBlocks(json& diagram)
{
    if (!diagram.contains("blocks") || !diagram["blocks"].is_array()) {
        return;
    }
    json& blocks = diagram["blocks"];
    if (!diagram.contains("connections") || !diagram["connections"].is_array()) {
        diagram["connections"] = json::array();
    }
    json& conns = diagram["connections"];
    for (auto& b : blocks) {
        if (b.contains("params") && b["params"].is_object() && b["params"].contains("subsystem")
            && b["params"]["subsystem"].is_object()) {
            applyCommentedBlocks(b["params"]["subsystem"]);
        }
    }
    std::unordered_map<std::string, std::string> mode; // id -> "on"|"through"
    for (auto& b : blocks) {
        if (b.contains("params") && b["params"].is_object() && b["params"].contains("Commented")
            && b["params"]["Commented"].is_string()) {
            const std::string c = b["params"]["Commented"].get<std::string>();
            if (c == "on" || c == "through") {
                mode[b.value("id", std::string())] = c;
            }
        }
    }
    if (mode.empty()) {
        return;
    }
    for (const auto& kv : mode) {
        if (kv.second != "through") {
            continue;
        }
        std::string srcFrom;
        int srcIdx = 0;
        bool haveSrc = false;
        for (const auto& c : conns) {
            if (c.value("to", std::string()) == kv.first && c.value("toIndex", -1) == 0) {
                srcFrom = c.value("from", std::string());
                srcIdx = c.value("fromIndex", 0);
                haveSrc = true;
                break;
            }
        }
        for (auto& c : conns) {
            if (c.value("from", std::string()) == kv.first && c.value("fromIndex", -1) == 0) {
                if (haveSrc && mode.find(srcFrom) == mode.end()) {
                    c["from"] = srcFrom;
                    c["fromIndex"] = srcIdx;
                }
            }
        }
    }
    json keptConns = json::array();
    for (const auto& c : conns) {
        if (mode.count(c.value("from", std::string())) != 0
            || mode.count(c.value("to", std::string())) != 0) {
            continue;
        }
        keptConns.push_back(c);
    }
    conns = std::move(keptConns);
    json keptBlocks = json::array();
    for (auto& b : blocks) {
        if (mode.count(b.value("id", std::string())) == 0) {
            keptBlocks.push_back(b);
        }
    }
    blocks = std::move(keptBlocks);
}
std::string
resolveDiagramStructure(json& diagram)
{
    // Commented blocks first, so that a commented variant or model reference is
    // never resolved (its file may not exist); then again on the resolved
    // content, which brings the commented blocks of the active variants and of
    // the referenced models. The document is first brought to the current
    // format (a refused format stops here).
    std::string formatError;
    if (!migrateDiagram(diagram, formatError)) {
        return formatError;
    }
    applyCommentedBlocks(diagram);
    const std::string error = applyStructuralBlocks(diagram);
    if (!error.empty()) {
        return error;
    }
    applyCommentedBlocks(diagram);
    const std::string portError = applyPortNumbers(diagram);
    if (!portError.empty()) {
        return portError;
    }
    Vars vars = numericVariables(diagram, Vars());
    addTypedParameters(diagram, vars);
    const std::string zeroPoleError = expandZeroPoles(diagram, vars, std::string());
    if (!zeroPoleError.empty()) {
        return zeroPoleError;
    }
    const std::string dataStoreError = resolveDataStores(diagram, vars);
    if (!dataStoreError.empty()) {
        return dataStoreError;
    }
    return resolveSampleTimes(diagram, vars, std::string());
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
