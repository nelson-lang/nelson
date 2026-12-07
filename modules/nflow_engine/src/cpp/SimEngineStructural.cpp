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
#include <algorithm>
#include <cctype>
#include <filesystem>
#include <fstream>
#include <sstream>
#include <stdexcept>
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
                pass.error = "variant subsystem '" + id + "': no variant choice named '" + label
                    + "'";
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
        b["type"] = "subsystem";
        return true;
    }
    //=========================================================================
    bool
    resolveModelReference(json& b, const std::filesystem::path& baseDir, Pass& pass)
    {
        const std::string id = b.value("id", std::string());
        json& params = b["params"];
        const std::string name
            = (params.contains("ModelName") && params["ModelName"].is_string())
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
        migrateLegacyDiagram(model);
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
        if (params.contains("maskParameters") && params["maskParameters"].is_object()) {
            scope = params["maskParameters"];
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
        // The block ports are the external ports of the referenced model, in
        // port-number order (document order without a number).
        for (const char* side : { "externalInputs", "externalOutputs" }) {
            if (model.contains(side) && model[side].is_array() && !model[side].empty()) {
                sub[side] = model[side];
                continue;
            }
            const std::string want
                = std::string(side) == "externalInputs" ? "labelSource" : "labelSink";
            std::vector<std::pair<double, json>> ports;
            for (const json& mb : model["blocks"]) {
                if (!mb.is_object() || mb.value("type", std::string()) != want
                    || !mb.contains("params") || !mb["params"].is_object()) {
                    continue;
                }
                const json& mp = mb["params"];
                if (!mp.contains("isExternalPort") || !mp["isExternalPort"].is_boolean()
                    || !mp["isExternalPort"].get<bool>()) {
                    continue;
                }
                const std::string pid = mb.value("id", std::string());
                std::string pname = pid;
                if (mp.contains(nflow::kGotoTag) && mp[nflow::kGotoTag].is_string()) {
                    pname = mp[nflow::kGotoTag].get<std::string>();
                }
                const double order = (mp.contains("Port") && mp["Port"].is_number())
                    ? mp["Port"].get<double>()
                    : 1e9 + static_cast<double>(ports.size());
                ports.push_back({ order, json { { "id", pid }, { "name", pname } } });
            }
            std::stable_sort(ports.begin(), ports.end(),
                [](const auto& a, const auto& b) { return a.first < b.first; });
            json list = json::array();
            for (auto& p : ports) {
                list.push_back(p.second);
            }
            sub[side] = list;
        }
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
            params["maskParameters"] = scope;
        }
        params["ReferencedModel"] = file.u8string();
        b["type"] = "subsystem";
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
            if (type == "modelReference") {
                if (!resolveModelReference(b, baseDir, pass)) {
                    return false;
                }
                continue; // already resolved at its own level
            }
            json& params = b["params"];
            if (params.contains("subsystem") && params["subsystem"].is_object()) {
                Vars inner = vars;
                if (params.contains("maskParameters") && params["maskParameters"].is_object()) {
                    for (const auto& [k, val] : params["maskParameters"].items()) {
                        if (val.is_number()) {
                            inner[k] = val.get<double>();
                        }
                    }
                }
                if (!resolveLevel(params["subsystem"], inner, baseDir, pass)) {
                    return false;
                }
            }
        }
        return true;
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
            if (type == "variantSubsystem" || type == "modelReference") {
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
    migrateLegacyDiagram(diagram);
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
} // namespace Nelson::NFlow
//=============================================================================
