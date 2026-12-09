//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NFlowSchemaValidator.hpp"
#include "SimEngineRuntime.hpp"
#include "BlockTypeRenames.hpp"
#include "NFlowBlockCatalog.hpp"
#include "NFlowStandardSpelling.hpp"
#include <cmath>
#include <regex>
#include <set>
#include <stdexcept>
//=============================================================================
using json = nlohmann::json;
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
namespace {
    //=========================================================================
    const std::set<std::string>&
    checkKeywords()
    {
        static const std::set<std::string> keys = { "$ref", "type", "const", "enum", "oneOf",
            "required", "properties", "additionalProperties", "items", "minItems", "maxItems",
            "minLength", "minimum", "exclusiveMinimum", "maximum", "pattern" };
        return keys;
    }
    //=========================================================================
    const std::set<std::string>&
    annotationKeywords()
    {
        static const std::set<std::string> keys
            = { "$schema", "$id", "$defs", "title", "description", "$comment" };
        return keys;
    }
    //=========================================================================
    std::string
    escapePointerToken(const std::string& token)
    {
        std::string out;
        for (char c : token) {
            if (c == '~') {
                out += "~0";
            } else if (c == '/') {
                out += "~1";
            } else {
                out += c;
            }
        }
        return out;
    }
    //=========================================================================
    std::string
    typeName(const json& v)
    {
        switch (v.type()) {
        case json::value_t::object:
            return "an object";
        case json::value_t::array:
            return "an array";
        case json::value_t::string:
            return "a string";
        case json::value_t::boolean:
            return "a boolean";
        case json::value_t::null:
            return "null";
        default:
            return "a number";
        }
    }
    //=========================================================================
    bool
    isInteger(const json& v)
    {
        if (v.is_number_integer()) {
            return true;
        }
        if (v.is_number_float()) {
            const double d = v.get<double>();
            return std::isfinite(d) && std::floor(d) == d;
        }
        return false;
    }
    //=========================================================================
    bool
    hasType(const json& v, const std::string& t)
    {
        if (t == "object") {
            return v.is_object();
        }
        if (t == "array") {
            return v.is_array();
        }
        if (t == "string") {
            return v.is_string();
        }
        if (t == "boolean") {
            return v.is_boolean();
        }
        if (t == "null") {
            return v.is_null();
        }
        if (t == "number") {
            return v.is_number();
        }
        if (t == "integer") {
            return isInteger(v);
        }
        throw std::invalid_argument("unknown schema type '" + t + "'");
    }
    //=========================================================================
    std::string
    shortValue(const json& v)
    {
        std::string s = v.dump();
        if (s.size() > 60) {
            s = s.substr(0, 57) + "...";
        }
        return s;
    }
    //=========================================================================
    class Validator
    {
    public:
        Validator(const json& root, size_t maxFindings) : m_root(root), m_max(maxFindings) { }
        //=====================================================================
        void
        check(const json& value, const json& schema, const std::string& path)
        {
            if (full()) {
                return;
            }
            if (schema.is_boolean()) {
                if (!schema.get<bool>()) {
                    add(path, "this value is not allowed");
                }
                return;
            }
            if (!schema.is_object()) {
                throw std::invalid_argument("a schema must be an object or a boolean");
            }
            for (const auto& [key, unused] : schema.items()) {
                (void)unused;
                if (!checkKeywords().count(key) && !annotationKeywords().count(key)) {
                    throw std::invalid_argument("unsupported schema keyword '" + key + "'");
                }
            }
            if (schema.contains("$ref")) {
                check(value, resolve(schema["$ref"].get<std::string>()), path);
            }
            if (schema.contains("type") && !checkType(value, schema["type"], path)) {
                return;
            }
            if (schema.contains("const") && value != schema["const"]) {
                add(path, "expected " + shortValue(schema["const"]) + ", got " + shortValue(value));
            }
            if (schema.contains("enum")) {
                bool found = false;
                std::string allowed;
                for (const auto& e : schema["enum"]) {
                    if (value == e) {
                        found = true;
                    }
                    allowed += (allowed.empty() ? "" : ", ") + shortValue(e);
                }
                if (!found) {
                    add(path, shortValue(value) + " is not one of: " + allowed);
                }
            }
            if (schema.contains("oneOf")) {
                checkOneOf(value, schema["oneOf"], path);
            }
            if (value.is_object()) {
                checkObject(value, schema, path);
            } else if (value.is_array()) {
                checkArray(value, schema, path);
            } else if (value.is_string()) {
                checkString(value.get<std::string>(), schema, path);
            } else if (value.is_number()) {
                checkNumber(value.get<double>(), schema, path);
            }
        }
        //=====================================================================
        std::vector<ModelFinding> findings;

    private:
        const json& m_root;
        size_t m_max;
        //=====================================================================
        bool
        full() const
        {
            return findings.size() >= m_max;
        }
        //=====================================================================
        void
        add(const std::string& path, const std::string& message)
        {
            if (!full()) {
                findings.push_back({ path, message });
            }
        }
        //=====================================================================
        const json&
        resolve(const std::string& ref)
        {
            if (ref.rfind("#", 0) != 0) {
                throw std::invalid_argument("only local references are supported: '" + ref + "'");
            }
            const std::string pointer = ref.substr(1);
            try {
                return m_root.at(json::json_pointer(pointer));
            } catch (const std::exception&) {
                throw std::invalid_argument("unresolved schema reference '" + ref + "'");
            }
        }
        //=====================================================================
        // A schema with its $ref followed (a branch of oneOf is often one).
        const json&
        dereference(const json& schema)
        {
            const json* s = &schema;
            for (int depth = 0; s->is_object() && s->contains("$ref"); ++depth) {
                if (depth > 32) {
                    throw std::invalid_argument("schema references form a cycle");
                }
                s = &resolve((*s)["$ref"].get<std::string>());
            }
            return *s;
        }
        //=====================================================================
        // The property whose value selects the branch of a oneOf ("type",
        // "kind"...): a property every branch declares with a const. Empty when
        // the branches have no such property.
        std::string
        discriminator(const json& branches)
        {
            std::string key;
            for (const auto& b : branches) {
                const json& branch = dereference(b);
                if (!branch.is_object() || !branch.contains("properties")) {
                    return {};
                }
                std::string found;
                for (const auto& [name, sub] : branch["properties"].items()) {
                    const json& s = dereference(sub);
                    if (s.is_object() && s.contains("const")) {
                        found = name;
                        break;
                    }
                }
                if (found.empty() || (!key.empty() && found != key)) {
                    return {};
                }
                key = found;
            }
            return key;
        }
        //=====================================================================
        // oneOf: the value matches exactly one branch. When it matches none, the
        // branch its discriminating property selects gives the findings, so a
        // message names the faulty key, not only "no branch matches".
        void
        checkOneOf(const json& value, const json& branches, const std::string& path)
        {
            if (!branches.is_array() || branches.empty()) {
                throw std::invalid_argument("'oneOf' must be a non-empty array");
            }
            std::vector<std::vector<ModelFinding>> results;
            size_t matches = 0;
            for (const auto& b : branches) {
                Validator sub(m_root, m_max);
                sub.check(value, b, path);
                if (sub.findings.empty()) {
                    ++matches;
                }
                results.push_back(std::move(sub.findings));
            }
            if (matches == 1) {
                return;
            }
            if (matches > 1) {
                add(path, "matches more than one of the allowed forms");
                return;
            }
            const std::string key = discriminator(branches);
            if (!key.empty() && value.is_object()) {
                std::string allowed;
                for (size_t k = 0; k < branches.size(); ++k) {
                    const json& selector = dereference(dereference(branches[k])["properties"][key]);
                    if (value.contains(key) && value[key] == selector["const"]) {
                        for (const auto& f : results[k]) {
                            add(f.path, f.message);
                        }
                        return;
                    }
                    allowed += (allowed.empty() ? "" : ", ") + shortValue(selector["const"]);
                }
                if (!value.contains(key)) {
                    add(path, "missing required key '" + key + "' (one of: " + allowed + ")");
                } else {
                    add(path + "/" + escapePointerToken(key),
                        shortValue(value[key]) + " is not one of: " + allowed);
                }
                return;
            }
            // No discriminating property: the closest branch gives the findings.
            size_t best = 0;
            for (size_t k = 1; k < results.size(); ++k) {
                if (results[k].size() < results[best].size()) {
                    best = k;
                }
            }
            for (const auto& f : results[best]) {
                add(f.path, f.message);
            }
        }
        //=====================================================================
        bool
        checkType(const json& value, const json& type, const std::string& path)
        {
            std::vector<std::string> names;
            if (type.is_string()) {
                names.push_back(type.get<std::string>());
            } else if (type.is_array()) {
                for (const auto& t : type) {
                    names.push_back(t.get<std::string>());
                }
            }
            for (const auto& n : names) {
                if (hasType(value, n)) {
                    return true;
                }
            }
            auto phrase = [](const std::string& n) -> std::string {
                if (n == "integer" || n == "object" || n == "array") {
                    return "an " + n;
                }
                return n == "null" ? n : "a " + n;
            };
            std::string expected;
            for (size_t k = 0; k < names.size(); ++k) {
                expected
                    += (k == 0 ? "" : (k + 1 == names.size() ? " or " : ", ")) + phrase(names[k]);
            }
            add(path, "expected " + expected + ", got " + typeName(value));
            return false;
        }
        //=====================================================================
        void
        checkObject(const json& value, const json& schema, const std::string& path)
        {
            if (schema.contains("required")) {
                for (const auto& r : schema["required"]) {
                    const std::string key = r.get<std::string>();
                    if (!value.contains(key)) {
                        add(path, "missing required key '" + key + "'");
                    }
                }
            }
            const json* props = schema.contains("properties") ? &schema["properties"] : nullptr;
            const json* extra = schema.contains("additionalProperties")
                ? &schema["additionalProperties"]
                : nullptr;
            for (const auto& [key, v] : value.items()) {
                const std::string sub = path + "/" + escapePointerToken(key);
                if (props && props->contains(key)) {
                    check(v, (*props)[key], sub);
                } else if (extra) {
                    if (extra->is_boolean()) {
                        if (!extra->get<bool>()) {
                            add(path, "unknown key '" + key + "'");
                        }
                    } else {
                        check(v, *extra, sub);
                    }
                }
            }
        }
        //=====================================================================
        void
        checkArray(const json& value, const json& schema, const std::string& path)
        {
            if (schema.contains("minItems") && value.size() < schema["minItems"].get<size_t>()) {
                add(path,
                    "expected at least " + std::to_string(schema["minItems"].get<size_t>())
                        + " items, got " + std::to_string(value.size()));
            }
            if (schema.contains("maxItems") && value.size() > schema["maxItems"].get<size_t>()) {
                add(path,
                    "expected at most " + std::to_string(schema["maxItems"].get<size_t>())
                        + " items, got " + std::to_string(value.size()));
            }
            if (schema.contains("items")) {
                for (size_t k = 0; k < value.size() && !full(); ++k) {
                    check(value[k], schema["items"], path + "/" + std::to_string(k));
                }
            }
        }
        //=====================================================================
        void
        checkString(const std::string& s, const json& schema, const std::string& path)
        {
            if (schema.contains("minLength") && s.size() < schema["minLength"].get<size_t>()) {
                add(path, s.empty() ? "expected a non-empty string" : "string too short");
            }
            if (schema.contains("pattern")) {
                const std::regex re(schema["pattern"].get<std::string>(), std::regex::ECMAScript);
                if (!std::regex_search(s, re)) {
                    add(path,
                        "\"" + s + "\" does not match the pattern "
                            + schema["pattern"].get<std::string>());
                }
            }
        }
        //=====================================================================
        void
        checkNumber(double d, const json& schema, const std::string& path)
        {
            if (schema.contains("minimum") && d < schema["minimum"].get<double>()) {
                add(path, "expected a value of at least " + shortValue(schema["minimum"]));
            }
            if (schema.contains("exclusiveMinimum")
                && !(d > schema["exclusiveMinimum"].get<double>())) {
                add(path,
                    "expected a value greater than " + shortValue(schema["exclusiveMinimum"]));
            }
            if (schema.contains("maximum") && d > schema["maximum"].get<double>()) {
                add(path, "expected a value of at most " + shortValue(schema["maximum"]));
            }
        }
    };
    //=========================================================================
    void
    collectUnsupported(const json& schema, std::set<std::string>& out)
    {
        if (!schema.is_object()) {
            return;
        }
        for (const auto& [key, v] : schema.items()) {
            if (!checkKeywords().count(key) && !annotationKeywords().count(key)) {
                out.insert(key);
            }
        }
        if (schema.contains("$defs") && schema["$defs"].is_object()) {
            for (const auto& [k, v] : schema["$defs"].items()) {
                (void)k;
                collectUnsupported(v, out);
            }
        }
        if (schema.contains("properties") && schema["properties"].is_object()) {
            for (const auto& [k, v] : schema["properties"].items()) {
                (void)k;
                collectUnsupported(v, out);
            }
        }
        if (schema.contains("items")) {
            collectUnsupported(schema["items"], out);
        }
        if (schema.contains("additionalProperties")) {
            collectUnsupported(schema["additionalProperties"], out);
        }
        if (schema.contains("oneOf") && schema["oneOf"].is_array()) {
            for (const auto& branch : schema["oneOf"]) {
                collectUnsupported(branch, out);
            }
        }
    }
    //=========================================================================
} // namespace
//=============================================================================
std::vector<ModelFinding>
validateJsonSchema(const json& document, const json& schema, size_t maxFindings)
{
    Validator v(schema, maxFindings);
    v.check(document, schema, "");
    return v.findings;
}
//=============================================================================
std::vector<std::string>
unsupportedSchemaKeywords(const json& schema)
{
    std::set<std::string> keys;
    collectUnsupported(schema, keys);
    return std::vector<std::string>(keys.begin(), keys.end());
}
//=============================================================================
// Calls visit(block, blockPath) for every block of the diagram, of its
// subsystems and of its variant choices.
template <typename Visit>
static void
forEachBlock(const json& diagram, const std::string& path, const Visit& visit)
{
    if (!diagram.is_object() || !diagram.contains("blocks") || !diagram["blocks"].is_array()) {
        return;
    }
    const json& blocks = diagram["blocks"];
    for (size_t k = 0; k < blocks.size(); ++k) {
        const json& block = blocks[k];
        if (!block.is_object()) {
            continue;
        }
        const std::string blockPath = path + "/blocks/" + std::to_string(k);
        visit(block, blockPath);
        if (!block.contains("params") || !block["params"].is_object()) {
            continue;
        }
        const json& params = block["params"];
        if (params.contains("subsystem")) {
            forEachBlock(params["subsystem"], blockPath + "/params/subsystem", visit);
        }
        if (params.contains("Variants") && params["Variants"].is_array()) {
            for (size_t v = 0; v < params["Variants"].size(); ++v) {
                const json& choice = params["Variants"][v];
                if (choice.is_object() && choice.contains("subsystem")) {
                    forEachBlock(choice["subsystem"],
                        blockPath + "/params/Variants/" + std::to_string(v) + "/subsystem", visit);
                }
            }
        }
    }
}
//=============================================================================
// Blocks whose type is an old type name (renamed to the standard name).
static void
findRenamedBlockTypes(const json& diagram, std::vector<ModelFinding>& out)
{
    forEachBlock(diagram, "", [&out](const json& block, const std::string& blockPath) {
        if (block.contains("type") && block["type"].is_string()) {
            const std::string message = renamedBlockTypeMessage(block["type"].get<std::string>());
            if (!message.empty()) {
                out.push_back({ blockPath + "/type", message });
            }
        }
    });
}
//=============================================================================
static std::string
lowerAscii(std::string text)
{
    for (char& c : text) {
        if (c >= 'A' && c <= 'Z') {
            c = static_cast<char>(c - 'A' + 'a');
        }
    }
    return text;
}
//=============================================================================
// The violation of a parameter value against the kind its block declares in
// the library manifest (paramSpecs), or "" when the value conforms.
static std::string
paramSpecViolation(
    const std::string& type, const std::string& name, const json& value, const json& spec)
{
    if (!spec.is_object()) {
        return {};
    }
    const std::string kind = spec.value("kind", std::string());
    const std::string subject = "Parameter '" + name + "' of the " + type + " block";
    if (kind == "enum") {
        if (!spec.contains("values") || !spec["values"].is_array()) {
            return {};
        }
        std::string list;
        const bool caseInsensitive = spec.value("caseInsensitive", false);
        const std::string wanted = value.is_string()
            ? (caseInsensitive ? lowerAscii(value.get<std::string>()) : value.get<std::string>())
            : std::string();
        for (const auto& allowed : spec["values"]) {
            if (!allowed.is_string()) {
                continue;
            }
            const std::string text = allowed.get<std::string>();
            if (value.is_string() && (caseInsensitive ? lowerAscii(text) : text) == wanted) {
                return {};
            }
            list += (list.empty() ? "'" : ", '") + text + "'";
        }
        // A historic spelling names the value of the de facto standard to use.
        const std::string hint = value.is_string()
            ? nflow::standardSpellingHint(type, name, value.get<std::string>())
            : std::string();
        return subject + " is " + value.dump() + (hint.empty() ? std::string() : ": " + hint)
            + "; expected one of " + list + ".";
    }
    if (kind == "string") {
        // allowNumber: a count given as a number is also accepted (the
        // number of inputs of Sum and Product, or their list of signs).
        if (value.is_string() || (spec.value("allowNumber", false) && value.is_number())) {
            return {};
        }
        return spec.value("allowNumber", false) ? subject + " must be text or a number."
                                                : subject + " must be text.";
    }
    if (kind == "boolean") {
        // A checkbox: true or false, 1 or 0, or the text 'on' or 'off'.
        if (value.is_boolean()) {
            return {};
        }
        if (value.is_number() && (value.get<double>() == 0.0 || value.get<double>() == 1.0)) {
            return {};
        }
        if (value.is_string()) {
            const std::string text = lowerAscii(value.get<std::string>());
            if (text == "on" || text == "off") {
                return {};
            }
        }
        return subject + " is " + value.dump() + "; expected true or false ('on' or 'off').";
    }
    if (kind == "expression") {
        return value.is_object() ? subject + " must be a number, an array or an expression text."
                                 : std::string();
    }
    return {};
}
//=============================================================================
// Block parameters checked against the kinds declared by the library
// manifests (only the block types the catalog knows, only declared params).
static void
findParamSpecViolations(const json& diagram, std::vector<ModelFinding>& out)
{
    const NFlowBlockCatalog& catalog = NFlowBlockCatalog::instance();
    forEachBlock(diagram, "", [&](const json& block, const std::string& blockPath) {
        if (!block.contains("type") || !block["type"].is_string() || !block.contains("params")
            || !block["params"].is_object()) {
            return;
        }
        const std::string type = block["type"].get<std::string>();
        const BlockCatalogEntry* entry = catalog.find(type);
        if (entry == nullptr || !entry->paramSpecs.is_object()) {
            return;
        }
        for (const auto& [name, value] : block["params"].items()) {
            // A historic parameter name (Relay uHigh...) gives the standard one.
            const std::string renamed = nflow::standardParamName(type, name);
            if (!renamed.empty()) {
                out.push_back({ blockPath + "/params/" + name,
                    "Parameter '" + name + "' of the " + type
                        + " block is not a parameter of the de facto standard: use '" + renamed
                        + "'." });
                continue;
            }
            auto spec = entry->paramSpecs.find(name);
            if (spec == entry->paramSpecs.end() || value.is_null()) {
                continue;
            }
            const std::string message = paramSpecViolation(type, name, value, *spec);
            if (!message.empty()) {
                out.push_back({ blockPath + "/params/" + name, message });
            }
        }
    });
}
//=============================================================================
std::vector<ModelFinding>
validateModelDocument(const json& document, const json& schema)
{
    std::vector<ModelFinding> findings = validateJsonSchema(document, schema);
    findRenamedBlockTypes(document, findings);
    findParamSpecViolations(document, findings);
    if (document.is_object()) {
        const std::string structure = diagramStructureError(document);
        if (!structure.empty()) {
            findings.push_back({ "", structure });
        }
    }
    return findings;
}
//=============================================================================
// Names given twice in a list of objects (ports, pins): one finding per repeat.
static void
findDuplicateNames(const json& items, const std::string& path, const std::string& what,
    std::vector<ModelFinding>& out)
{
    if (!items.is_array()) {
        return;
    }
    std::set<std::string> seen;
    for (size_t k = 0; k < items.size(); ++k) {
        const json& item = items[k];
        if (!item.is_object() || !item.contains("name") || !item["name"].is_string()) {
            continue;
        }
        const std::string name = item["name"].get<std::string>();
        if (!seen.insert(name).second) {
            out.push_back({ path + "/" + std::to_string(k) + "/name",
                "two " + what + " share the name '" + name + "'" });
        }
    }
}
//=============================================================================
// What a schema cannot express in a library manifest: block types unique in
// the library, port and pin names unique in their block, an acausal block
// with its physical pins (and pins only on an acausal block), and the default
// value of each parameter of the kind its paramSpecs declare.
static void
findLibraryInconsistencies(const json& manifest, std::vector<ModelFinding>& out)
{
    if (!manifest.is_object() || !manifest.contains("blocks") || !manifest["blocks"].is_array()) {
        return;
    }
    const json& blocks = manifest["blocks"];
    std::set<std::string> types;
    for (size_t k = 0; k < blocks.size(); ++k) {
        const json& block = blocks[k];
        if (!block.is_object()) {
            continue;
        }
        const std::string blockPath = "/blocks/" + std::to_string(k);
        const std::string type = (block.contains("type") && block["type"].is_string())
            ? block["type"].get<std::string>()
            : std::string();
        if (!type.empty() && !types.insert(type).second) {
            out.push_back({ blockPath + "/type", "two blocks share the type '" + type + "'" });
        }
        if (block.contains("inputs")) {
            findDuplicateNames(block["inputs"], blockPath + "/inputs", "input ports", out);
        }
        if (block.contains("outputs")) {
            findDuplicateNames(block["outputs"], blockPath + "/outputs", "output ports", out);
        }
        const bool hasPins = block.contains("physicalPins") && block["physicalPins"].is_array()
            && !block["physicalPins"].empty();
        if (hasPins) {
            findDuplicateNames(
                block["physicalPins"], blockPath + "/physicalPins", "physical pins", out);
        }
        const bool acausal = block.contains("acausal") && block["acausal"].is_boolean()
            && block["acausal"].get<bool>();
        if (acausal && !hasPins) {
            out.push_back({ blockPath, "an acausal block declares its physicalPins" });
        } else if (hasPins && !acausal) {
            out.push_back({ blockPath + "/physicalPins",
                "physical pins belong to an acausal block (\"acausal\": true)" });
        }
        if (block.contains("defaultParams") && block["defaultParams"].is_object()
            && block.contains("paramSpecs") && block["paramSpecs"].is_object()) {
            const json& specs = block["paramSpecs"];
            for (const auto& [name, value] : block["defaultParams"].items()) {
                if (!specs.contains(name) || value.is_null()) {
                    continue;
                }
                const std::string message = paramSpecViolation(type, name, value, specs[name]);
                if (!message.empty()) {
                    out.push_back({ blockPath + "/defaultParams/" + escapePointerToken(name),
                        "default value: " + message });
                }
            }
        }
    }
}
//=============================================================================
std::vector<ModelFinding>
validateLibraryManifest(const json& manifest, const json& schema)
{
    std::vector<ModelFinding> findings = validateJsonSchema(manifest, schema);
    findLibraryInconsistencies(manifest, findings);
    return findings;
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
