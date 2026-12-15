//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "FunctionDependencies.hpp"
#include <algorithm>
#include <cctype>
#include <functional>
#include <optional>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include "AstParser.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "Evaluator.hpp"
#include "FunctionResolution.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
#include "nlohmann/json.hpp"
//=============================================================================
namespace Nelson {
namespace {
    using Json = nlohmann::ordered_json;
    struct DependencyReference
    {
        std::string name;
        std::string kind;
        std::string origin = "body";
        std::string scope;
        FunctionResolutionRecord resolution;
        int32 line = 0;
        int32 column = 0;
        int64 startByte = -1;
        int64 endByte = -1;
    };
    struct LocalFunction
    {
        std::string name;
        std::string sourceName;
        int32 inputArity = 0;
        int32 outputArity = 0;
    };
    struct DependencyOptions
    {
        std::string source = "file";
        std::string sourceName;
        bool trace = false;
    };
    //=============================================================================
    ArrayOf
    cellVector(const ArrayOfVector& values)
    {
        ArrayOfMatrix rows;
        rows.push_back(values);
        return ArrayOf::cellArray(rows);
    }
    //=============================================================================
    ArrayOf
    referencesArray(const std::vector<DependencyReference>& references)
    {
        const stringVector fields = { "Name", "Kind", "Origin", "Scope", "Status", "QualifiedName",
            "FullPath", "StartByte", "EndByte", "Line", "Column", "Candidates", "Reason" };
        if (references.empty()) {
            Dimensions dimensions(0, 1);
            return ArrayOf::emptyStruct(fields, dimensions);
        }
        ArrayOfVector values[13];
        for (const auto& reference : references) {
            values[0] << ArrayOf::characterArray(reference.name);
            values[1] << ArrayOf::characterArray(reference.kind);
            values[2] << ArrayOf::characterArray(reference.origin);
            values[3] << ArrayOf::characterArray(reference.scope);
            values[4] << ArrayOf::characterArray(reference.resolution.status);
            values[5] << ArrayOf::characterArray(reference.resolution.qualifiedName);
            values[6] << ArrayOf::characterArray(reference.resolution.fullPath);
            values[7] << ArrayOf::int64Scalar(reference.startByte);
            values[8] << ArrayOf::int64Scalar(reference.endByte);
            values[9] << ArrayOf::int32Scalar(reference.line);
            values[10] << ArrayOf::int32Scalar(reference.column);
            values[11] << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(
                reference.resolution.candidates);
            values[12] << ArrayOf::characterArray(reference.resolution.reason);
        }
        ArrayOfVector fieldValues;
        for (auto& field : values) {
            fieldValues << cellVector(field);
        }
        return ArrayOf::structArray(fields, fieldValues);
    }
    //=============================================================================
    std::string
    stringField(const Json& value, const std::string& field)
    {
        const auto it = value.find(field);
        return it != value.end() && it->is_string() ? it->get<std::string>() : std::string();
    }
    //=============================================================================
    int32
    intField(const Json& value, const std::string& field)
    {
        const auto it = value.find(field);
        return it != value.end() && it->is_number_integer() ? it->get<int32>() : 0;
    }
    //=============================================================================
    int64
    int64Field(const Json& value, const std::string& field)
    {
        const auto it = value.find(field);
        return it != value.end() && it->is_number_integer() ? it->get<int64>() : -1;
    }
    //=============================================================================
    void
    collectAssignments(const Json& node, std::unordered_set<std::string>& names, size_t depth = 0)
    {
        if (!node.is_object() || depth > 2048) {
            return;
        }
        if (depth > 0 && stringField(node, "kind") == "Function") {
            return;
        }
        if (stringField(node, "kind") == "Assignment") {
            const auto children = node.find("children");
            if (children != node.end() && children->is_array() && !children->empty()) {
                const Json& target = children->front();
                if (stringField(target, "kind") == "Name") {
                    const std::string name = stringField(target, "text");
                    if (!name.empty()) {
                        names.insert(name);
                    }
                }
            }
        } else if (stringField(node, "kind") == "For") {
            const auto variable = node.find("variable");
            if (variable != node.end()) {
                const std::string name = stringField(*variable, "text");
                if (!name.empty()) {
                    names.insert(name);
                }
            }
        } else if (stringField(node, "kind") == "Global"
            || stringField(node, "kind") == "Persistent") {
            for (const auto& variable : node.value("names", Json::array())) {
                const std::string name = stringField(variable, "text");
                if (!name.empty()) {
                    names.insert(name);
                }
            }
        } else if (stringField(node, "kind") == "Name") {
            const Json children = node.value("children", Json::array());
            if (children.is_array() && !children.empty()
                && stringField(children.front(), "kind") == "Range") {
                const std::string name = stringField(node, "text");
                if (!name.empty()) {
                    names.insert(name);
                }
            }
        }
        for (auto it = node.begin(); it != node.end(); ++it) {
            if (it->is_object()) {
                collectAssignments(*it, names, depth + 1);
            } else if (it->is_array()) {
                for (const auto& child : *it) {
                    collectAssignments(child, names, depth + 1);
                }
            }
        }
    }
    //=============================================================================
    std::string
    functionHandleName(const std::string& text)
    {
        size_t position = text.find('@');
        if (position == std::string::npos || position + 1 >= text.size()) {
            return {};
        }
        std::string name = text.substr(position + 1);
        const size_t end = name.find_first_of("() \t\r\n");
        if (end != std::string::npos) {
            name.resize(end);
        }
        return name;
    }
    //=============================================================================
    std::string
    functionHandleTargetName(const Json& node, size_t depth = 0)
    {
        if (!node.is_object() || depth > 64) {
            return {};
        }
        std::string name = functionHandleName(stringField(node, "text"));
        if (!name.empty()) {
            return name;
        }
        const Json children = node.value("children", Json::array());
        if (children.is_array()) {
            for (const auto& child : children) {
                if (stringField(child, "kind") == "Name") {
                    name = stringField(child, "text");
                    if (!name.empty()) {
                        return name;
                    }
                }
                name = functionHandleTargetName(child, depth + 1);
                if (!name.empty()) {
                    return name;
                }
            }
        }
        return {};
    }
    //=============================================================================
    void
    collectImportSpecs(const Json& node, std::vector<std::string>& imports, size_t depth = 0)
    {
        if (depth > 2048) {
            return;
        }
        if (node.is_object()) {
            const std::string kind = stringField(node, "kind");
            if (depth > 0 && kind == "Function") {
                return;
            }
            if (kind == "Import") {
                for (const auto& name : node.value("names", Json::array())) {
                    const std::string spec = stringField(name, "text");
                    if (!spec.empty()) {
                        imports.push_back(spec);
                    }
                }
                return;
            }
            if (kind == "Command") {
                const Json children = node.value("children", Json::array());
                if (children.is_array() && children.size() > 1
                    && stringField(children.front(), "kind") == "Name"
                    && stringField(children.front(), "text") == "import") {
                    for (size_t index = 1; index < children.size(); ++index) {
                        const std::string importSpec = stringField(children[index], "text");
                        if (!importSpec.empty()) {
                            imports.push_back(importSpec);
                        }
                    }
                    return;
                }
            }
            for (auto it = node.begin(); it != node.end(); ++it) {
                collectImportSpecs(*it, imports, depth + 1);
            }
        } else if (node.is_array()) {
            for (const auto& child : node) {
                collectImportSpecs(child, imports, depth + 1);
            }
        }
    }
    //=============================================================================
    FunctionResolutionRecord
    resolveDependencyName(Context* context, const std::string& name,
        const std::vector<std::string>& imports, bool trace)
    {
        for (const auto& importSpec : imports) {
            std::string candidate;
            if (importSpec.size() > 2 && importSpec.compare(importSpec.size() - 2, 2, ".*") == 0) {
                candidate = importSpec.substr(0, importSpec.size() - 2) + "." + name;
            } else {
                const size_t dot = importSpec.find_last_of('.');
                if (dot == std::string::npos || importSpec.substr(dot + 1) != name) {
                    continue;
                }
                candidate = importSpec;
            }
            FunctionResolutionRecord imported = resolveFunctionName(context, candidate, {}, trace);
            if (imported.status == "resolved") {
                return imported;
            }
        }
        return resolveFunctionName(context, name, {}, trace);
    }
    //=============================================================================
    void
    appendReference(const Json& node, const std::string& name, const std::string& kind,
        const std::string& scopeName, const std::unordered_set<std::string>& boundNames,
        const std::unordered_map<std::string, LocalFunction>& localFunctions,
        const std::vector<std::string>& imports, Context* context, bool trace,
        std::vector<DependencyReference>& references)
    {
        DependencyReference reference;
        reference.name = name;
        reference.kind = kind;
        reference.origin = "body";
        reference.scope = scopeName;
        const Json span = node.value("span", Json::object());
        reference.line = intField(span, "startLine");
        reference.column = intField(span, "startColumn");
        reference.startByte = int64Field(span, "startByte");
        reference.endByte = int64Field(span, "endByte");
        if (name.empty()) {
            reference.resolution.status = "dynamic";
            reference.resolution.dispatchStatus = "unknown";
            reference.resolution.reason = "The reference target is not a named function.";
            reference.resolution.kind = "unknown";
            references.push_back(std::move(reference));
            return;
        }
        if (boundNames.count(name) != 0) {
            reference.resolution.status = "dynamic";
            reference.resolution.dispatchStatus = "unknown";
            reference.resolution.name = name;
            reference.resolution.qualifiedName = name;
            reference.resolution.kind = "variable";
            reference.resolution.reason
                = "The reference head is bound as a variable in this scope.";
            references.push_back(std::move(reference));
            return;
        }
        auto local = localFunctions.find(name);
        if (local != localFunctions.end()) {
            reference.resolution.status = "resolved";
            reference.resolution.dispatchStatus = "notRequested";
            reference.resolution.name = name;
            reference.resolution.qualifiedName = name;
            reference.resolution.kind = "macro";
            reference.resolution.fullPath = local->second.sourceName;
            reference.resolution.inputArity = local->second.inputArity;
            reference.resolution.outputArity = local->second.outputArity;
            reference.resolution.reason.clear();
            if (trace) {
                reference.resolution.candidates.push_back("local:" + name);
            }
            references.push_back(std::move(reference));
            return;
        }
        reference.resolution = resolveDependencyName(context, name, imports, trace);
        references.push_back(std::move(reference));
    }
    //=============================================================================
    void
    appendMethodReference(const Json& methodNameNode, const std::string& scopeName,
        std::vector<DependencyReference>& references)
    {
        DependencyReference reference;
        reference.name = stringField(methodNameNode, "text");
        reference.kind = "methodCall";
        reference.origin = "body";
        reference.scope = scopeName;
        reference.resolution.status = "dynamic";
        reference.resolution.dispatchStatus = "unknown";
        reference.resolution.kind = "method";
        reference.resolution.name = reference.name;
        reference.resolution.reason
            = "The receiver class is unknown to the direct dependency index.";
        const Json span = methodNameNode.value("span", Json::object());
        reference.line = intField(span, "startLine");
        reference.column = intField(span, "startColumn");
        reference.startByte = int64Field(span, "startByte");
        reference.endByte = int64Field(span, "endByte");
        references.push_back(std::move(reference));
    }
    //=============================================================================
    bool
    appendPackageReference(const Json& receiverNode, const Json& functionNameNode,
        const std::string& scopeName, Context* context, bool trace,
        std::vector<DependencyReference>& references)
    {
        const std::string receiver = stringField(receiverNode, "text");
        const std::string functionName = stringField(functionNameNode, "text");
        if (receiver.empty() || functionName.empty()) {
            return false;
        }
        const std::string qualifiedName = receiver + "." + functionName;
        FunctionResolutionRecord resolution
            = resolveFunctionName(context, qualifiedName, {}, trace);
        if (resolution.status != "resolved") {
            return false;
        }
        DependencyReference reference;
        reference.name = qualifiedName;
        reference.kind = "callOrIndex";
        reference.origin = "body";
        reference.scope = scopeName;
        reference.resolution = std::move(resolution);
        const Json receiverSpan = receiverNode.value("span", Json::object());
        const Json functionSpan = functionNameNode.value("span", Json::object());
        reference.line = intField(receiverSpan, "startLine");
        reference.column = intField(receiverSpan, "startColumn");
        reference.startByte = int64Field(receiverSpan, "startByte");
        reference.endByte = int64Field(functionSpan, "endByte");
        references.push_back(std::move(reference));
        return true;
    }
    //=============================================================================
    void
    collectReferences(const Json& node, const std::unordered_set<std::string>& boundNames,
        const std::unordered_map<std::string, LocalFunction>& localFunctions,
        const std::vector<std::string>& imports, const std::string& scopeName, Context* context,
        bool trace, std::vector<DependencyReference>& references, size_t depth = 0)
    {
        if (!node.is_object() || depth > 2048) {
            return;
        }
        const std::string kind = stringField(node, "kind");
        if (depth > 0 && kind == "Function") {
            return;
        }
        if (kind == "Name") {
            const Json children = node.value("children", Json::array());
            if (children.is_array() && children.size() >= 2
                && stringField(children[0], "kind") == "Field"
                && stringField(children[1], "kind") == "ParenApply") {
                const Json fieldChildren = children[0].value("children", Json::array());
                if (fieldChildren.is_array() && !fieldChildren.empty()
                    && stringField(fieldChildren.front(), "kind") == "Name") {
                    const bool receiverIsBound = boundNames.count(stringField(node, "text")) != 0;
                    if (receiverIsBound
                        || !appendPackageReference(
                            node, fieldChildren.front(), scopeName, context, trace, references)) {
                        appendMethodReference(fieldChildren.front(), scopeName, references);
                    }
                }
            } else if (children.is_array() && !children.empty()
                && stringField(children.front(), "kind") == "ParenApply") {
                appendReference(node, stringField(node, "text"), "callOrIndex", scopeName,
                    boundNames, localFunctions, imports, context, trace, references);
            }
        } else if (kind == "FunctionHandle") {
            appendReference(node, functionHandleTargetName(node), "functionHandle", scopeName,
                boundNames, localFunctions, imports, context, trace, references);
        }
        for (auto it = node.begin(); it != node.end(); ++it) {
            if (it->is_object()) {
                collectReferences(*it, boundNames, localFunctions, imports, scopeName, context,
                    trace, references, depth + 1);
            } else if (it->is_array()) {
                for (const auto& child : *it) {
                    collectReferences(child, boundNames, localFunctions, imports, scopeName,
                        context, trace, references, depth + 1);
                }
            }
        }
    }
    //=============================================================================
    void
    addLocalFunction(const Json& function, const std::string& sourceName,
        std::unordered_map<std::string, LocalFunction>& localFunctions)
    {
        LocalFunction local;
        local.name = stringField(function, "name");
        local.sourceName = sourceName;
        const Json inputs = function.value("inputs", Json::array());
        const Json outputs = function.value("outputs", Json::array());
        local.inputArity = static_cast<int32>(inputs.size());
        local.outputArity = static_cast<int32>(outputs.size());
        if (!local.name.empty()) {
            localFunctions.emplace(local.name, std::move(local));
        }
    }
    //=============================================================================
    void
    collectLocalFunctions(const Json& root, const std::string& sourceName,
        std::unordered_map<std::string, LocalFunction>& localFunctions)
    {
        const Json children = root.value("children", Json::array());
        if (!children.is_array()) {
            return;
        }
        for (const auto& child : children) {
            if (stringField(child, "kind") != "Function") {
                continue;
            }
            addLocalFunction(child, sourceName, localFunctions);
        }
    }
    //=============================================================================
    void
    collectNestedLocalFunctions(const Json& node, const std::string& sourceName,
        std::unordered_map<std::string, LocalFunction>& localFunctions, size_t depth = 0)
    {
        if (depth > 2048) {
            return;
        }
        if (node.is_object()) {
            if (stringField(node, "kind") == "Function") {
                addLocalFunction(node, sourceName, localFunctions);
                collectNestedLocalFunctions(
                    node.value("body", Json::object()), sourceName, localFunctions, depth + 1);
                return;
            }
            for (auto it = node.begin(); it != node.end(); ++it) {
                collectNestedLocalFunctions(*it, sourceName, localFunctions, depth + 1);
            }
        } else if (node.is_array()) {
            for (const auto& child : node) {
                collectNestedLocalFunctions(child, sourceName, localFunctions, depth + 1);
            }
        }
    }
    //=============================================================================
    std::vector<std::string>
    splitTopLevelCommaList(const std::string& text)
    {
        std::vector<std::string> result;
        size_t start = 0;
        int parenDepth = 0;
        int braceDepth = 0;
        int bracketDepth = 0;
        char stringDelimiter = '\0';
        for (size_t i = 0; i <= text.size(); ++i) {
            const char ch = i < text.size() ? text[i] : ',';
            if (stringDelimiter != '\0') {
                if (ch == stringDelimiter) {
                    if (i + 1 < text.size() && text[i + 1] == stringDelimiter) {
                        ++i;
                    } else {
                        stringDelimiter = '\0';
                    }
                }
                continue;
            }
            if (ch == '\'' || ch == '"') {
                stringDelimiter = ch;
            } else if (ch == '(') {
                ++parenDepth;
            } else if (ch == ')' && parenDepth > 0) {
                --parenDepth;
            } else if (ch == '{') {
                ++braceDepth;
            } else if (ch == '}' && braceDepth > 0) {
                --braceDepth;
            } else if (ch == '[') {
                ++bracketDepth;
            } else if (ch == ']' && bracketDepth > 0) {
                --bracketDepth;
            } else if (ch == ',' && parenDepth == 0 && braceDepth == 0 && bracketDepth == 0) {
                size_t first = start;
                while (first < i && std::isspace(static_cast<unsigned char>(text[first]))) {
                    ++first;
                }
                size_t last = i;
                while (last > first && std::isspace(static_cast<unsigned char>(text[last - 1]))) {
                    --last;
                }
                if (last > first) {
                    result.push_back(text.substr(first, last - first));
                }
                start = i + 1;
            }
        }
        return result;
    }
    //=============================================================================
    std::string
    validatorName(const std::string& validator)
    {
        size_t start = 0;
        while (start < validator.size()
            && std::isspace(static_cast<unsigned char>(validator[start]))) {
            ++start;
        }
        size_t end = start;
        while (end < validator.size()) {
            const unsigned char ch = static_cast<unsigned char>(validator[end]);
            if (!(std::isalnum(ch) || ch == '_' || ch == '.' || ch == '/')) {
                break;
            }
            ++end;
        }
        return validator.substr(start, end - start);
    }
    //=============================================================================
    void
    collectSignatureReferences(const Json& function,
        const std::unordered_set<std::string>& boundNames,
        const std::unordered_map<std::string, LocalFunction>& localFunctions,
        const std::vector<std::string>& imports, const std::string& scopeName, bool trace,
        std::vector<DependencyReference>& references)
    {
        const Json signature = function.value("signature", Json::object());
        for (const auto* group :
            { "inputs", "repeatingInputs", "nameValueInputs", "outputDeclarations" }) {
            const Json declarations = signature.value(group, Json::array());
            if (!declarations.is_array()) {
                continue;
            }
            for (const auto& declaration : declarations) {
                const int32 sourceLine = intField(declaration, "sourceLine");
                if (declaration.value("hasDefault", false)) {
                    const std::string defaultValue = stringField(declaration, "defaultValue");
                    if (!defaultValue.empty()) {
                        ArrayOfVector parserArgs;
                        parserArgs << ArrayOf::characterArray(defaultValue);
                        parserArgs << ArrayOf::characterArray("Source")
                                   << ArrayOf::characterArray("text");
                        parserArgs << ArrayOf::characterArray("Format")
                                   << ArrayOf::characterArray("json");
                        const ArrayOfVector parsed = astparseSource(nullptr, 1, parserArgs);
                        if (!parsed.empty()) {
                            const Json envelope = Json::parse(parsed[0].asUtf8String());
                            const Json root = envelope.value("root", Json::object());
                            const size_t firstReference = references.size();
                            collectReferences(root, boundNames, localFunctions, imports, scopeName,
                                nullptr, trace, references);
                            for (size_t index = firstReference; index < references.size();
                                ++index) {
                                DependencyReference& reference = references[index];
                                reference.origin = "default";
                                if (sourceLine > 0) {
                                    reference.line += sourceLine - 1;
                                }
                                reference.startByte = -1;
                                reference.endByte = -1;
                            }
                        }
                    }
                }
                const std::string validators = stringField(declaration, "validators");
                for (const auto& validator : splitTopLevelCommaList(validators)) {
                    const std::string name = validatorName(validator);
                    if (name.empty()) {
                        continue;
                    }
                    const size_t firstReference = references.size();
                    appendReference(Json::object(), name, "validator", scopeName, boundNames,
                        localFunctions, imports, nullptr, trace, references);
                    if (references.size() > firstReference) {
                        DependencyReference& reference = references.back();
                        reference.origin = "validator";
                        reference.line = sourceLine;
                        reference.column = 0;
                        reference.startByte = -1;
                        reference.endByte = -1;
                    }
                }
            }
        }
    }
    //=============================================================================
    void
    collectPropertyReferences(const Json& property, const std::string& scopeName,
        const std::unordered_map<std::string, LocalFunction>& localFunctions, bool trace,
        std::vector<DependencyReference>& references)
    {
        const std::unordered_set<std::string> boundNames;
        const std::vector<std::string> imports;
        const Json span = property.value("span", Json::object());
        const int32 line = intField(span, "startLine");
        const std::string defaultValue = stringField(property, "defaultExpression");
        if (property.value("hasDefault", false) && !defaultValue.empty()) {
            ArrayOfVector args;
            args << ArrayOf::characterArray(defaultValue);
            args << ArrayOf::characterArray("Source") << ArrayOf::characterArray("text");
            args << ArrayOf::characterArray("Format") << ArrayOf::characterArray("json");
            const ArrayOfVector parsed = astparseSource(nullptr, 1, args);
            if (!parsed.empty()) {
                const Json root
                    = Json::parse(parsed[0].asUtf8String()).value("root", Json::object());
                const size_t first = references.size();
                collectReferences(root, boundNames, localFunctions, imports, scopeName, nullptr,
                    trace, references);
                for (size_t i = first; i < references.size(); ++i) {
                    references[i].origin = "default";
                    references[i].line = line;
                    references[i].column = 0;
                    references[i].startByte = -1;
                    references[i].endByte = -1;
                }
            }
        }
        const std::string validation = stringField(property, "validationExpression");
        const size_t open = validation.find('{');
        const size_t close = validation.rfind('}');
        if (open != std::string::npos && close != std::string::npos && open < close) {
            for (const auto& validator :
                splitTopLevelCommaList(validation.substr(open + 1, close - open - 1))) {
                const std::string name = validatorName(validator);
                if (name.empty()) {
                    continue;
                }
                const size_t first = references.size();
                appendReference(Json::object(), name, "validator", scopeName, boundNames,
                    localFunctions, imports, nullptr, trace, references);
                if (references.size() > first) {
                    references.back().origin = "validator";
                    references.back().line = line;
                }
            }
        }
    }
    //=============================================================================
    void
    collectFunctionScope(const Json& function,
        const std::unordered_set<std::string>& enclosingNames,
        const std::unordered_map<std::string, LocalFunction>& localFunctions, Context* context,
        bool trace, std::vector<DependencyReference>& references, size_t depth = 0,
        const std::string& scopeOverride = {})
    {
        const std::string kind = stringField(function, "kind");
        if (depth > 2048 || (kind != "Function" && kind != "Method")) {
            return;
        }
        std::unordered_set<std::string> boundNames = enclosingNames;
        const Json inputs = function.value("inputs", Json::array());
        for (const auto& input : inputs) {
            if (input.is_string()) {
                boundNames.insert(input.get<std::string>());
            }
        }
        const Json body = function.value("body", Json::object());
        std::vector<std::string> imports;
        collectImportSpecs(body, imports);
        collectAssignments(body, boundNames);
        const std::string scopeName
            = scopeOverride.empty() ? stringField(function, "name") : scopeOverride;
        collectSignatureReferences(
            function, boundNames, localFunctions, imports, scopeName, trace, references);
        collectReferences(
            body, boundNames, localFunctions, imports, scopeName, context, trace, references);

        std::function<void(const Json&, size_t)> visitNestedFunctions;
        visitNestedFunctions = [&](const Json& node, size_t nestedDepth) {
            if (nestedDepth > 2048) {
                return;
            }
            if (node.is_object()) {
                if (stringField(node, "kind") == "Function") {
                    collectFunctionScope(
                        node, boundNames, localFunctions, context, trace, references, depth + 1);
                    return;
                }
                for (auto it = node.begin(); it != node.end(); ++it) {
                    visitNestedFunctions(*it, nestedDepth + 1);
                }
            } else if (node.is_array()) {
                for (const auto& child : node) {
                    visitNestedFunctions(child, nestedDepth + 1);
                }
            }
        };
        visitNestedFunctions(body, 0);
    }
    //=============================================================================
    DependencyOptions
    parseOptions(const ArrayOfVector& argIn)
    {
        DependencyOptions options;
        if (argIn.size() > 1 && (argIn.size() % 2 == 0)) {
            RaiseError("Options must be specified as name-value pairs.",
                "Nelson:interpreter:invalidFunctionDependencyOptions");
        }
        for (size_t i = 1; i < argIn.size(); i += 2) {
            if (!(argIn[i].isRowVectorCharacterArray()
                    || (argIn[i].isStringArray() && argIn[i].isScalar()))) {
                Error(L"Nelson:invalidType", L"An option name must be a string.");
            }
            const std::string option = argIn[i].asUtf8String();
            if (option == "Source" || option == "SourceName") {
                if (!(argIn[i + 1].isRowVectorCharacterArray()
                        || (argIn[i + 1].isStringArray() && argIn[i + 1].isScalar()))) {
                    Error(L"Nelson:invalidType", L"Option value must be a string.");
                }
                const std::string value = argIn[i + 1].asUtf8String();
                if (option == "Source") {
                    options.source = value;
                } else {
                    options.sourceName = value;
                }
            } else if (option == "Trace") {
                if (!argIn[i + 1].isLogical() || !argIn[i + 1].isScalar()) {
                    Error(L"Nelson:invalidType", L"Trace must be a logical scalar.");
                }
                options.trace = argIn[i + 1].asLogicalScalar() != 0;
            } else {
                RaiseError(
                    "Unknown nelson.introspection.functiondependencies option '" + option + "'.",
                    "Nelson:interpreter:invalidFunctionDependencyOptions");
            }
        }
        if (options.source != "file" && options.source != "text") {
            RaiseError("Source must be 'file' or 'text'.",
                "Nelson:interpreter:invalidFunctionDependencyOptions");
        }
        return options;
    }
    //=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
Nelson::functionDependencies(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector result;
    nargoutcheck(nLhs, 0, 3);
    nargincheck(argIn, 1, 7);
    if (!(argIn[0].isRowVectorCharacterArray()
            || (argIn[0].isStringArray() && argIn[0].isScalar()))) {
        Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", (1), L"string");
    }
    const DependencyOptions options = parseOptions(argIn);
    ArrayOfVector parserArgs;
    parserArgs << argIn[0];
    parserArgs << ArrayOf::characterArray("Source") << ArrayOf::characterArray(options.source);
    parserArgs << ArrayOf::characterArray("Format") << ArrayOf::characterArray("json");
    if (!options.sourceName.empty()) {
        parserArgs << ArrayOf::characterArray("SourceName")
                   << ArrayOf::characterArray(options.sourceName);
    }
    ArrayOfVector parsed = astparseSource(eval, 2, parserArgs);
    Json envelope = Json::object();
    if (!parsed.empty()) {
        envelope = Json::parse(parsed[0].asUtf8String());
    }
    std::vector<DependencyReference> references;
    if (envelope.is_object()) {
        const Json root = envelope.value("root", Json::object());
        std::unordered_map<std::string, LocalFunction> localFunctions;
        collectLocalFunctions(
            root, stringField(envelope.value("source", Json::object()), "name"), localFunctions);
        const Json topLevel = root.value("children", Json::array());
        for (const auto& item : topLevel) {
            const std::string itemKind = stringField(item, "kind");
            if (itemKind == "Function") {
                auto scopedFunctions = localFunctions;
                collectNestedLocalFunctions(item.value("body", Json::object()),
                    stringField(envelope.value("source", Json::object()), "name"), scopedFunctions);
                collectFunctionScope(item, {}, scopedFunctions, nullptr, options.trace, references);
            } else if (itemKind == "Script") {
                std::unordered_set<std::string> boundNames;
                collectAssignments(item, boundNames);
                std::vector<std::string> imports;
                collectImportSpecs(item, imports);
                collectReferences(item, boundNames, localFunctions, imports, "script", nullptr,
                    options.trace, references);
            } else if (itemKind == "Class") {
                const std::string className = stringField(item, "name");
                for (const auto& member : item.value("children", Json::array())) {
                    if (stringField(member, "kind") == "Method"
                        && !member.value("prototype", false)) {
                        collectFunctionScope(member, {}, localFunctions, nullptr, options.trace,
                            references, 0, className + "/" + stringField(member, "name"));
                    } else if (stringField(member, "kind") == "Property") {
                        collectPropertyReferences(member,
                            className + "/" + stringField(member, "name"), localFunctions,
                            options.trace, references);
                    }
                }
            }
        }
    }
    result << referencesArray(references);
    if (nLhs > 1) {
        if (parsed.size() > 1) {
            result << parsed[1];
        } else {
            Dimensions dimensions(0, 1);
            result << ArrayOf::emptyStruct(
                stringVector { "code", "severity", "message", "line", "column" }, dimensions);
        }
    }
    if (nLhs > 2) {
        result << ArrayOf::logicalScalar(envelope.is_object() && envelope.value("complete", false));
    }
    return result;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
