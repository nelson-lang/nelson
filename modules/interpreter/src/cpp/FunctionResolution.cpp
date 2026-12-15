//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "FunctionResolution.hpp"
#include <algorithm>
#include <cctype>
#include <filesystem>
#include <fstream>
#include <functional>
#include <sstream>
#include "AstParser.hpp"
#include "CodeAnalyzerFunctionModel.hpp"
#include "BuiltInFunctionDef.hpp"
#include "BuiltInFunctionDefManager.hpp"
#include "ClassdefConcatenationHelpers.hpp"
#include "ClassdefParser.hpp"
#include "ClassName.hpp"
#include "Context.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "Evaluator.hpp"
#include "FunctionDef.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "MacroFunctionDef.hpp"
#include "MexFunctionDef.hpp"
#include "OverloadDispatchArgument.hpp"
#include "PathFunctionIndexerManager.hpp"
#include "Scope.hpp"
#include "characters_encoding.hpp"
#include "nlohmann/json.hpp"
//=============================================================================
namespace Nelson {
namespace {
    //=============================================================================
    std::string
    functionKind(const FunctionDef& function)
    {
        switch (function.type()) {
        case NLS_MACRO_FUNCTION:
            return "macro";
        case NLS_ANONYMOUS_MACRO_FUNCTION:
            return "anonymous";
        case NLS_BUILT_IN_FUNCTION:
            return "builtin";
        case NLS_MEX_FUNCTION:
            return "mex";
        }
        return "unknown";
    }
    //=============================================================================
    void
    setDefinition(FunctionResolutionRecord& record, FunctionDef* definition)
    {
        if (definition == nullptr) {
            return;
        }
        record.status = "resolved";
        record.dispatchStatus = "unknown";
        record.qualifiedName = definition->getName();
        record.kind = functionKind(*definition);
        record.fullPath = wstring_to_utf8(definition->getFilename());
        record.inputArity = definition->inputArgCount();
        record.outputArity = definition->outputArgCount();
    }
    //=============================================================================
    std::string
    importedName(Scope* scope, const std::string& name)
    {
        if (scope == nullptr) {
            return {};
        }
        for (const auto& importSpec : scope->getImports()) {
            if (importSpec.size() > 2 && importSpec.compare(importSpec.size() - 2, 2, ".*") == 0) {
                const std::string prefix = importSpec.substr(0, importSpec.size() - 2);
                return prefix + "." + name;
            }
            const size_t dot = importSpec.find_last_of('.');
            if (dot != std::string::npos && importSpec.substr(dot + 1) == name) {
                return importSpec;
            }
        }
        return {};
    }
    //=============================================================================
    void
    appendTrace(FunctionResolutionRecord& record, const std::string& candidate,
        const std::string& outcome, const std::string& reason, const std::string& kind = {},
        const std::string& fullPath = {}, const std::string& className = {},
        int32 argumentIndex = 0)
    {
        FunctionResolutionTraceEntry entry;
        entry.candidate = candidate;
        entry.outcome = outcome;
        entry.reason = reason;
        entry.kind = kind;
        entry.fullPath = fullPath;
        entry.className = className;
        entry.argumentIndex = argumentIndex;
        record.trace.push_back(std::move(entry));
    }
    //=============================================================================
    void
    appendOverloadTrace(FunctionResolutionRecord& record, const std::string& name,
        const stringVector& candidateTypes, const std::vector<int32>& argumentIndices,
        size_t selectedTypeIndex, const std::string& selectedClass,
        const std::string& callerClassName, const FunctionDefPtr& selectedDefinition)
    {
        for (size_t i = 0; i < candidateTypes.size(); ++i) {
            std::string candidateName;
            if (!classdefResolveMethodFunction(
                    candidateTypes[i], name, candidateName, callerClassName)) {
                continue;
            }
            const bool selected = i == selectedTypeIndex;
            std::string reason;
            if (!selected) {
                if (ClassdefConcatenationHelpers::classdefDominates(
                        selectedClass, candidateTypes[i])) {
                    reason = "Dominated by class '" + selectedClass + "'.";
                } else {
                    reason = "An earlier candidate remained selected under Nelson's class priority "
                             "rules.";
                }
            }
            std::string fullPath;
            if (selected && selectedDefinition != nullptr) {
                fullPath = wstring_to_utf8(selectedDefinition->getFilename());
            }
            const int32 argumentIndex = i < argumentIndices.size() ? argumentIndices[i] : 0;
            appendTrace(record, candidateTypes[i] + "/" + name, selected ? "selected" : "rejected",
                reason, "method", fullPath, candidateTypes[i], argumentIndex);
        }
    }
    //=============================================================================
    bool
    resolveOverloadMethodImpl(const stringVector& argumentTypes, const std::string& name,
        std::string& resolvedName, std::string& resolvedClass, const std::string& callerClassName,
        size_t* selectedArgumentIndex = nullptr)
    {
        if (argumentTypes.empty()) {
            return false;
        }
        size_t selected = static_cast<size_t>(-1);
        if (dispatchesOnFirstArgumentOnly(name)) {
            selected = 0;
            if (!classdefResolveMethodFunction(
                    argumentTypes[0], name, resolvedName, callerClassName)) {
                return false;
            }
            resolvedClass = argumentTypes[0];
            if (selectedArgumentIndex != nullptr) {
                *selectedArgumentIndex = 0;
            }
            return true;
        }
        for (size_t i = 0; i < argumentTypes.size(); ++i) {
            std::string candidate;
            if (!classdefResolveMethodFunction(
                    argumentTypes[i], name, candidate, callerClassName)) {
                continue;
            }
            if (selected == static_cast<size_t>(-1)
                || ClassdefConcatenationHelpers::classdefDominates(
                    argumentTypes[i], argumentTypes[selected])) {
                selected = i;
                resolvedName = std::move(candidate);
            }
        }
        if (selected == static_cast<size_t>(-1)) {
            return false;
        }
        resolvedClass = argumentTypes[selected];
        if (selectedArgumentIndex != nullptr) {
            *selectedArgumentIndex = selected;
        }
        return true;
    }
    //=============================================================================
    stringVector
    readArgumentTypes(const ArrayOf& value)
    {
        if (!(value.isRowVectorCharacterArray() || value.isStringArray()
                || value.isCellArrayOfCharacterVectors())) {
            RaiseError(
                "ArgumentTypes must contain strings.", "Nelson:interpreter:invalidArgumentTypes");
        }
        const auto names = value.asWideStringVector(false);
        stringVector result;
        result.reserve(names.size());
        for (const auto& name : names) {
            std::string utf8Name = wstring_to_utf8(name);
            if (utf8Name.empty()) {
                RaiseError("ArgumentTypes cannot contain an empty class name.",
                    "Nelson:interpreter:invalidArgumentTypes");
            }
            result.push_back(std::move(utf8Name));
        }
        if (result.empty()) {
            RaiseError("ArgumentTypes must contain at least one class name.",
                "Nelson:interpreter:invalidArgumentTypes");
        }
        return result;
    }
    //=============================================================================
    ArrayOf
    resolutionStruct(const FunctionResolutionRecord& record)
    {
        const stringVector traceFields
            = { "Candidate", "Outcome", "Reason", "Kind", "FullPath", "Class", "ArgumentIndex" };
        ArrayOf traceArray;
        if (record.trace.empty()) {
            Dimensions dimensions(0, 1);
            traceArray = ArrayOf::emptyStruct(traceFields, dimensions);
        } else {
            ArrayOfVector traceValues[7];
            for (const auto& entry : record.trace) {
                traceValues[0] << ArrayOf::characterArray(entry.candidate);
                traceValues[1] << ArrayOf::characterArray(entry.outcome);
                traceValues[2] << ArrayOf::characterArray(entry.reason);
                traceValues[3] << ArrayOf::characterArray(entry.kind);
                traceValues[4] << ArrayOf::characterArray(entry.fullPath);
                traceValues[5] << ArrayOf::characterArray(entry.className);
                traceValues[6] << ArrayOf::int32Scalar(entry.argumentIndex);
            }
            ArrayOfVector traceFieldValues;
            for (auto& values : traceValues) {
                ArrayOfMatrix rows;
                rows.push_back(values);
                traceFieldValues << ArrayOf::cellArray(rows);
            }
            traceArray = ArrayOf::structArray(traceFields, traceFieldValues);
        }
        ArrayOfVector fields;
        fields << ArrayOf::characterArray(record.status);
        fields << ArrayOf::characterArray(record.dispatchStatus);
        fields << ArrayOf::characterArray(record.name);
        fields << ArrayOf::characterArray(record.qualifiedName);
        fields << ArrayOf::characterArray(record.kind);
        fields << ArrayOf::characterArray(record.fullPath);
        fields << ArrayOf::int32Scalar(record.inputArity);
        fields << ArrayOf::int32Scalar(record.outputArity);
        fields << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(record.candidates);
        fields << ArrayOf::characterArray(record.reason);
        fields << traceArray;
        return ArrayOf::structScalar(
            { "Status", "DispatchStatus", "Name", "QualifiedName", "Kind", "FullPath", "InputArity",
                "OutputArity", "Candidates", "Reason", "Trace" },
            fields);
    }
    //=============================================================================
} // namespace
//=============================================================================
bool
Nelson::resolveOverloadMethod(const stringVector& argumentTypes, const std::string& name,
    std::string& resolvedName, std::string& resolvedClass, const std::string& callerClassName)
{
    return resolveOverloadMethodImpl(
        argumentTypes, name, resolvedName, resolvedClass, callerClassName);
}
//=============================================================================
bool
Nelson::resolveOverloadMethod(const ArrayOfVector& arguments, const std::string& name,
    std::string& resolvedName, std::string& resolvedClass, const std::string& callerClassName)
{
    if (arguments.empty()) {
        return false;
    }
    const size_t index = overloadDispatchArgumentIndex(arguments, name);
    if (index >= arguments.size()
        || !(arguments[index].isClassType() || arguments[index].isHandle())) {
        return false;
    }
    return resolveOverloadMethod(stringVector { ClassName(arguments[index]) }, name, resolvedName,
        resolvedClass, callerClassName);
}
//=============================================================================
FunctionResolutionRecord
Nelson::resolveFunctionName(Context* context, const std::string& name,
    const stringVector& argumentTypes, bool includeTrace, const std::string& callerClassName,
    bool includeStructuredTrace)
{
    return resolveFunctionName(context, name, argumentTypes, ArrayOfVector(), includeTrace,
        callerClassName, includeStructuredTrace);
}
//=============================================================================
static FunctionResolutionRecord
resolveFunctionNameForContext(Context* context, const std::string& name,
    const stringVector& argumentTypes, const ArrayOfVector& arguments, bool includeTrace,
    const std::string& callerClassName, bool includeStructuredTrace, bool useCurrentScope)
{
    FunctionResolutionRecord result;
    result.status = "notFound";
    result.dispatchStatus = argumentTypes.empty() && arguments.empty() ? "notRequested" : "unknown";
    result.name = name;
    result.qualifiedName = name;
    result.kind = "unknown";
    result.reason = "No accessible function definition was found.";
    if (name.empty()) {
        result.status = "dynamic";
        result.reason = "A function name is required for static resolution.";
        return result;
    }

    const size_t methodSeparator = name.find('/');
    if (methodSeparator != std::string::npos) {
        const size_t secondSeparator = name.find('/', methodSeparator + 1);
        if (methodSeparator == 0 || methodSeparator + 1 == name.size()
            || secondSeparator != std::string::npos || !argumentTypes.empty()
            || !arguments.empty()) {
            result.status = "dynamic";
            result.dispatchStatus = "unknown";
            result.reason = "A qualified class/method name cannot be combined with ArgumentTypes.";
            return result;
        }
        const std::string className = name.substr(0, methodSeparator);
        const std::string method = name.substr(methodSeparator + 1);
        std::string functionName;
        const bool isStatic
            = classdefResolveStaticMethodFunction(className, method, functionName, callerClassName);
        if (!isStatic
            && !classdefResolveMethodFunction(className, method, functionName, callerClassName)) {
            result.reason = "No accessible method was found for the qualified class name.";
            return result;
        }
        FunctionDefPtr definition = nullptr;
        if (context == nullptr || !context->lookupFunction(functionName, definition)
            || definition == nullptr) {
            result.reason = "The method is indexed but its definition is not available in context.";
            result.qualifiedName = className + "/" + method;
            if (includeTrace) {
                result.candidates.push_back(functionName);
                if (includeStructuredTrace) {
                    appendTrace(result, functionName, "unavailable",
                        "The method is indexed but its definition is not available in context.",
                        "method", {}, className);
                }
            }
            return result;
        }
        setDefinition(result, definition);
        result.qualifiedName = className + "/" + method;
        result.kind = "method";
        result.dispatchStatus = "resolved";
        result.reason.clear();
        if (includeTrace) {
            result.candidates.push_back(functionName);
            if (includeStructuredTrace) {
                appendTrace(
                    result, functionName, "selected", {}, "method", result.fullPath, className);
            }
        }
        return result;
    }

    Scope* scope = context == nullptr || !useCurrentScope ? nullptr : context->getCurrentScope();
    if (scope != nullptr && scope->isVariable(name)) {
        result.status = "dynamic";
        result.reason = "The name is bound to a variable in the current scope.";
        if (includeTrace) {
            result.candidates.push_back("variable:" + name);
            if (includeStructuredTrace) {
                appendTrace(result, "variable:" + name, "dynamic", result.reason, "variable");
            }
        }
        return result;
    }

    std::string methodName = name;
    std::string methodClass;
    size_t selectedTypeIndex = static_cast<size_t>(-1);
    stringVector candidateTypes;
    std::vector<int32> candidateArgumentIndices;
    bool methodResolved = false;
    if (!arguments.empty()) {
        const size_t selectedArgument = overloadDispatchArgumentIndex(arguments, name);
        if (selectedArgument < arguments.size()
            && (arguments[selectedArgument].isClassType()
                || arguments[selectedArgument].isHandle())) {
            const std::string selectedType = ClassName(arguments[selectedArgument]);
            methodResolved = resolveOverloadMethodImpl(stringVector { selectedType }, name,
                methodName, methodClass, callerClassName, &selectedTypeIndex);
            if (methodResolved) {
                if (dispatchesOnFirstArgumentOnly(name)) {
                    candidateTypes.push_back(ClassName(arguments.front()));
                    candidateArgumentIndices.push_back(1);
                } else {
                    for (size_t i = 0; i < arguments.size(); ++i) {
                        if (arguments[i].isClassType() || arguments[i].isHandle()) {
                            candidateTypes.push_back(ClassName(arguments[i]));
                            candidateArgumentIndices.push_back(static_cast<int32>(i + 1));
                        }
                    }
                    const auto selected = std::find(candidateArgumentIndices.begin(),
                        candidateArgumentIndices.end(), static_cast<int32>(selectedArgument + 1));
                    selectedTypeIndex = selected == candidateArgumentIndices.end()
                        ? 0
                        : static_cast<size_t>(selected - candidateArgumentIndices.begin());
                }
            }
        }
    } else if (!argumentTypes.empty()) {
        methodResolved = resolveOverloadMethodImpl(
            argumentTypes, name, methodName, methodClass, callerClassName, &selectedTypeIndex);
        if (methodResolved) {
            if (dispatchesOnFirstArgumentOnly(name)) {
                candidateTypes.push_back(argumentTypes.front());
                candidateArgumentIndices.push_back(1);
                selectedTypeIndex = 0;
            } else {
                candidateTypes = argumentTypes;
                candidateArgumentIndices.reserve(argumentTypes.size());
                for (size_t i = 0; i < argumentTypes.size(); ++i) {
                    candidateArgumentIndices.push_back(static_cast<int32>(i + 1));
                }
            }
        }
    }
    if (methodResolved) {
        FunctionDefPtr methodDefinition = nullptr;
        if (context != nullptr && context->lookupFunction(methodName, methodDefinition)
            && methodDefinition != nullptr) {
            setDefinition(result, methodDefinition);
            result.qualifiedName = methodClass + "/" + name;
            result.kind = "method";
            result.dispatchStatus = "resolved";
            result.reason.clear();
            if (includeTrace) {
                result.candidates.push_back(result.qualifiedName);
                if (includeStructuredTrace) {
                    appendOverloadTrace(result, name, candidateTypes, candidateArgumentIndices,
                        selectedTypeIndex, methodClass, callerClassName, methodDefinition);
                }
            }
            return result;
        }
        if (includeStructuredTrace) {
            appendTrace(result, methodClass + "/" + name, "unavailable",
                "The method is indexed but its definition is not available in context.", "method",
                {}, methodClass,
                selectedTypeIndex < candidateArgumentIndices.size()
                    ? candidateArgumentIndices[selectedTypeIndex]
                    : 0);
        }
    }

    FunctionDefPtr localDefinition = nullptr;
    if (scope != nullptr && scope->lookupFunction(name, localDefinition)
        && localDefinition != nullptr) {
        setDefinition(result, localDefinition);
        result.kind = "local";
        result.dispatchStatus
            = argumentTypes.empty() && arguments.empty() ? "notRequested" : "resolved";
        result.reason.clear();
        if (includeTrace) {
            result.candidates.push_back("scope:" + localDefinition->getName());
            if (includeStructuredTrace) {
                appendTrace(result, "scope:" + localDefinition->getName(), "selected", {}, "local",
                    result.fullPath);
            }
        }
        return result;
    }

    const std::string imported = importedName(scope, name);
    const std::string lookupName = imported.empty() ? name : imported;
    wstringVector filenames;
    PathFunctionIndexerManager* path = PathFunctionIndexerManager::getInstance();
    if (path->find(lookupName, filenames) && !filenames.empty()) {
        result.status = "resolved";
        result.dispatchStatus
            = argumentTypes.empty() && arguments.empty() ? "notRequested" : "resolved";
        result.qualifiedName = lookupName;
        result.kind = "macro";
        result.fullPath = wstring_to_utf8(filenames.front());
        result.reason.clear();
        if (includeTrace) {
            result.candidates.reserve(filenames.size());
            for (size_t i = 0; i < filenames.size(); ++i) {
                const std::string candidatePath = wstring_to_utf8(filenames[i]);
                result.candidates.push_back(candidatePath);
                if (includeStructuredTrace) {
                    appendTrace(result, candidatePath, i == 0 ? "selected" : "rejected",
                        i == 0
                            ? std::string()
                            : "A higher-priority search path entry defines the same function name.",
                        "macro", candidatePath);
                }
            }
        }
        return result;
    }

    FunctionDefPtr builtinDefinition = nullptr;
    if (BuiltInFunctionDefManager::getInstance()->find(lookupName, builtinDefinition)
        && builtinDefinition != nullptr) {
        setDefinition(result, builtinDefinition);
        result.qualifiedName = lookupName;
        result.dispatchStatus
            = argumentTypes.empty() && arguments.empty() ? "notRequested" : "resolved";
        result.reason.clear();
        if (includeTrace) {
            result.candidates.push_back("builtin:" + lookupName);
            if (includeStructuredTrace) {
                appendTrace(
                    result, "builtin:" + lookupName, "selected", {}, "builtin", result.fullPath);
            }
        }
        return result;
    }
    result.qualifiedName = lookupName;
    if (includeTrace) {
        result.candidates.push_back("unresolved:" + lookupName);
        if (includeStructuredTrace) {
            appendTrace(result, "unresolved:" + lookupName, "unresolved", result.reason);
        }
    }
    return result;
}
//=============================================================================
FunctionResolutionRecord
Nelson::resolveFunctionName(Context* context, const std::string& name,
    const stringVector& argumentTypes, const ArrayOfVector& arguments, bool includeTrace,
    const std::string& callerClassName, bool includeStructuredTrace)
{
    return resolveFunctionNameForContext(context, name, argumentTypes, arguments, includeTrace,
        callerClassName, includeStructuredTrace, true);
}
//=============================================================================
// Resolve a source scope without registering or executing the caller file.
static FunctionResolutionRecord
resolveFromFile(Context* context, const std::string& name, const std::string& callerFile,
    const std::string& requestedScope, const stringVector& argumentTypes,
    const ArrayOfVector& arguments, bool trace, const std::string& callerClassName)
{
    namespace fs = std::filesystem;
    FunctionResolutionRecord unknown;
    unknown.name = name;
    unknown.qualifiedName = name;
    unknown.status = "dynamic";
    unknown.dispatchStatus = "unknown";
    unknown.kind = "unknown";
    std::error_code ec;
    const fs::path file = fs::absolute(fs::u8path(callerFile), ec).lexically_normal();
    if (ec || !fs::is_regular_file(file, ec)) {
        unknown.reason = "The caller source file is unavailable.";
        return unknown;
    }
    std::ifstream input(file, std::ios::binary);
    std::ostringstream bytes;
    bytes << input.rdbuf();
    if (!input && !input.eof()) {
        unknown.reason = "The caller source file could not be read.";
        return unknown;
    }
    std::string source = bytes.str();
    std::string encoding;
    if (source.size() >= 4
        && ((static_cast<unsigned char>(source[0]) == 0xFF
                && static_cast<unsigned char>(source[1]) == 0xFE && source[2] == 0
                && source[3] == 0)
            || (source[0] == 0 && source[1] == 0 && static_cast<unsigned char>(source[2]) == 0xFE
                && static_cast<unsigned char>(source[3]) == 0xFF))) {
        encoding = "UTF-32";
    } else if (source.size() >= 2
        && ((static_cast<unsigned char>(source[0]) == 0xFF
                && static_cast<unsigned char>(source[1]) == 0xFE)
            || (static_cast<unsigned char>(source[0]) == 0xFE
                && static_cast<unsigned char>(source[1]) == 0xFF))) {
        encoding = "UTF-16";
    } else if (source.size() >= 3 && static_cast<unsigned char>(source[0]) == 0xEF
        && static_cast<unsigned char>(source[1]) == 0xBB
        && static_cast<unsigned char>(source[2]) == 0xBF) {
        source.erase(0, 3);
    } else {
        std::wstring validation;
        if (!utf8_to_wstring(source, validation)) {
            encoding = detectBestEncoding(source);
        }
    }
    if (!encoding.empty()) {
        std::string decoded;
        if (!charsetToUtf8Converter(source, encoding, decoded)) {
            unknown.reason = "The caller source encoding could not be decoded.";
            return unknown;
        }
        source = std::move(decoded);
    }
    // Validate the same snapshot used to build the lexical scope index.
    ArrayOfVector parseArgs;
    parseArgs << ArrayOf::characterArray(source) << ArrayOf::characterArray("Source")
              << ArrayOf::characterArray("text") << ArrayOf::characterArray("Format")
              << ArrayOf::characterArray("json");
    const ArrayOfVector parsed = astparseSource(nullptr, 1, parseArgs);
    const auto envelope = nlohmann::json::parse(parsed[0].asUtf8String());
    for (const auto& diagnostic : envelope.at("diagnostics")) {
        if (diagnostic.value("severity", std::string()) == "error") {
            unknown.reason = "The caller source could not be parsed.";
            return unknown;
        }
    }
    stringVector lines;
    std::istringstream stream(source);
    std::string line;
    while (std::getline(stream, line)) {
        if (!line.empty() && line.back() == '\r') {
            line.pop_back();
        }
        lines.push_back(line);
    }
    const auto functions = buildCodeAnalyzerFunctionModel(lines, nullptr);
    const auto rootChildren = envelope.at("root").value("children", nlohmann::json::array());
    const bool isScript
        = !rootChildren.empty() && rootChildren.front().value("kind", std::string()) == "Script";
    auto byLine = [&](int lineNumber) -> const CodeAnalyzerFunction* {
        for (const auto& function : functions) {
            if (function.line == lineNumber) {
                return &function;
            }
        }
        return nullptr;
    };
    const CodeAnalyzerFunction* selected = nullptr;
    if (requestedScope.empty()) {
        if (!isScript && !functions.empty()) {
            selected = &functions.front();
        }
    } else if (requestedScope != "<script>") {
        for (const auto& function : functions) {
            std::string qualified = function.name;
            const CodeAnalyzerFunction* parent = byLine(function.parentLine);
            while (parent != nullptr) {
                qualified = parent->name + ">" + qualified;
                parent = byLine(parent->parentLine);
            }
            if (qualified == requestedScope) {
                selected = &function;
                break;
            }
        }
        if (selected == nullptr) {
            unknown.reason = "The requested lexical scope was not found in the caller file.";
            return unknown;
        }
    } else {
        if (!isScript) {
            unknown.reason = "The caller file does not contain a script scope.";
            return unknown;
        }
    }
    std::vector<const CodeAnalyzerFunction*> scopes;
    for (auto current = selected; current != nullptr; current = byLine(current->parentLine)) {
        size_t matches = 0;
        for (const auto& child : rootChildren) {
            if (child.value("kind", std::string()) == "Function"
                && child.value("name", std::string()) == current->name) {
                ++matches;
            }
        }
        if (matches != 1) {
            unknown.reason
                = "The lexical scope cannot be uniquely associated with its source tree.";
            return unknown;
        }
        scopes.push_back(current);
    }
    stringVector imports;
    std::function<bool(const nlohmann::json&)> targetMatches;
    targetMatches = [&](const nlohmann::json& target) {
        if (!target.is_object()) {
            return false;
        }
        const auto kind = target.value("kind", std::string());
        if (kind == "Name") {
            return target.value("text", std::string()) == name;
        }
        if (kind != "Matrix" && kind != "RowSeparator" && kind != "Expression") {
            return false;
        }
        for (const auto& child : target.value("children", nlohmann::json::array())) {
            if (targetMatches(child)) {
                return true;
            }
        }
        return false;
    };
    std::function<bool(const nlohmann::json&)> inspectNode;
    inspectNode = [&](const nlohmann::json& node) {
        if (node.is_object()) {
            const auto kind = node.value("kind", std::string());
            if (kind == "Function") {
                return false;
            }
            if (kind == "Assignment") {
                const auto children = node.value("children", nlohmann::json::array());
                if (!children.empty() && targetMatches(children.front())) {
                    return true;
                }
            }
            if (kind == "For" && node.contains("variable") && targetMatches(node.at("variable"))) {
                return true;
            }
            if (kind == "Global" || kind == "Persistent" || kind == "Import") {
                for (const auto& entry : node.value("names", nlohmann::json::array())) {
                    const auto text = entry.value("text", std::string());
                    if (kind == "Import") {
                        imports.push_back(text);
                    } else if (text == name) {
                        return true;
                    }
                }
                return false;
            }
            for (const auto& child : node) {
                if ((child.is_object() || child.is_array()) && inspectNode(child)) {
                    return true;
                }
            }
        } else if (node.is_array()) {
            for (const auto& child : node) {
                if (inspectNode(child)) {
                    return true;
                }
            }
        }
        return false;
    };
    auto inspectScope = [&](const CodeAnalyzerFunction* scope) {
        if (scope != nullptr
            && (std::find(scope->inputs.begin(), scope->inputs.end(), name) != scope->inputs.end()
                || std::find(scope->outputs.begin(), scope->outputs.end(), name)
                    != scope->outputs.end())) {
            return true;
        }
        for (const auto& child : rootChildren) {
            const auto kind = child.value("kind", std::string());
            if (scope == nullptr && kind == "Script") {
                return inspectNode(child);
            }
            if (scope != nullptr && kind == "Function"
                && child.value("name", std::string()) == scope->name) {
                return inspectNode(child.value("body", nlohmann::json::object()));
            }
        }
        return false;
    };
    if (scopes.empty()) {
        scopes.push_back(nullptr);
    }
    for (const auto* scope : scopes) {
        if (inspectScope(scope)) {
            unknown.reason = "The name is bound to a variable in the caller scope.";
            if (trace) {
                unknown.candidates.push_back("variable:" + name);
                appendTrace(unknown, "variable:" + name, "dynamic", unknown.reason, "variable");
            }
            return unknown;
        }
    }
    auto selectLocal = [&](const CodeAnalyzerFunction& function) {
        FunctionResolutionRecord result;
        result.status = "resolved";
        result.dispatchStatus
            = argumentTypes.empty() && arguments.empty() ? "notRequested" : "resolved";
        result.name = name;
        result.qualifiedName = name;
        result.kind = "local";
        result.fullPath = wstring_to_utf8(file.wstring());
        result.inputArity = !function.inputs.empty() && function.inputs.back() == "varargin"
            ? -1
            : static_cast<int>(function.inputs.size());
        result.outputArity = !function.outputs.empty() && function.outputs.back() == "varargout"
            ? -1
            : static_cast<int>(function.outputs.size());
        if (trace) {
            result.candidates.push_back("scope:" + name);
            appendTrace(result, "scope:" + name, "selected", {}, "local", result.fullPath);
        }
        return result;
    };
    for (const auto* scope : scopes) {
        const int parentLine = scope == nullptr ? 0 : scope->line;
        for (const auto& function : functions) {
            if (function.parentLine == parentLine && function.name == name) {
                return selectLocal(function);
            }
        }
        if (scope != nullptr && scope->name == name) {
            return selectLocal(*scope);
        }
    }
    for (const auto& function : functions) {
        if (function.parentLine == 0 && function.name == name) {
            return selectLocal(function);
        }
    }
    // Imports are resolved against the same ordered catalogue as ordinary lookups.
    for (const auto& spec : imports) {
        std::string candidate;
        if (spec.size() > 2 && spec.compare(spec.size() - 2, 2, ".*") == 0) {
            candidate = spec.substr(0, spec.size() - 1) + name;
        } else {
            const size_t dot = spec.find_last_of('.');
            if (dot == std::string::npos || spec.substr(dot + 1) != name) {
                continue;
            }
            candidate = spec;
        }
        auto result = resolveFunctionNameForContext(
            context, candidate, argumentTypes, arguments, trace, callerClassName, trace, false);
        if (result.status == "resolved") {
            result.name = name;
            return result;
        }
    }
    if (name.find_first_not_of("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_")
            == std::string::npos
        && !name.empty()) {
        const fs::path privateFile = file.parent_path() / "private" / fs::u8path(name + ".m");
        if (fs::is_regular_file(privateFile, ec)) {
            FunctionResolutionRecord result;
            result.status = "resolved";
            result.dispatchStatus
                = argumentTypes.empty() && arguments.empty() ? "notRequested" : "resolved";
            result.name = result.qualifiedName = name;
            result.kind = "macro";
            result.fullPath = wstring_to_utf8(privateFile.wstring());
            if (trace) {
                result.candidates.push_back(result.fullPath);
                appendTrace(result, result.fullPath, "selected", {}, "macro", result.fullPath);
            }
            return result;
        }
    }
    return resolveFunctionNameForContext(
        context, name, argumentTypes, arguments, trace, callerClassName, trace, false);
}
//=============================================================================
ArrayOfVector
Nelson::resolveFunction(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 1);
    nargincheck(argIn, 1, 9);
    if (argIn.size() != 1 && (argIn.size() < 3 || argIn.size() % 2 == 0)) {
        RaiseError("Options must be specified as name-value pairs.",
            "Nelson:interpreter:invalidFunctionResolutionOptions");
    }
    if (!(argIn[0].isRowVectorCharacterArray()
            || (argIn[0].isStringArray() && argIn[0].isScalar()))) {
        Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", (1), L"string");
    }
    stringVector argumentTypes;
    ArrayOfVector arguments;
    bool hasArgumentTypes = false;
    bool hasArguments = false;
    bool hasTrace = false;
    bool includeTrace = false;
    std::string callerFile;
    std::string callerScope;
    bool hasCallerFile = false;
    bool hasScope = false;
    for (size_t i = 1; i < argIn.size(); i += 2) {
        if (!(argIn[i].isRowVectorCharacterArray()
                || (argIn[i].isStringArray() && argIn[i].isScalar()))) {
            Error(L"Nelson:invalidType", L"An option name must be a string.");
        }
        const std::string option = argIn[i].asUtf8String();
        if (option == "ArgumentTypes") {
            if (hasArgumentTypes) {
                RaiseError("ArgumentTypes can be specified only once.",
                    "Nelson:interpreter:invalidFunctionResolutionOptions");
            }
            if (hasArguments) {
                RaiseError("ArgumentTypes and Arguments cannot be combined.",
                    "Nelson:interpreter:invalidFunctionResolutionOptions");
            }
            argumentTypes = readArgumentTypes(argIn[i + 1]);
            hasArgumentTypes = true;
        } else if (option == "Arguments") {
            if (hasArguments) {
                RaiseError("Arguments can be specified only once.",
                    "Nelson:interpreter:invalidFunctionResolutionOptions");
            }
            if (hasArgumentTypes) {
                RaiseError("ArgumentTypes and Arguments cannot be combined.",
                    "Nelson:interpreter:invalidFunctionResolutionOptions");
            }
            if (!argIn[i + 1].isCell()) {
                RaiseError("Arguments must be a cell array.",
                    "Nelson:interpreter:invalidFunctionResolutionOptions");
            }
            const auto* elements = static_cast<const ArrayOf*>(argIn[i + 1].dataPointer());
            const size_t count = static_cast<size_t>(argIn[i + 1].dimensions().elementCount());
            arguments.reserve(count);
            for (size_t k = 0; k < count; ++k) {
                arguments.push_back(elements[k]);
            }
            hasArguments = true;
        } else if (option == "CallerFile" || option == "Scope") {
            bool& seen = option == "CallerFile" ? hasCallerFile : hasScope;
            if (seen
                || !(argIn[i + 1].isRowVectorCharacterArray()
                    || (argIn[i + 1].isStringArray() && argIn[i + 1].isScalar()))) {
                RaiseError(option + " must be a string specified once.",
                    "Nelson:interpreter:invalidFunctionResolutionOptions");
            }
            seen = true;
            (option == "CallerFile" ? callerFile : callerScope) = argIn[i + 1].asUtf8String();
        } else if (option == "Trace") {
            if (hasTrace) {
                RaiseError("Trace can be specified only once.",
                    "Nelson:interpreter:invalidFunctionResolutionOptions");
            }
            if (!argIn[i + 1].isLogical() || !argIn[i + 1].isScalar()) {
                Error(L"Nelson:invalidType", L"Trace must be a logical scalar.");
            }
            hasTrace = true;
            includeTrace = argIn[i + 1].asLogicalScalar() != 0;
        } else {
            RaiseError("Unknown nelson.introspection.resolvefunction option '" + option + "'.",
                "Nelson:interpreter:invalidFunctionResolutionOptions");
        }
    }
    if (eval == nullptr || eval->getContext() == nullptr) {
        RaiseError("The current Nelson context is unavailable.",
            "Nelson:interpreter:functionResolutionContext");
    }
    if ((hasScope && !hasCallerFile) || (hasCallerFile && callerFile.empty())) {
        RaiseError("Scope requires a nonempty CallerFile.",
            "Nelson:interpreter:invalidFunctionResolutionOptions");
    }
    if (argIn[0].asUtf8String().find('/') != std::string::npos
        && (hasArgumentTypes || hasArguments)) {
        RaiseError("Argument options cannot be used with a qualified method name.",
            "Nelson:interpreter:invalidFunctionResolutionOptions");
    }
    FunctionResolutionRecord resolution = hasCallerFile
        ? resolveFromFile(eval->getContext(), argIn[0].asUtf8String(), callerFile, callerScope,
              argumentTypes, arguments, includeTrace, {})
        : resolveFunctionName(eval->getContext(), argIn[0].asUtf8String(), argumentTypes, arguments,
              includeTrace, eval->getClassdefAccessContext(), includeTrace);
    return ArrayOfVector { resolutionStruct(resolution) };
}
//=============================================================================
} // namespace Nelson
//=============================================================================
