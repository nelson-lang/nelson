//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cctype>
#include <fstream>
#include <filesystem>
#include <iterator>
#include <sstream>
#include <string>
#include <utility>
#include <unordered_map>
#include <vector>
#include "Context.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "Evaluator.hpp"
#include "FunctionDef.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "ClassdefMixinNames.hpp"
#include "ClassdefParser.hpp"
#include "BuiltInFunctionDef.hpp"
#include "characters_encoding.hpp"
#include "ArgumentsSignature.hpp"
#include "MacroFunctionDef.hpp"
#include "MetaFunction.hpp"
#include "FunctionResolution.hpp"
#include "CodeAnalyzerFunctionModel.hpp"
#include "PathFunctionIndexerManager.hpp"
#include "ParserInterface.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace {
std::pair<std::string, std::string>
functionDescriptionsFromLines(const std::vector<std::string>& lines, size_t sourceStartLine)
{
    size_t definitionLine = sourceStartLine == 0 ? 0 : sourceStartLine - 1;
    if (sourceStartLine == 0) {
        while (definitionLine < lines.size()) {
            const std::string& line = lines[definitionLine];
            const size_t first = line.find_first_not_of(" \t\r");
            if (first != std::string::npos && line[first] != '%') {
                break;
            }
            ++definitionLine;
        }
    }
    if (definitionLine >= lines.size()) {
        return {};
    }
    const std::string& declaration = lines[definitionLine];
    const size_t declarationFirst = declaration.find_first_not_of(" \t\r");
    if (declarationFirst == std::string::npos
        || declaration.compare(declarationFirst, 8, "function") != 0) {
        return {};
    }

    // Help comments are the first comment block in the function body. Read the
    // source directly: metadata queries must not parse, register or execute it.
    std::vector<std::string> comments;
    bool started = false;
    bool multiline = false;
    for (size_t lineNumber = definitionLine + 1; lineNumber < lines.size(); ++lineNumber) {
        const std::string& line = lines[lineNumber];
        const size_t first = line.find_first_not_of(" \t");
        if (first == std::string::npos) {
            if (started && !multiline) {
                break;
            }
            continue;
        }
        const std::string trimmed = line.substr(first);
        if (!started) {
            if (trimmed.rfind("%{", 0) == 0) {
                started = true;
                multiline = true;
                const size_t contentStart = 2;
                const size_t close = trimmed.find("%}", contentStart);
                std::string content = trimmed.substr(contentStart,
                    close == std::string::npos ? std::string::npos : close - contentStart);
                const size_t contentFirst = content.find_first_not_of(" \t");
                if (contentFirst != std::string::npos) {
                    comments.push_back(content.substr(contentFirst));
                }
                if (close != std::string::npos) {
                    multiline = false;
                    break;
                }
                continue;
            }
            if (trimmed.front() != '%') {
                break;
            }
            started = true;
        }
        if (multiline) {
            const size_t close = trimmed.find("%}");
            std::string content = close == std::string::npos ? trimmed : trimmed.substr(0, close);
            const size_t contentFirst = content.find_first_not_of(" \t%");
            if (contentFirst != std::string::npos) {
                comments.push_back(content.substr(contentFirst));
            }
            if (close != std::string::npos) {
                break;
            }
            continue;
        }
        if (trimmed.front() != '%') {
            break;
        }
        const size_t contentFirst = trimmed.find_first_not_of(" \t%", 1);
        comments.push_back(
            contentFirst == std::string::npos ? std::string() : trimmed.substr(contentFirst));
    }

    std::string detailed;
    for (const auto& comment : comments) {
        if (!detailed.empty()) {
            detailed.push_back('\n');
        }
        detailed += comment;
    }
    if (detailed.empty()) {
        return {};
    }
    const size_t firstLineEnd = detailed.find('\n');
    const std::string description = detailed.substr(0, firstLineEnd);
    return { description, detailed };
}

std::pair<std::string, std::string>
functionDescriptionsFromSource(const std::string& source)
{
    std::istringstream input(source);
    std::vector<std::string> lines;
    std::string line;
    while (std::getline(input, line)) {
        if (!line.empty() && line.back() == '\r') {
            line.pop_back();
        }
        lines.push_back(std::move(line));
    }
    return functionDescriptionsFromLines(lines, 0);
}

std::pair<std::string, std::string>
functionDescriptions(const std::wstring& filename)
{
    std::ifstream file;
#ifdef _MSC_VER
    file.open(filename, std::ios::binary);
#else
    file.open(wstring_to_utf8(filename), std::ios::binary);
#endif
    if (!file.is_open()) {
        return {};
    }
    std::string source(std::istreambuf_iterator<char>(file), {});
    std::string encoding = "UTF-8";
    std::string converterEncoding;
    if (source.size() >= 4 && static_cast<unsigned char>(source[0]) == 0xFF
        && static_cast<unsigned char>(source[1]) == 0xFE && source[2] == 0 && source[3] == 0) {
        encoding = "UTF-32LE";
        converterEncoding = "UTF-32";
    } else if (source.size() >= 4 && source[0] == 0 && source[1] == 0
        && static_cast<unsigned char>(source[2]) == 0xFE
        && static_cast<unsigned char>(source[3]) == 0xFF) {
        encoding = "UTF-32BE";
        converterEncoding = "UTF-32";
    } else if (source.size() >= 3 && static_cast<unsigned char>(source[0]) == 0xEF
        && static_cast<unsigned char>(source[1]) == 0xBB
        && static_cast<unsigned char>(source[2]) == 0xBF) {
        source.erase(0, 3);
    } else if (source.size() >= 2 && static_cast<unsigned char>(source[0]) == 0xFF
        && static_cast<unsigned char>(source[1]) == 0xFE) {
        encoding = "UTF-16LE";
        converterEncoding = "UTF-16";
    } else if (source.size() >= 2 && static_cast<unsigned char>(source[0]) == 0xFE
        && static_cast<unsigned char>(source[1]) == 0xFF) {
        encoding = "UTF-16BE";
        converterEncoding = "UTF-16";
    } else {
        std::wstring validation;
        if (!utf8_to_wstring(source, validation)) {
            encoding = detectBestEncoding(source);
        }
    }
    if (encoding != "UTF-8") {
        std::string utf8;
        if (!charsetToUtf8Converter(
                source, converterEncoding.empty() ? encoding : converterEncoding, utf8)) {
            return {};
        }
        source = std::move(utf8);
    }
    return functionDescriptionsFromSource(source);
}

std::string
methodAttributeValue(
    const stringVector& attributes, const std::string& name, const std::string& defaultValue)
{
    for (std::string attribute : attributes) {
        const size_t equals = attribute.find('=');
        if (equals == std::string::npos) {
            continue;
        }
        std::string key = attribute.substr(0, equals);
        key.erase(0, key.find_first_not_of(" \t"));
        const size_t last = key.find_last_not_of(" \t");
        if (last != std::string::npos) {
            key.erase(last + 1);
        }
        if (key != name) {
            continue;
        }
        std::string value = attribute.substr(equals + 1);
        const size_t first = value.find_first_not_of(" \t");
        if (first == std::string::npos) {
            return {};
        }
        value.erase(0, first);
        const size_t valueLast = value.find_last_not_of(" \t");
        value.erase(valueLast + 1);
        if (value.size() >= 2
            && ((value.front() == '\'' && value.back() == '\'')
                || (value.front() == '"' && value.back() == '"'))) {
            value = value.substr(1, value.size() - 2);
        }
        return value;
    }
    return defaultValue;
}
//=============================================================================
bool
methodHasAttribute(const stringVector& attributes, const std::string& name)
{
    for (const auto& attribute : attributes) {
        const size_t equals = attribute.find('=');
        std::string key = equals == std::string::npos ? attribute : attribute.substr(0, equals);
        const size_t keyFirst = key.find_first_not_of(" \t");
        if (keyFirst == std::string::npos) {
            continue;
        }
        key.erase(0, keyFirst);
        key.erase(key.find_last_not_of(" \t") + 1);
        if (key == name) {
            if (equals == std::string::npos) {
                return true;
            }
            std::string value = attribute.substr(equals + 1);
            const size_t first = value.find_first_not_of(" \t");
            if (first == std::string::npos) {
                return true;
            }
            value.erase(0, first);
            value.erase(value.find_last_not_of(" \t") + 1);
            if (value.size() >= 2
                && ((value.front() == '\'' && value.back() == '\'')
                    || (value.front() == '"' && value.back() == '"'))) {
                value = value.substr(1, value.size() - 2);
            }
            std::transform(value.begin(), value.end(), value.begin(),
                [](unsigned char ch) { return static_cast<char>(std::tolower(ch)); });
            return value != "false" && value != "0";
        }
    }
    return false;
}
//=============================================================================
ArrayOf
definingClassMetadata(Evaluator* eval, const std::string& className)
{
    struct Cache
    {
        size_t generation = 0;
        std::unordered_map<std::string, ArrayOf> classes;
    };
    static thread_local Cache cache;
    const size_t generation = classdefRegistryGeneration();
    if (cache.generation != generation) {
        cache.classes.clear();
        cache.generation = generation;
    }
    const auto cached = cache.classes.find(className);
    if (cached != cache.classes.end()) {
        return cached->second;
    }
    FunctionDefPtr definition = nullptr;
    if (classdefLoadClass(className) && eval->getContext()->lookupFunction("metaclass", definition)
        && dynamic_cast<BuiltInFunctionDef*>(definition) != nullptr) {
        ArrayOfVector arguments;
        arguments << ArrayOf::characterArray(className);
        ArrayOfVector result = definition->evaluateFunction(eval, arguments, 1);
        if (result.size() == 1 && result[0].isClassType()
            && result[0].classType() == NLS_METADATA_CLASS) {
            cache.generation = classdefRegistryGeneration();
            cache.classes.emplace(className, result[0]);
            return result[0];
        }
    }
    ArrayOfVector values;
    values << ArrayOf::characterArray(className);
    return ArrayOf::classdefArray(NLS_METADATA_CLASS, { "Name" }, values);
}
//=============================================================================
ArrayOf
methodMetadata(Evaluator* eval, const std::string& requestedClass, const std::string& methodName,
    MacroFunctionDef& function, bool isStatic)
{
    std::string definingClass = function.classdefOwnerClassName;
    if (definingClass.empty()) {
        definingClass = requestedClass;
    }
    stringVector attributes;
    std::pair<std::string, std::string> descriptions;
    for (const auto& method : classdefMethodDefinitions(definingClass)) {
        if (method.name == methodName) {
            attributes = method.attributes;
            isStatic = method.isStatic;
            descriptions = { method.description, method.detailedDescription };
            break;
        }
    }
    const stringVector fields = { "Name", "DefiningClass", "Access", "Static", "Hidden", "Sealed",
        "Abstract", "Attributes", "Signature", "Description", "DetailedDescription", "FullPath" };
    ArrayOfVector values;
    values << ArrayOf::characterArray(methodName);
    values << definingClassMetadata(eval, definingClass);
    values << ArrayOf::characterArray(methodAttributeValue(attributes, "Access", "public"));
    values << ArrayOf::logicalScalar(isStatic);
    values << ArrayOf::logicalScalar(methodHasAttribute(attributes, "Hidden"));
    values << ArrayOf::logicalScalar(methodHasAttribute(attributes, "Sealed"));
    values << ArrayOf::logicalScalar(methodHasAttribute(attributes, "Abstract"));
    values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(attributes);
    values << buildMetaCallSignature(function, true,
        [eval](const std::string& className) { return definingClassMetadata(eval, className); });
    values << ArrayOf::characterArray(descriptions.first)
           << ArrayOf::characterArray(descriptions.second);
    values << ArrayOf::characterArray(function.getFilenameUtf8());
    return ArrayOf::classdefArray(NLS_METADATA_METHOD, fields, values);
}
//=============================================================================
stringVector
argumentTypeNames(const ArrayOf& value)
{
    if (!(value.isRowVectorCharacterArray() || value.isStringArray()
            || value.isCellArrayOfCharacterVectors())) {
        RaiseError(
            "ArgumentTypes must contain strings.", "Nelson:interpreter:invalidArgumentTypes");
    }
    const wstringVector wideNames = value.asWideStringVector(false);
    stringVector names;
    names.reserve(wideNames.size());
    for (const auto& name : wideNames) {
        const std::string utf8Name = wstring_to_utf8(name);
        if (utf8Name.empty()) {
            RaiseError("ArgumentTypes cannot contain an empty class name.",
                "Nelson:interpreter:invalidArgumentTypes");
        }
        names.push_back(utf8Name);
    }
    return names;
}
//=============================================================================
ArrayOfVector
metadataForFunction(Evaluator* eval, const std::string& name, FunctionDef& function)
{
    ArrayOfVector retval;
    std::string namespaceName;
    const size_t separator = function.getName().rfind('.');
    if (separator != std::string::npos) {
        namespaceName = function.getName().substr(0, separator);
    }
    ArrayOf signature;
    if (auto* macro = dynamic_cast<MacroFunctionDef*>(&function)) {
        signature = buildMetaCallSignature(*macro, true, [eval](const std::string& className) {
            return definingClassMetadata(eval, className);
        });
    } else if (auto* builtin = dynamic_cast<BuiltInFunctionDef*>(&function)) {
        signature = buildMetaCallSignature(*builtin);
    } else {
        RaiseError("Function metadata is unavailable for '" + name + "'.",
            "Nelson:interpreter:metafunctionUnsupported");
    }
    const stringVector fields = { "Name", "FullPath", "NamespaceName", "Signature", "Description",
        "DetailedDescription" };
    std::pair<std::string, std::string> descriptions;
    ArrayOfVector values;
    values << ArrayOf::characterArray(function.getName());
    if (auto* macro = dynamic_cast<MacroFunctionDef*>(&function)) {
        values << ArrayOf::characterArray(macro->getFilenameUtf8());
        descriptions = functionDescriptions(macro->getFilename());
    } else if (auto* builtin = dynamic_cast<BuiltInFunctionDef*>(&function)) {
        const std::string path = wstring_to_utf8(builtin->fileName);
        values << ArrayOf::characterArray(path.empty() ? "built-in" : path);
    }
    values << ArrayOf::characterArray(namespaceName) << signature;
    values << ArrayOf::characterArray(descriptions.first)
           << ArrayOf::characterArray(descriptions.second);
    retval << ArrayOf::classdefArray(NLS_METADATA_FUNCTION, fields, values);
    return retval;
}
//=============================================================================
ArrayOf
localFunctionMetadata(Evaluator* eval, const std::string& qualifiedName)
{
    const size_t separator = qualifiedName.find('>');
    const std::string fileName = qualifiedName.substr(0, separator);
    const std::string requested = qualifiedName.substr(separator + 1);
    wstringVector files;
    if (fileName.empty() || requested.empty()
        || !PathFunctionIndexerManager::getInstance()->find(fileName, files) || files.empty()) {
        RaiseError("Function not found: " + qualifiedName, "Nelson:interpreter:functionNotFound");
    }
    const std::string filename = wstring_to_utf8(files.front());
    std::ifstream input(std::filesystem::u8path(filename), std::ios::binary);
    std::ostringstream bytes;
    bytes << input.rdbuf();
    if (!input && !input.eof()) {
        RaiseError(
            "Cannot read function source: " + filename, "Nelson:interpreter:functionNotFound");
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
            RaiseError("Cannot decode function source: " + filename,
                "Nelson:interpreter:metafunctionUnsupported");
        }
        source = std::move(decoded);
    }
    auto session = parseStringSession(source, filename);
    if (session.parserContext.state() != FuncDef) {
        RaiseError("Function source could not be parsed: " + filename,
            "Nelson:interpreter:metafunctionUnsupported");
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
    const auto model = buildCodeAnalyzerFunctionModel(lines, nullptr);
    const CodeAnalyzerFunction* match = nullptr;
    for (const auto& function : model) {
        std::string path = function.name;
        int parent = function.parentLine;
        while (parent != 0) {
            auto found = std::find_if(model.begin(), model.end(),
                [&](const auto& entry) { return entry.line == parent; });
            if (found == model.end()) {
                break;
            }
            path = found->name + ">" + path;
            parent = found->parentLine;
        }
        // A direct file local is addressed as file>local.
        if (path == requested || (function.parentLine == 0 && function.name == requested)) {
            if (match != nullptr) {
                RaiseError("Ambiguous local function: " + qualifiedName,
                    "Nelson:interpreter:metafunctionUnsupported");
            }
            match = &function;
        }
    }
    if (match == nullptr || match == &model.front()) {
        RaiseError("Function not found: " + qualifiedName, "Nelson:interpreter:functionNotFound");
    }
    MacroFunctionDef* definition = nullptr;
    for (auto* function = session.parserContext.macroFunctionDef; function != nullptr;
        function = function->nextFunction) {
        if (function->getName() == match->name) {
            if (definition != nullptr) {
                RaiseError("Ambiguous local function: " + qualifiedName,
                    "Nelson:interpreter:metafunctionUnsupported");
            }
            definition = function;
        }
    }
    if (definition == nullptr) {
        RaiseError("Function not found: " + qualifiedName, "Nelson:interpreter:functionNotFound");
    }
    const auto descriptions
        = functionDescriptionsFromLines(lines, static_cast<size_t>(match->line));
    ArrayOfVector values;
    values << ArrayOf::characterArray(match->name) << ArrayOf::characterArray(filename)
           << ArrayOf::characterArray("")
           << buildMetaCallSignature(*definition, false,
                  [eval](const std::string& className) {
                      return definingClassMetadata(eval, className);
                  })
           << ArrayOf::characterArray(descriptions.first)
           << ArrayOf::characterArray(descriptions.second);
    return ArrayOf::classdefArray(NLS_METADATA_FUNCTION,
        { "Name", "FullPath", "NamespaceName", "Signature", "Description", "DetailedDescription" },
        values);
}
//=============================================================================
} // namespace
//=============================================================================
std::pair<std::string, std::string>
Nelson::getFunctionDescriptionsFromLines(
    const std::vector<std::string>& utf8Lines, size_t sourceStartLine)
{
    return functionDescriptionsFromLines(utf8Lines, sourceStartLine);
}
//=============================================================================
ArrayOfVector
Nelson::metaFunction(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargoutcheck(nLhs, 0, 1);
    nargincheck(argIn, 1, 3);
    if (argIn.size() == 2) {
        RaiseError("Options must be specified as name-value pairs.",
            "Nelson:interpreter:invalidFunctionMetadataOptions");
    }
    if (!(argIn[0].isRowVectorCharacterArray()
            || (argIn[0].isStringArray() && argIn[0].isScalar()))) {
        Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", (1), L"string");
    }
    std::string name = argIn[0].asUtf8String();
    stringVector requestedTypes;
    ArrayOfVector requestedValues;
    enum class DispatchQuery
    {
        None,
        Types,
        Values
    } query
        = DispatchQuery::None;
    if (argIn.size() == 3) {
        if (!(argIn[1].isRowVectorCharacterArray()
                || (argIn[1].isStringArray() && argIn[1].isScalar()))) {
            Error(L"Nelson:invalidType", L"The option name must be a string.");
        }
        const std::string option = argIn[1].asUtf8String();
        if (option == "ArgumentTypes") {
            if (!argIn[2].isEmpty()) {
                requestedTypes = argumentTypeNames(argIn[2]);
                query = DispatchQuery::Types;
            }
        } else if (option == "Arguments") {
            if (!argIn[2].isCell()) {
                Error(L"Nelson:invalidType", L"Arguments must be a cell array.");
            }
            const auto* elements = static_cast<const ArrayOf*>(argIn[2].dataPointer());
            const size_t count = static_cast<size_t>(argIn[2].dimensions().elementCount());
            query = count == 0 ? DispatchQuery::None : DispatchQuery::Values;
            requestedValues.reserve(count);
            for (size_t i = 0; i < count; ++i) {
                requestedValues.push_back(elements[i]);
            }
        } else {
            RaiseError("Unknown metafunction option '" + option + "'.",
                "Nelson:interpreter:invalidFunctionMetadataOptions");
        }
    }
    if (name.find('>') != std::string::npos) {
        if (query != DispatchQuery::None || name.find('/') != std::string::npos) {
            RaiseError("Argument options cannot be used with a local function name.",
                "Nelson:interpreter:invalidFunctionMetadataOptions");
        }
        retval << localFunctionMetadata(eval, name);
        return retval;
    }
    // A dotted name can identify a package function or a static method.
    // Prefer an existing package function before trying the class method.
    const size_t dot = name.rfind('.');
    if (query == DispatchQuery::None && name.find('/') == std::string::npos
        && dot != std::string::npos && dot > 0 && dot + 1 < name.size()) {
        FunctionDefPtr definition = nullptr;
        if (eval->getContext()->lookupFunction(name, definition) && definition) {
            return metadataForFunction(eval, name, *definition);
        }
        std::string resolvedName;
        if (classdefResolveStaticMethodFunction(name.substr(0, dot), name.substr(dot + 1),
                resolvedName, eval->getClassdefAccessContext())) {
            name[dot] = '/';
        }
    }
    const size_t methodSeparator = name.find('/');
    if (methodSeparator != std::string::npos) {
        if (query != DispatchQuery::None) {
            RaiseError("Argument options cannot be used with a qualified method name.",
                "Nelson:interpreter:invalidFunctionMetadataOptions");
        }
        const size_t secondSeparator = name.find('/', methodSeparator + 1);
        if (methodSeparator == 0 || methodSeparator + 1 == name.size()
            || secondSeparator != std::string::npos) {
            RaiseError("Expected a class/method name.", "Nelson:interpreter:invalidFunctionName");
        }
        const std::string className = name.substr(0, methodSeparator);
        const std::string methodName = name.substr(methodSeparator + 1);
        std::string resolvedName;
        bool isStatic = classdefResolveStaticMethodFunction(
            className, methodName, resolvedName, eval->getClassdefAccessContext());
        if (!isStatic) {
            if (!classdefResolveMethodFunction(
                    className, methodName, resolvedName, eval->getClassdefAccessContext())) {
                RaiseError("Function not found: " + name, "Nelson:interpreter:functionNotFound");
            }
        }
        FunctionDefPtr methodDefinition = nullptr;
        if (!eval->getContext()->lookupFunction(resolvedName, methodDefinition)
            || methodDefinition == nullptr) {
            RaiseError("Function not found: " + name, "Nelson:interpreter:functionNotFound");
        }
        auto* methodFunction = dynamic_cast<MacroFunctionDef*>(methodDefinition);
        if (methodFunction == nullptr) {
            RaiseError("Function metadata is unavailable for '" + name + "'.",
                "Nelson:interpreter:metafunctionUnsupported");
        }
        retval << methodMetadata(eval, className, methodName, *methodFunction, isStatic);
        return retval;
    }
    if (query != DispatchQuery::None) {
        std::string resolvedName;
        std::string resolvedClass;
        bool resolvedMethod = false;
        if (query == DispatchQuery::Types) {
            resolvedMethod = resolveOverloadMethod(requestedTypes, name, resolvedName,
                resolvedClass, eval->getClassdefAccessContext());
        } else if (query == DispatchQuery::Values) {
            resolvedMethod = resolveOverloadMethod(requestedValues, name, resolvedName,
                resolvedClass, eval->getClassdefAccessContext());
        }
        if (resolvedMethod) {
            FunctionDefPtr methodDefinition = nullptr;
            if (!eval->getContext()->lookupFunction(resolvedName, methodDefinition)
                || methodDefinition == nullptr) {
                RaiseError(
                    "Function not found: " + resolvedName, "Nelson:interpreter:functionNotFound");
            }
            auto* methodFunction = dynamic_cast<MacroFunctionDef*>(methodDefinition);
            if (methodFunction == nullptr) {
                RaiseError("Function metadata is unavailable for '" + resolvedName + "'.",
                    "Nelson:interpreter:metafunctionUnsupported");
            }
            retval << methodMetadata(eval, resolvedClass, name, *methodFunction, false);
            return retval;
        }
    }
    FunctionDefPtr definition = nullptr;
    if (name.empty() || !eval->getContext()->lookupFunction(name, definition) || !definition) {
        RaiseError("Function not found: " + name, "Nelson:interpreter:functionNotFound");
    }
    return metadataForFunction(eval, name, *definition);
}
//=============================================================================
