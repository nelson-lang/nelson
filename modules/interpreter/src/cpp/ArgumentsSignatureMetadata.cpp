//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ArgumentsSignature.hpp"
#include <algorithm>
#include <cctype>
#include <charconv>
#include <utility>
#include <vector>
#include <unordered_map>
#include <tuple>
#include "ArgumentsBlockLowering.hpp"
#include "AnonymousMacroFunctionDef.hpp"
#include "BuiltInFunctionDef.hpp"
#include "ClassdefMixinNames.hpp"
#include "MacroFunctionDef.hpp"
//=============================================================================
namespace Nelson {
namespace {
    //=============================================================================
    ArrayOf
    classdefArrayFromElements(std::vector<ArrayOf>& elements, const std::string& className,
        const stringVector& fieldnames)
    {
        if (elements.size() == 1) {
            return std::move(elements.front());
        }
        Dimensions dimensions(elements.empty() ? 0 : 1, static_cast<indexType>(elements.size()));
        auto* data = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(
            NLS_CLASSDEF_ARRAY, dimensions.elementCount(), fieldnames, true));
        ArrayOf result(NLS_CLASSDEF_ARRAY, dimensions, data, false, fieldnames);
        result.setClassType(className);
        for (indexType k = 0; k < static_cast<indexType>(elements.size()); ++k) {
            elements[static_cast<size_t>(k)].copyElements(0, data, k, 1);
        }
        return result;
    }
    //=============================================================================
    ArgumentsFunctionSignature
    signatureFromUnloweredFunction(const MacroFunctionDef& function)
    {
        std::vector<std::string> blockTexts;
        std::vector<uint32> blockStartLines;
        const AbstractSyntaxTreePtr body = function.code;
        if (body != nullptr && body->opNum == OP_BLOCK) {
            bool leadingArgumentsBlocks = true;
            for (AbstractSyntaxTreePtr statement = body->down; statement != nullptr;
                statement = statement->right) {
                const AbstractSyntaxTreePtr statementNode = statement->down;
                if (statementNode == nullptr || statementNode->isEmpty()) {
                    continue;
                }
                if (leadingArgumentsBlocks && statementNode->opNum == OP_ARGUMENTS) {
                    const AbstractSyntaxTreePtr textNode = statementNode->down;
                    blockTexts.push_back(textNode == nullptr ? std::string() : textNode->text);
                    const int context = statementNode->getContext();
                    blockStartLines.push_back(
                        context < 0 ? 0 : static_cast<uint32>(context & 0xFFFF));
                    continue;
                }
                leadingArgumentsBlocks = false;
            }
        }
        return lowerArgumentsBlocks(blockTexts, function.arguments, blockStartLines,
            function.classdefOwnerClassName, function.classdefConstructor)
            .signature;
    }
    //=============================================================================
    ArrayOf
    emptyIdentifiers()
    {
        Dimensions dimensions(0, 0);
        return ArrayOf::emptyClassdef(
            NLS_METADATA_ARGUMENT_IDENTIFIER, { "Name", "GroupName" }, dimensions);
    }
    //=============================================================================
    std::string
    trimMetadataText(const std::string& value)
    {
        const size_t start = value.find_first_not_of(" \t\r\n");
        if (start == std::string::npos) {
            return {};
        }
        const size_t end = value.find_last_not_of(" \t\r\n");
        return value.substr(start, end - start + 1);
    }
    //=============================================================================
    std::vector<std::string>
    splitMetadataExpressions(const std::string& value)
    {
        std::vector<std::string> result;
        size_t start = 0;
        int depth = 0;
        char quote = 0;
        for (size_t i = 0; i < value.size(); ++i) {
            const char ch = value[i];
            if (quote != 0) {
                if (ch == quote) {
                    if (i + 1 < value.size() && value[i + 1] == quote) {
                        ++i;
                    } else {
                        quote = 0;
                    }
                }
            } else if (ch == '\'' || ch == '"') {
                quote = ch;
            } else if (ch == '(' || ch == '[' || ch == '{') {
                ++depth;
            } else if (ch == ')' || ch == ']' || ch == '}') {
                --depth;
            } else if (ch == ',' && depth == 0) {
                result.push_back(trimMetadataText(value.substr(start, i - start)));
                start = i + 1;
            }
        }
        if (start < value.size()) {
            result.push_back(trimMetadataText(value.substr(start)));
        }
        return result;
    }
    //=============================================================================
    ArrayOf
    referencedIdentifiers(const std::string& expression,
        const std::vector<ArgumentsArgumentDeclaration>& declarations)
    {
        std::vector<bool> quoted(expression.size(), false);
        char quote = 0;
        char previous = 0;
        bool comment = false;
        const auto identifierByte
            = [](unsigned char ch) { return std::isalnum(ch) != 0 || ch == '_' || ch >= 0x80; };
        for (size_t i = 0; i < expression.size(); ++i) {
            const char ch = expression[i];
            if (comment) {
                quoted[i] = true;
                if (ch == '\n' || ch == '\r') {
                    comment = false;
                    previous = 0;
                }
                continue;
            }
            if (quote != 0) {
                quoted[i] = true;
                if (ch == quote) {
                    if (i + 1 < expression.size() && expression[i + 1] == quote) {
                        quoted[++i] = true;
                    } else {
                        quote = 0;
                        previous = ')';
                    }
                }
            } else if (ch == '%') {
                comment = true;
                quoted[i] = true;
            } else if (ch == '"') {
                quote = ch;
                quoted[i] = true;
            } else if (ch == '\'') {
                const bool transpose = identifierByte(static_cast<unsigned char>(previous))
                    || previous == ')' || previous == ']' || previous == '}' || previous == '.';
                if (transpose) {
                    previous = ch;
                } else {
                    quote = ch;
                    quoted[i] = true;
                }
            } else if (std::isspace(static_cast<unsigned char>(ch)) == 0) {
                previous = ch;
            }
        }
        std::vector<ArrayOf> items;
        for (const auto& declaration : declarations) {
            const std::string& name = declaration.rootName;
            if (name.empty()) {
                continue;
            }
            size_t pos = expression.find(name);
            while (pos != std::string::npos) {
                const size_t end = pos + name.size();
                const bool before = pos == 0
                    || (!identifierByte(static_cast<unsigned char>(expression[pos - 1]))
                        && expression[pos - 1] != '.' && expression[pos - 1] != '@');
                const bool after = end == expression.size()
                    || !identifierByte(static_cast<unsigned char>(expression[end]));
                if (before && after && !quoted[pos]) {
                    ArrayOfVector values;
                    values << ArrayOf::characterArray(name) << ArrayOf::characterArray("");
                    items.push_back(ArrayOf::classdefArray(
                        NLS_METADATA_ARGUMENT_IDENTIFIER, { "Name", "GroupName" }, values));
                    break;
                }
                pos = expression.find(name, end);
            }
        }
        return items.empty() ? emptyIdentifiers()
                             : classdefArrayFromElements(items, NLS_METADATA_ARGUMENT_IDENTIFIER,
                                   { "Name", "GroupName" });
    }
    //=============================================================================
    ArrayOf
    metadataDimensions(const std::string& sizeSpec)
    {
        if (sizeSpec.size() < 2) {
            Dimensions dimensions(0, 0);
            return ArrayOf::emptyClassdef(NLS_METADATA_ARRAY_DIMENSION,
                { "Length", "Unrestricted", "Expression" }, dimensions);
        }
        std::vector<ArrayOf> items;
        for (const auto& expression :
            splitMetadataExpressions(sizeSpec.substr(1, sizeSpec.size() - 2))) {
            const bool unrestricted = expression == ":";
            uint64 length = 0;
            if (!unrestricted && !expression.empty()
                && std::all_of(expression.begin(), expression.end(),
                    [](unsigned char ch) { return std::isdigit(ch) != 0; })) {
                const char* begin = expression.data();
                const char* end = begin + expression.size();
                const auto parsed = std::from_chars(begin, end, length);
                if (parsed.ec != std::errc()) {
                    length = 0;
                }
            }
            ArrayOfVector values;
            values << ArrayOf::uint64Scalar(length) << ArrayOf::logicalScalar(unrestricted)
                   << ArrayOf::characterArray(expression);
            items.push_back(ArrayOf::classdefArray(
                unrestricted ? NLS_METADATA_UNRESTRICTED_DIMENSION : NLS_METADATA_FIXED_DIMENSION,
                { "Length", "Unrestricted", "Expression" }, values));
        }
        return classdefArrayFromElements(
            items, NLS_METADATA_ARRAY_DIMENSION, { "Length", "Unrestricted", "Expression" });
    }
    //=============================================================================
    ArrayOf
    metadataValidators(const std::string& validators,
        const std::vector<ArgumentsArgumentDeclaration>& declarations,
        const MacroFunctionDef* owner)
    {
        std::vector<ArrayOf> items;
        for (const auto& expression : splitMetadataExpressions(validators)) {
            if (expression.empty()) {
                continue;
            }
            const size_t call = expression.find('(');
            const std::string name = trimMetadataText(expression.substr(0, call));
            ArrayOfVector values;
            values << ArrayOf::characterArray(name);
            function_handle handle;
            MacroFunctionDef* bound = nullptr;
            if (owner != nullptr) {
                const MacroFunctionDef* head = owner;
                while (head->prevFunction != nullptr) {
                    head = head->prevFunction;
                }
                for (auto* local = head->nextFunction; local != nullptr;
                    local = local->nextFunction) {
                    if (local->getName() == name && !local->nestedFunction) {
                        bound = local;
                        break;
                    }
                }
            }
            handle.anonymousHandle = reinterpret_cast<nelson_handle*>(bound == nullptr
                    ? new AnonymousMacroFunctionDef(name)
                    : new AnonymousMacroFunctionDef(name, bound, {}, {}));
            values << ArrayOf::functionHandle(handle);
            values << referencedIdentifiers(expression, declarations);
            items.push_back(ArrayOf::classdefArray(NLS_METADATA_ARGUMENT_VALIDATOR,
                { "Name", "Function", "ReferencedArguments" }, values));
        }
        if (items.empty()) {
            Dimensions dimensions(0, 0);
            return ArrayOf::emptyClassdef(NLS_METADATA_ARGUMENT_VALIDATOR,
                { "Name", "Function", "ReferencedArguments" }, dimensions);
        }
        return classdefArrayFromElements(
            items, NLS_METADATA_ARGUMENT_VALIDATOR, { "Name", "Function", "ReferencedArguments" });
    }
    //=============================================================================
    ArrayOf
    argumentMetadata(const std::vector<ArgumentsArgumentDeclaration>& declarations, bool repeating,
        bool nameValue, const MacroFunctionDef* owner = nullptr,
        const MetaClassResolver& classResolver = {})
    {
        const stringVector fields = { "Identifier", "Description", "DetailedDescription",
            "Required", "Repeating", "NameValue", "Validation", "DefaultValue", "SourceClass",
            "SourceBlock", "SourceLine" };
        std::vector<ArrayOf> elements;
        elements.reserve(declarations.size());
        static const ArrayOf emptyValidation = [] {
            Dimensions dimensions(0, 0);
            return ArrayOf::emptyClassdef(
                NLS_METADATA_ARGUMENT_VALIDATION, { "Class", "Size", "Functions" }, dimensions);
        }();
        static const ArrayOf emptyDefault = [] {
            Dimensions dimensions(0, 0);
            return ArrayOf::emptyClassdef(NLS_METADATA_DEFAULT_ARGUMENT_VALUE,
                { "Expression", "ReferencedArguments" }, dimensions);
        }();
        static const ArrayOf emptyClass = [] {
            Dimensions dimensions(0, 0);
            return ArrayOf::emptyClassdef(NLS_METADATA_CLASS, { "Name" }, dimensions);
        }();
        for (const auto& declaration : declarations) {
            ArrayOf identifier;
            if (declaration.name == "varargin" || declaration.name == "varargout") {
                identifier = ArrayOf::characterArray(declaration.name);
            } else {
                const std::string group = nameValue ? declaration.rootName : std::string();
                const std::string name = nameValue ? declaration.fieldPath : declaration.name;
                ArrayOfVector identifierValues;
                identifierValues << ArrayOf::characterArray(name) << ArrayOf::characterArray(group);
                identifier = ArrayOf::classdefArray(
                    NLS_METADATA_ARGUMENT_IDENTIFIER, { "Name", "GroupName" }, identifierValues);
            }
            ArrayOf validation = emptyValidation;
            if (!declaration.sizeSpec.empty() || !declaration.className.empty()
                || !declaration.validators.empty()) {
                ArrayOf validationClass = emptyClass;
                if (!declaration.className.empty()) {
                    if (classResolver) {
                        validationClass = classResolver(declaration.className);
                    } else {
                        ArrayOfVector classValues;
                        classValues << ArrayOf::characterArray(declaration.className);
                        validationClass
                            = ArrayOf::classdefArray(NLS_METADATA_CLASS, { "Name" }, classValues);
                    }
                }
                ArrayOfVector validationValues;
                validationValues << validationClass;
                validationValues << metadataDimensions(declaration.sizeSpec);
                validationValues << metadataValidators(declaration.validators, declarations, owner);
                validation = ArrayOf::classdefArray(NLS_METADATA_ARGUMENT_VALIDATION,
                    { "Class", "Size", "Functions" }, validationValues);
            }
            ArrayOf defaultValue = emptyDefault;
            if (declaration.hasDefault) {
                ArrayOfVector defaultValues;
                defaultValues << ArrayOf::characterArray(declaration.defaultValue);
                defaultValues << referencedIdentifiers(declaration.defaultValue, declarations);
                defaultValue = ArrayOf::classdefArray(NLS_METADATA_DEFAULT_ARGUMENT_VALUE,
                    { "Expression", "ReferencedArguments" }, defaultValues);
            }
            ArrayOf sourceClass = emptyClass;
            if (!declaration.sourceClassName.empty()) {
                if (classResolver) {
                    sourceClass = classResolver(declaration.sourceClassName);
                } else {
                    ArrayOfVector classValues;
                    classValues << ArrayOf::characterArray(declaration.sourceClassName);
                    sourceClass
                        = ArrayOf::classdefArray(NLS_METADATA_CLASS, { "Name" }, classValues);
                }
            }
            ArrayOfVector values;
            values << identifier << ArrayOf::characterArray("") << ArrayOf::characterArray("");
            values << ArrayOf::logicalScalar(!nameValue && !declaration.hasDefault
                && declaration.name != "varargin" && declaration.name != "varargout");
            values << ArrayOf::logicalScalar(repeating);
            values << ArrayOf::logicalScalar(nameValue);
            values << validation << defaultValue;
            values << sourceClass;
            values << ArrayOf::uint32Scalar(static_cast<uint32>(declaration.sourceBlock));
            values << ArrayOf::uint32Scalar(declaration.sourceLine);
            elements.push_back(ArrayOf::classdefArray(NLS_METADATA_ARGUMENT, fields, values));
        }
        return classdefArrayFromElements(elements, NLS_METADATA_ARGUMENT, fields);
    }
    //=============================================================================
    ArrayOf
    orderedInputMetadata(const std::vector<ArgumentsArgumentDeclaration>& positional,
        const std::vector<ArgumentsArgumentDeclaration>& repeating,
        const std::vector<ArgumentsArgumentDeclaration>& nameValue, const ArrayOf& inputs,
        const ArrayOf& repeatedInputs, const ArrayOf& nameValueInputs)
    {
        if (repeating.empty() && nameValue.empty()) {
            return inputs;
        }
        struct Entry
        {
            size_t block;
            uint32 line;
            size_t category;
            indexType index;
        };
        std::vector<Entry> order;
        const auto append = [&order](const auto& declarations, size_t category) {
            for (size_t i = 0; i < declarations.size(); ++i) {
                order.push_back({ declarations[i].sourceBlock, declarations[i].sourceLine, category,
                    static_cast<indexType>(i) });
            }
        };
        append(positional, 0);
        append(repeating, 1);
        append(nameValue, 2);
        std::stable_sort(order.begin(), order.end(), [](const Entry& left, const Entry& right) {
            return std::tie(left.block, left.line) < std::tie(right.block, right.line);
        });
        const stringVector fields = inputs.fieldNames();
        Dimensions dimensions(1, static_cast<indexType>(order.size()));
        auto* data = static_cast<ArrayOf*>(
            ArrayOf::allocateArrayOf(NLS_CLASSDEF_ARRAY, dimensions.elementCount(), fields, true));
        ArrayOf result(NLS_CLASSDEF_ARRAY, dimensions, data, false, fields);
        result.setClassType(NLS_METADATA_ARGUMENT);
        const ArrayOf* groups[] = { &inputs, &repeatedInputs, &nameValueInputs };
        for (indexType k = 0; k < static_cast<indexType>(order.size()); ++k) {
            const Entry& entry = order[static_cast<size_t>(k)];
            ArrayOf source = *groups[entry.category];
            source.copyElements(entry.index, data, k, 1);
        }
        return result;
    }
    //=============================================================================
} // namespace
//=============================================================================
ArgumentsFunctionSignature
extractArgumentsFunctionSignature(const MacroFunctionDef& function)
{
    return signatureFromUnloweredFunction(function);
}
//=============================================================================
ArrayOf
buildEmptyMetaCallSignature()
{
    const stringVector argumentFields = { "Identifier", "Description", "DetailedDescription",
        "Required", "Repeating", "NameValue", "Validation", "DefaultValue", "SourceClass",
        "SourceBlock", "SourceLine" };
    Dimensions argumentDimensions(0, 0);
    ArrayOf emptyArguments
        = ArrayOf::emptyClassdef(NLS_METADATA_ARGUMENT, argumentFields, argumentDimensions);
    ArrayOfVector values;
    values << emptyArguments << emptyArguments << emptyArguments << emptyArguments;
    values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(stringVector());
    values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(stringVector());
    values << ArrayOf::logicalScalar(false) << ArrayOf::logicalScalar(false);
    values << ArrayOf::characterArray("unknown") << ArrayOf::int32Scalar(-1)
           << ArrayOf::int32Scalar(-1);
    return ArrayOf::classdefArray(NLS_METADATA_CALL_SIGNATURE,
        { "Inputs", "RepeatingInputs", "NameValueInputs", "Outputs", "DeclaredInputs",
            "ExecutionInputs", "HasInputValidation", "HasOutputValidation", "Coverage",
            "InputArity", "OutputArity" },
        values);
}
//=============================================================================
ArrayOf
buildMetaCallSignature(const MacroFunctionDef& function)
{
    return buildMetaCallSignature(function, true);
}
//=============================================================================
ArrayOf
buildMetaCallSignature(const MacroFunctionDef& function, bool bindLocalValidators,
    const MetaClassResolver& classResolver)
{
    std::vector<ArgumentsArgumentDeclaration> positional;
    std::vector<ArgumentsArgumentDeclaration> repeating;
    std::vector<ArgumentsArgumentDeclaration> nameValue;
    std::vector<ArgumentsArgumentDeclaration> outputs;
    stringVector declaredInputs = function.arguments;
    stringVector executionInputs = function.arguments;
    bool hasInputValidation = false;
    bool hasOutputValidation = false;
    ArgumentsFunctionSignature extractedSignature;
    const ArgumentsFunctionSignature* retainedSignature = function.argumentsSignature.get();
    if (retainedSignature == nullptr) {
        extractedSignature = signatureFromUnloweredFunction(function);
        if (extractedSignature.hasInputBlock || extractedSignature.hasOutputBlock) {
            retainedSignature = &extractedSignature;
        }
    }
    if (retainedSignature != nullptr) {
        const auto& signature = *retainedSignature;
        positional = signature.positionalInputs;
        repeating = signature.repeatingInputs;
        nameValue = signature.nameValueInputs;
        outputs = signature.outputs;
        declaredInputs = signature.declaredInputNames;
        executionInputs = signature.executionInputNames;
        hasInputValidation = signature.hasInputBlock;
        hasOutputValidation = signature.hasOutputBlock;
    } else {
        for (const auto& name : declaredInputs) {
            ArgumentsArgumentDeclaration argument;
            argument.name = name;
            argument.rootName = name;
            positional.push_back(std::move(argument));
        }
    }
    if (outputs.empty()) {
        for (const auto& name : function.returnVals) {
            ArgumentsArgumentDeclaration argument;
            argument.name = name;
            argument.rootName = name;
            outputs.push_back(std::move(argument));
        }
    }
    const MacroFunctionDef* validatorOwner = bindLocalValidators ? &function : nullptr;
    ArrayOf inputs = argumentMetadata(positional, false, false, validatorOwner, classResolver);
    ArrayOf repeatedInputs
        = argumentMetadata(repeating, true, false, validatorOwner, classResolver);
    ArrayOf nameValueInputs
        = argumentMetadata(nameValue, false, true, validatorOwner, classResolver);
    ArrayOf outputArguments
        = argumentMetadata(outputs, false, false, validatorOwner, classResolver);
    ArrayOfVector values;
    values << orderedInputMetadata(
        positional, repeating, nameValue, inputs, repeatedInputs, nameValueInputs)
           << repeatedInputs << nameValueInputs << outputArguments;
    values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(declaredInputs);
    values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(executionInputs);
    values << ArrayOf::logicalScalar(hasInputValidation);
    values << ArrayOf::logicalScalar(hasOutputValidation);
    values << ArrayOf::characterArray("complete");
    const bool repeatsInputs = !repeating.empty()
        || std::find(executionInputs.begin(), executionInputs.end(), "varargin")
            != executionInputs.end();
    const bool repeatsOutputs
        = std::find(function.returnVals.begin(), function.returnVals.end(), "varargout")
        != function.returnVals.end();
    const int32 inputArity = repeatsInputs ? -1 : static_cast<int32>(declaredInputs.size());
    const int32 outputArity = repeatsOutputs ? -1 : static_cast<int32>(outputs.size());
    values << ArrayOf::int32Scalar(inputArity);
    values << ArrayOf::int32Scalar(outputArity);
    return ArrayOf::classdefArray(NLS_METADATA_CALL_SIGNATURE,
        { "Inputs", "RepeatingInputs", "NameValueInputs", "Outputs", "DeclaredInputs",
            "ExecutionInputs", "HasInputValidation", "HasOutputValidation", "Coverage",
            "InputArity", "OutputArity" },
        values);
}
//=============================================================================
ArrayOf
buildMetaCallSignature(const BuiltInFunctionDef& function)
{
    // Descriptions are available before a gateway is loaded. These entries
    // describe public names only; option contracts are not inferred from arity.
    struct NativeNames
    {
        stringVector inputs;
        stringVector outputs;
    };
    static const std::unordered_map<std::string, NativeNames> catalogue = {
        { "nelson.introspection.astversion", { {}, { "version" } } },
        { "nelson.introspection.astparse",
            { { "source", "varargin" }, { "tree", "diagnostics" } } },
        { "metafunction", { { "name", "varargin" }, { "metadata" } } },
        { "nelson.introspection.resolvefunction", { { "name", "varargin" }, { "resolution" } } },
        { "nelson.introspection.functiondependencies",
            { { "source", "varargin" }, { "references", "diagnostics", "complete" } } }
    };
    // FunctionDef exposes its read-only name through a non-const accessor.
    const auto descriptor = catalogue.find(const_cast<BuiltInFunctionDef&>(function).getName());
    if (descriptor != catalogue.end()) {
        auto declarations = [](const stringVector& names) {
            std::vector<ArgumentsArgumentDeclaration> result;
            for (const auto& name : names) {
                ArgumentsArgumentDeclaration entry;
                entry.name = name;
                entry.rootName = name;
                result.push_back(std::move(entry));
            }
            return result;
        };
        ArrayOfVector values;
        values << argumentMetadata(declarations(descriptor->second.inputs), false, false);
        values << argumentMetadata({}, false, false) << argumentMetadata({}, false, true);
        values << argumentMetadata(declarations(descriptor->second.outputs), false, false);
        values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(descriptor->second.inputs);
        values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(descriptor->second.inputs);
        values << ArrayOf::logicalScalar(false) << ArrayOf::logicalScalar(false);
        values << ArrayOf::characterArray("partial") << ArrayOf::int32Scalar(function.argCount)
               << ArrayOf::int32Scalar(function.retCount);
        return ArrayOf::classdefArray(NLS_METADATA_CALL_SIGNATURE,
            { "Inputs", "RepeatingInputs", "NameValueInputs", "Outputs", "DeclaredInputs",
                "ExecutionInputs", "HasInputValidation", "HasOutputValidation", "Coverage",
                "InputArity", "OutputArity" },
            values);
    }
    const bool knownInputArity = function.argCount >= 0;
    const bool knownOutputArity = function.retCount >= 0;
    const std::string coverage = knownInputArity && knownOutputArity ? "partial" : "unknown";
    const stringVector argumentFields = { "Identifier", "Description", "DetailedDescription",
        "Required", "Repeating", "NameValue", "Validation", "DefaultValue", "SourceClass",
        "SourceBlock", "SourceLine" };
    Dimensions emptyDimensions(0, 0);
    const ArrayOf emptyArguments
        = ArrayOf::emptyClassdef(NLS_METADATA_ARGUMENT, argumentFields, emptyDimensions);
    ArrayOfVector values;
    values << emptyArguments << emptyArguments << emptyArguments << emptyArguments;
    values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(stringVector());
    values << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(stringVector());
    values << ArrayOf::logicalScalar(false) << ArrayOf::logicalScalar(false);
    values << ArrayOf::characterArray(coverage);
    values << ArrayOf::int32Scalar(function.argCount);
    values << ArrayOf::int32Scalar(function.retCount);
    return ArrayOf::classdefArray(NLS_METADATA_CALL_SIGNATURE,
        { "Inputs", "RepeatingInputs", "NameValueInputs", "Outputs", "DeclaredInputs",
            "ExecutionInputs", "HasInputValidation", "HasOutputValidation", "Coverage",
            "InputArity", "OutputArity" },
        values);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
