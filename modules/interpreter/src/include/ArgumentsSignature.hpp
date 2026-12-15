//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <cstddef>
#include <functional>
#include <string>
#include <vector>
#include "ArrayOf.hpp"
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
// Source level description of a single declaration in an arguments block.
// Expressions stay as source text and are never evaluated while describing a
// function signature.
struct ArgumentsArgumentDeclaration
{
    std::string name;
    std::string rootName;
    std::string fieldPath;
    std::string sizeSpec;
    std::string className;
    // Nonempty for a name-value option expanded from group.?ClassName.
    std::string sourceClassName;
    bool sourceClassValidation = false;
    std::string validators;
    std::string defaultValue;
    bool hasDefault = false;
    // One-based source block index. It keeps separate arguments blocks
    // distinguishable even when execution lowering merges their declarations.
    size_t sourceBlock = 0;
    // One-based line of the declaration, or zero when the parser has no source
    // location for it.
    uint32 sourceLine = 0;
    // Last physical line of the declaration, including continuations.
    uint32 sourceEndLine = 0;
};
// The groups preserve declaration order within each dispatch category.
struct ArgumentsFunctionSignature
{
    std::vector<std::string> declaredInputNames;
    std::vector<std::string> executionInputNames;
    std::vector<ArgumentsArgumentDeclaration> positionalInputs;
    std::vector<ArgumentsArgumentDeclaration> repeatingInputs;
    std::vector<ArgumentsArgumentDeclaration> nameValueInputs;
    std::vector<ArgumentsArgumentDeclaration> outputs;
    bool hasInputBlock = false;
    bool hasOutputBlock = false;
};
// Build public metadata using the same retained signature used by metafunction
// and class method introspection.
class MacroFunctionDef;
class BuiltInFunctionDef;
using MetaClassResolver = std::function<ArrayOf(const std::string&)>;
NLSINTERPRETER_IMPEXP ArgumentsFunctionSignature
extractArgumentsFunctionSignature(const MacroFunctionDef& function);
NLSINTERPRETER_IMPEXP ArrayOf
buildMetaCallSignature(const MacroFunctionDef& function);
NLSINTERPRETER_IMPEXP ArrayOf
buildMetaCallSignature(const MacroFunctionDef& function, bool bindLocalValidators,
    const MetaClassResolver& classResolver = {});
NLSINTERPRETER_IMPEXP ArrayOf
buildMetaCallSignature(const BuiltInFunctionDef& function);
NLSINTERPRETER_IMPEXP ArrayOf
buildEmptyMetaCallSignature();
} // namespace Nelson
//=============================================================================
