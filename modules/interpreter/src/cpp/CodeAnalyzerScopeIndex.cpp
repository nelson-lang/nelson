//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "CodeAnalyzerScopeIndex.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
CodeAnalyzerScopeIndex::CodeAnalyzerScopeIndex(const std::vector<CodeAnalyzerFunction>& functions,
    const std::vector<CodeAnalyzerLineUsage>& lineUsages)
    : m_functions(functions), m_lineUsages(lineUsages)
{
}
//=============================================================================
std::set<std::string>
CodeAnalyzerScopeIndex::localFunctionNamesFor(const CodeAnalyzerFunction& function) const
{
    std::set<std::string> names;
    for (const CodeAnalyzerFunction& localFunction : m_functions) {
        if (localFunction.line != function.line && !localFunction.name.empty()
            && !localFunction.classdefMethod
            && (localFunction.parentLine == function.parentLine
                || localFunction.parentLine == function.line)) {
            names.insert(localFunction.name);
        }
    }
    return names;
}
//=============================================================================
const CodeAnalyzerFunction*
CodeAnalyzerScopeIndex::childFunctionAtLine(
    const CodeAnalyzerFunction& function, int lineNumber) const
{
    for (const CodeAnalyzerFunction& candidate : m_functions) {
        if (candidate.parentLine == function.line && candidate.line == lineNumber) {
            return &candidate;
        }
    }
    return nullptr;
}
//=============================================================================
const CodeAnalyzerFunction*
CodeAnalyzerScopeIndex::functionByLine(int lineNumber) const
{
    for (const CodeAnalyzerFunction& function : m_functions) {
        if (function.line == lineNumber) {
            return &function;
        }
    }
    return nullptr;
}
//=============================================================================
void
CodeAnalyzerScopeIndex::appendAssignedSymbols(
    std::set<std::string>& symbols, const CodeAnalyzerFunction& function) const
{
    bool inArgumentsBlock = false;
    for (int lineNumber = function.line; lineNumber <= function.endLine; ++lineNumber) {
        if (lineNumber <= 0 || lineNumber > static_cast<int>(m_lineUsages.size())) {
            continue;
        }
        const CodeAnalyzerLineUsage& usage = m_lineUsages[static_cast<size_t>(lineNumber - 1)];
        if (lineNumber == function.line) {
            // The header line counts only for the body of a one-line function.
            if (!usage.usageFromAst && !usage.assignmentFromAst) {
                continue;
            }
        } else if (usage.functionDeclaration) {
            const CodeAnalyzerFunction* child = childFunctionAtLine(function, lineNumber);
            if (child != nullptr) {
                lineNumber = child->endLine;
                continue;
            }
            break;
        }
        if (inArgumentsBlock) {
            if (usage.endsBlock) {
                inArgumentsBlock = false;
            }
            continue;
        }
        if (usage.startsArgumentsBlock) {
            inArgumentsBlock = true;
            continue;
        }
        symbols.insert(usage.assigned.begin(), usage.assigned.end());
    }
}
//=============================================================================
std::set<std::string>
CodeAnalyzerScopeIndex::parentScopeSymbolsFor(const CodeAnalyzerFunction& function) const
{
    std::set<std::string> symbols;
    // Only a nested function shares the workspace of its parent.
    if (!function.nested) {
        return symbols;
    }
    const CodeAnalyzerFunction* parent = functionByLine(function.parentLine);
    while (parent != nullptr) {
        symbols.insert(parent->inputs.begin(), parent->inputs.end());
        symbols.insert(parent->outputs.begin(), parent->outputs.end());
        appendAssignedSymbols(symbols, *parent);
        parent = functionByLine(parent->parentLine);
    }
    return symbols;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
