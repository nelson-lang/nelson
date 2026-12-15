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
#include <set>
#include <vector>
#include "CodeAnalyzerAst.hpp"
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSINTERPRETER_IMPEXP CodeAnalyzerScopeIndex
{
public:
    CodeAnalyzerScopeIndex(const std::vector<CodeAnalyzerFunction>& functions,
        const std::vector<CodeAnalyzerLineUsage>& lineUsages);

    std::set<std::string>
    localFunctionNamesFor(const CodeAnalyzerFunction& function) const;
    const CodeAnalyzerFunction*
    childFunctionAtLine(const CodeAnalyzerFunction& function, int lineNumber) const;
    const CodeAnalyzerFunction*
    functionByLine(int lineNumber) const;
    std::set<std::string>
    parentScopeSymbolsFor(const CodeAnalyzerFunction& function) const;

private:
    void
    appendAssignedSymbols(
        std::set<std::string>& symbols, const CodeAnalyzerFunction& function) const;

    const std::vector<CodeAnalyzerFunction>& m_functions;
    const std::vector<CodeAnalyzerLineUsage>& m_lineUsages;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
