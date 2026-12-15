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
#include <cstdio>
#include <utility>
#include <string>
#include <vector>
#include "AbstractSyntaxTree.hpp"
#include "FunctionDef.hpp"
#include "MacroFunctionDef.hpp"
#include "ParserState.hpp"
#include "nlsInterpreter_exports.h"
#include "LexerContext.hpp"
//=============================================================================
namespace Nelson {
struct ParserDiagnostic
{
    std::string message;
    std::string filename;
    int line = 0;
    int column = 0;
};
//=============================================================================
struct ParserContext
{
    AbstractSyntaxTreePtr ast = nullptr;
    MacroFunctionDef* macroFunctionDef = nullptr;
    ParserState parserState = FuncDef;
    ParserDiagnostic diagnostic;

    ParserState
    state() const
    {
        return parserState;
    }
};
//=============================================================================
// Owning result for static parses. The raw ParserContext remains convenient for
// existing interpreter paths; this wrapper takes ownership of all nodes created
// by one parse and of any unregistered function definitions returned by it.
class NLSINTERPRETER_IMPEXP ParserSessionResult
{
public:
    ParserContext parserContext;
    AbstractSyntaxTreePtrVector astNodes;

    ParserSessionResult() = default;
    ~ParserSessionResult();
    ParserSessionResult(const ParserSessionResult&) = delete;
    ParserSessionResult&
    operator=(const ParserSessionResult&)
        = delete;
    ParserSessionResult(ParserSessionResult&& other) noexcept;
    ParserSessionResult&
    operator=(ParserSessionResult&& other) noexcept;

private:
    MacroFunctionDef* functionDefinitions = nullptr;
    friend NLSINTERPRETER_IMPEXP ParserSessionResult
    parseStringSession(
        LexerContext& lexerContext, const std::string& source, const std::string& sourceName);
};
//=============================================================================
NLSINTERPRETER_IMPEXP ParserSessionResult
parseStringSession(
    LexerContext& lexerContext, const std::string& source, const std::string& sourceName = "");
NLSINTERPRETER_IMPEXP ParserSessionResult
parseStringSession(const std::string& source, const std::string& sourceName = "");
NLSINTERPRETER_IMPEXP void
clearLastParserResult();
//=============================================================================
NLSINTERPRETER_IMPEXP void
resetParser();
NLSINTERPRETER_IMPEXP AbstractSyntaxTreePtr
getParsedScriptBlock();
NLSINTERPRETER_IMPEXP MacroFunctionDef*
getParsedFunctionDef();
NLSINTERPRETER_IMPEXP ParserState
parseState();
NLSINTERPRETER_IMPEXP ParserState
parseString(LexerContext& lexerContext, const std::string& txt);
NLSINTERPRETER_IMPEXP ParserContext
parseStringResult(LexerContext& lexerContext, const std::string& txt);
NLSINTERPRETER_IMPEXP ParserState
parseFile(LexerContext& lexerContext, FILE* /*fp*/, const std::string& /*fname*/);
NLSINTERPRETER_IMPEXP ParserContext
parseFileResult(LexerContext& lexerContext, FILE* /*fp*/, const std::string& /*fname*/);
/**
 * Ranges [start, end) of the metaclass queries "?Name" / "?pkg.Name" in the source
 * (strings and comments skipped). Runtime parsing rewrites them as
 * metaclass('Name'); AST parsing uses an internal equivalent and preserves the source range.
 */
NLSINTERPRETER_IMPEXP std::vector<std::pair<size_t, size_t>>
findMetaclassQueryRanges(const std::string& txt);
// Lex a source buffer to its end without constructing or registering functions.
// The caller supplies source text with metaclass queries replaced by equal-width
// identifiers, and receives offsets in that same buffer.
NLSINTERPRETER_IMPEXP bool
collectSourceLexemes(const std::string& source, std::vector<LexerTokenSourceSpan>& tokens,
    std::vector<LexerCommentSourceSpan>& comments, std::string& error);
//=============================================================================
} // namespace Nelson
//=============================================================================
