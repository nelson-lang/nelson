//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "AstParser.hpp"
#include <fstream>
#include <filesystem>
#include <algorithm>
#include <cctype>
#include <limits>
#include <optional>
#include <sstream>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include "AbstractSyntaxTree.hpp"
#include "ClassdefParserNative.hpp"
#include "BytecodeVMRange.hpp"
#include "LexerContext.hpp"
#include "characters_encoding.hpp"
#include "Error.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "MacroFunctionDef.hpp"
#include "NelsonException.hpp"
#include "NelsonParserTokens.hpp"
#include "ParserInterface.hpp"
#include <picoSHA2/picosha2.h>
#include "nlohmann/json.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace {
using Json = nlohmann::ordered_json;
constexpr const char* AST_SCHEMA_VERSION = "1.4.0";
//=============================================================================
std::string
nodeKind(const AbstractSyntaxTree* node)
{
    if (node == nullptr) {
        return "UnsupportedSyntax";
    }
    if (node->type == id_node) {
        return "Name";
    }
    if (node->type == reserved_node) {
        switch (node->tokenNumber) {
        case NLS_KEYWORD_IF:
            return "If";
        case NLS_KEYWORD_FOR:
            return "For";
        case NLS_KEYWORD_WHILE:
            return "While";
        case NLS_KEYWORD_SWITCH:
            return "Switch";
        case NLS_KEYWORD_TRY:
            return "Try";
        case NLS_KEYWORD_BREAK:
            return "Break";
        case NLS_KEYWORD_CONTINUE:
            return "Continue";
        case NLS_KEYWORD_RETURN:
            return "Return";
        case NLS_KEYWORD_END:
            return "EndIndex";
        default:
            break;
        }
    }
    if (node->type != non_terminal) {
        return node->type == null_node ? "Empty" : "Literal";
    }
    switch (node->opNum) {
    case OP_BLOCK:
        return "Block";
    case OP_ASSIGN:
        return "Assignment";
    case OP_COLON:
        return "Range";
    case OP_UMINUS:
    case OP_UPLUS:
    case OP_NOT:
        return "Unary";
    case OP_PLUS:
    case OP_SUBTRACT:
    case OP_TIMES:
    case OP_RDIV:
    case OP_LDIV:
    case OP_OR:
    case OP_AND:
    case OP_SOR:
    case OP_SAND:
    case OP_LT:
    case OP_LEQ:
    case OP_GT:
    case OP_GEQ:
    case OP_EQ:
    case OP_NEQ:
    case OP_DOT_TIMES:
    case OP_DOT_RDIV:
    case OP_DOT_LDIV:
    case OP_MPOWER:
    case OP_POWER:
        return "Binary";
    case OP_TRANSPOSE:
    case OP_DOT_TRANSPOSE:
        return "Unary";
    case OP_BRACKETS:
        return "Matrix";
    case OP_BRACES:
        return "Cell";
    case OP_PARENS:
        return "ParenApply";
    case OP_DOT:
        return "Field";
    case OP_DOTDYN:
        return "DynamicField";
    case OP_ALL:
        return "AllIndices";
    case OP_FUNCTION_HANDLE_ANONYMOUS:
        return "AnonymousFunction";
    case OP_FUNCTION_HANDLE_NAMED:
        return "FunctionHandle";
    case OP_ARGUMENTS:
        return "ArgumentsBlock";
    case OP_CSTAT:
    case OP_CASEBLOCK:
    case OP_ELSEIFBLOCK:
        return "UnsupportedSyntax";
    case OP_SCALL:
        return "Command";
    case OP_RHS:
        return "Expression";
    case OP_MULTICALL:
        return "Call";
    case OP_EMPTY:
        return "Matrix";
    case OP_EMPTY_CELL:
        return "Cell";
    case OP_SEMICOLON:
        return "RowSeparator";
    case OP_NULL:
        return "Empty";
    case OP_RSTATEMENT:
        return "DisplayStatement";
    case OP_QSTATEMENT:
        return "ExpressionStatement";
    case OP_KEYWORD:
        return "Keyword";
    case OP_POSTFIX:
        return "Postfix";
    case OP_SUPERCLASS_CALL:
        return "SuperclassCall";
    default:
        return "UnsupportedSyntax";
    }
}
//=============================================================================
std::string
operatorText(const AbstractSyntaxTree* node)
{
    if (node == nullptr || node->type != non_terminal) {
        return {};
    }
    switch (node->opNum) {
    case OP_ASSIGN:
        return "=";
    case OP_COLON:
        return ":";
    case OP_PLUS:
        return "+";
    case OP_SUBTRACT:
        return "-";
    case OP_TIMES:
        return "*";
    case OP_RDIV:
        return "/";
    case OP_LDIV:
        return "\\";
    case OP_OR:
        return "|";
    case OP_AND:
        return "&";
    case OP_SOR:
        return "||";
    case OP_SAND:
        return "&&";
    case OP_LT:
        return "<";
    case OP_LEQ:
        return "<=";
    case OP_GT:
        return ">";
    case OP_GEQ:
        return ">=";
    case OP_EQ:
        return "==";
    case OP_NEQ:
        return "~=";
    case OP_DOT_TIMES:
        return ".*";
    case OP_DOT_RDIV:
        return "./";
    case OP_DOT_LDIV:
        return ".\\";
    case OP_UMINUS:
        return "-";
    case OP_UPLUS:
        return "+";
    case OP_NOT:
        return "~";
    case OP_MPOWER:
        return "^";
    case OP_POWER:
        return ".^";
    case OP_TRANSPOSE:
        return "'";
    case OP_DOT_TRANSPOSE:
        return ".'";
    default:
        return {};
    }
}
//=============================================================================
struct NormalizedSource
{
    std::string text;
    std::vector<size_t> normalizedToSource { 0 };
};
//=============================================================================
NormalizedSource
normalizeForSpanMapping(const std::string& source)
{
    NormalizedSource result;
    size_t i = 0;
    while (i < source.size()) {
        if (source[i] == '\r') {
            const size_t newlineWidth = (i + 1 < source.size() && source[i + 1] == '\n') ? 2 : 1;
            result.text.push_back('\n');
            result.normalizedToSource.push_back(i + newlineWidth);
            i += newlineWidth;
            continue;
        }
        if (source[i] == '\n') {
            result.text.push_back('\n');
            result.normalizedToSource.push_back(i + 1);
            ++i;
            continue;
        }
        result.text.push_back(source[i]);
        result.normalizedToSource.push_back(i + 1);
        ++i;
    }
    if (result.text.empty() || result.text.back() != '\n') {
        result.text.push_back('\n');
        result.normalizedToSource.push_back(source.size());
    }
    return result;
}
//=============================================================================
using ByteRange = std::pair<size_t, size_t>;
struct ControlSourceRange
{
    ByteRange keyword;
    std::optional<ByteRange> end;
    std::vector<ByteRange> branches;
};
//=============================================================================
class AstSpanResolver
{
public:
    AstSpanResolver(const std::string& source, const std::vector<size_t>& offsetMap,
        const std::vector<LexerTokenSourceSpan>& tokens,
        const std::vector<ByteRange>& metaclassQueries, bool includeUtf16Offsets, Evaluator* eval)
        : source(source)
        , offsetMap(offsetMap)
        , metaclassQueries(metaclassQueries)
        , includeUtf16Offsets(includeUtf16Offsets)
        , eval(eval)
    {
        for (const auto& token : tokens) {
            tokensInSourceOrder.push_back(token);
            tokensByContext[token.context].push_back(token);
        }
        if (includeUtf16Offsets) {
            // Build offsets once so exporting many spans does not rescan the
            // entire source for every UTF-16 position.
            utf16Offsets.reserve(source.size() + 1);
            utf16Offsets.push_back(0);
            size_t units = 0;
            for (unsigned char ch : source) {
                if ((ch & 0xC0) != 0x80) {
                    units += (ch & 0xF8) == 0xF0 ? 2 : 1;
                }
                utf16Offsets.push_back(units);
            }
        }
        lineStarts.push_back(0);
        for (size_t i = 0; i < source.size(); ++i) {
            if (source[i] == '\r') {
                if (i + 1 < source.size() && source[i + 1] == '\n') {
                    ++i;
                }
                lineStarts.push_back(i + 1);
            } else if (source[i] == '\n') {
                lineStarts.push_back(i + 1);
            }
        }
    }

    void
    pollCancellation()
    {
        if (eval != nullptr && (++visitedNodes & 4095) == 0) {
            bcvm_detail::pollInterrupt(eval);
        }
    }

    std::optional<ByteRange>
    tokenRange(AbstractSyntaxTree* node, const std::string& expectedText = {}, int tokenType = -1,
        bool useNodeText = true)
    {
        if (node == nullptr) {
            return std::nullopt;
        }
        const int expectedType = tokenType < 0 ? node->tokenNumber : tokenType;
        std::string expectedToken = expectedText;
        if (expectedToken.empty() && useNodeText) {
            expectedToken = node->text;
        }
        const std::string cursorKey = std::to_string(expectedType) + ":" + expectedToken;
        auto advanceTextCursor = [&](const LexerTokenSourceSpan& token) {
            if (expectedToken.empty()) {
                return;
            }
            auto sourceToken
                = std::lower_bound(tokensInSourceOrder.begin(), tokensInSourceOrder.end(),
                    token.startOffset, [](const LexerTokenSourceSpan& candidate, size_t offset) {
                        return candidate.startOffset < offset;
                    });
            if (sourceToken != tokensInSourceOrder.end()
                && sourceToken->startOffset == token.startOffset
                && sourceToken->endOffset == token.endOffset
                && sourceToken->tokenType == token.tokenType) {
                const size_t sourceIndex
                    = static_cast<size_t>(sourceToken - tokensInSourceOrder.begin());
                size_t& sourceCursor = tokenTextCursors[cursorKey];
                sourceCursor = std::max(sourceCursor, sourceIndex + 1);
            }
        };
        auto matches = [&](const LexerTokenSourceSpan& token, bool requireTokenType) {
            if (requireTokenType && expectedType != 0 && token.tokenType != expectedType) {
                return false;
            }
            if (expectedToken.empty()) {
                return true;
            }
            const std::string tokenText = normalizedTokenText(token);
            if (tokenText == expectedToken) {
                return true;
            }
            if (tokenText.size() < expectedToken.size()
                || tokenText.compare(0, expectedToken.size(), expectedToken) != 0) {
                return false;
            }
            return std::all_of(
                tokenText.begin() + static_cast<std::ptrdiff_t>(expectedToken.size()),
                tokenText.end(), [](unsigned char ch) { return std::isspace(ch) != 0; });
        };
        auto rangeFor = [&](const LexerTokenSourceSpan& token) -> std::optional<ByteRange> {
            if (token.startOffset >= offsetMap.size() || token.endOffset >= offsetMap.size()) {
                return std::nullopt;
            }
            const size_t startByte = offsetMap[token.startOffset];
            size_t endOffset = token.endOffset;
            const std::string tokenText = normalizedTokenText(token);
            if (!expectedToken.empty() && tokenText.size() > expectedToken.size()
                && tokenText.compare(0, expectedToken.size(), expectedToken) == 0
                && std::all_of(
                    tokenText.begin() + static_cast<std::ptrdiff_t>(expectedToken.size()),
                    tokenText.end(), [](unsigned char ch) { return std::isspace(ch) != 0; })) {
                endOffset = token.startOffset + expectedToken.size();
            }
            if (endOffset >= offsetMap.size()) {
                return std::nullopt;
            }
            const size_t endByte = offsetMap[endOffset];
            if (startByte <= endByte && endByte <= source.size()) {
                return ByteRange { startByte, endByte };
            }
            return std::nullopt;
        };

        // Prefer the parser context. It remains the most precise association,
        // while the lexical spelling fallback handles identifiers whose AST
        // node keeps a context from before the lexer advanced to the token end.
        auto found = tokensByContext.find(node->getContext());
        if (found != tokensByContext.end()) {
            size_t& cursor = tokenCursors[node->getContext()];
            const auto& candidates = found->second;
            for (size_t i = cursor; i < candidates.size(); ++i) {
                const auto& token = candidates[i];
                if (!matches(token, true)) {
                    continue;
                }
                cursor = i + 1;
                advanceTextCursor(token);
                return rangeFor(token);
            }
        }

        if (expectedToken.empty()) {
            return std::nullopt;
        }
        size_t& sourceCursor = tokenTextCursors[cursorKey];
        for (size_t i = sourceCursor; i < tokensInSourceOrder.size(); ++i) {
            const auto& token = tokensInSourceOrder[i];
            if (!matches(token, true)) {
                continue;
            }
            sourceCursor = i + 1;
            advanceTextCursor(token);
            return rangeFor(token);
        }
        for (size_t i = sourceCursor; i < tokensInSourceOrder.size(); ++i) {
            const auto& token = tokensInSourceOrder[i];
            if (!matches(token, false)) {
                continue;
            }
            sourceCursor = i + 1;
            advanceTextCursor(token);
            return rangeFor(token);
        }
        return std::nullopt;
    }

    Json
    spanJson(const std::optional<ByteRange>& range) const
    {
        if (!range.has_value() || range->first > range->second || range->second > source.size()) {
            return Json { { "precision", "unknown" } };
        }
        const auto start = lineColumn(range->first);
        const auto end = lineColumn(range->second);
        Json result { { "startByte", range->first }, { "endByte", range->second },
            { "startLine", start.first }, { "startColumn", start.second }, { "endLine", end.first },
            { "endColumn", end.second }, { "precision", "exact" } };
        if (includeUtf16Offsets) {
            result["startUtf16"] = utf16Offset(range->first);
            result["endUtf16"] = utf16Offset(range->second);
        }
        return result;
    }

    Json
    physicalLinesSpan(size_t first, size_t last, const std::string& name) const
    {
        if (first == 0 || last < first || last > lineStarts.size()) {
            return spanJson(std::nullopt);
        }
        size_t nameStart = lineStarts[first - 1];
        while (
            nameStart < source.size() && (source[nameStart] == ' ' || source[nameStart] == '\t')) {
            ++nameStart;
        }
        // Parser contexts can lack a reliable line number. Avoid presenting a
        // location as exact when the expected declaration is absent there.
        if (name.empty() || source.compare(nameStart, name.size(), name) != 0) {
            return spanJson(std::nullopt);
        }
        size_t end = last < lineStarts.size() ? lineStarts[last] : source.size();
        while (end > lineStarts[last - 1] && (source[end - 1] == '\n' || source[end - 1] == '\r')) {
            --end;
        }
        return spanJson(ByteRange { lineStarts[first - 1], end });
    }

    Json
    diagnosticSpan(size_t line, size_t column) const
    {
        if (line == 0 || column == 0 || line > lineStarts.size()) {
            return spanJson(std::nullopt);
        }
        size_t offset = lineStarts[line - 1];
        size_t remaining = column - 1;
        while (remaining > 0 && offset < source.size() && source[offset] != '\r'
            && source[offset] != '\n') {
            ++offset;
            while (offset < source.size()
                && (static_cast<unsigned char>(source[offset]) & 0xC0) == 0x80) {
                ++offset;
            }
            --remaining;
        }
        if (remaining != 0) {
            return spanJson(std::nullopt);
        }
        Json span = spanJson(std::optional<ByteRange>(ByteRange { offset, offset }));
        span["precision"] = "approximate";
        return span;
    }

    std::string
    tokenText(const ByteRange& range) const
    {
        if (range.first > range.second || range.second > source.size()) {
            return {};
        }
        return source.substr(range.first, range.second - range.first);
    }

    std::optional<ByteRange>
    sourceTokenRange(const LexerTokenSourceSpan& token) const
    {
        if (token.startOffset >= offsetMap.size() || token.endOffset >= offsetMap.size()) {
            return std::nullopt;
        }
        const size_t start = offsetMap[token.startOffset];
        const size_t end = offsetMap[token.endOffset];
        if (start > end || end > source.size()) {
            return std::nullopt;
        }
        return ByteRange { start, end };
    }

    std::optional<ByteRange>
    delimiterRange(char open, char close, const std::optional<ByteRange>& contents,
        const std::optional<size_t>& anchor = std::nullopt)
    {
        if (!delimitersBuilt) {
            delimitersBuilt = true;
            std::vector<std::pair<char, ByteRange>> stack;
            for (const auto& token : tokensInSourceOrder) {
                const auto range = sourceTokenRange(token);
                if (!range.has_value() || range->second != range->first + 1) {
                    continue;
                }
                const char ch = source[range->first];
                if (ch == '(' || ch == '[' || ch == '{') {
                    stack.emplace_back(ch, *range);
                } else if (ch == ')' || ch == ']' || ch == '}') {
                    const char matching = ch == ')' ? '(' : ch == ']' ? '[' : '{';
                    if (!stack.empty() && stack.back().first == matching) {
                        const auto entry = stack.back();
                        stack.pop_back();
                        delimiterPairs.emplace_back(
                            entry.first, ByteRange { entry.second.first, range->second });
                    }
                }
            }
            std::sort(delimiterPairs.begin(), delimiterPairs.end(),
                [](const auto& a, const auto& b) { return a.second.first < b.second.first; });
        }
        const char expectedClose = open == '(' ? ')' : open == '[' ? ']' : '}';
        if (close != expectedClose) {
            return std::nullopt;
        }
        const size_t position = anchor.has_value() ? *anchor
            : contents.has_value()                 ? contents->first
                                                   : source.size();
        auto it = std::upper_bound(delimiterPairs.begin(), delimiterPairs.end(), position,
            [](size_t offset, const auto& pair) { return offset < pair.second.first; });
        if (anchor.has_value()) {
            it = std::lower_bound(delimiterPairs.begin(), delimiterPairs.end(), *anchor,
                [](const auto& pair, size_t offset) { return pair.second.first < offset; });
            if (it == delimiterPairs.end() || it->first != open) {
                return std::nullopt;
            }
            for (size_t i = *anchor; i < it->second.first; ++i) {
                if (!std::isspace(static_cast<unsigned char>(source[i]))) {
                    return std::nullopt;
                }
            }
            return it->second;
        }
        while (it != delimiterPairs.begin()) {
            --it;
            if (it->first == open && contents.has_value() && it->second.first <= contents->first
                && contents->second < it->second.second) {
                return it->second;
            }
        }
        return std::nullopt;
    }

    std::optional<ByteRange>
    statementRange(const std::optional<ByteRange>& range) const
    {
        if (!range.has_value()) {
            return std::nullopt;
        }
        size_t end = range->second;
        while (end < source.size() && (source[end] == ' ' || source[end] == '\t')) {
            ++end;
        }
        if (end < source.size() && source[end] == ';') {
            ++end;
        } else {
            end = range->second;
        }
        return ByteRange { range->first, end };
    }

    std::optional<ByteRange>
    fieldRange(const std::optional<ByteRange>& contents, std::optional<size_t> anchor) const
    {
        if (!contents.has_value()) {
            return std::nullopt;
        }
        size_t dot = contents->first;
        while (dot > 0 && std::isspace(static_cast<unsigned char>(source[dot - 1]))) {
            --dot;
        }
        if (dot == 0 || source[dot - 1] != '.') {
            return std::nullopt;
        }
        --dot;
        if (anchor.has_value() && dot < *anchor) {
            return std::nullopt;
        }
        return ByteRange { dot, contents->second };
    }

    std::optional<ByteRange>
    groupRange(const std::optional<ByteRange>& contents)
    {
        if (!contents.has_value()) {
            return std::nullopt;
        }
        size_t left = contents->first;
        size_t right = contents->second;
        while (left > 0 && std::isspace(static_cast<unsigned char>(source[left - 1]))) {
            --left;
        }
        while (right < source.size() && std::isspace(static_cast<unsigned char>(source[right]))) {
            ++right;
        }
        if (left == 0 || right == source.size() || source[left - 1] != '('
            || source[right] != ')') {
            return std::nullopt;
        }
        const auto pair = delimiterRange('(', ')', contents);
        if (!pair.has_value()) {
            return std::nullopt;
        }
        if (pair->first != left - 1 || pair->second != right + 1) {
            return std::nullopt;
        }
        size_t before = pair->first;
        while (before > 0 && (source[before - 1] == ' ' || source[before - 1] == '\t')) {
            --before;
        }
        if (before > 0) {
            const unsigned char ch = static_cast<unsigned char>(source[before - 1]);
            if (std::isalnum(ch) || ch == '_' || ch == ')' || ch == ']' || ch == '}' || ch == '.'
                || ch == '@') {
                return std::nullopt;
            }
        }
        return pair;
    }

    std::vector<ByteRange>
    declarationNames(const ByteRange& keyword, size_t& end) const
    {
        std::vector<ByteRange> names;
        end = keyword.second;
        size_t i = end;
        while (i < source.size()) {
            while (i < source.size() && (source[i] == ' ' || source[i] == '\t')) {
                ++i;
            }
            const size_t start = i;
            if (i >= source.size()
                || !(std::isalpha(static_cast<unsigned char>(source[i])) || source[i] == '_')) {
                break;
            }
            while (i < source.size()
                && (std::isalnum(static_cast<unsigned char>(source[i])) || source[i] == '_'
                    || source[i] == '.' || source[i] == '*')) {
                ++i;
            }
            names.emplace_back(start, i);
            end = i;
        }
        return names;
    }

    const ControlSourceRange*
    controlRange(const ByteRange& keyword)
    {
        if (!controlRangesBuilt) {
            buildControlRanges();
        }
        const auto found = controlRanges.find(keyword.first);
        return found == controlRanges.end() ? nullptr : &found->second;
    }

    ByteRange
    branchRange(const ControlSourceRange& control, size_t index) const
    {
        const ByteRange keyword = index == 0 ? control.keyword : control.branches[index - 1];
        size_t end = index < control.branches.size() ? control.branches[index].first
            : control.end.has_value()                ? control.end->first
                                                     : keyword.second;
        while (end > keyword.second && std::isspace(static_cast<unsigned char>(source[end - 1]))) {
            --end;
        }
        return { keyword.first, end };
    }

    std::optional<ByteRange>
    metaclassQueryRange(AbstractSyntaxTree* node) const
    {
        if (node == nullptr || node->type != id_node) {
            return std::nullopt;
        }
        const auto found = tokensByContext.find(node->getContext());
        if (found == tokensByContext.end()) {
            return std::nullopt;
        }
        for (const auto& token : found->second) {
            if (node->tokenNumber != 0 && token.tokenType != node->tokenNumber) {
                continue;
            }
            if (token.startOffset >= offsetMap.size() || token.endOffset >= offsetMap.size()) {
                continue;
            }
            const ByteRange range { offsetMap[token.startOffset], offsetMap[token.endOffset] };
            if (range.second > source.size() || range.first >= range.second
                || source[range.first] != '?') {
                continue;
            }
            if (std::find(metaclassQueries.begin(), metaclassQueries.end(), range)
                != metaclassQueries.end()) {
                return range;
            }
        }
        return std::nullopt;
    }

    std::optional<ByteRange>
    controlKeywordBefore(const std::optional<ByteRange>& nextRange) const
    {
        if (!nextRange.has_value()) {
            return std::nullopt;
        }
        const auto nextPosition = lineColumn(nextRange->first);
        const auto normalizedPosition
            = std::lower_bound(offsetMap.begin(), offsetMap.end(), nextRange->first);
        if (normalizedPosition == offsetMap.end()) {
            return std::nullopt;
        }
        const size_t nextNormalizedOffset
            = static_cast<size_t>(normalizedPosition - offsetMap.begin());
        static const std::unordered_set<std::string> keywords
            = { "if", "elseif", "for", "while", "switch", "try", "case", "otherwise", "catch" };
        auto token = std::lower_bound(tokensInSourceOrder.begin(), tokensInSourceOrder.end(),
            nextNormalizedOffset, [](const LexerTokenSourceSpan& candidate, size_t offset) {
                return candidate.startOffset < offset;
            });
        while (token != tokensInSourceOrder.begin()) {
            --token;
            const auto& candidateToken = *token;
            if (candidateToken.startOffset >= offsetMap.size()
                || candidateToken.endOffset >= offsetMap.size()) {
                continue;
            }
            const size_t start = offsetMap[candidateToken.startOffset];
            const size_t end = offsetMap[candidateToken.endOffset];
            if (end > nextRange->first || start > end || end > source.size()) {
                continue;
            }
            const auto position = lineColumn(start);
            if (position.first + 1 < nextPosition.first) {
                break;
            }
            const std::string candidate = source.substr(start, end - start);
            if (keywords.find(candidate) != keywords.end()) {
                return ByteRange { start, end };
            }
        }
        return std::nullopt;
    }

    static std::optional<ByteRange>
    unionRanges(const std::vector<std::optional<ByteRange>>& ranges)
    {
        if (ranges.empty()) {
            return std::nullopt;
        }
        size_t start = std::numeric_limits<size_t>::max();
        size_t end = 0;
        for (const auto& range : ranges) {
            if (!range.has_value()) {
                return std::nullopt;
            }
            start = std::min(start, range->first);
            end = std::max(end, range->second);
        }
        return ByteRange { start, end };
    }

private:
    void
    buildControlRanges()
    {
        controlRangesBuilt = true;
        std::vector<size_t> stack;
        for (const auto& token : tokensInSourceOrder) {
            const auto range = sourceTokenRange(token);
            if (!range.has_value() || range->first == range->second) {
                continue;
            }
            switch (token.tokenType) {
            case IF:
            case FOR:
            case WHILE:
            case SWITCH:
            case TRY:
                controlRanges.emplace(
                    range->first, ControlSourceRange { *range, std::nullopt, {} });
                stack.push_back(range->first);
                break;
            case ELSEIF:
            case ELSE:
            case CASE:
            case OTHERWISE:
            case CATCH:
                if (!stack.empty()) {
                    controlRanges.at(stack.back()).branches.push_back(*range);
                }
                break;
            case END:
                if (!stack.empty()) {
                    controlRanges.at(stack.back()).end = *range;
                    stack.pop_back();
                }
                break;
            default:
                break;
            }
        }
    }
    size_t
    utf16Offset(size_t byteOffset) const
    {
        return utf16Offsets[std::min(byteOffset, source.size())];
    }

    std::string
    normalizedTokenText(const LexerTokenSourceSpan& token) const
    {
        if (token.startOffset > token.endOffset || token.endOffset >= offsetMap.size()) {
            return {};
        }
        const size_t start = offsetMap[token.startOffset];
        const size_t end = offsetMap[token.endOffset];
        return start <= end && end <= source.size() ? source.substr(start, end - start)
                                                    : std::string();
    }

    std::pair<size_t, size_t>
    lineColumn(size_t byteOffset) const
    {
        auto it = std::upper_bound(lineStarts.begin(), lineStarts.end(), byteOffset);
        const size_t lineIndex
            = it == lineStarts.begin() ? 0 : static_cast<size_t>(it - lineStarts.begin() - 1);
        const size_t lineStart = lineStarts[lineIndex];
        size_t column = 1;
        for (size_t i = lineStart; i < byteOffset && i < source.size(); ++i) {
            const unsigned char ch = static_cast<unsigned char>(source[i]);
            if ((ch & 0xC0) != 0x80) {
                ++column;
            }
        }
        return { lineIndex + 1, column };
    }

    const std::string& source;
    const std::vector<size_t>& offsetMap;
    const std::vector<ByteRange>& metaclassQueries;
    std::vector<LexerTokenSourceSpan> tokensInSourceOrder;
    std::unordered_map<int, std::vector<LexerTokenSourceSpan>> tokensByContext;
    std::unordered_map<int, size_t> tokenCursors;
    std::unordered_map<std::string, size_t> tokenTextCursors;
    std::vector<size_t> lineStarts;
    std::vector<size_t> utf16Offsets;
    std::unordered_map<size_t, ControlSourceRange> controlRanges;
    std::vector<std::pair<char, ByteRange>> delimiterPairs;
    bool delimitersBuilt = false;
    bool controlRangesBuilt = false;
    bool includeUtf16Offsets = false;
    Evaluator* eval = nullptr;
    size_t visitedNodes = 0;
};
//=============================================================================
struct SerializedAstNode
{
    Json json;
    std::optional<ByteRange> range;
};
//=============================================================================
void
shiftNodeIds(Json& value)
{
    if (value.is_object()) {
        if (value.contains("kind") && value.contains("id") && value.contains("span")) {
            value["id"] = value["id"].get<uint64>() + 1;
        }
        for (auto& child : value.items()) {
            shiftNodeIds(child.value());
        }
    } else if (value.is_array()) {
        for (auto& child : value) {
            shiftNodeIds(child);
        }
    }
}
//=============================================================================
void
setIndexDimension(Json& value, size_t dimension)
{
    if (value.is_object()) {
        const std::string kind = value.value("kind", std::string());
        if (kind == "ParenApply" || kind == "BraceIndex") {
            return;
        }
        if (kind == "EndIndex") {
            value["dimension"] = dimension;
        }
        for (auto& child : value.items()) {
            setIndexDimension(child.value(), dimension);
        }
    } else if (value.is_array()) {
        for (auto& child : value) {
            setIndexDimension(child, dimension);
        }
    }
}
//=============================================================================
int
controlTokenType(const AbstractSyntaxTree* node)
{
    if (node == nullptr || node->type != reserved_node) {
        return -1;
    }
    switch (node->tokenNumber) {
    case NLS_KEYWORD_IF:
        return IF;
    case NLS_KEYWORD_FOR:
        return FOR;
    case NLS_KEYWORD_WHILE:
        return WHILE;
    case NLS_KEYWORD_SWITCH:
        return SWITCH;
    case NLS_KEYWORD_TRY:
        return TRY;
    case NLS_KEYWORD_BREAK:
        return BREAK;
    case NLS_KEYWORD_CONTINUE:
        return CONTINUE;
    case NLS_KEYWORD_RETURN:
        return RETURN;
    default:
        return -1;
    }
}
//=============================================================================
SerializedAstNode
astNodeJson(AbstractSyntaxTree* node, uint64& nextId, AstSpanResolver& spanResolver,
    size_t depth = 0, std::optional<size_t> delimiterAnchor = std::nullopt)
{
    spanResolver.pollCancellation();
    if (depth > 2048) {
        Json error = Json::object();
        error["kind"] = "UnsupportedSyntax";
        error["id"] = nextId++;
        error["span"] = spanResolver.spanJson(std::nullopt);
        error["message"] = "AST depth limit reached.";
        return { std::move(error), std::nullopt };
    }
    const int controlType = controlTokenType(node);
    if (controlType >= 0) {
        const auto keyword = spanResolver.tokenRange(node, {}, controlType);
        if (!keyword.has_value()) {
            // The parser inserts a return at a function terminator. It has no
            // source statement and must not be exported as a return.
            Json empty { { "kind", "Empty" }, { "id", nextId++ },
                { "span", spanResolver.spanJson(std::nullopt) }, { "children", Json::array() } };
            return { std::move(empty), std::nullopt };
        }
        Json result = Json::object();
        result["kind"] = nodeKind(node);
        result["id"] = nextId++;
        result["text"] = spanResolver.tokenText(*keyword);
        result["keywordSpan"] = spanResolver.spanJson(keyword);
        const ControlSourceRange* control = nullptr;
        if (controlType == IF || controlType == FOR || controlType == WHILE || controlType == SWITCH
            || controlType == TRY) {
            control = spanResolver.controlRange(*keyword);
            if (control == nullptr || !control->end.has_value()) {
                result["kind"] = "UnsupportedSyntax";
                result["message"] = "The control block source range could not be established.";
                result["span"] = spanResolver.spanJson(keyword);
                return { std::move(result), keyword };
            }
        }
        auto serialize = [&](AbstractSyntaxTree* child) {
            return astNodeJson(child, nextId, spanResolver, depth + 1).json;
        };
        auto serializeExpression = [&](AbstractSyntaxTree* child) {
            if (child != nullptr && child->type == non_terminal && child->opNum == OP_RHS
                && child->down != nullptr && child->down->right == nullptr) {
                child = child->down;
            }
            return serialize(child);
        };
        auto makeBranch = [&](const char* kind, const ByteRange& branchKeyword,
                              const ByteRange& branchSpan, const char* expressionRole,
                              AbstractSyntaxTree* expression, AbstractSyntaxTree* body) {
            Json branch = Json::object();
            branch["kind"] = kind;
            branch["id"] = nextId++;
            branch["text"] = spanResolver.tokenText(branchKeyword);
            branch["keywordSpan"] = spanResolver.spanJson(std::optional<ByteRange>(branchKeyword));
            branch["span"] = spanResolver.spanJson(std::optional<ByteRange>(branchSpan));
            if (expression != nullptr) {
                branch[expressionRole] = serializeExpression(expression);
            }
            if (body != nullptr) {
                branch["body"] = serialize(body);
            }
            return branch;
        };
        auto serializeName = [&](AbstractSyntaxTree* name) {
            Json value = Json::object();
            value["kind"] = "Name";
            value["id"] = nextId++;
            value["text"] = name->text;
            value["children"] = Json::array();
            value["span"] = spanResolver.spanJson(spanResolver.tokenRange(name));
            return value;
        };
        if (controlType == IF && control != nullptr && control->end.has_value()) {
            result["branches"] = Json::array();
            size_t branchIndex = 0;
            auto conditioned = [&](AbstractSyntaxTree* conditionBlock) {
                if (conditionBlock == nullptr || conditionBlock->down == nullptr
                    || branchIndex > control->branches.size()) {
                    return;
                }
                const ByteRange branchKeyword
                    = branchIndex == 0 ? control->keyword : control->branches[branchIndex - 1];
                AbstractSyntaxTree* condition = conditionBlock->down;
                result["branches"].push_back(makeBranch("Branch", branchKeyword,
                    spanResolver.branchRange(*control, branchIndex), "condition", condition,
                    condition->right));
                ++branchIndex;
            };
            AbstractSyntaxTree* first = node->down;
            conditioned(first);
            AbstractSyntaxTree* next = first == nullptr ? nullptr : first->right;
            if (next != nullptr && next->opNum == OP_ELSEIFBLOCK) {
                for (AbstractSyntaxTree* branch = next->down; branch != nullptr;
                    branch = branch->right) {
                    conditioned(branch);
                }
                next = next->right;
            }
            if (next != nullptr && branchIndex <= control->branches.size() && branchIndex > 0) {
                result["branches"].push_back(makeBranch("Branch",
                    control->branches[branchIndex - 1],
                    spanResolver.branchRange(*control, branchIndex), "condition", nullptr, next));
            }
        } else if (controlType == FOR) {
            AbstractSyntaxTree* variable = node->down;
            if (variable != nullptr) {
                result["variable"] = serializeName(variable);
                if (variable->down != nullptr) {
                    result["iterable"] = serializeExpression(variable->down);
                }
                if (variable->right != nullptr) {
                    result["body"] = serialize(variable->right);
                }
            }
        } else if (controlType == WHILE) {
            AbstractSyntaxTree* condition = node->down;
            if (condition != nullptr) {
                result["condition"] = serializeExpression(condition);
                if (condition->right != nullptr) {
                    result["body"] = serialize(condition->right);
                }
            }
        } else if (controlType == SWITCH && control != nullptr && control->end.has_value()) {
            result["cases"] = Json::array();
            AbstractSyntaxTree* expression = node->down;
            if (expression != nullptr) {
                result["expression"] = serializeExpression(expression);
                AbstractSyntaxTree* cases = expression->right;
                size_t branchIndex = 1;
                AbstractSyntaxTree* otherwise = cases;
                if (cases != nullptr && cases->opNum == OP_CASEBLOCK) {
                    for (AbstractSyntaxTree* item = cases->down; item != nullptr;
                        item = item->right) {
                        if (branchIndex > control->branches.size() || item->down == nullptr) {
                            break;
                        }
                        result["cases"].push_back(
                            makeBranch("Case", control->branches[branchIndex - 1],
                                spanResolver.branchRange(*control, branchIndex), "value",
                                item->down, item->down->right));
                        ++branchIndex;
                    }
                    otherwise = cases->right;
                }
                if (otherwise != nullptr && branchIndex <= control->branches.size()) {
                    result["otherwise"] = makeBranch("Branch", control->branches[branchIndex - 1],
                        spanResolver.branchRange(*control, branchIndex), "condition", nullptr,
                        otherwise);
                }
            }
        } else if (controlType == TRY && control != nullptr && control->end.has_value()) {
            AbstractSyntaxTree* body = node->down;
            if (body != nullptr) {
                result["body"] = serialize(body);
                if (body->right != nullptr && !control->branches.empty()) {
                    AbstractSyntaxTree* handler = body->right;
                    Json catchNode = Json::object();
                    catchNode["kind"] = "Catch";
                    catchNode["id"] = nextId++;
                    catchNode["text"] = spanResolver.tokenText(control->branches[0]);
                    catchNode["keywordSpan"]
                        = spanResolver.spanJson(std::optional<ByteRange>(control->branches[0]));
                    catchNode["span"] = spanResolver.spanJson(
                        std::optional<ByteRange>(spanResolver.branchRange(*control, 1)));
                    if (handler->type == id_node) {
                        catchNode["binding"] = serializeName(handler);
                    }
                    AbstractSyntaxTree* handlerBody
                        = handler->type == id_node ? handler->down : handler;
                    if (handlerBody != nullptr) {
                        catchNode["body"] = serialize(handlerBody);
                    }
                    result["handler"] = std::move(catchNode);
                }
            }
        }
        std::optional<ByteRange> range = keyword;
        if (controlType == IF || controlType == FOR || controlType == WHILE || controlType == SWITCH
            || controlType == TRY) {
            range = control != nullptr && control->end.has_value()
                ? std::optional<ByteRange>(ByteRange { keyword->first, control->end->second })
                : std::nullopt;
        }
        result["span"] = spanResolver.spanJson(range);
        return { std::move(result), range };
    }
    if (node != nullptr && node->type == id_node
        && node->text == "__nelson_internal_metaclass_query__") {
        const std::optional<ByteRange> queryRange = spanResolver.metaclassQueryRange(node);
        if (queryRange.has_value()) {
            Json query = Json::object();
            query["kind"] = "MetaClassQuery";
            query["id"] = nextId++;
            query["text"] = spanResolver.tokenText(*queryRange);
            query["name"]
                = spanResolver.tokenText(ByteRange { queryRange->first + 1, queryRange->second });
            query["children"] = Json::array();
            query["span"] = spanResolver.spanJson(queryRange);
            return { std::move(query), queryRange };
        }
    }
    if (node != nullptr && node->type == non_terminal && node->opNum == OP_SCALL
        && node->down != nullptr && node->down->type == id_node) {
        const std::string& command = node->down->text;
        if (command == "global" || command == "persistent" || command == "import") {
            const auto keyword = spanResolver.tokenRange(node->down);
            if (keyword.has_value()) {
                size_t end = keyword->second;
                const auto names = spanResolver.declarationNames(*keyword, end);
                Json result { { "kind",
                                  command == "global"           ? "Global"
                                      : command == "persistent" ? "Persistent"
                                                                : "Import" },
                    { "id", nextId++ }, { "text", command },
                    { "keywordSpan", spanResolver.spanJson(keyword) }, { "names", Json::array() } };
                for (const auto& name : names) {
                    result["names"].push_back(Json { { "kind", "Name" }, { "id", nextId++ },
                        { "text", spanResolver.tokenText(name) },
                        { "span", spanResolver.spanJson(std::optional<ByteRange>(name)) } });
                }
                const ByteRange range { keyword->first, end };
                result["span"] = spanResolver.spanJson(std::optional<ByteRange>(range));
                return { std::move(result), range };
            }
        }
    }
    Json output = Json::object();
    const bool ignoredOutput
        = node != nullptr && node->type == id_node && isPlaceholderIdentifier(node->text);
    std::string kind = ignoredOutput ? "IgnoredOutput" : nodeKind(node);
    if (kind == "Cell" && delimiterAnchor.has_value()) {
        kind = "BraceIndex";
    }
    output["kind"] = kind;
    output["id"] = nextId++;
    if (node != nullptr && !node->text.empty() && !ignoredOutput) {
        output["text"] = node->text;
    }
    const std::string op = operatorText(node);
    std::optional<ByteRange> operatorRange;
    std::optional<ByteRange> leafRange;
    if (node != nullptr && node->type == id_node) {
        leafRange = spanResolver.tokenRange(node, ignoredOutput ? "~" : "");
    }
    if (!op.empty()) {
        output["operator"] = op;
        operatorRange = spanResolver.tokenRange(node, op);
        if (operatorRange.has_value()) {
            output["operatorSpan"] = spanResolver.spanJson(operatorRange);
        }
    }
    Json children = Json::array();
    std::vector<std::optional<ByteRange>> childRanges;
    std::optional<size_t> childAnchor
        = leafRange.has_value() ? std::optional<size_t>(leafRange->second) : std::nullopt;
    if (node != nullptr) {
        size_t childIndex = 0;
        for (AbstractSyntaxTree* child = node->down; child != nullptr; child = child->right) {
            AbstractSyntaxTree* childToSerialize = child;
            if (kind == "Binary" && nodeKind(child) == "Expression" && child->down != nullptr
                && child->down->right == nullptr) {
                childToSerialize = child->down;
            }
            const std::optional<size_t> anchor
                = (node->type == id_node || kind == "Postfix") ? childAnchor : std::nullopt;
            SerializedAstNode serializedChild
                = astNodeJson(childToSerialize, nextId, spanResolver, depth + 1, anchor);
            if (kind == "ParenApply" || kind == "BraceIndex") {
                setIndexDimension(serializedChild.json, childIndex + 1);
            }
            if ((node->type == id_node || kind == "Postfix") && serializedChild.range.has_value()) {
                childAnchor = serializedChild.range->second;
            }
            if (kind == "Binary") {
                if (childIndex == 0) {
                    output["left"] = std::move(serializedChild.json);
                } else if (childIndex == 1) {
                    output["right"] = std::move(serializedChild.json);
                } else {
                    children.push_back(std::move(serializedChild.json));
                }
            } else {
                children.push_back(std::move(serializedChild.json));
            }
            ++childIndex;
            childRanges.push_back(serializedChild.range);
        }
    }
    std::optional<ByteRange> structuralTokenRange;
    if (kind == "ControlStatement" || kind == "Case" || kind == "Branch") {
        const std::optional<ByteRange> childRange
            = childRanges.empty() ? std::nullopt : childRanges.front();
        structuralTokenRange = spanResolver.controlKeywordBefore(childRange);
        if (structuralTokenRange.has_value()) {
            output["text"] = spanResolver.tokenText(*structuralTokenRange);
            output["keywordSpan"] = spanResolver.spanJson(structuralTokenRange);
        }
    }
    if (kind != "Binary" || !children.empty()) {
        output["children"] = std::move(children);
    }

    std::optional<ByteRange> range;
    if (node != nullptr && node->type == id_node) {
        range = leafRange;
        if (!childRanges.empty()) {
            childRanges.push_back(range);
            range = AstSpanResolver::unionRanges(childRanges);
        }
    } else if (node != nullptr && node->type != non_terminal) {
        if (kind == "Literal" && node->type <= const_complex_node) {
            const int literalToken = node->type == const_string_node ? STRING
                : node->type == const_character_array_node           ? CHARACTER
                                                                     : NUMERIC;
            range = spanResolver.tokenRange(node, {}, literalToken, false);
            if (range.has_value()) {
                output["lexeme"] = spanResolver.tokenText(*range);
            }
        } else if (kind == "EndIndex") {
            range = spanResolver.tokenRange(node, "end", MAGICEND);
        } else {
            range = spanResolver.tokenRange(node, ignoredOutput ? "~" : "");
        }
    } else if (kind == "Binary" || kind == "Assignment" || kind == "Unary" || kind == "Range") {
        childRanges.push_back(operatorRange);
        range = AstSpanResolver::unionRanges(childRanges);
    } else if (kind == "Field") {
        range = spanResolver.fieldRange(AstSpanResolver::unionRanges(childRanges), delimiterAnchor);
    } else if (kind == "DynamicField") {
        const auto parentheses
            = spanResolver.delimiterRange('(', ')', AstSpanResolver::unionRanges(childRanges));
        range = spanResolver.fieldRange(parentheses, delimiterAnchor);
    } else if (kind == "Matrix" || kind == "Cell" || kind == "BraceIndex" || kind == "ParenApply") {
        const char open = kind == "Matrix" ? '[' : kind == "ParenApply" ? '(' : '{';
        const char close = open == '[' ? ']' : open == '(' ? ')' : '}';
        if (childRanges.empty() && !delimiterAnchor.has_value()) {
            const auto opening = spanResolver.tokenRange(node, std::string(1, open), open);
            if (opening.has_value()) {
                delimiterAnchor = opening->first;
            }
        }
        range = spanResolver.delimiterRange(
            open, close, AstSpanResolver::unionRanges(childRanges), delimiterAnchor);
    } else if (kind == "AllIndices") {
        range = spanResolver.tokenRange(node, ":", ':');
    } else if (kind == "Postfix" || kind == "Expression" || kind == "RowSeparator"
        || kind == "Block" || kind == "ExpressionStatement" || kind == "DisplayStatement") {
        range = AstSpanResolver::unionRanges(childRanges);
        if (kind == "ExpressionStatement" || kind == "DisplayStatement") {
            range = spanResolver.statementRange(range);
        }
    }
    output["span"] = spanResolver.spanJson(range);
    if (kind == "Binary" || kind == "Unary" || kind == "Range" || kind == "Name"
        || kind == "Literal" || kind == "Expression" || kind == "Postfix" || kind == "Matrix"
        || kind == "Cell") {
        while (const auto group = spanResolver.groupRange(range)) {
            const uint64 groupId = output["id"].get<uint64>();
            shiftNodeIds(output);
            ++nextId;
            Json wrapper { { "kind", "Group" }, { "id", groupId },
                { "span", spanResolver.spanJson(group) }, { "expression", std::move(output) } };
            output = std::move(wrapper);
            range = group;
        }
    }
    return { std::move(output), range };
}
//=============================================================================
Json
astBodyJson(AbstractSyntaxTree* body, uint64& nextId, AstSpanResolver& spanResolver)
{
    Json result = Json::object();
    result["kind"] = "Block";
    result["id"] = nextId++;
    result["span"] = spanResolver.spanJson(std::nullopt);
    result["children"] = Json::array();
    for (AbstractSyntaxTree* statement = body; statement != nullptr; statement = statement->right) {
        result["children"].push_back(astNodeJson(statement, nextId, spanResolver).json);
    }
    return result;
}
//=============================================================================
ArrayOf
jsonToArray(const Json& value, AstSpanResolver* resolver = nullptr)
{
    if (resolver != nullptr) {
        resolver->pollCancellation();
    }
    if (value.is_object()) {
        stringVector fields;
        ArrayOfVector values;
        fields.reserve(value.size());
        values.reserve(value.size());
        for (auto item = value.begin(); item != value.end(); ++item) {
            fields.push_back(item.key());
            values.push_back(jsonToArray(item.value(), resolver));
        }
        return ArrayOf::structScalar(fields, values);
    }
    if (value.is_array()) {
        ArrayOfVector elements;
        elements.reserve(value.size());
        for (const auto& element : value) {
            elements.push_back(jsonToArray(element, resolver));
        }
        if (elements.empty()) {
            return ArrayOf::emptyCell(Dimensions(1, 0));
        }
        ArrayOfMatrix rows;
        rows.push_back(std::move(elements));
        return ArrayOf::cellArray(rows);
    }
    if (value.is_string()) {
        return ArrayOf::characterArray(value.get<std::string>());
    }
    if (value.is_boolean()) {
        return ArrayOf::logicalScalar(value.get<bool>());
    }
    if (value.is_number_unsigned()) {
        return ArrayOf::uint64Scalar(value.get<uint64>());
    }
    if (value.is_number_integer()) {
        return ArrayOf::int64Scalar(value.get<int64>());
    }
    if (value.is_number()) {
        return ArrayOf::doubleScalar(value.get<double>());
    }
    return ArrayOf::characterArray("");
}
//=============================================================================
Json
stringVectorJson(const stringVector& values)
{
    Json result = Json::array();
    for (const auto& value : values) {
        result.push_back(isPlaceholderIdentifier(value) ? "~" : value);
    }
    return result;
}
//=============================================================================
Json
argumentDeclarationsJson(const std::vector<ArgumentsArgumentDeclaration>& declarations,
    const AstSpanResolver& spans, size_t precedingLines)
{
    Json result = Json::array();
    for (const auto& declaration : declarations) {
        result.push_back(Json { { "name", declaration.name }, { "rootName", declaration.rootName },
            { "fieldPath", declaration.fieldPath }, { "sizeSpec", declaration.sizeSpec },
            { "className", declaration.className }, { "validators", declaration.validators },
            { "hasDefault", declaration.hasDefault }, { "defaultValue", declaration.defaultValue },
            { "sourceBlock", declaration.sourceBlock },
            { "sourceLine",
                declaration.sourceLine == 0 ? 0 : declaration.sourceLine + precedingLines },
            { "span",
                declaration.sourceLine == 0
                    ? spans.spanJson(std::nullopt)
                    : spans.physicalLinesSpan(declaration.sourceLine + precedingLines,
                          declaration.sourceEndLine + precedingLines, declaration.name) } });
    }
    return result;
}
//=============================================================================
Json
functionSignatureJson(
    const MacroFunctionDef& function, const AstSpanResolver& spans, size_t precedingLines = 0)
{
    Json result = Json::object();
    result["declaredInputs"] = stringVectorJson(function.arguments);
    result["outputs"] = stringVectorJson(function.returnVals);
    result["inputs"] = Json::array();
    result["repeatingInputs"] = Json::array();
    result["nameValueInputs"] = Json::array();
    result["outputDeclarations"] = Json::array();
    result["hasInputBlock"] = false;
    result["hasOutputBlock"] = false;
    ArgumentsFunctionSignature extractedSignature;
    const ArgumentsFunctionSignature* signature = function.argumentsSignature.get();
    if (signature == nullptr) {
        extractedSignature = extractArgumentsFunctionSignature(function);
        signature = &extractedSignature;
    }
    if (signature->hasInputBlock || signature->hasOutputBlock) {
        result["declaredInputs"] = stringVectorJson(signature->declaredInputNames);
        result["executionInputs"] = stringVectorJson(signature->executionInputNames);
        result["inputs"]
            = argumentDeclarationsJson(signature->positionalInputs, spans, precedingLines);
        result["repeatingInputs"]
            = argumentDeclarationsJson(signature->repeatingInputs, spans, precedingLines);
        result["nameValueInputs"]
            = argumentDeclarationsJson(signature->nameValueInputs, spans, precedingLines);
        result["outputDeclarations"]
            = argumentDeclarationsJson(signature->outputs, spans, precedingLines);
        result["hasInputBlock"] = signature->hasInputBlock;
        result["hasOutputBlock"] = signature->hasOutputBlock;
    } else {
        result["executionInputs"] = stringVectorJson(function.arguments);
    }
    return result;
}
//=============================================================================
stringVector
classAttributeList(const std::string& joined)
{
    stringVector result;
    for (size_t start = 0; start < joined.size();) {
        const size_t end = joined.find(';', start);
        result.push_back(joined.substr(start, end == std::string::npos ? end : end - start));
        if (end == std::string::npos) {
            break;
        }
        start = end + 1;
    }
    return result;
}
//=============================================================================
void
rebaseAstSpans(Json& value, size_t offset, AstSpanResolver& spans)
{
    if (value.is_object()) {
        if (value.contains("precision")) {
            if (value.contains("startByte") && value.contains("endByte")) {
                const size_t start = value.at("startByte").get<size_t>();
                const size_t end = value.at("endByte").get<size_t>();
                value = spans.spanJson(ByteRange { offset + start, offset + end });
            }
            return;
        }
        for (auto& field : value) {
            rebaseAstSpans(field, offset, spans);
        }
    } else if (value.is_array()) {
        for (auto& element : value) {
            rebaseAstSpans(element, offset, spans);
        }
    }
}
//=============================================================================
Json
classdefJson(const std::string& source, uint64& nextId, AstSpanResolver& spans,
    std::optional<size_t>& localFunctionsStart)
{
    classdef_detail::ClassdefSkeletonNative skeleton;
    classdef_detail::ClassdefSourceLocationsNative locations;
    std::string error;
    Json result = Json::object();
    result["kind"] = "Class";
    result["id"] = nextId++;
    result["span"] = spans.spanJson(std::nullopt);
    result["children"] = Json::array();
    if (!classdef_detail::parseClassdefSkeletonWithLocationsNative(
            source, skeleton, locations, error)) {
        result["kind"] = "UnsupportedSyntax";
        result.erase("children");
        result["text"] = "classdef";
        return result;
    }
    result["span"] = spans.spanJson(ByteRange { locations.classStart, locations.classEnd });
    result["name"] = skeleton.name;
    result["attributes"] = stringVectorJson(skeleton.classAttributes);
    result["superclasses"] = stringVectorJson(skeleton.superclasses);

    for (const auto& member : locations.members) {
        spans.pollCancellation();
        Json item = Json::object();
        item["kind"] = member.kind;
        item["id"] = nextId++;
        const bool validRange = member.start < member.end && member.end <= source.size();
        item["span"] = spans.spanJson(validRange
                ? std::optional<ByteRange>(ByteRange { member.start, member.end })
                : std::nullopt);
        const size_t index = member.index;
        if (member.kind == "UnsupportedSyntax") {
            if (validRange) {
                item["text"] = source.substr(member.start, member.end - member.start);
            }
        } else if (member.kind == "Property") {
            item["name"] = skeleton.properties.at(index);
            item["attributes"]
                = stringVectorJson(classAttributeList(skeleton.propertyAttributes.at(index)));
            item["hasDefault"] = member.hasDefault;
            item["defaultExpression"]
                = member.hasDefault ? skeleton.propertyDefaults.at(index) : std::string();
            item["validationExpression"] = skeleton.propertyValidations.at(index);
            if (validRange) {
                item["text"] = source.substr(member.start, member.end - member.start);
            }
        } else if (member.kind == "Event") {
            item["name"] = skeleton.events.at(index);
            item["attributes"]
                = stringVectorJson(classAttributeList(skeleton.eventAttributes.at(index)));
        } else if (member.kind == "Enumeration") {
            item["name"] = skeleton.enumerations.at(index);
            item["argumentSource"] = skeleton.enumerationArguments.at(index);
        } else if (member.kind == "Method") {
            item["name"] = skeleton.methods.at(index);
            item["attributes"]
                = stringVectorJson(classAttributeList(skeleton.methodAttributes.at(index)));
            item["prototype"] = member.prototype;
            std::string methodSource;
            if (validRange) {
                methodSource = source.substr(member.start, member.end - member.start);
            }
            if (member.prototype && validRange) {
                methodSource = "function " + methodSource + "\nend";
            }
            const NormalizedSource normalized = normalizeForSpanMapping(methodSource);
            std::vector<LexerTokenSourceSpan> tokens;
            std::vector<size_t> rewrittenOffsets;
            LexerContext methodLexer;
            methodLexer.sourceTokenSpans = &tokens;
            methodLexer.rewrittenSourceOffsets = &rewrittenOffsets;
            methodLexer.preserveMetaclassQueries = true;
            ParserSessionResult method;
            try {
                method = parseStringSession(methodLexer, normalized.text);
            } catch (const NelsonException&) {
                method.parserContext.parserState = ParseError;
            }
            if (method.parserContext.parserState == FuncDef
                && method.parserContext.macroFunctionDef != nullptr
                && method.parserContext.macroFunctionDef->getName() == skeleton.methods.at(index)) {
                const MacroFunctionDef& function = *method.parserContext.macroFunctionDef;
                size_t precedingLines = 0;
                if (!member.prototype && validRange) {
                    const Json location = spans.spanJson(ByteRange { member.start, member.start });
                    precedingLines = location.at("startLine").get<size_t>() - 1;
                }
                item["signature"] = functionSignatureJson(function, spans, precedingLines);
                item["inputs"] = stringVectorJson(function.arguments);
                item["outputs"] = stringVectorJson(function.returnVals);
                if (!member.prototype) {
                    std::vector<size_t> offsets;
                    for (size_t pos : rewrittenOffsets) {
                        if (pos < normalized.normalizedToSource.size()) {
                            offsets.push_back(normalized.normalizedToSource[pos]);
                        }
                    }
                    std::vector<ByteRange> queries;
                    for (const auto& range : findMetaclassQueryRanges(normalized.text)) {
                        if (range.second < normalized.normalizedToSource.size()) {
                            queries.emplace_back(normalized.normalizedToSource[range.first],
                                normalized.normalizedToSource[range.second]);
                        }
                    }
                    AstSpanResolver methodSpans(
                        methodSource, offsets, tokens, queries, false, nullptr);
                    item["body"] = astBodyJson(function.code, nextId, methodSpans);
                    rebaseAstSpans(item["body"], member.start, spans);
                }
                if (function.nextFunction != nullptr) {
                    item["children"] = Json::array({ Json { { "kind", "UnsupportedSyntax" },
                        { "id", nextId++ }, { "span", spans.spanJson(std::nullopt) },
                        { "text", "nested method functions" } } });
                }
            } else {
                item["children"]
                    = Json::array({ Json { { "kind", "UnsupportedSyntax" }, { "id", nextId++ },
                        { "span", spans.spanJson(std::nullopt) }, { "text", "method source" } } });
            }
        }
        result["children"].push_back(std::move(item));
    }
    if (!skeleton.localFunctionsSource.empty()) {
        localFunctionsStart = locations.classEnd;
    }
    return result;
}
//=============================================================================
void
classLocalFunctionsJson(
    const std::string& source, size_t start, uint64& nextId, AstSpanResolver& spans, Json& children)
{
    const std::string fragment = source.substr(start);
    const NormalizedSource normalized = normalizeForSpanMapping(fragment);
    std::vector<LexerTokenSourceSpan> tokens;
    std::vector<size_t> rewrittenOffsets;
    LexerContext lexer;
    lexer.sourceTokenSpans = &tokens;
    lexer.rewrittenSourceOffsets = &rewrittenOffsets;
    lexer.preserveMetaclassQueries = true;
    ParserSessionResult session;
    try {
        session = parseStringSession(lexer, normalized.text);
    } catch (const NelsonException&) {
        session.parserContext.parserState = ParseError;
    }
    if (session.parserContext.parserState == ScriptBlock && session.parserContext.ast == nullptr) {
        return;
    }
    if (session.parserContext.parserState != FuncDef) {
        children.push_back(Json { { "kind", "UnsupportedSyntax" }, { "id", nextId++ },
            { "span", spans.spanJson(std::nullopt) }, { "text", "class local functions" } });
        return;
    }
    std::vector<size_t> offsets;
    for (size_t pos : rewrittenOffsets) {
        if (pos < normalized.normalizedToSource.size()) {
            offsets.push_back(normalized.normalizedToSource[pos]);
        }
    }
    std::vector<ByteRange> queries;
    for (const auto& range : findMetaclassQueryRanges(normalized.text)) {
        if (range.second < normalized.normalizedToSource.size()) {
            queries.emplace_back(normalized.normalizedToSource[range.first],
                normalized.normalizedToSource[range.second]);
        }
    }
    AstSpanResolver localSpans(fragment, offsets, tokens, queries, false, nullptr);
    const Json location = spans.spanJson(ByteRange { start, start });
    for (MacroFunctionDef* function = session.parserContext.macroFunctionDef; function != nullptr;
        function = function->nextFunction) {
        Json item { { "kind", "Function" }, { "id", nextId++ },
            { "span", spans.spanJson(std::nullopt) }, { "name", function->getName() },
            { "inputs", stringVectorJson(function->arguments) },
            { "outputs", stringVectorJson(function->returnVals) },
            { "signature",
                functionSignatureJson(
                    *function, spans, location.at("startLine").get<size_t>() - 1) } };
        item["body"] = astBodyJson(function->code, nextId, localSpans);
        rebaseAstSpans(item["body"], start, spans);
        children.push_back(std::move(item));
    }
}
//=============================================================================
std::string
jsonStringField(const Json& value, const std::string& key)
{
    const auto field = value.find(key);
    if (field != value.end() && field->is_string()) {
        return field->get<std::string>();
    }
    return {};
}
//=============================================================================
double
jsonNumberField(const Json& value, const std::string& key)
{
    const auto field = value.find(key);
    if (field != value.end() && field->is_number()) {
        return field->get<double>();
    }
    return 0;
}
//=============================================================================
ArrayOf
diagnosticsToStruct(const Json& diagnostics)
{
    const stringVector fields = { "code", "severity", "message", "line", "column", "producer",
        "phase", "primarySpan", "relatedSpans", "parameters", "suggestion" };
    const auto& items = diagnostics;
    if (items.empty()) {
        Dimensions dimensions(0, 1);
        return ArrayOf::emptyStruct(fields, dimensions);
    }
    ArrayOfVector columns[11];
    for (const auto& item : items) {
        columns[0] << ArrayOf::characterArray(jsonStringField(item, "code"));
        columns[1] << ArrayOf::characterArray(jsonStringField(item, "severity"));
        columns[2] << ArrayOf::characterArray(jsonStringField(item, "message"));
        columns[3] << ArrayOf::doubleScalar(jsonNumberField(item, "line"));
        columns[4] << ArrayOf::doubleScalar(jsonNumberField(item, "column"));
        columns[5] << ArrayOf::characterArray(jsonStringField(item, "producer"));
        columns[6] << ArrayOf::characterArray(jsonStringField(item, "phase"));
        columns[7] << jsonToArray(item.at("primarySpan"));
        columns[8] << jsonToArray(item.at("relatedSpans"));
        columns[9] << jsonToArray(item.at("parameters"));
        columns[10] << ArrayOf::characterArray(jsonStringField(item, "suggestion"));
    }
    ArrayOfVector values;
    for (const auto& column : columns) {
        ArrayOfMatrix rows;
        rows.push_back(column);
        values << ArrayOf::cellArray(rows);
    }
    return ArrayOf::structArray(fields, values);
}
//=============================================================================
bool
containsUnsupported(const Json& value)
{
    if (value.is_object()) {
        const auto kind = value.find("kind");
        if (kind != value.end() && kind->is_string()
            && kind->get<std::string>() == "UnsupportedSyntax") {
            return true;
        }
        for (auto member = value.begin(); member != value.end(); ++member) {
            // Source locations and signatures contain metadata, not syntax nodes.
            if ((!member->is_object() && !member->is_array()) || member.key() == "span"
                || member.key() == "keywordSpan" || member.key() == "operatorSpan"
                || member.key() == "signature") {
                continue;
            }
            if (containsUnsupported(member.value())) {
                return true;
            }
        }
    } else if (value.is_array()) {
        for (const auto& child : value) {
            if (containsUnsupported(child)) {
                return true;
            }
        }
    }
    return false;
}
//=============================================================================
struct AstParseOptions
{
    std::string source = "file";
    std::string format = "struct";
    std::string mode = "strict";
    std::string schemaVersion = AST_SCHEMA_VERSION;
    std::string sourceName;
    std::string revision;
    std::string positionEncoding = "utf8";
    bool includeComments = false;
    bool includeTokens = false;
};
//=============================================================================
std::string
tokenKindName(int tokenType)
{
    switch (tokenType) {
    case IDENT:
        return "identifier";
    case NUMERIC:
        return "number";
    case CHARACTER:
        return "character";
    case STRING:
        return "string";
    case SPECIALCALL:
        return "command";
    case ENDSTMNT:
    case ENDQSTMNT:
    case LEXER_SOURCE_CONTINUATION:
        return "separator";
    case IF:
    case FUNCTION:
    case FOR:
    case BREAK:
    case WHILE:
    case ELSE:
    case ELSEIF:
    case SWITCH:
    case CASE:
    case OTHERWISE:
    case CONTINUE:
    case TRY:
    case CATCH:
    case RETURN:
    case END:
    case MAGICEND:
    case ENDFUNCTION:
    case ARGUMENTS:
    case KEYBOARD:
    case ABORT:
    case VARARGIN:
    case VARARGOUT:
        return "keyword";
    case LE:
    case GE:
    case EQ:
    case DOTTIMES:
    case DOTRDIV:
    case DOTLDIV:
    case DOTPOWER:
    case DOTTRANSPOSE:
    case SOR:
    case SAND:
    case NE:
        return "operator";
    case ';':
    case ',':
        return "separator";
    case '+':
    case '-':
    case '*':
    case '/':
    case '\\':
    case '^':
    case '~':
    case '&':
    case '|':
    case '<':
    case '>':
    case '=':
    case ':':
    case '\'':
        return "operator";
    default:
        return tokenType >= 0 && tokenType < 128 ? "punctuation" : "operator";
    }
}
//=============================================================================
void
readOptions(const ArrayOfVector& argIn, AstParseOptions& options)
{
    for (size_t i = 1; i < argIn.size(); i += 2) {
        if (i + 1 >= argIn.size()) {
            RaiseError(
                "Option names must be followed by a value.", "Nelson:astparse:invalidOption");
        }
        if (!(argIn[i].isRowVectorCharacterArray()
                || (argIn[i].isStringArray() && argIn[i].isScalar()))) {
            RaiseError("Option names must be strings.", "Nelson:invalidType");
        }
        const std::string name = argIn[i].asUtf8String();
        if (name == "IncludeComments" || name == "IncludeTokens") {
            if (!argIn[i + 1].isLogical() || !argIn[i + 1].isScalar()) {
                RaiseError("This option must be a logical scalar.", "Nelson:invalidType");
            }
            if (name == "IncludeComments") {
                options.includeComments = argIn[i + 1].asLogicalScalar();
            } else {
                options.includeTokens = argIn[i + 1].asLogicalScalar();
            }
            continue;
        }
        if (!(argIn[i + 1].isRowVectorCharacterArray()
                || (argIn[i + 1].isStringArray() && argIn[i + 1].isScalar()))) {
            RaiseError("Option values must be strings.", "Nelson:invalidType");
        }
        const std::string value = argIn[i + 1].asUtf8String();
        if (name == "Source") {
            options.source = value;
        } else if (name == "Format") {
            options.format = value;
        } else if (name == "SourceName") {
            options.sourceName = value;
        } else if (name == "Revision") {
            options.revision = value;
        } else if (name == "PositionEncoding") {
            options.positionEncoding = value;
        } else if (name == "Mode") {
            options.mode = value;
        } else if (name == "SchemaVersion") {
            options.schemaVersion = value;
        } else {
            RaiseError("Unknown nelson.introspection.astparse option '" + name + "'.",
                "Nelson:astparse:invalidOption");
        }
    }
    if (options.source != "file" && options.source != "text") {
        RaiseError("Source must be 'file' or 'text'.", "Nelson:astparse:invalidOption");
    }
    if (options.format != "struct" && options.format != "json") {
        RaiseError("Format must be 'struct' or 'json'.", "Nelson:astparse:invalidOption");
    }
    if (options.mode != "strict" && options.mode != "editor") {
        RaiseError("Mode must be 'strict' or 'editor'.", "Nelson:astparse:invalidOption");
    }
    if (options.positionEncoding != "utf8" && options.positionEncoding != "utf16") {
        RaiseError("PositionEncoding must be 'utf8' or 'utf16'.", "Nelson:astparse:invalidOption");
    }
    if (options.schemaVersion != AST_SCHEMA_VERSION) {
        RaiseError(
            "Requested AST schema version is not available.", "Nelson:astparse:schemaVersion");
    }
}
//=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
Nelson::astparseSource(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 2);
    nargincheck(argIn, 1);
    if (!(argIn[0].isRowVectorCharacterArray()
            || (argIn[0].isStringArray() && argIn[0].isScalar()))) {
        RaiseError("The source must be a string.", "Nelson:invalidType");
    }
    AstParseOptions options;
    readOptions(argIn, options);
    if (eval != nullptr) {
        bcvm_detail::pollInterrupt(eval);
    }
    std::string source = argIn[0].asUtf8String();
    std::string sourceEncoding = "UTF-8";
    std::string sourceConverterEncoding;
    bool sourceReadFailed = false;
    std::string sourceReadError;
    std::string sourceBytes;
    if (options.source == "file") {
        std::ifstream input(std::filesystem::u8path(source), std::ios::binary);
        if (!input) {
            sourceReadFailed = true;
            sourceReadError = "Cannot open source file '" + source + "'.";
        } else {
            std::ostringstream content;
            content << input.rdbuf();
            source = content.str();
        }
        if (!sourceReadFailed) {
            sourceBytes = source;
        }
        if (!sourceReadFailed && source.size() >= 4 && static_cast<unsigned char>(source[0]) == 0xFF
            && static_cast<unsigned char>(source[1]) == 0xFE && source[2] == 0 && source[3] == 0) {
            sourceEncoding = "UTF-32LE";
            sourceConverterEncoding = "UTF-32";
        } else if (!sourceReadFailed && source.size() >= 4 && source[0] == 0 && source[1] == 0
            && static_cast<unsigned char>(source[2]) == 0xFE
            && static_cast<unsigned char>(source[3]) == 0xFF) {
            sourceEncoding = "UTF-32BE";
            sourceConverterEncoding = "UTF-32";
        } else if (!sourceReadFailed && source.size() >= 3
            && static_cast<unsigned char>(source[0]) == 0xEF
            && static_cast<unsigned char>(source[1]) == 0xBB
            && static_cast<unsigned char>(source[2]) == 0xBF) {
            source.erase(0, 3);
        } else if (!sourceReadFailed && source.size() >= 2
            && static_cast<unsigned char>(source[0]) == 0xFF
            && static_cast<unsigned char>(source[1]) == 0xFE) {
            sourceEncoding = "UTF-16LE";
            sourceConverterEncoding = "UTF-16";
        } else if (!sourceReadFailed && source.size() >= 2
            && static_cast<unsigned char>(source[0]) == 0xFE
            && static_cast<unsigned char>(source[1]) == 0xFF) {
            sourceEncoding = "UTF-16BE";
            sourceConverterEncoding = "UTF-16";
        } else if (!sourceReadFailed) {
            std::wstring validation;
            if (!utf8_to_wstring(source, validation)) {
                sourceEncoding = detectBestEncoding(source);
                sourceConverterEncoding = sourceEncoding;
            }
        }
        if (sourceEncoding != "UTF-8") {
            std::string utf8;
            const std::string& converterEncoding
                = sourceConverterEncoding.empty() ? sourceEncoding : sourceConverterEncoding;
            if (!charsetToUtf8Converter(source, converterEncoding, utf8)) {
                sourceReadFailed = true;
                sourceReadError
                    = "Could not decode the source file encoding '" + sourceEncoding + "'.";
            } else {
                source = std::move(utf8);
            }
        }
        if (options.sourceName.empty()) {
            options.sourceName = wstring_to_utf8(
                std::filesystem::u8path(argIn[0].asUtf8String()).filename().wstring());
        }
    } else {
        sourceBytes = source;
        if (options.sourceName.empty()) {
            options.sourceName = "<memory>";
        }
    }

    // AST public byte offsets are relative to the decoded UTF-8 source without
    // an initial byte-order mark, regardless of whether the source came from a
    // file or was supplied directly.
    if (options.source == "text" && source.size() >= 3
        && static_cast<unsigned char>(source[0]) == 0xEF
        && static_cast<unsigned char>(source[1]) == 0xBB
        && static_cast<unsigned char>(source[2]) == 0xBF) {
        source.erase(0, 3);
    }

    NormalizedSource normalizedSource = normalizeForSpanMapping(source);
    std::vector<LexerTokenSourceSpan> tokenSpans;
    std::vector<LexerTokenSourceSpan> exportedTokenSpans;
    std::vector<LexerCommentSourceSpan> commentSpans;
    std::vector<size_t> rewrittenSourceOffsets;
    LexerContext lexerContext;
    lexerContext.sourceTokenSpans = &tokenSpans;
    lexerContext.preserveMetaclassQueries = true;
    lexerContext.rewrittenSourceOffsets = &rewrittenSourceOffsets;

    ParserSessionResult session;
    if (sourceReadFailed) {
        session.parserContext.parserState = ParseError;
        session.parserContext.diagnostic.filename = options.sourceName;
        session.parserContext.diagnostic.message = sourceReadError;
    } else {
        try {
            session = parseStringSession(lexerContext, normalizedSource.text, options.sourceName);
        } catch (const NelsonException& exception) {
            session.parserContext.parserState = ParseError;
            session.parserContext.diagnostic.message = wstring_to_utf8(exception.message());
            session.parserContext.diagnostic.filename = options.sourceName;
            session.parserContext.diagnostic.line = exception.getLine();
        }
    }
    if (eval != nullptr) {
        bcvm_detail::pollInterrupt(eval);
    }
    std::vector<size_t> astOffsetMap;
    astOffsetMap.reserve(rewrittenSourceOffsets.size());
    for (size_t normalizedOffset : rewrittenSourceOffsets) {
        if (normalizedOffset < normalizedSource.normalizedToSource.size()) {
            astOffsetMap.push_back(normalizedSource.normalizedToSource[normalizedOffset]);
        }
    }
    std::vector<ByteRange> metaclassQueries;
    std::vector<ByteRange> argumentsKeywords;
    const auto normalizedQueryRanges = findMetaclassQueryRanges(normalizedSource.text);
    for (const auto& normalizedRange : normalizedQueryRanges) {
        if (normalizedRange.first < normalizedSource.normalizedToSource.size()
            && normalizedRange.second < normalizedSource.normalizedToSource.size()) {
            metaclassQueries.emplace_back(
                normalizedSource.normalizedToSource[normalizedRange.first],
                normalizedSource.normalizedToSource[normalizedRange.second]);
        }
    }
    AstSpanResolver spanResolver(source, astOffsetMap, tokenSpans, metaclassQueries,
        options.positionEncoding == "utf16", eval);
    uint64 nextId = 1;
    Json root = Json::object();
    root["kind"] = "File";
    root["id"] = nextId++;
    std::optional<ByteRange> sourceRange;
    if (!sourceReadFailed) {
        sourceRange = ByteRange { 0, source.size() };
    }
    root["span"] = spanResolver.spanJson(sourceRange);
    root["children"] = Json::array();
    if (session.parserContext.parserState == ScriptBlock && session.parserContext.ast != nullptr) {
        Json script = astBodyJson(session.parserContext.ast->down, nextId, spanResolver);
        script["kind"] = "Script";
        script["span"] = spanResolver.spanJson(sourceRange);
        root["children"].push_back(std::move(script));
    } else if (options.mode == "editor" && session.parserContext.parserState == ParseError
        && session.parserContext.ast != nullptr) {
        Json script = astBodyJson(session.parserContext.ast->down, nextId, spanResolver);
        script["kind"] = "Script";
        script["span"] = spanResolver.spanJson(sourceRange);
        root["children"].push_back(std::move(script));
    } else if (session.parserContext.parserState == FuncDef) {
        for (MacroFunctionDef* function = session.parserContext.macroFunctionDef;
            function != nullptr; function = function->nextFunction) {
            Json item = Json::object();
            item["kind"] = "Function";
            item["id"] = nextId++;
            item["span"] = spanResolver.spanJson(std::nullopt);
            item["name"] = function->getName();
            item["inputs"] = stringVectorJson(function->arguments);
            item["outputs"] = stringVectorJson(function->returnVals);
            item["signature"] = functionSignatureJson(*function, spanResolver);
            item["body"] = astBodyJson(function->code, nextId, spanResolver);
            root["children"].push_back(std::move(item));
        }
    } else if (session.parserContext.parserState == ClassDef) {
        std::optional<size_t> localFunctionsStart;
        root["children"].push_back(classdefJson(source, nextId, spanResolver, localFunctionsStart));
        if (localFunctionsStart.has_value()) {
            classLocalFunctionsJson(
                source, *localFunctionsStart, nextId, spanResolver, root["children"]);
        }
    }
    Json diagnostics = Json::array();
    bool complete = !sourceReadFailed && session.parserContext.parserState != ParseError;
    if (containsUnsupported(root)) {
        complete = false;
        diagnostics.push_back(Json { { "code", "NLS-AST-UNSUPPORTED" }, { "severity", "warning" },
            { "message", "The source contains syntax without a public AST node." }, { "line", 0 },
            { "column", 0 } });
    }
    if (sourceReadFailed) {
        diagnostics.push_back(Json { { "code", "NLS-AST-003" }, { "severity", "error" },
            { "message", sourceReadError }, { "line", 0 }, { "column", 0 } });
    } else if (!session.parserContext.diagnostic.message.empty()) {
        complete = false;
        diagnostics.push_back(Json { { "code", "NLS-AST-001" }, { "severity", "error" },
            { "message", session.parserContext.diagnostic.message },
            { "line", session.parserContext.diagnostic.line },
            { "column", session.parserContext.diagnostic.column } });
    }
    if (!sourceReadFailed && (options.includeComments || options.includeTokens)) {
        // Equal-width placeholders let the lexer inspect source spelling without
        // seeing the synthetic calls used by the parser for metaclass queries.
        std::string lexicalSource = normalizedSource.text;
        for (const auto& range : normalizedQueryRanges) {
            lexicalSource[range.first] = 'Q';
        }
        // The parser consumes an arguments block as a single token. Lex its
        // contents as source too, using an equal-width identifier for its header.
        for (const auto& token : tokenSpans) {
            if (token.tokenType != ARGUMENTS) {
                continue;
            }
            const auto range = spanResolver.sourceTokenRange(token);
            if (!range.has_value()) {
                continue;
            }
            const auto pos = std::lower_bound(normalizedSource.normalizedToSource.begin(),
                normalizedSource.normalizedToSource.end(), range->first);
            const size_t offset
                = static_cast<size_t>(pos - normalizedSource.normalizedToSource.begin());
            if (offset < lexicalSource.size()
                && lexicalSource.compare(offset, 9, "arguments") == 0) {
                lexicalSource[offset] = 'Q';
                argumentsKeywords.emplace_back(range->first, range->first + 9);
            }
        }
        std::sort(argumentsKeywords.begin(), argumentsKeywords.end());
        std::string lexicalError;
        if (!collectSourceLexemes(lexicalSource, exportedTokenSpans, commentSpans, lexicalError)) {
            complete = false;
            diagnostics.push_back(
                Json { { "code", "NLS-AST-UNSUPPORTED" }, { "severity", "warning" },
                    { "message", "The source could not be fully tokenized: " + lexicalError },
                    { "line", 0 }, { "column", 0 } });
        }
    }
    for (auto& diagnostic : diagnostics) {
        const std::string code = jsonStringField(diagnostic, "code");
        const std::string message = jsonStringField(diagnostic, "message");
        diagnostic["producer"] = "Nelson";
        diagnostic["phase"] = code == "NLS-AST-003" ? "source"
            : code == "NLS-AST-001"
            ? (message.rfind("Lexical error", 0) == 0 ? "lexing" : "parsing")
            : "conversion";
        diagnostic["primarySpan"]
            = spanResolver.diagnosticSpan(static_cast<size_t>(jsonNumberField(diagnostic, "line")),
                static_cast<size_t>(jsonNumberField(diagnostic, "column")));
        diagnostic["relatedSpans"] = Json::array();
        diagnostic["parameters"] = Json::object();
        diagnostic["suggestion"] = "";
    }
    std::stable_sort(diagnostics.begin(), diagnostics.end(), [](const Json& a, const Json& b) {
        const double aLine = jsonNumberField(a, "line");
        const double bLine = jsonNumberField(b, "line");
        if (aLine != bLine) {
            return aLine < bLine;
        }
        const double aColumn = jsonNumberField(a, "column");
        const double bColumn = jsonNumberField(b, "column");
        if (aColumn != bColumn) {
            return aColumn < bColumn;
        }
        return jsonStringField(a, "code") < jsonStringField(b, "code");
    });
    Json envelope = Json::object();
    const std::string sourceHash
        = sourceReadFailed ? std::string() : picosha2::hash256_hex_string(sourceBytes);
    envelope["schemaVersion"] = AST_SCHEMA_VERSION;
    envelope["requiredFeatures"]
        = Json::array({ "ordered-node-ids", "utf8-byte-spans", "named-node-roles" });
    Json sourceMetadata = Json::object();
    sourceMetadata["name"] = options.sourceName;
    sourceMetadata["kind"] = options.source;
    sourceMetadata["encoding"] = sourceEncoding;
    sourceMetadata["revision"] = options.revision;
    sourceMetadata["hashAlgorithm"] = "SHA-256";
    sourceMetadata["hash"] = sourceHash;
    sourceMetadata["positionEncoding"] = options.positionEncoding;
    envelope["source"] = std::move(sourceMetadata);
    envelope["root"] = std::move(root);
    envelope["diagnostics"] = diagnostics;
    envelope["complete"] = complete;
    if (options.includeComments) {
        Json comments = Json::array();
        for (const auto& comment : commentSpans) {
            if (comment.startOffset >= normalizedSource.normalizedToSource.size()
                || comment.endOffset >= normalizedSource.normalizedToSource.size()) {
                continue;
            }
            const ByteRange range { normalizedSource.normalizedToSource[comment.startOffset],
                normalizedSource.normalizedToSource[comment.endOffset] };
            const std::string text = spanResolver.tokenText(range);
            comments.push_back(
                Json { { "kind", text.rfind("%{", 0) == 0 ? "block" : "line" }, { "text", text },
                    { "span", spanResolver.spanJson(std::optional<ByteRange>(range)) } });
        }
        envelope["comments"] = std::move(comments);
    }
    if (options.includeTokens) {
        Json tokens = Json::array();
        size_t commentIndex = 0;
        size_t queryIndex = 0;
        for (const auto& token : exportedTokenSpans) {
            if (token.startOffset >= normalizedSource.normalizedToSource.size()
                || token.endOffset >= normalizedSource.normalizedToSource.size()) {
                continue;
            }
            size_t startOffset = token.startOffset;
            while (commentIndex < commentSpans.size()
                && commentSpans[commentIndex].endOffset <= startOffset) {
                ++commentIndex;
            }
            if (commentIndex < commentSpans.size()) {
                const auto& comment = commentSpans[commentIndex];
                if (startOffset >= comment.startOffset && startOffset < comment.endOffset) {
                    startOffset = comment.endOffset;
                }
            }
            if (startOffset > token.endOffset) {
                continue;
            }
            const ByteRange range { normalizedSource.normalizedToSource[startOffset],
                normalizedSource.normalizedToSource[token.endOffset] };
            // The grammar may receive synthetic punctuation for a source
            // metaclass query. Only its source spelling belongs in the export.
            if (range.first == range.second) {
                continue;
            }
            while (queryIndex < metaclassQueries.size()
                && metaclassQueries[queryIndex].second <= range.first) {
                ++queryIndex;
            }
            const bool metaclassQuery
                = queryIndex < metaclassQueries.size() && metaclassQueries[queryIndex] == range;
            const bool argumentsKeyword
                = std::binary_search(argumentsKeywords.begin(), argumentsKeywords.end(), range,
                    [](const ByteRange& a, const ByteRange& b) { return a.first < b.first; });
            tokens.push_back(Json { { "kind",
                                        metaclassQuery         ? "metaclassQuery"
                                            : argumentsKeyword ? "keyword"
                                                               : tokenKindName(token.tokenType) },
                { "text", spanResolver.tokenText(range) },
                { "span", spanResolver.spanJson(std::optional<ByteRange>(range)) } });
        }
        envelope["tokens"] = std::move(tokens);
    }
    if (eval != nullptr) {
        bcvm_detail::pollInterrupt(eval);
    }
    ArrayOfVector retval;
    if (options.format == "json") {
        retval << ArrayOf::characterArray(envelope.dump());
    } else {
        ArrayOfVector sourceFields;
        sourceFields << ArrayOf::characterArray(options.sourceName);
        sourceFields << ArrayOf::characterArray(options.source);
        sourceFields << ArrayOf::characterArray(sourceEncoding);
        sourceFields << ArrayOf::characterArray(options.revision);
        sourceFields << ArrayOf::characterArray("SHA-256");
        sourceFields << ArrayOf::characterArray(sourceHash);
        sourceFields << ArrayOf::characterArray(options.positionEncoding);
        ArrayOf sourceValue
            = ArrayOf::structScalar(stringVector { "name", "kind", "encoding", "revision",
                                        "hashAlgorithm", "hash", "positionEncoding" },
                sourceFields);
        ArrayOfVector envelopeFields;
        envelopeFields << ArrayOf::characterArray(AST_SCHEMA_VERSION);
        envelopeFields << jsonToArray(envelope.at("requiredFeatures"));
        envelopeFields << sourceValue;
        envelopeFields << jsonToArray(envelope.at("root"), &spanResolver);
        envelopeFields << diagnosticsToStruct(diagnostics);
        envelopeFields << ArrayOf::logicalScalar(complete);
        stringVector envelopeFieldNames { "schemaVersion", "requiredFeatures", "source", "root",
            "diagnostics", "complete" };
        if (options.includeComments) {
            envelopeFieldNames.push_back("comments");
            envelopeFields << jsonToArray(envelope.at("comments"), &spanResolver);
        }
        if (options.includeTokens) {
            envelopeFieldNames.push_back("tokens");
            envelopeFields << jsonToArray(envelope.at("tokens"), &spanResolver);
        }
        retval << ArrayOf::structScalar(envelopeFieldNames, envelopeFields);
    }
    if (nLhs > 1) {
        retval << diagnosticsToStruct(diagnostics);
    }
    return retval;
}
//=============================================================================
