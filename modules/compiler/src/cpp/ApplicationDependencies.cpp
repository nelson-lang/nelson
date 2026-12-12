//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ApplicationDependencies.hpp"
#include "ApplicationRelays.hpp"
#include "BuiltinEmptyTypeName.hpp"
#include "BytecodeChunk.hpp"
#include "ClassdefParser.hpp"
#include "Keywords.hpp"
#include "MacroFunctionDef.hpp"
#include "characters_encoding.hpp"
#include "picoSHA2/picosha2.h"
#include <algorithm>
#include <array>
#include <cctype>
#include <fstream>
#include <map>
#include <stdexcept>
#include <tuple>
//=============================================================================
namespace Nelson::Application {
std::string
digestFile(const std::filesystem::path& path)
{
    std::ifstream input(path, std::ios::binary);
    if (!input.good()) {
        throw std::runtime_error("Cannot read application dependency: " + path.generic_u8string());
    }
    picosha2::hash256_one_by_one hash;
    std::array<char, 32768> buffer;
    while (input) {
        input.read(buffer.data(), buffer.size());
        hash.process(buffer.begin(), buffer.begin() + input.gcount());
    }
    if (!input.eof()) {
        throw std::runtime_error("Cannot read application dependency: " + path.generic_u8string());
    }
    hash.finish();
    return picosha2::get_hash_hex_string(hash);
}
//=============================================================================
namespace {
    bool
    isOperation(AbstractSyntaxTreePtr node, OP_TYPE operation)
    {
        return node != nullptr && node->type == non_terminal && node->opNum == operation;
    }
    //=============================================================================
    AbstractSyntaxTreePtr
    unwrap(AbstractSyntaxTreePtr node)
    {
        return isOperation(node, OP_RHS) ? node->down : node;
    }
    //=============================================================================
    std::string
    literal(AbstractSyntaxTreePtr node)
    {
        node = unwrap(node);
        return node != nullptr
                && (node->type == const_character_array_node || node->type == const_string_node)
            ? node->text
            : std::string();
    }
    //=============================================================================
    void
    append(SourceDependencies& result, AbstractSyntaxTreePtr node, const std::string& name,
        const std::string& kind, bool loadFilename = false)
    {
        if (!name.empty()) {
            result.references.push_back({ name, kind,
                node == nullptr ? 0 : node->getContext() & 0xFFFF, {}, loadFilename });
        }
    }
    //=============================================================================
    bool
    callbackProperty(std::string name)
    {
        std::transform(name.begin(), name.end(), name.begin(),
            [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
        return (name.size() >= 3 && name.compare(name.size() - 3, 3, "fcn") == 0)
            || (name.size() >= 8 && name.compare(name.size() - 8, 8, "callback") == 0);
    }
    //=============================================================================
    bool
    possibleCallbackProperty(AbstractSyntaxTreePtr node, const std::set<std::string>& known = {})
    {
        node = unwrap(node);
        if (node == nullptr) {
            return true;
        }
        // a known name holds a non-callback name or a cell of such names; brace
        // indexing reads one of those names (and fails on a char value)
        if (node->type == id_node && known.count(node->text) != 0
            && (node->down == nullptr
                || (isOperation(node->down, OP_BRACES) && node->down->right == nullptr))) {
            return false;
        }
        if (node->type == const_character_array_node || node->type == const_string_node) {
            return callbackProperty(node->text);
        }
        if (isOperation(node, OP_BRACKETS) && isOperation(node->down, OP_SEMICOLON)
            && node->down->right == nullptr) {
            auto* last = node->down->down;
            while (last != nullptr && last->right != nullptr) {
                last = last->right;
            }
            auto suffix = literal(last);
            if (!suffix.empty()) {
                std::transform(suffix.begin(), suffix.end(), suffix.begin(),
                    [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
                for (const std::string ending : { "fcn", "callback" }) {
                    const auto length = std::min(suffix.size(), ending.size());
                    if (suffix.compare(
                            suffix.size() - length, length, ending, ending.size() - length, length)
                        == 0) {
                        return true;
                    }
                }
                return false;
            }
        }
        return true;
    }
    //=============================================================================
    bool
    staticCallback(AbstractSyntaxTreePtr node)
    {
        node = unwrap(node);
        if (node == nullptr || isOperation(node, OP_EMPTY) || isOperation(node, OP_EMPTY_CELL)
            || isOperation(node, OP_FUNCTION_HANDLE_NAMED)
            || isOperation(node, OP_FUNCTION_HANDLE_ANONYMOUS)) {
            return true;
        }
        if (node->type == const_character_array_node || node->type == const_string_node) {
            return node->text.empty();
        }
        if (isOperation(node, OP_BRACES) && isOperation(node->down, OP_SEMICOLON)) {
            auto* first = unwrap(node->down->down);
            return isOperation(first, OP_FUNCTION_HANDLE_NAMED)
                || isOperation(first, OP_FUNCTION_HANDLE_ANONYMOUS);
        }
        return false;
    }
    //=============================================================================
    bool
    dynamicCallbackArguments(const std::string& name, AbstractSyntaxTreePtr arguments,
        const std::set<std::string>& known)
    {
        if (name == "set" && arguments != nullptr) {
            for (auto* property = arguments->right; property != nullptr;) {
                auto* value = property->right;
                if (possibleCallbackProperty(property, known)
                    && (value != nullptr ? !staticCallback(value) : literal(property).empty())) {
                    return true;
                }
                property = value == nullptr ? nullptr : value->right;
            }
            return false;
        }
        for (auto* argument = arguments; argument != nullptr; argument = argument->right) {
            if (callbackProperty(literal(argument)) && argument->right != nullptr
                && !staticCallback(argument->right)) {
                return true;
            }
        }
        return false;
    }
    //=============================================================================
    // What the scan of a function body knows besides its own nodes.
    struct ScanContext
    {
        const std::set<std::string>* locals = nullptr;
        const RelayAnalysis* relays = nullptr;
        // the node belongs to an anonymous function body
        bool anonymous = false;
    };
    //=============================================================================
    bool
    isNumberLiteral(AbstractSyntaxTreePtr node)
    {
        node = unwrap(node);
        if (isOperation(node, OP_UMINUS) || isOperation(node, OP_UPLUS)) {
            node = unwrap(node->down);
        }
        return node != nullptr && node->type >= const_double_node && node->type <= const_float_node;
    }
    //=============================================================================
    // An argument that may expand into a list of any length.
    bool
    listArgument(AbstractSyntaxTreePtr node, const ScanContext& context)
    {
        node = unwrap(node);
        AbstractSyntaxTreePtr postfix = nullptr;
        if (node != nullptr && node->type == id_node) {
            postfix = node->down;
            // a function, unless it may be a variable: its name, then its arguments
            if (!context.anonymous && context.locals != nullptr
                && context.locals->count(node->text) == 0) {
                while (isOperation(postfix, OP_DOT)) {
                    postfix = postfix->right;
                }
                if (isOperation(postfix, OP_PARENS)) {
                    postfix = postfix->right;
                }
            }
        } else if (isOperation(node, OP_POSTFIX) && node->down != nullptr) {
            postfix = node->down->right;
        }
        for (; postfix != nullptr; postfix = postfix->right) {
            if (isOperation(postfix, OP_DOT) || isOperation(postfix, OP_DOTDYN)) {
                return true;
            }
            if (isOperation(postfix, OP_BRACES)
                && !(postfix->down != nullptr && postfix->down->right == nullptr
                    && isNumberLiteral(postfix->down))) {
                return true;
            }
        }
        return false;
    }
    //=============================================================================
    // A literal argument holding no callback property name, and from which
    // none comes out as an element: a relay function reads no more from it.
    bool
    safeArgument(AbstractSyntaxTreePtr node)
    {
        node = unwrap(node);
        if (node == nullptr) {
            return false;
        }
        if (node->type == const_character_array_node || node->type == const_string_node) {
            return !callbackProperty(node->text);
        }
        if (isNumberLiteral(node) || isOperation(node, OP_EMPTY) || isOperation(node, OP_EMPTY_CELL)
            || isOperation(node, OP_FUNCTION_HANDLE_NAMED)
            || isOperation(node, OP_FUNCTION_HANDLE_ANONYMOUS)) {
            return true;
        }
        if (!isOperation(node, OP_BRACES) && !isOperation(node, OP_BRACKETS)) {
            return false;
        }
        size_t rows = 0;
        bool numbers = true;
        bool cells = true;
        bool strings = false;
        AbstractSyntaxTreePtr last = nullptr;
        for (auto* row = node->down; row != nullptr; row = row->right) {
            ++rows;
            for (auto* element = row->down; element != nullptr; element = element->right) {
                if (!safeArgument(element)) {
                    return false;
                }
                last = unwrap(element);
                numbers = numbers && isNumberLiteral(element);
                cells = cells && (isOperation(last, OP_BRACES) || isOperation(last, OP_EMPTY_CELL));
                strings = strings || last->type == const_string_node;
            }
        }
        // a cell, numbers, or a string array: its elements are the pieces
        if (isOperation(node, OP_BRACES) || numbers || cells || strings) {
            return true;
        }
        // Characters join into one text: its end must not end a callback name.
        if (rows != 1 || last == nullptr || last->type != const_character_array_node
            || last->text.empty()) {
            return false;
        }
        std::string text = last->text;
        std::transform(text.begin(), text.end(), text.begin(),
            [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
        for (const std::string ending : { "fcn", "callback" }) {
            const auto length = std::min(text.size(), ending.size());
            if (text.compare(text.size() - length, length, ending, ending.size() - length, length)
                == 0) {
                return false;
            }
        }
        return true;
    }
    //=============================================================================
    CallSite
    callSite(AbstractSyntaxTreePtr arguments, bool commandForm, const ScanContext& context)
    {
        // functions returning one graphics object, unless the caller shadows them
        static const std::set<std::string> graphicsFunctions { "gca", "gcf", "axes", "subplot",
            "nexttile", "figure", "polaraxes", "uiaxes", "uifigure", "tiledlayout" };
        CallSite site;
        int position = 0;
        for (auto* argument = arguments; argument != nullptr; argument = argument->right) {
            ++position;
            if (commandForm) {
                if (callbackProperty(argument->text)) {
                    site.unsafe = position;
                }
                continue;
            }
            if (listArgument(argument, context)) {
                site.unsafe = NO_POSITION;
                break;
            }
            if (!safeArgument(argument)) {
                site.unsafe = position;
            }
        }
        auto* first = unwrap(arguments);
        if (first == nullptr) {
            return site;
        }
        if (commandForm || first->type == const_character_array_node
            || first->type == const_string_node) {
            site.first = TEXT_FIRST_ARGUMENT;
        } else if (first->type == id_node && !context.anonymous
            && graphicsFunctions.count(first->text) != 0
            && (context.locals == nullptr || context.locals->count(first->text) == 0)
            && (first->down == nullptr
                || (isOperation(first->down, OP_PARENS) && first->down->right == nullptr))) {
            site.first = GRAPHICS_FIRST_ARGUMENT;
            site.firstSource = first->text;
        }
        return site;
    }
    //=============================================================================
    void
    collectCall(SourceDependencies& result, AbstractSyntaxTreePtr node, const std::string& name,
        AbstractSyntaxTreePtr arguments, bool commandForm = false,
        const std::set<std::string>& known = {}, const ScanContext& context = {})
    {
        append(result, node, name, "call");
        if (node != nullptr && !name.empty()) {
            result.references.back().site = callSite(arguments, commandForm, context);
        }
        if (dynamicCallbackArguments(name, arguments, known)) {
            // Property names that come from literals or from the arguments of a
            // relay function: its callers are checked instead (see analyzeRelays).
            const RelayVerdict* verdict = nullptr;
            if (context.relays != nullptr && node != nullptr) {
                const auto found = context.relays->verdicts.find(node);
                verdict = found == context.relays->verdicts.end() ? nullptr : &found->second;
            }
            if (verdict != nullptr && !verdict->unknown) {
                for (size_t k = 0; k < result.relay.size(); ++k) {
                    result.relay[k] = std::min(result.relay[k], verdict->from[k]);
                }
                result.statementCalls.insert(
                    context.relays->statements.begin(), context.relays->statements.end());
                result.runtimeCalls.insert(
                    context.relays->assumed.begin(), context.relays->assumed.end());
            } else {
                append(result, node, name, "callback");
            }
        }
        static const std::set<std::string> dynamic { "eval", "evalc", "evalin", "execstr", "feval",
            "str2func", "run", "assignin", "addpath", "rmpath", "path", "cd" };
        if (dynamic.count(name) != 0) {
            append(result, node, name, "dynamic");
        }
        const auto target
            = commandForm && arguments != nullptr ? arguments->text : literal(arguments);
        if (name == "feval" || name == "str2func" || name == "builtin") {
            append(result, node, target, name == "builtin" ? "builtin" : "handle");
            if (name == "builtin" && dynamic.count(target) != 0) {
                append(result, node, target, "dynamic");
            }
        } else if (name == "run") {
            append(result, node, target, "script");
        } else if (name == "dlopen") {
            append(result, node, target, "native-library");
        } else if (name == "fopen" || name == "fileread" || name == "load" || name == "loadmat"
            || name == "loadnh5" || name == "imread" || name == "audioread" || name == "readmatrix"
            || name == "readtable") {
            const auto mode = name == "fopen" && arguments != nullptr && arguments->right != nullptr
                ? (commandForm ? arguments->right->text : literal(arguments->right))
                : std::string();
            if (!mode.empty() && (mode[0] == 'w' || mode[0] == 'a')) {
                return;
            }
            append(result, node, target, "resource", name == "load");
        }
    }
    //=============================================================================
    void
    collectIdentifier(SourceDependencies& result, AbstractSyntaxTreePtr node,
        const std::set<std::string>& locals, const std::set<std::string>& definitions,
        const std::set<std::string>& known, const ScanContext& context)
    {
        const bool anonymous = context.anonymous;
        if (node == nullptr || node->type != id_node) {
            return;
        }
        std::string name = node->text;
        auto* postfix = node->down;
        while (isOperation(postfix, OP_DOT) && postfix->down != nullptr
            && postfix->down->type == id_node) {
            name += "." + postfix->down->text;
            postfix = postfix->right;
        }
        const bool local = locals.count(node->text) != 0;
        if (!local && name == node->text + ".empty" && isBuiltinEmptyTypeName(node->text)) {
            return;
        }
        if (!local && definitions.count(name) == 0) {
            if (isOperation(postfix, OP_PARENS)) {
                collectCall(result, node, name, postfix->down, false, known, context);
            } else if (postfix == nullptr) {
                append(result, node, name, "identifier");
            }
        }
        // In a function body the bytecode tells which local reads can still
        // reach a function (see analyzeFunctions). An anonymous function body
        // is compiled apart: a local not captured at creation is a call there.
        if (local && anonymous && isOperation(postfix, OP_PARENS)) {
            append(result, node, name, "possible-call");
        }
    }
    //=============================================================================
    void
    collectCallbackAssignment(
        SourceDependencies& result, AbstractSyntaxTreePtr node, const std::set<std::string>& known)
    {
        auto* lhs = node->down;
        if (lhs == nullptr || lhs->type != id_node || staticCallback(lhs->right)) {
            return;
        }
        for (auto* index = lhs->down; index != nullptr; index = index->right) {
            if (isOperation(index, OP_DOT) && index->down != nullptr
                && callbackProperty(index->down->text)) {
                append(result, node, "callback-property:" + index->down->text, "dynamic");
                return;
            }
            if (isOperation(index, OP_DOTDYN)) {
                if (possibleCallbackProperty(index->down, known)) {
                    append(result, node, "computed-callback-property", "dynamic");
                    return;
                }
            }
        }
    }
    //=============================================================================
    bool
    nonCallbackLiteral(AbstractSyntaxTreePtr node)
    {
        node = unwrap(node);
        return node != nullptr
            && (node->type == const_character_array_node || node->type == const_string_node)
            && !callbackProperty(node->text);
    }
    //=============================================================================
    bool
    nonCallbackNames(AbstractSyntaxTreePtr node)
    {
        // a cell literal whose elements are all non-callback literal names
        node = unwrap(node);
        if (!isOperation(node, OP_BRACES)) {
            return false;
        }
        for (auto* row = node->down; row != nullptr; row = row->right) {
            if (!isOperation(row, OP_SEMICOLON)) {
                return false;
            }
            for (auto* element = row->down; element != nullptr; element = element->right) {
                if (!nonCallbackLiteral(element)) {
                    return false;
                }
            }
        }
        return true;
    }
    //=============================================================================
    std::set<std::string>
    literalParameters(MacroFunctionDef& entry, MacroFunctionDef& function)
    {
        // A local function is called only from its own file. When every use of
        // its name is a call passing a non-callback literal at some position,
        // that parameter holds such a name. Any other use (a handle, a command
        // form, an indexed result) leaves all its parameters unknown.
        const auto& name = function.getName();
        const auto& arguments = function.arguments;
        std::vector<bool> literal(arguments.size(), true);
        bool called = false;
        for (auto* caller = &entry; caller != nullptr; caller = caller->nextFunction) {
            std::vector<AbstractSyntaxTreePtr> pending;
            if (caller->code != nullptr) {
                pending.push_back(caller->code);
            }
            size_t visited = 0;
            while (!pending.empty()) {
                auto* node = pending.back();
                pending.pop_back();
                if (++visited > 1000000) {
                    throw std::runtime_error("Application source tree limit exceeded.");
                }
                if (isOperation(node, OP_FUNCTION_HANDLE_NAMED) && node->down != nullptr
                    && node->down->text == name) {
                    return {};
                }
                if (node->type == id_node && node->text == name) {
                    auto* parens = node->down;
                    if (!isOperation(parens, OP_PARENS) || parens->right != nullptr) {
                        return {};
                    }
                    called = true;
                    size_t index = 0;
                    for (auto* argument = parens->down;
                        argument != nullptr && index < arguments.size();
                        argument = argument->right, ++index) {
                        literal[index] = literal[index] && nonCallbackLiteral(argument);
                    }
                }
                if (node->right != nullptr) {
                    pending.push_back(node->right);
                }
                if (node->down != nullptr) {
                    pending.push_back(node->down);
                }
            }
        }
        std::set<std::string> result;
        for (size_t index = 0; called && index < arguments.size(); ++index) {
            if (literal[index] && arguments[index] != "varargin") {
                result.insert(arguments[index]);
            }
        }
        return result;
    }
    //=============================================================================
    std::set<std::string>
    nonCallbackLocals(AbstractSyntaxTreePtr root, const std::vector<std::string>& arguments,
        const std::set<std::string>& literalArguments)
    {
        struct Write
        {
            size_t count = 0;
            bool indexed = false;
            AbstractSyntaxTreePtr value = nullptr;
        };
        std::map<std::string, Write> writes;
        std::vector<AbstractSyntaxTreePtr> pending;
        if (root != nullptr) {
            pending.push_back(root);
        }
        size_t visited = 0;
        while (!pending.empty()) {
            auto* node = pending.back();
            pending.pop_back();
            if (++visited > 1000000) {
                throw std::runtime_error("Application source tree limit exceeded.");
            }
            if ((node->type == reserved_node && node->tokenNumber == NLS_KEYWORD_TRY)
                || (node->type == id_node
                    && (node->text == "load" || node->text == "global"
                        || node->text == "persistent"))) {
                return {};
            }
            if (isOperation(node, OP_ASSIGN) && node->down != nullptr
                && node->down->type == id_node) {
                auto* lhs = node->down;
                auto& write = writes[lhs->text];
                ++write.count;
                write.indexed = lhs->down != nullptr;
                write.value = lhs->right;
            }
            if (isOperation(node, OP_MULTICALL) && isOperation(node->down, OP_BRACKETS)
                && isOperation(node->down->down, OP_SEMICOLON)) {
                for (auto* lhs = node->down->down->down; lhs != nullptr; lhs = lhs->right) {
                    auto* target = unwrap(lhs);
                    if (target != nullptr && target->type == id_node) {
                        writes[target->text].count += 2;
                    }
                }
            }
            if (node->type == reserved_node && node->tokenNumber == NLS_KEYWORD_FOR
                && node->down != nullptr) {
                writes[node->down->text].count += 2;
            }
            if (node->right != nullptr) {
                pending.push_back(node->right);
            }
            if (node->down != nullptr) {
                pending.push_back(node->down);
            }
        }
        auto single = [&](const std::string& name, const Write& write) {
            return write.count == 1 && !write.indexed
                && std::find(arguments.begin(), arguments.end(), name) == arguments.end();
        };
        // cells of names first: a name read from one of them is known too
        std::set<std::string> result;
        for (const auto& [name, write] : writes) {
            if (single(name, write) && nonCallbackNames(write.value)) {
                result.insert(name);
            }
        }
        const auto cells = result;
        for (const auto& [name, write] : writes) {
            if (single(name, write) && !possibleCallbackProperty(write.value, cells)) {
                result.insert(name);
            }
        }
        for (const auto& name : literalArguments) {
            if (writes.count(name) == 0) {
                result.insert(name);
            }
        }
        return result;
    }
    //=============================================================================
    void
    scan(SourceDependencies& result, AbstractSyntaxTreePtr root,
        const std::set<std::string>& locals, const std::set<std::string>& definitions,
        const std::set<std::string>& known, const RelayAnalysis& relays)
    {
        // second member: the node belongs to an anonymous function body
        std::vector<std::pair<AbstractSyntaxTreePtr, bool>> pending;
        if (root != nullptr) {
            pending.emplace_back(root, false);
        }
        size_t visited = 0;
        while (!pending.empty()) {
            auto [node, anonymous] = pending.back();
            pending.pop_back();
            if (++visited > 1000000) {
                throw std::runtime_error("Application source tree limit exceeded.");
            }
            if (node->type == non_terminal) {
                ScanContext context;
                context.locals = &locals;
                context.relays = &relays;
                context.anonymous = anonymous;
                switch (node->opNum) {
                case OP_ASSIGN:
                    collectCallbackAssignment(result, node, known);
                    break;
                case OP_RHS:
                    collectIdentifier(result, node->down, locals, definitions, known, context);
                    break;
                case OP_SCALL:
                    if (node->down != nullptr && node->down->text != "import"
                        && node->down->text != "global" && node->down->text != "persistent") {
                        collectCall(result, node->down, node->down->text, node->down->right, true,
                            known, context);
                    }
                    break;
                case OP_FUNCTION_HANDLE_NAMED:
                    if (node->down != nullptr && definitions.count(node->down->text) == 0) {
                        append(result, node, node->down->text, "handle");
                    }
                    break;
                default:
                    break;
                }
            }
            if (node->right != nullptr) {
                pending.emplace_back(node->right, anonymous);
            }
            if (node->down != nullptr) {
                pending.emplace_back(
                    node->down, anonymous || isOperation(node, OP_FUNCTION_HANDLE_ANONYMOUS));
            }
        }
    }
    //=============================================================================
    // Names called alone as a statement, which may be scripts.
    std::set<std::string>
    statementNames(AbstractSyntaxTreePtr root, const std::set<std::string>& locals,
        const std::set<std::string>& definitions)
    {
        std::set<std::string> names;
        std::vector<AbstractSyntaxTreePtr> pending;
        if (root != nullptr) {
            pending.push_back(root);
        }
        while (!pending.empty()) {
            auto* node = pending.back();
            pending.pop_back();
            if (isOperation(node, OP_RSTATEMENT) || isOperation(node, OP_QSTATEMENT)) {
                auto* id = unwrap(node->down);
                if (id != nullptr && id->type == id_node && locals.count(id->text) == 0
                    && definitions.count(id->text) == 0) {
                    std::string name = id->text;
                    auto* postfix = id->down;
                    while (isOperation(postfix, OP_DOT) && postfix->down != nullptr
                        && postfix->down->type == id_node) {
                        name += "." + postfix->down->text;
                        postfix = postfix->right;
                    }
                    if (postfix == nullptr
                        || (isOperation(postfix, OP_PARENS) && postfix->down == nullptr
                            && postfix->right == nullptr)) {
                        names.insert(name);
                    }
                }
            }
            if (node->right != nullptr) {
                pending.push_back(node->right);
            }
            if (node->down != nullptr && !isOperation(node, OP_FUNCTION_HANDLE_ANONYMOUS)) {
                pending.push_back(node->down);
            }
        }
        return names;
    }
    //=============================================================================
    // Two sites of one reference: the arguments of either one.
    std::optional<CallSite>
    mergeSites(const std::optional<CallSite>& a, const std::optional<CallSite>& b)
    {
        if (!a || !b) {
            // a reference without a site passes unknown arguments
            return std::nullopt;
        }
        CallSite site;
        site.unsafe = std::max(a->unsafe, b->unsafe);
        if (a->first == b->first && a->firstSource == b->firstSource) {
            site.first = a->first;
            site.firstSource = a->firstSource;
        }
        return site;
    }
    //=============================================================================
    void
    mergeReferences(std::vector<Reference>& references)
    {
        std::sort(references.begin(), references.end(), [](const Reference& a, const Reference& b) {
            return std::tie(a.name, a.kind, a.line, a.imports, a.loadFilename)
                < std::tie(b.name, b.kind, b.line, b.imports, b.loadFilename);
        });
        std::vector<Reference> merged;
        for (auto& reference : references) {
            if (!merged.empty() && merged.back().name == reference.name
                && merged.back().kind == reference.kind && merged.back().line == reference.line
                && merged.back().imports == reference.imports
                && merged.back().loadFilename == reference.loadFilename) {
                merged.back().site = mergeSites(merged.back().site, reference.site);
            } else {
                merged.push_back(std::move(reference));
            }
        }
        references = std::move(merged);
    }
    //=============================================================================
} // namespace
//=============================================================================
bool
isCallbackPropertyName(std::string name)
{
    return callbackProperty(std::move(name));
}
//=============================================================================
void
analyzeFunctions(SourceDependencies& result, MacroFunctionDef& entry, bool wholeFile)
{
    std::set<std::string> definitions;
    bool nested = false;
    for (auto* function = &entry; function != nullptr; function = function->nextFunction) {
        definitions.insert(function->getName());
        result.definitions.insert(function->getName());
        nested = nested || function->nestedFunction;
    }
    for (auto* function = &entry; function != nullptr; function = function->nextFunction) {
        function->ensureBytecodeCompiled();
        if (function->bytecodeChunk == nullptr) {
            throw std::runtime_error("Cannot analyze application function bytecode: "
                + wstring_to_utf8(entry.getFilename()) + " (" + function->getName() + ").");
        }
    }
    // Every caller of a function file names it, unless it is a method found
    // by the class of an argument.
    bool method = false;
    for (const auto& part : std::filesystem::path(entry.getFilename()).parent_path()) {
        method = method || part.wstring().rfind(L"@", 0) == 0;
    }
    const auto relays = wholeFile && !nested && !method && !entry.getIsScript()
        ? analyzeRelays(entry)
        : RelayAnalysis();
    std::map<MacroFunctionDef*, std::vector<std::string>> lexicalImports;
    for (auto* function = &entry; function != nullptr; function = function->nextFunction) {
        const auto& chunk = *function->bytecodeChunk;
        const auto firstReference = result.references.size();
        auto& imports = lexicalImports[function];
        if (function->nestedFunction && function->prevFunction != nullptr) {
            imports = lexicalImports[function->prevFunction];
        }
        std::set<std::string> locals(function->arguments.begin(), function->arguments.end());
        locals.insert(chunk.capturedNames.begin(), chunk.capturedNames.end());
        for (size_t i = 0; i < chunk.localAssigned.size(); ++i) {
            if (chunk.localAssigned[i]) {
                locals.insert(chunk.localNames[i]);
            }
        }
        // A single local assignment with a fixed non-callback suffix cannot
        // become a callback property. Shared or externally populated scopes
        // stay conservative; this is not general constant propagation. All
        // the calls of a local function are known only for a whole file.
        const auto known = nested || entry.getIsScript()
            ? std::set<std::string>()
            : nonCallbackLocals(function->code, function->arguments,
                  wholeFile && function != &entry ? literalParameters(entry, *function)
                                                  : std::set<std::string>());
        scan(result, function->code, locals, definitions, known, relays);
        if (!known.empty()) {
            // a script would run in this workspace, and could change them
            const auto names = statementNames(function->code, locals, definitions);
            result.statementCalls.insert(names.begin(), names.end());
        }
        // the bytecode repeats these calls, with their arguments unseen
        std::set<std::string> sourceCalls;
        for (size_t i = firstReference; i < result.references.size(); ++i) {
            if (result.references[i].kind == "call" && result.references[i].site) {
                sourceCalls.insert(result.references[i].name);
            }
        }
        // Argument validation is lowered from opaque parser text. Its names
        // must be retained too, including custom validation functions.
        for (const auto& instruction : chunk.code) {
            if (instruction.op == OpCode::DECLARE_IMPORT) {
                const auto& name = chunk.names[instruction.A];
                if (std::find(imports.begin(), imports.end(), name) == imports.end()) {
                    imports.push_back(name);
                }
            }
            if (instruction.op == OpCode::CALL_NAMED || instruction.op == OpCode::MAKE_FH_NAMED) {
                const auto& name = chunk.names[instruction.A];
                if (locals.count(name) == 0 && definitions.count(name) == 0) {
                    const auto call = result.references.size();
                    collectCall(result, nullptr, name, nullptr);
                    if (call < result.references.size()) {
                        CallSite site;
                        site.unsafe
                            = sourceCalls.count(name) != 0 && instruction.op == OpCode::CALL_NAMED
                            ? 0
                            : NO_POSITION;
                        result.references[call].site = site;
                    }
                }
            }
            // A local is read by slot once it is assigned earlier in the source.
            // Before that, these named lookups fall back to a function of that name.
            const bool namedLookup = instruction.op == OpCode::CALL_NAMED
                || instruction.op == OpCode::CALL_NAMED_DYNAMIC
                || (instruction.op == OpCode::LOAD_GLOBAL
                    && (instruction.flags & INST_FLAG_ALLOW_UNDEFINED) == 0);
            const auto nameIndex = instruction.op == OpCode::LOAD_GLOBAL_OR_JUMP
                ? static_cast<size_t>(instruction.B)
                : static_cast<size_t>(instruction.A);
            if ((namedLookup || instruction.op == OpCode::LOAD_GLOBAL_OR_JUMP)
                && nameIndex < chunk.names.size()) {
                const auto& name = chunk.names[nameIndex];
                if (locals.count(name) != 0 && definitions.count(name) == 0) {
                    append(result, nullptr, name, "possible-call");
                }
            }
        }
        for (size_t i = firstReference; i < result.references.size(); ++i) {
            result.references[i].imports = imports;
        }
    }
}
//=============================================================================
SourceDependencies
analyzeSource(const std::filesystem::path& source)
{
    const auto filename = utf8_to_wstring(source.u8string());
    SourceDependencies result;
    if (source.extension() == ".m" && classdefIsClassdefFile(filename)) {
        result = analyzeClassSource(source);
    } else {
        if (source.extension() == ".nbc") {
            result.references.push_back({ "precompiled-unit", "dynamic", 0 });
        }
        MacroFunctionDef entry(filename, false, false);
        result.script = entry.getIsScript();
        analyzeFunctions(result, entry, true);
        retainConstructorMethods(result, source);
    }
    mergeReferences(result.references);
    return result;
}
//=============================================================================
} // namespace Nelson::Application
//=============================================================================
