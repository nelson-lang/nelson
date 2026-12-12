//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ApplicationRelays.hpp"
#include "AbstractSyntaxTree.hpp"
#include "Keywords.hpp"
#include "MacroFunctionDef.hpp"
#include <algorithm>
#include <cctype>
#include <optional>
#include <set>
#include <vector>
//=============================================================================
namespace Nelson::Application {
namespace {
    // A construct the analysis does not follow: the file gets no verdict.
    struct Unsupported
    { };
    //=============================================================================
    // What a value may hold, as far as property names go. SAFE: no callback
    // property name, and none can come out of it by indexing. INPUT: values
    // from the main function's arguments at position 'low' or later, besides
    // safe values. UNKNOWN: anything.
    struct Value
    {
        enum Kind : unsigned char
        {
            SAFE,
            INPUT,
            UNKNOWN
        };
        Kind kind = SAFE;
        int low = 0;
        // INPUT, exact: the argument at 'low' itself, or for an aligned value,
        // the arguments from 'low' on. Aligned: a cell (or list) whose element
        // j comes from position low + j - 1 or later, or is safe.
        bool exact = false;
        bool aligned = false;
        // A cell: indexing it with parentheses keeps its elements whole.
        bool cell = false;
        // SAFE, number: at least 'least' when positive, exactly when 'known'.
        // A number that is also a cell is an empty array.
        bool number = false;
        int least = 0;
        bool known = false;
        bool
        operator==(const Value& other) const
        {
            return kind == other.kind && low == other.low && exact == other.exact
                && aligned == other.aligned && cell == other.cell && number == other.number
                && least == other.least && known == other.known;
        }
    };
    //=============================================================================
    struct State
    {
        bool reachable = true;
        std::map<std::string, Value> variables;
        bool
        operator==(const State& other) const
        {
            return reachable == other.reachable && variables == other.variables;
        }
    };
    //=============================================================================
    enum class Truth
    {
        NO,
        YES,
        MAYBE
    };
    //=============================================================================
    // Each call: where its returns, breaks, continues and errors go.
    struct Frame
    {
        std::vector<State> returns;
        std::vector<std::vector<State>*> breaks;
        std::vector<std::vector<State>*> continues;
        std::vector<State*> catches;
    };
    //=============================================================================
    using Verdicts = std::map<const AbstractSyntaxTree*, RelayVerdict>;
    //=============================================================================
    constexpr size_t maximumSteps = 2000000;
    constexpr size_t maximumDepth = 16;
    constexpr int maximumIterations = 32;
    //=============================================================================
    bool
    isOperation(const AbstractSyntaxTree* node, OP_TYPE operation)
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
    bool
    isText(const AbstractSyntaxTree* node)
    {
        return node != nullptr
            && (node->type == const_character_array_node || node->type == const_string_node);
    }
    //=============================================================================
    bool
    isNumber(const AbstractSyntaxTree* node)
    {
        return node != nullptr && node->type >= const_double_node && node->type <= const_float_node;
    }
    //=============================================================================
    Value
    safeValue()
    {
        return {};
    }
    //=============================================================================
    Value
    safeCell()
    {
        Value value;
        value.cell = true;
        return value;
    }
    //=============================================================================
    Value
    numberValue(int least = 0, bool known = false)
    {
        Value value;
        value.number = true;
        value.least = least > 0 ? least : 0;
        value.known = known && value.least > 0;
        return value;
    }
    //=============================================================================
    Value
    emptyValue()
    {
        Value value = numberValue();
        value.cell = true;
        return value;
    }
    //=============================================================================
    Value
    unknownValue()
    {
        Value value;
        value.kind = Value::UNKNOWN;
        return value;
    }
    //=============================================================================
    Value
    inputValue(int position, bool exact, bool aligned, bool cell = false)
    {
        Value value;
        value.kind = Value::INPUT;
        value.low = position;
        value.exact = exact;
        value.aligned = aligned;
        value.cell = aligned || cell;
        return value;
    }
    //=============================================================================
    // An element or a field of a value: whole, not a piece of a text.
    Value
    elementOf(const Value& value)
    {
        if (value.kind == Value::INPUT) {
            return inputValue(value.low, false, false);
        }
        return value.kind == Value::UNKNOWN ? unknownValue() : safeValue();
    }
    //=============================================================================
    Value
    join(const Value& a, const Value& b)
    {
        if (a.kind == Value::UNKNOWN || b.kind == Value::UNKNOWN) {
            return unknownValue();
        }
        if (a.kind == Value::SAFE && b.kind == Value::SAFE) {
            Value result;
            result.cell = a.cell && b.cell;
            if (a.number && b.number) {
                const bool both = a.least > 0 && b.least > 0;
                result.number = true;
                result.least = both ? std::min(a.least, b.least) : 0;
                result.known = both && a.known && b.known && a.least == b.least;
            }
            return result;
        }
        if (a.kind == Value::SAFE || b.kind == Value::SAFE) {
            // safe elements in place of arguments keep their positions
            const Value& safe = a.kind == Value::SAFE ? a : b;
            Value result = a.kind == Value::INPUT ? a : b;
            result.exact = false;
            result.aligned = result.aligned && safe.cell;
            result.cell = result.cell && safe.cell;
            return result;
        }
        return inputValue(std::min(a.low, b.low),
            a.exact && b.exact && a.low == b.low && a.aligned == b.aligned, a.aligned && b.aligned,
            a.cell && b.cell);
    }
    //=============================================================================
    // A variable missing on one side may not hold a value there.
    State
    join(const State& a, const State& b)
    {
        if (!a.reachable) {
            return b;
        }
        if (!b.reachable) {
            return a;
        }
        State result;
        for (const auto& [name, value] : a.variables) {
            const auto found = b.variables.find(name);
            result.variables[name]
                = found == b.variables.end() ? unknownValue() : join(value, found->second);
        }
        for (const auto& [name, value] : b.variables) {
            if (a.variables.count(name) == 0) {
                result.variables[name] = unknownValue();
            }
        }
        return result;
    }
    //=============================================================================
    Truth
    negate(Truth truth)
    {
        return truth == Truth::MAYBE ? Truth::MAYBE
                                     : (truth == Truth::YES ? Truth::NO : Truth::YES);
    }
    //=============================================================================
    Value
    textValue(const std::string& text)
    {
        return isCallbackPropertyName(text) ? unknownValue() : safeValue();
    }
    //=============================================================================
    Value
    numberText(const std::string& text)
    {
        if (!text.empty() && text.size() < 9
            && std::all_of(
                text.begin(), text.end(), [](unsigned char c) { return std::isdigit(c) != 0; })) {
            return numberValue(std::stoi(text), true);
        }
        return numberValue();
    }
    //=============================================================================
    // A character vector ending neither like a callback property nor like the
    // start of one of their endings: no text ending with it is such a name.
    bool
    endsAwayFromCallback(const AbstractSyntaxTree* node)
    {
        if (node == nullptr || node->type != const_character_array_node || node->text.empty()) {
            return false;
        }
        std::string text = node->text;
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
    // Type tests decided by a first argument known to be a text, or a graphics
    // object. A deleted graphics object is no graphics object.
    Truth
    firstArgumentTest(FirstArgument first, const std::string& name)
    {
        static const std::set<std::string> notGraphics { "ischar", "isstring", "iscellstr",
            "isStringScalar", "isnumeric", "iscell", "isstruct", "islogical", "isfloat",
            "isinteger" };
        static const std::set<std::string> notText { "isgraphics", "ishghandle", "iscellstr",
            "isnumeric", "iscell", "isstruct", "islogical", "isfloat", "isinteger" };
        if (first == GRAPHICS_FIRST_ARGUMENT && notGraphics.count(name) != 0) {
            return Truth::NO;
        }
        if (first == TEXT_FIRST_ARGUMENT && notText.count(name) != 0) {
            return Truth::NO;
        }
        return Truth::MAYBE;
    }
    //=============================================================================
    // Names whose use changes what other names mean, or calls a function by
    // its text.
    bool
    unfollowed(const std::string& name)
    {
        static const std::set<std::string> names { "eval", "evalc", "evalin", "execstr", "assignin",
            "feval", "str2func", "builtin", "load", "clear", "clearvars", "global", "persistent",
            "inputname", "run", "cd", "addpath", "rmpath", "path", "import" };
        return names.count(name) != 0;
    }
    //=============================================================================
    // Functions returning numbers or logical values only.
    bool
    numberFunction(const std::string& name)
    {
        static const std::set<std::string> names { "nargin", "nargout", "numel", "length", "size",
            "ndims", "isempty", "isscalar", "isvector", "isrow", "iscolumn", "ischar", "isstring",
            "iscell", "iscellstr", "isStringScalar", "isnumeric", "islogical", "isstruct",
            "isfloat", "isinteger", "isreal", "isgraphics", "ishghandle", "isprop", "isfield",
            "isa", "isequal", "isvalid", "strcmp", "strcmpi", "strncmp", "strncmpi", "any", "all",
            "round", "floor", "ceil", "fix", "mod", "rem", "abs", "double", "logical", "find",
            "nnz", "sum", "prod", "ismember", "contains", "startsWith", "endsWith", "true", "false",
            "zeros", "ones", "pi", "eps", "nan", "NaN", "inf", "Inf" };
        return names.count(name) != 0;
    }
    //=============================================================================
    // Functions returning their argument, converted element by element.
    bool
    identityFunction(const std::string& name)
    {
        return name == "convertStringToCharArgs" || name == "convertStringsToChars"
            || name == "convertCharsToStrings";
    }
    //=============================================================================
    void
    collectNames(const AbstractSyntaxTree* node, std::set<std::string>& names)
    {
        std::vector<const AbstractSyntaxTree*> pending;
        if (node != nullptr) {
            pending.push_back(node);
        }
        while (!pending.empty()) {
            const auto* current = pending.back();
            pending.pop_back();
            if (current->type == id_node || isText(current)) {
                names.insert(current->text);
            }
            if (current->right != nullptr) {
                pending.push_back(current->right);
            }
            if (current->down != nullptr) {
                pending.push_back(current->down);
            }
        }
    }
    //=============================================================================
    // The names a file can reach other than by a direct call: function handles
    // and anonymous function bodies, which run later (handles), and texts that
    // may name a local function to a function taking its name (texts).
    void
    indirectNames(
        MacroFunctionDef& entry, std::set<std::string>& handles, std::set<std::string>& texts)
    {
        for (auto* function = &entry; function != nullptr; function = function->nextFunction) {
            std::vector<const AbstractSyntaxTree*> pending;
            if (function->code != nullptr) {
                pending.push_back(function->code);
            }
            while (!pending.empty()) {
                const auto* node = pending.back();
                pending.pop_back();
                if (isOperation(node, OP_FUNCTION_HANDLE_NAMED)
                    || isOperation(node, OP_FUNCTION_HANDLE_ANONYMOUS)) {
                    collectNames(node->down, handles);
                } else {
                    if (isText(node)) {
                        texts.insert(node->text);
                    }
                    if (node->down != nullptr) {
                        pending.push_back(node->down);
                    }
                }
                if (node->right != nullptr) {
                    pending.push_back(node->right);
                }
            }
        }
    }
    //=============================================================================
    class Interpreter
    {
    public:
        Interpreter(MacroFunctionDef& main, FirstArgument kind, RelayAnalysis& result)
            : entry(main)
            , first(kind)
            , verdicts(result.verdicts)
            , statements(result.statements)
            , assumed(result.assumed)
        {
            for (auto* function = entry.nextFunction; function != nullptr;
                function = function->nextFunction) {
                locals.emplace(function->getName(), function);
            }
        }
        //=============================================================================
        void
        run(const std::set<std::string>& escaped)
        {
            std::map<std::string, Value> parameters;
            const auto& names = entry.arguments;
            for (size_t i = 0; i < names.size(); ++i) {
                const bool rest = i + 1 == names.size() && names[i] == "varargin";
                parameters[names[i]] = inputValue(static_cast<int>(i) + 1, true, rest);
            }
            invoke(entry, std::move(parameters), 1);
            // A handle or a text can call a local function with any argument.
            for (const auto& [name, function] : locals) {
                if (escaped.count(name) != 0) {
                    std::map<std::string, Value> unknown;
                    for (const auto& parameter : function->arguments) {
                        unknown[parameter] = unknownValue();
                    }
                    invoke(*function, std::move(unknown), 1);
                }
            }
        }

    private:
        MacroFunctionDef& entry;
        FirstArgument first;
        Verdicts& verdicts;
        std::set<std::string>& statements;
        std::set<std::string>& assumed;
        std::map<std::string, MacroFunctionDef*> locals;
        std::vector<MacroFunctionDef*> stack;
        size_t steps = 0;
        //=============================================================================
        void
        step()
        {
            if (++steps > maximumSteps) {
                throw Unsupported {};
            }
        }
        //=============================================================================
        std::vector<Value>
        invoke(MacroFunctionDef& function, std::map<std::string, Value> parameters, size_t outputs)
        {
            if (std::find(stack.begin(), stack.end(), &function) != stack.end()
                || stack.size() >= maximumDepth) {
                throw Unsupported {};
            }
            stack.push_back(&function);
            Frame frame;
            State state;
            state.variables = std::move(parameters);
            block(function.code, state, frame);
            for (const auto& returned : frame.returns) {
                state = join(state, returned);
            }
            stack.pop_back();
            std::vector<Value> result;
            const auto& names = function.returnVals;
            const bool rest = !names.empty() && names.back() == "varargout";
            for (size_t i = 0; i < std::max<size_t>(outputs, 1); ++i) {
                Value value = unknownValue();
                if (!state.reachable) {
                    // it never returns
                    value = safeValue();
                } else if (i < names.size() && !(rest && i + 1 == names.size())) {
                    const auto found = state.variables.find(names[i]);
                    if (found != state.variables.end()) {
                        value = found->second;
                    }
                } else if (rest) {
                    const auto found = state.variables.find("varargout");
                    if (found != state.variables.end()) {
                        value = elementOf(found->second);
                    }
                }
                result.push_back(value);
            }
            return result;
        }
        //=============================================================================
        // Parameters from the arguments of a call. A list argument expands into
        // any number of values, as far as the parameters allow: without
        // varargin, a call with more arguments than parameters fails.
        std::map<std::string, Value>
        bind(MacroFunctionDef& function, const std::vector<Value>& values,
            const std::vector<bool>& lists)
        {
            const auto& names = function.arguments;
            const bool rest = !names.empty() && names.back() == "varargin";
            const size_t fixed = rest ? names.size() - 1 : names.size();
            const size_t plain = static_cast<size_t>(std::count(lists.begin(), lists.end(), false));
            const size_t unbounded = values.size() + fixed + 1;
            const size_t slack = rest ? unbounded : (fixed > plain ? fixed - plain : 0);
            std::vector<std::optional<Value>> parameters(fixed);
            std::optional<Value> remaining;
            const auto place = [&](size_t from, size_t to, const Value& value) {
                for (size_t p = from; p <= to && p < fixed; ++p) {
                    parameters[p] = parameters[p] ? join(*parameters[p], value) : value;
                }
                if (rest && to >= fixed) {
                    Value element = elementOf(value);
                    element.cell = true;
                    remaining = remaining ? join(*remaining, element) : element;
                }
            };
            size_t before = 0;
            bool listed = false;
            for (size_t j = 0; j < values.size(); ++j) {
                if (lists[j]) {
                    if (slack > 0) {
                        place(before, before + slack - 1, elementOf(values[j]));
                    }
                    listed = true;
                } else {
                    place(before, listed ? before + slack : before, values[j]);
                    ++before;
                }
            }
            // A parameter no argument reaches cannot be read.
            std::map<std::string, Value> result;
            for (size_t p = 0; p < fixed; ++p) {
                result[names[p]] = parameters[p] ? *parameters[p] : emptyValue();
            }
            if (rest) {
                Value cell = remaining ? *remaining : safeCell();
                cell.cell = true;
                cell.aligned = false;
                cell.exact = false;
                cell.number = false;
                result[names.back()] = cell;
            }
            return result;
        }
        //=============================================================================
        void
        block(AbstractSyntaxTreePtr node, State& state, Frame& frame)
        {
            if (node == nullptr) {
                return;
            }
            auto* statement = isOperation(node, OP_BLOCK) ? node->down : node;
            for (; statement != nullptr && state.reachable; statement = statement->right) {
                execute(statement, state, frame);
                // an error after this statement goes to the catch blocks
                for (auto* caught : frame.catches) {
                    *caught = join(*caught, state);
                }
            }
        }
        //=============================================================================
        void
        execute(AbstractSyntaxTreePtr node, State& state, Frame& frame)
        {
            step();
            if (isOperation(node, OP_RSTATEMENT) || isOperation(node, OP_QSTATEMENT)) {
                node = node->down;
            }
            if (node == nullptr) {
                return;
            }
            if (node->type == reserved_node) {
                keyword(node, state, frame);
                return;
            }
            if (isOperation(node, OP_ASSIGN)) {
                auto* target = node->down;
                if (target != nullptr) {
                    Value value = expression(target->right, state);
                    // a list gives its first value
                    if (isList(target->right, state)) {
                        value = elementOf(value);
                    }
                    store(target, value, isOperation(target->right, OP_EMPTY), state);
                }
                return;
            }
            if (isOperation(node, OP_MULTICALL)) {
                std::vector<AbstractSyntaxTreePtr> targets;
                if (node->down != nullptr) {
                    for (auto* row = node->down->down; row != nullptr; row = row->right) {
                        for (auto* element = isOperation(row, OP_SEMICOLON) ? row->down : row;
                            element != nullptr; element = element->right) {
                            targets.push_back(element);
                            if (!isOperation(row, OP_SEMICOLON)) {
                                break;
                            }
                        }
                    }
                }
                auto* source = node->down == nullptr ? nullptr : node->down->right;
                auto values = results(source, state, targets.size());
                if (isList(source, state)) {
                    values.assign(targets.size(), elementOf(values.front()));
                }
                for (size_t i = 0; i < targets.size(); ++i) {
                    store(targets[i], i < values.size() ? values[i] : unknownValue(), false, state);
                }
                return;
            }
            if (isOperation(node, OP_SCALL)) {
                command(node);
                return;
            }
            statementCall(node, state);
            expression(node, state);
            // error with a message always throws
            auto* call = unwrap(node);
            if (call != nullptr && call->type == id_node && call->text == "error"
                && state.variables.count("error") == 0 && locals.count("error") == 0
                && isOperation(call->down, OP_PARENS) && call->down->right == nullptr) {
                auto* message = unwrap(call->down->down);
                if (isText(message) && !message->text.empty()) {
                    assumed.insert("error");
                    state.reachable = false;
                }
            }
        }
        //=============================================================================
        // A name alone, or with empty parentheses, may call a script.
        void
        statementCall(AbstractSyntaxTreePtr node, const State& state)
        {
            auto* id = unwrap(node);
            if (id == nullptr || id->type != id_node || state.variables.count(id->text) != 0
                || locals.count(id->text) != 0) {
                return;
            }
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
                statements.insert(name);
            }
        }
        //=============================================================================
        void
        keyword(AbstractSyntaxTreePtr node, State& state, Frame& frame)
        {
            switch (node->tokenNumber) {
            case NLS_KEYWORD_IF:
                ifStatement(node->down, state, frame);
                break;
            case NLS_KEYWORD_SWITCH:
                switchStatement(node->down, state, frame);
                break;
            case NLS_KEYWORD_FOR:
                loop(node->down, nullptr, state, frame);
                break;
            case NLS_KEYWORD_WHILE:
                loop(nullptr, node->down, state, frame);
                break;
            case NLS_KEYWORD_TRY:
                tryStatement(node->down, state, frame);
                break;
            case NLS_KEYWORD_RETURN:
                frame.returns.push_back(state);
                state.reachable = false;
                break;
            case NLS_KEYWORD_BREAK:
                if (frame.breaks.empty()) {
                    throw Unsupported {};
                }
                frame.breaks.back()->push_back(state);
                state.reachable = false;
                break;
            case NLS_KEYWORD_CONTINUE:
                if (frame.continues.empty()) {
                    throw Unsupported {};
                }
                frame.continues.back()->push_back(state);
                state.reachable = false;
                break;
            case NLS_KEYWORD_KEYBOARD:
            case NLS_KEYWORD_ABORT:
                throw Unsupported {};
            default:
                break;
            }
        }
        //=============================================================================
        void
        ifStatement(AbstractSyntaxTreePtr node, State& state, Frame& frame)
        {
            std::vector<AbstractSyntaxTreePtr> branches;
            AbstractSyntaxTreePtr otherwise = nullptr;
            if (node != nullptr) {
                branches.push_back(node);
                otherwise = node->right;
                if (isOperation(otherwise, OP_ELSEIFBLOCK)) {
                    for (auto* branch = otherwise->down; branch != nullptr;
                        branch = branch->right) {
                        branches.push_back(branch);
                    }
                    otherwise = otherwise->right;
                }
            }
            State result;
            result.reachable = false;
            for (auto* branch : branches) {
                auto* condition = branch->down;
                const Truth truth = test(condition, state);
                if (truth != Truth::NO) {
                    State taken = state;
                    block(condition == nullptr ? nullptr : condition->right, taken, frame);
                    result = join(result, taken);
                }
                if (truth == Truth::YES) {
                    state = result;
                    return;
                }
            }
            if (otherwise != nullptr) {
                block(otherwise, state, frame);
            }
            state = join(result, state);
        }
        //=============================================================================
        void
        switchStatement(AbstractSyntaxTreePtr selector, State& state, Frame& frame)
        {
            if (selector == nullptr) {
                return;
            }
            expression(selector, state);
            State result;
            result.reachable = false;
            auto* part = selector->right;
            if (isOperation(part, OP_CASEBLOCK)) {
                for (auto* item = part->down; item != nullptr; item = item->right) {
                    auto* value = item->down;
                    if (value == nullptr) {
                        continue;
                    }
                    expression(value, state);
                    State taken = state;
                    block(value->right, taken, frame);
                    result = join(result, taken);
                }
                part = part->right;
            }
            if (part != nullptr) {
                block(part, state, frame);
            }
            state = join(result, state);
        }
        //=============================================================================
        // A for loop (index: its variable over its range) or a while loop.
        void
        loop(AbstractSyntaxTreePtr index, AbstractSyntaxTreePtr condition, State& state,
            Frame& frame)
        {
            Value element = unknownValue();
            AbstractSyntaxTreePtr body = nullptr;
            if (index != nullptr) {
                if (index->type != id_node) {
                    throw Unsupported {};
                }
                const Value range = expression(index->down, state);
                // the columns of the range, one by one
                if (range.number && !range.cell) {
                    element = numberValue(range.least);
                } else if (range.cell) {
                    element = join(elementOf(range), safeCell());
                } else {
                    element = range.kind == Value::SAFE ? safeValue() : unknownValue();
                }
                body = index->right;
            } else if (condition != nullptr) {
                body = condition->right;
            }
            std::vector<State> breaks;
            State head = state;
            for (int iteration = 0;; ++iteration) {
                if (iteration > maximumIterations) {
                    throw Unsupported {};
                }
                State current = head;
                if (condition != nullptr && test(condition, current) == Truth::NO) {
                    break;
                }
                if (index != nullptr) {
                    current.variables[index->text] = element;
                }
                std::vector<State> continues;
                frame.breaks.push_back(&breaks);
                frame.continues.push_back(&continues);
                block(body, current, frame);
                frame.breaks.pop_back();
                frame.continues.pop_back();
                State next = join(head, current);
                for (const auto& continued : continues) {
                    next = join(next, continued);
                }
                if (next == head) {
                    break;
                }
                head = next;
            }
            for (const auto& broken : breaks) {
                head = join(head, broken);
            }
            state = head;
        }
        //=============================================================================
        void
        tryStatement(AbstractSyntaxTreePtr body, State& state, Frame& frame)
        {
            // the catch block starts from any state the try block went through
            State caught = state;
            frame.catches.push_back(&caught);
            State done = state;
            block(body, done, frame);
            frame.catches.pop_back();
            auto* handler = body == nullptr ? nullptr : body->right;
            if (handler != nullptr && handler->type == id_node) {
                caught.variables[handler->text] = unknownValue();
                block(handler->down, caught, frame);
            } else if (handler != nullptr) {
                block(handler, caught, frame);
            }
            state = join(done, caught);
        }
        //=============================================================================
        void
        store(AbstractSyntaxTreePtr target, const Value& value, bool empty, State& state)
        {
            target = unwrap(target);
            if (target == nullptr || target->type != id_node) {
                throw Unsupported {};
            }
            const auto& name = target->text;
            auto* head = target->down;
            if (head == nullptr) {
                state.variables[name] = value;
                return;
            }
            // what goes in: the value, and the names of the fields it creates
            Value element = value;
            bool nestedPiece = false;
            for (auto* postfix = head; postfix != nullptr; postfix = postfix->right) {
                if (isOperation(postfix, OP_PARENS) || isOperation(postfix, OP_BRACES)) {
                    for (auto* argument = postfix->down; argument != nullptr;
                        argument = argument->right) {
                        expression(argument, state);
                    }
                    // a piece of an element could be a piece of a text
                    nestedPiece
                        = nestedPiece || (postfix != head && isOperation(postfix, OP_PARENS));
                } else if (isOperation(postfix, OP_DOT)) {
                    element = join(element,
                        textValue(postfix->down == nullptr ? std::string() : postfix->down->text));
                } else if (isOperation(postfix, OP_DOTDYN)) {
                    element = join(element, elementOf(expression(postfix->down, state)));
                } else {
                    throw Unsupported {};
                }
            }
            const auto found = state.variables.find(name);
            Value result;
            if (nestedPiece) {
                result = unknownValue();
            } else if (isOperation(head, OP_PARENS)) {
                result = found == state.variables.end()
                    ? element
                    : storePart(found->second, element, empty && head->right == nullptr);
            } else if (isOperation(head, OP_BRACES)) {
                if (found == state.variables.end() || element.kind == Value::SAFE) {
                    // safe elements keep the positions of the others
                    result = found == state.variables.end() ? safeCell() : found->second;
                    result
                        = element.kind == Value::SAFE ? result : join(result, elementOf(element));
                } else {
                    result = join(found->second, elementOf(element));
                    result.aligned = false;
                }
                result.cell = true;
                result.number = false;
            } else {
                // a field of a structure, or a property of an object
                result = found == state.variables.end() ? element : join(found->second, element);
                result.aligned = false;
                result.cell = false;
                result.number = false;
            }
            result.exact = false;
            result.least = 0;
            result.known = false;
            state.variables[name] = result;
        }
        //=============================================================================
        // x(...) = element, or x(...) = [] when deleting.
        Value
        storePart(const Value& previous, const Value& element, bool deletion)
        {
            if (previous.kind == Value::UNKNOWN) {
                return previous;
            }
            if (previous.number && previous.cell) {
                // an empty array takes the type of what goes in
                return deletion ? previous : element;
            }
            if (previous.cell) {
                if (deletion || element.kind == Value::SAFE) {
                    return previous;
                }
                Value result = join(previous, elementOf(element));
                result.aligned = false;
                result.cell = true;
                return result;
            }
            if (previous.number && previous.kind == Value::SAFE) {
                // characters stored in a numeric array become numbers
                return numberValue();
            }
            // pieces of a text can make any name
            return unknownValue();
        }
        //=============================================================================
        void
        command(AbstractSyntaxTreePtr node)
        {
            auto* name = node->down;
            if (name == nullptr) {
                return;
            }
            if (unfollowed(name->text)) {
                throw Unsupported {};
            }
            std::vector<Value> words;
            for (auto* word = name->right; word != nullptr; word = word->right) {
                words.push_back(textValue(word->text));
            }
            if (name->text == "set") {
                RelayVerdict verdict;
                for (size_t i = 1; i < words.size(); ++i) {
                    verdict.unknown = verdict.unknown || words[i].kind != Value::SAFE;
                }
                record(name, verdict);
                return;
            }
            const auto local = locals.find(name->text);
            if (local != locals.end()) {
                invoke(*local->second,
                    bind(*local->second, words, std::vector<bool>(words.size(), false)), 1);
            } else if (name->text == entry.getName()) {
                throw Unsupported {};
            }
        }
        //=============================================================================
        void
        record(const AbstractSyntaxTree* node, const RelayVerdict& verdict)
        {
            auto& merged = verdicts[node];
            merged.unknown = merged.unknown || verdict.unknown;
            for (size_t i = 0; i < merged.from.size(); ++i) {
                merged.from[i] = std::min(merged.from[i], verdict.from[i]);
            }
        }
        //=============================================================================
        Truth
        test(AbstractSyntaxTreePtr node, const State& state)
        {
            step();
            if (isOperation(node, OP_SAND) || isOperation(node, OP_AND)) {
                const Truth left = test(node->down, state);
                if (left == Truth::NO && isOperation(node, OP_SAND)) {
                    return Truth::NO;
                }
                const Truth right
                    = test(node->down == nullptr ? nullptr : node->down->right, state);
                if (left == Truth::NO || right == Truth::NO) {
                    return Truth::NO;
                }
                return left == Truth::YES && right == Truth::YES ? Truth::YES : Truth::MAYBE;
            }
            if (isOperation(node, OP_SOR) || isOperation(node, OP_OR)) {
                const Truth left = test(node->down, state);
                if (left == Truth::YES && isOperation(node, OP_SOR)) {
                    return Truth::YES;
                }
                const Truth right
                    = test(node->down == nullptr ? nullptr : node->down->right, state);
                if (left == Truth::YES || right == Truth::YES) {
                    return Truth::YES;
                }
                return left == Truth::NO && right == Truth::NO ? Truth::NO : Truth::MAYBE;
            }
            if (isOperation(node, OP_NOT)) {
                return negate(test(node->down, state));
            }
            expression(node, state);
            // a type test of the first argument of the main function
            auto* call = unwrap(node);
            if (first == ANY_FIRST_ARGUMENT || call == nullptr || call->type != id_node
                || state.variables.count(call->text) != 0 || locals.count(call->text) != 0
                || !isOperation(call->down, OP_PARENS) || call->down->right != nullptr
                || call->down->down == nullptr) {
                return Truth::MAYBE;
            }
            const Value tested = expression(call->down->down, state);
            if (tested.kind != Value::INPUT || !tested.exact || tested.aligned || tested.low != 1) {
                return Truth::MAYBE;
            }
            const Truth truth = firstArgumentTest(first, call->text);
            if (truth != Truth::MAYBE) {
                assumed.insert(call->text);
            }
            return truth;
        }
        //=============================================================================
        Value
        expression(AbstractSyntaxTreePtr node, const State& state)
        {
            return results(node, state, 1).front();
        }
        //=============================================================================
        std::vector<Value>
        results(AbstractSyntaxTreePtr node, const State& state, size_t outputs)
        {
            step();
            if (node == nullptr) {
                return { safeValue() };
            }
            if (isText(node)) {
                return { textValue(node->text) };
            }
            if (isNumber(node)) {
                return { numberText(node->text) };
            }
            if (node->type == reserved_node) {
                // 'end' in an index
                return { numberValue() };
            }
            if (node->type == id_node) {
                return reference(node, state, outputs);
            }
            if (node->type != non_terminal) {
                return { unknownValue() };
            }
            switch (node->opNum) {
            case OP_RHS:
                return reference(node->down, state, outputs);
            case OP_FUNCTION_HANDLE_NAMED:
            case OP_FUNCTION_HANDLE_ANONYMOUS:
                // its body runs later, with unknown arguments (see indirectNames)
                return { safeValue() };
            case OP_EMPTY:
                return { emptyValue() };
            case OP_ALL:
                return { numberValue() };
            case OP_EMPTY_CELL:
                return { safeCell() };
            case OP_COLON: {
                const Value start = expression(node->down, state);
                if (node->down != nullptr) {
                    expression(node->down->right, state);
                }
                // with a step, the range may go down from its start
                const bool stepped = isOperation(node->down, OP_COLON);
                return { numberValue(start.number && !stepped ? start.least : 0) };
            }
            case OP_PLUS: {
                const Value left = expression(node->down, state);
                const Value right
                    = expression(node->down == nullptr ? nullptr : node->down->right, state);
                if (left.number && right.number && !left.cell && !right.cell) {
                    const bool both = left.least > 0 && right.least > 0;
                    return { numberValue(
                        both ? left.least + right.least : 0, both && left.known && right.known) };
                }
                // texts add up too
                return { unknownValue() };
            }
            case OP_SUBTRACT:
            case OP_TIMES:
            case OP_RDIV:
            case OP_LDIV:
            case OP_DOT_TIMES:
            case OP_DOT_RDIV:
            case OP_DOT_LDIV:
            case OP_MPOWER:
            case OP_POWER:
            case OP_UMINUS:
            case OP_UPLUS:
            case OP_LT:
            case OP_LEQ:
            case OP_GT:
            case OP_GEQ:
            case OP_EQ:
            case OP_NEQ:
            case OP_AND:
            case OP_OR:
            case OP_SAND:
            case OP_SOR:
            case OP_NOT:
                for (auto* operand = node->down; operand != nullptr; operand = operand->right) {
                    expression(operand, state);
                }
                return { numberValue() };
            case OP_TRANSPOSE:
            case OP_DOT_TRANSPOSE: {
                Value value = expression(node->down, state);
                value.exact = false;
                value.least = 0;
                value.known = false;
                return { value };
            }
            case OP_BRACKETS:
                return { concatenation(node, state) };
            case OP_BRACES:
                return { cellLiteral(node, state) };
            case OP_POSTFIX: {
                const Value base = expression(node->down, state);
                return { apply(base, node->down == nullptr ? nullptr : node->down->right, state) };
            }
            default:
                for (auto* child = node->down; child != nullptr; child = child->right) {
                    expression(child, state);
                }
                return std::vector<Value>(std::max<size_t>(outputs, 1), unknownValue());
            }
        }
        //=============================================================================
        std::vector<AbstractSyntaxTreePtr>
        rowElements(AbstractSyntaxTreePtr node, size_t& rows) const
        {
            std::vector<AbstractSyntaxTreePtr> elements;
            rows = 0;
            for (auto* row = node->down; row != nullptr; row = row->right) {
                ++rows;
                for (auto* element = row->down; element != nullptr; element = element->right) {
                    elements.push_back(element);
                }
            }
            return elements;
        }
        //=============================================================================
        Value
        concatenation(AbstractSyntaxTreePtr node, const State& state)
        {
            size_t rows = 0;
            const auto elements = rowElements(node, rows);
            bool numbers = true;
            bool safe = true;
            bool cells = true;
            bool listed = false;
            Value only = emptyValue();
            for (auto* element : elements) {
                const Value value = expression(element, state);
                listed = listed || isList(element, state);
                numbers = numbers && value.number && !value.cell;
                safe = safe && value.kind == Value::SAFE;
                cells = cells && value.cell && !value.number;
                only = value;
            }
            if (elements.empty()) {
                return emptyValue();
            }
            if (numbers) {
                return elements.size() == 1 && !listed ? only : numberValue();
            }
            if (elements.size() == 1 && !listed) {
                return only;
            }
            if (safe && cells) {
                return safeCell();
            }
            // Characters join into one text: only its end tells what it names.
            // Strings or cells keep the pieces apart, each safe.
            if (safe && rows == 1 && endsAwayFromCallback(unwrap(elements.back()))) {
                return safeValue();
            }
            return unknownValue();
        }
        //=============================================================================
        Value
        cellLiteral(AbstractSyntaxTreePtr node, const State& state)
        {
            size_t rows = 0;
            const auto elements = rowElements(node, rows);
            if (elements.size() == 1 && isList(elements.front(), state)) {
                // {list} keeps the order of the list
                Value value = expression(elements.front(), state);
                if (value.kind == Value::SAFE) {
                    return safeCell();
                }
                value.exact = false;
                value.cell = true;
                value.number = false;
                return value;
            }
            Value result = safeCell();
            for (auto* element : elements) {
                const Value value = expression(element, state);
                result = join(result, value.kind == Value::SAFE ? safeCell() : elementOf(value));
            }
            result.cell = true;
            result.aligned = false;
            result.exact = false;
            result.number = false;
            return result;
        }
        //=============================================================================
        // An argument expanding into a comma-separated list of any length.
        bool
        isList(AbstractSyntaxTreePtr node, const State& state) const
        {
            node = unwrap(node);
            AbstractSyntaxTreePtr postfix = nullptr;
            if (node != nullptr && node->type == id_node) {
                postfix = node->down;
                if (state.variables.count(node->text) == 0) {
                    // a function: its dotted name, then its arguments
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
                        && isNumber(postfix->down))) {
                    return true;
                }
            }
            return false;
        }
        //=============================================================================
        std::vector<Value>
        reference(AbstractSyntaxTreePtr id, const State& state, size_t outputs)
        {
            if (id == nullptr || id->type != id_node) {
                return { unknownValue() };
            }
            auto* postfix = id->down;
            const auto found = state.variables.find(id->text);
            if (found != state.variables.end()) {
                return { apply(found->second, postfix, state) };
            }
            std::string name = id->text;
            while (isOperation(postfix, OP_DOT) && postfix->down != nullptr
                && postfix->down->type == id_node) {
                name += "." + postfix->down->text;
                postfix = postfix->right;
            }
            AbstractSyntaxTreePtr arguments = nullptr;
            if (isOperation(postfix, OP_PARENS)) {
                arguments = postfix->down;
                postfix = postfix->right;
            }
            auto values = call(id, name, arguments, state, postfix == nullptr ? outputs : 1);
            if (postfix != nullptr) {
                return { apply(values.front(), postfix, state) };
            }
            return values;
        }
        //=============================================================================
        std::vector<Value>
        call(const AbstractSyntaxTree* id, const std::string& name, AbstractSyntaxTreePtr arguments,
            const State& state, size_t outputs)
        {
            if (unfollowed(name) || name == entry.getName()) {
                throw Unsupported {};
            }
            std::vector<AbstractSyntaxTreePtr> nodes;
            std::vector<Value> values;
            std::vector<bool> lists;
            for (auto* argument = arguments; argument != nullptr; argument = argument->right) {
                nodes.push_back(argument);
                values.push_back(expression(argument, state));
                lists.push_back(isList(argument, state));
            }
            const bool listed = std::find(lists.begin(), lists.end(), true) != lists.end();
            const size_t count = std::max<size_t>(outputs, 1);
            if (name == "set") {
                setCall(id, values, lists);
                return std::vector<Value>(count, unknownValue());
            }
            const auto local = locals.find(name);
            if (local != locals.end()) {
                return invoke(*local->second, bind(*local->second, values, lists), count);
            }
            if (identityFunction(name) && values.size() == 1 && !listed) {
                assumed.insert(name);
                return std::vector<Value>(count, values.front());
            }
            if (numberFunction(name)) {
                assumed.insert(name);
                return std::vector<Value>(count, numberValue());
            }
            if (name == "cell") {
                assumed.insert(name);
                return std::vector<Value>(count, safeCell());
            }
            if (name == "deal" && !listed && (values.size() == 1 || values.size() == count)) {
                assumed.insert(name);
                std::vector<Value> dealt;
                for (size_t i = 0; i < count; ++i) {
                    dealt.push_back(values.size() == 1 ? values.front() : values[i]);
                }
                return dealt;
            }
            return std::vector<Value>(count, unknownValue());
        }
        //=============================================================================
        // Property names of a set call: every other argument after the target,
        // and every one from a list on.
        void
        setCall(const AbstractSyntaxTree* id, const std::vector<Value>& values,
            const std::vector<bool>& lists)
        {
            RelayVerdict verdict;
            bool listed = false;
            for (size_t i = 0; i < values.size(); ++i) {
                listed = listed || lists[i];
                if (!listed && i % 2 == 0) {
                    continue;
                }
                if (values[i].kind == Value::UNKNOWN) {
                    verdict.unknown = true;
                } else if (values[i].kind == Value::INPUT) {
                    verdict.from[first] = std::min(verdict.from[first], values[i].low);
                }
            }
            record(id, verdict);
        }
        //=============================================================================
        // Indexing and field access, in order.
        Value
        apply(Value value, AbstractSyntaxTreePtr postfix, const State& state)
        {
            for (; postfix != nullptr; postfix = postfix->right) {
                step();
                if (isOperation(postfix, OP_DOT)) {
                    value = elementOf(value);
                } else if (isOperation(postfix, OP_DOTDYN)) {
                    expression(postfix->down, state);
                    value = elementOf(value);
                } else if (isOperation(postfix, OP_PARENS) || isOperation(postfix, OP_BRACES)) {
                    value = index(value, postfix, state);
                } else {
                    throw Unsupported {};
                }
            }
            return value;
        }
        //=============================================================================
        Value
        index(const Value& value, AbstractSyntaxTreePtr postfix, const State& state)
        {
            const bool braces = isOperation(postfix, OP_BRACES);
            std::vector<AbstractSyntaxTreePtr> arguments;
            std::vector<Value> values;
            for (auto* argument = postfix->down; argument != nullptr; argument = argument->right) {
                arguments.push_back(argument);
                values.push_back(expression(argument, state));
            }
            if (value.kind == Value::UNKNOWN) {
                return value;
            }
            if (value.kind == Value::SAFE) {
                if (braces) {
                    return safeValue();
                }
                if (value.number || value.cell) {
                    Value result = safeValue();
                    result.number = value.number;
                    result.cell = value.cell;
                    return result;
                }
                // a piece of a text
                return unknownValue();
            }
            if (!value.aligned || arguments.size() != 1) {
                if (braces) {
                    return inputValue(value.low, false, false);
                }
                return value.cell ? inputValue(value.low, false, false, true) : unknownValue();
            }
            // one index into a cell of arguments
            auto* only = arguments.front();
            if (isOperation(only, OP_ALL)) {
                return inputValue(value.low, value.exact, true);
            }
            const Value& at = values.front();
            const int start = at.number && at.least > 0 ? at.least : 1;
            const int low = value.low + start - 1;
            if (isOperation(only, OP_COLON) && !isOperation(only->down, OP_COLON)) {
                // a range to the end from a known start keeps the positions
                const Value from = expression(only->down, state);
                const bool toEnd = only->down != nullptr && only->down->right != nullptr
                    && only->down->right->type == reserved_node;
                return inputValue(low, value.exact && from.known && toEnd, true);
            }
            if (at.known) {
                // a single element, or a cell holding it
                return braces ? inputValue(low, value.exact, false) : inputValue(low, false, true);
            }
            return braces ? inputValue(low, false, false) : inputValue(low, false, false, true);
        }
    };
    //=============================================================================
} // namespace
//=============================================================================
RelayAnalysis
analyzeRelays(MacroFunctionDef& entry)
{
    RelayAnalysis analysis;
    try {
        std::set<std::string> handles;
        std::set<std::string> texts;
        indirectNames(entry, handles, texts);
        // A handle to the main function calls it unseen by the link plan. A
        // text naming it calls the global function, as any other caller does.
        if (handles.count(entry.getName()) != 0) {
            return {};
        }
        std::set<std::string> escaped = handles;
        escaped.insert(texts.begin(), texts.end());
        for (const auto first :
            { ANY_FIRST_ARGUMENT, TEXT_FIRST_ARGUMENT, GRAPHICS_FIRST_ARGUMENT }) {
            Interpreter interpreter(entry, first, analysis);
            interpreter.run(escaped);
        }
    } catch (const Unsupported&) {
        return {};
    }
    return analysis;
}
//=============================================================================
} // namespace Nelson::Application
//=============================================================================
