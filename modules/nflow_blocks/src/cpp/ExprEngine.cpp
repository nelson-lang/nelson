//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Expression engine of the block parameters: a strict parser (any character
// outside the language is an error that gives its position) building a syntax
// tree, an evaluator over real arrays, and a C / Rust emitter for the scalar
// subset. See ExprEngine.hpp for the language.
//=============================================================================
#define _CRT_SECURE_NO_WARNINGS
#define _USE_MATH_DEFINES
#include "ExprEngine.hpp"
#include <algorithm>
#include <cctype>
#include <cmath>
#include <cstdlib>
#include <limits>
#include <memory>
#include <nlohmann/json.hpp>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>
//=============================================================================
#ifndef M_PI
#define M_PI 3.14159265358979323846
#endif
#ifndef M_E
#define M_E 2.71828182845904523536
#endif
//=============================================================================
using json = nlohmann::json;
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    using VarMap = std::unordered_map<std::string, double>;
    //=============================================================================
    // Arrays
    //=============================================================================
    static ExprArray
    makeScalar(double v)
    {
        ExprArray a;
        a.rows = 1;
        a.cols = 1;
        a.data.assign(1, v);
        return a;
    }
    //=============================================================================
    static ExprArray
    makeArray(std::size_t rows, std::size_t cols)
    {
        ExprArray a;
        a.rows = rows;
        a.cols = cols;
        a.data.assign(rows * cols, 0.0);
        return a;
    }
    //=============================================================================
    static bool
    isScalarArray(const ExprArray& a)
    {
        return a.rows == 1 && a.cols == 1;
    }
    //=============================================================================
    static std::size_t
    numelOf(const ExprArray& a)
    {
        return a.rows * a.cols;
    }
    //=============================================================================
    static std::string
    sizeText(const ExprArray& a)
    {
        return std::to_string(a.rows) + "x" + std::to_string(a.cols);
    }
    //=============================================================================
    static std::string
    formatNumber(double v)
    {
        if (std::isfinite(v) && v == std::floor(v) && std::fabs(v) < 1e15) {
            return std::to_string(static_cast<long long>(v));
        }
        char buf[64];
        std::snprintf(buf, sizeof(buf), "%.17g", v);
        return buf;
    }
    //=============================================================================
    [[noreturn]] static void
    fail(const std::string& expr, std::size_t pos, const std::string& message)
    {
        throw std::runtime_error(
            message + " at position " + std::to_string(pos + 1) + " in '" + expr + "'");
    }
    //=============================================================================
    // Lexer
    //=============================================================================
    enum class Tk
    {
        Number,
        Ident,
        Op,
        LParen,
        RParen,
        LBracket,
        RBracket,
        Comma,
        Semi,
        End
    };
    //=============================================================================
    struct Token
    {
        Tk type;
        std::string text;
        double num = 0.0;
        std::size_t pos = 0;
    };
    //=============================================================================
    static bool
    endsOperand(const std::vector<Token>& toks)
    {
        if (toks.empty()) {
            return false;
        }
        const Token& t = toks.back();
        return t.type == Tk::Number || t.type == Tk::Ident || t.type == Tk::RParen
            || t.type == Tk::RBracket || (t.type == Tk::Op && (t.text == "'" || t.text == ".'"));
    }
    //=============================================================================
    static bool
    isBlank(char c)
    {
        return c == ' ' || c == '\t' || c == '\r';
    }
    //=============================================================================
    static bool
    isDigit(char c)
    {
        return std::isdigit(static_cast<unsigned char>(c)) != 0;
    }
    //=============================================================================
    static bool
    isIdentStart(char c)
    {
        return std::isalpha(static_cast<unsigned char>(c)) != 0 || c == '_';
    }
    //=============================================================================
    static bool
    isIdentChar(char c)
    {
        return std::isalnum(static_cast<unsigned char>(c)) != 0 || c == '_';
    }
    //=============================================================================
    static std::vector<Token>
    lex(const std::string& s)
    {
        std::vector<Token> toks;
        std::vector<char> nest; // '(' or '['
        const std::size_t n = s.size();
        std::size_t i = 0;
        auto inBracket = [&]() { return !nest.empty() && nest.back() == '['; };
        while (true) {
            // Blanks, '...' continuations and '%' comments.
            bool space = false;
            for (;;) {
                if (i < n && isBlank(s[i])) {
                    ++i;
                    space = true;
                    continue;
                }
                if (i + 3 <= n && s.compare(i, 3, "...") == 0) {
                    i += 3;
                    while (i < n && s[i] != '\n') {
                        ++i;
                    }
                    if (i < n) {
                        ++i;
                    }
                    space = true;
                    continue;
                }
                if (i < n && s[i] == '%') {
                    while (i < n && s[i] != '\n') {
                        ++i;
                    }
                    continue;
                }
                break;
            }
            if (i >= n) {
                break;
            }
            const char c = s[i];
            if (c == '\n') {
                if (inBracket()) {
                    // A new line inside [ ] starts a new row.
                    if (!toks.empty() && toks.back().type != Tk::Semi
                        && toks.back().type != Tk::LBracket) {
                        toks.push_back({ Tk::Semi, ";", 0.0, i });
                    }
                    ++i;
                    continue;
                }
                std::size_t j = i;
                while (j < n && (s[j] == '\n' || isBlank(s[j]))) {
                    ++j;
                }
                if (j >= n) {
                    i = j;
                    break;
                }
                fail(s, i, "unexpected new line (an expression is a single statement)");
            }
            // Inside [ ], a blank separates two elements: [1 2], [a -b], [x' y].
            if (space && inBracket() && endsOperand(toks)) {
                const bool next = i + 1 < n;
                const bool startsOperand = isDigit(c) || (c == '.' && next && isDigit(s[i + 1]))
                    || isIdentStart(c) || c == '(' || c == '['
                    || (c == '~' && !(next && s[i + 1] == '='));
                const bool signedOperand
                    = (c == '+' || c == '-') && next && !isBlank(s[i + 1]) && s[i + 1] != '\n';
                if (c == '\'') {
                    fail(s, i, "strings are not supported in expressions");
                }
                if (startsOperand || signedOperand) {
                    toks.push_back({ Tk::Comma, ",", 0.0, i });
                }
            }
            if (isDigit(c) || (c == '.' && i + 1 < n && isDigit(s[i + 1]))) {
                const std::size_t start = i;
                while (i < n && isDigit(s[i])) {
                    ++i;
                }
                // '1.*2' is 1 .* 2: a dot followed by an operator is not part
                // of the number.
                if (i < n && s[i] == '.'
                    && !(i + 1 < n
                        && (s[i + 1] == '*' || s[i + 1] == '/' || s[i + 1] == '\\'
                            || s[i + 1] == '^' || s[i + 1] == '\''))) {
                    ++i;
                    while (i < n && isDigit(s[i])) {
                        ++i;
                    }
                }
                if (i < n && (s[i] == 'e' || s[i] == 'E')) {
                    std::size_t j = i + 1;
                    if (j < n && (s[j] == '+' || s[j] == '-')) {
                        ++j;
                    }
                    if (j >= n || !isDigit(s[j])) {
                        fail(s, start, "malformed number '" + s.substr(start, j - start) + "'");
                    }
                    while (j < n && isDigit(s[j])) {
                        ++j;
                    }
                    i = j;
                }
                if (i < n && isIdentChar(s[i])) {
                    fail(s, i, std::string("unexpected character '") + s[i] + "' after a number");
                }
                Token tok { Tk::Number, s.substr(start, i - start), 0.0, start };
                tok.num = std::strtod(tok.text.c_str(), nullptr);
                toks.push_back(tok);
                continue;
            }
            if (isIdentStart(c)) {
                const std::size_t start = i;
                while (i < n && isIdentChar(s[i])) {
                    ++i;
                }
                toks.push_back({ Tk::Ident, s.substr(start, i - start), 0.0, start });
                continue;
            }
            static const char* twoChar[]
                = { "==", "~=", "<=", ">=", "&&", "||", ".*", "./", ".\\", ".^", ".'" };
            bool matched = false;
            for (const char* op : twoChar) {
                if (i + 2 <= n && s.compare(i, 2, op) == 0) {
                    if (std::string(op) == ".'" && !(endsOperand(toks) && !space)) {
                        fail(s, i, "unexpected '.'");
                    }
                    toks.push_back({ Tk::Op, op, 0.0, i });
                    i += 2;
                    matched = true;
                    break;
                }
            }
            if (matched) {
                continue;
            }
            switch (c) {
            case '+':
            case '-':
            case '*':
            case '/':
            case '\\':
            case '^':
            case '<':
            case '>':
            case '&':
            case '|':
            case '~':
            case ':':
                toks.push_back({ Tk::Op, std::string(1, c), 0.0, i });
                ++i;
                continue;
            case '\'':
                if (endsOperand(toks) && !space) {
                    toks.push_back({ Tk::Op, "'", 0.0, i });
                    ++i;
                    continue;
                }
                fail(s, i, "strings are not supported in expressions");
            case '"':
                fail(s, i, "strings are not supported in expressions");
            case '(':
                nest.push_back('(');
                toks.push_back({ Tk::LParen, "(", 0.0, i });
                ++i;
                continue;
            case ')':
                if (nest.empty() || nest.back() != '(') {
                    fail(s, i, "unbalanced ')'");
                }
                nest.pop_back();
                toks.push_back({ Tk::RParen, ")", 0.0, i });
                ++i;
                continue;
            case '[':
                nest.push_back('[');
                toks.push_back({ Tk::LBracket, "[", 0.0, i });
                ++i;
                continue;
            case ']':
                if (nest.empty() || nest.back() != '[') {
                    fail(s, i, "unbalanced ']'");
                }
                nest.pop_back();
                toks.push_back({ Tk::RBracket, "]", 0.0, i });
                ++i;
                continue;
            case ',':
                toks.push_back({ Tk::Comma, ",", 0.0, i });
                ++i;
                continue;
            case ';':
                if (!inBracket()) {
                    fail(s, i, "';' is only allowed inside [ ]");
                }
                toks.push_back({ Tk::Semi, ";", 0.0, i });
                ++i;
                continue;
            case '=':
                fail(s, i, "'=' is not an operator of expressions (use == to compare)");
            case '!':
                fail(s, i, "unexpected character '!' (use ~ for not and ~= for not equal)");
            default:
                fail(s, i, std::string("unexpected character '") + c + "'");
            }
        }
        if (!nest.empty()) {
            fail(s, n, nest.back() == '(' ? "missing ')'" : "missing ']'");
        }
        toks.push_back({ Tk::End, "", 0.0, n });
        return toks;
    }
    //=============================================================================
    // Syntax tree
    //=============================================================================
    enum class Nk
    {
        Num,
        Var,
        Call,
        Matrix,
        Unary,
        Binary,
        Transpose,
        Range,
        Colon,
        EndKw
    };
    //=============================================================================
    struct Node
    {
        Nk kind = Nk::Num;
        double num = 0.0;
        std::string text; // number text, name or operator
        std::size_t pos = 0;
        std::vector<std::unique_ptr<Node>> args;
        std::vector<std::vector<std::unique_ptr<Node>>> rows;
    };
    using NodeP = std::unique_ptr<Node>;
    //=============================================================================
    static NodeP
    makeNode(Nk kind, const std::string& text, std::size_t pos)
    {
        auto node = std::make_unique<Node>();
        node->kind = kind;
        node->text = text;
        node->pos = pos;
        return node;
    }
    //=============================================================================
    class Parser
    {
    public:
        Parser(const std::string& expr, std::vector<Token> toks)
            : m_expr(expr), m_toks(std::move(toks))
        {
        }
        //=========================================================================
        NodeP
        parse()
        {
            if (peek().type == Tk::End) {
                fail(m_expr, 0, "empty expression");
            }
            NodeP node = parseOrOr();
            if (peek().type != Tk::End) {
                unexpected();
            }
            return node;
        }
        //=========================================================================
    private:
        const std::string& m_expr;
        std::vector<Token> m_toks;
        std::size_t m_k = 0;
        int m_indexDepth = 0;
        //=========================================================================
        const Token&
        peek() const
        {
            return m_toks[m_k];
        }
        //=========================================================================
        bool
        isOp(const char* op) const
        {
            return m_toks[m_k].type == Tk::Op && m_toks[m_k].text == op;
        }
        //=========================================================================
        Token
        take()
        {
            return m_toks[m_k++];
        }
        //=========================================================================
        [[noreturn]] void
        unexpected() const
        {
            const Token& t = peek();
            if (t.type == Tk::End) {
                fail(m_expr, t.pos, "unexpected end of expression");
            }
            fail(m_expr, t.pos, "unexpected '" + t.text + "'");
        }
        //=========================================================================
        static NodeP
        binary(const Token& op, NodeP a, NodeP b)
        {
            NodeP node = makeNode(Nk::Binary, op.text, op.pos);
            node->args.push_back(std::move(a));
            node->args.push_back(std::move(b));
            return node;
        }
        //=========================================================================
        template <typename Next>
        NodeP
        leftAssoc(Next next, std::initializer_list<const char*> ops)
        {
            NodeP a = (this->*next)();
            for (;;) {
                bool found = false;
                for (const char* op : ops) {
                    if (isOp(op)) {
                        Token t = take();
                        a = binary(t, std::move(a), (this->*next)());
                        found = true;
                        break;
                    }
                }
                if (!found) {
                    return a;
                }
            }
        }
        //=========================================================================
        NodeP
        parseOrOr()
        {
            return leftAssoc(&Parser::parseAndAnd, { "||" });
        }
        NodeP
        parseAndAnd()
        {
            return leftAssoc(&Parser::parseOr, { "&&" });
        }
        NodeP
        parseOr()
        {
            return leftAssoc(&Parser::parseAnd, { "|" });
        }
        NodeP
        parseAnd()
        {
            return leftAssoc(&Parser::parseCompare, { "&" });
        }
        NodeP
        parseCompare()
        {
            return leftAssoc(&Parser::parseRange, { "==", "~=", "<=", ">=", "<", ">" });
        }
        //=========================================================================
        NodeP
        parseRange()
        {
            NodeP a = parseAdd();
            if (!isOp(":")) {
                return a;
            }
            Token t = take();
            NodeP range = makeNode(Nk::Range, ":", t.pos);
            range->args.push_back(std::move(a));
            range->args.push_back(parseAdd());
            if (isOp(":")) {
                take();
                range->args.push_back(parseAdd());
            }
            return range;
        }
        //=========================================================================
        NodeP
        parseAdd()
        {
            return leftAssoc(&Parser::parseMul, { "+", "-" });
        }
        NodeP
        parseMul()
        {
            return leftAssoc(&Parser::parseUnary, { ".*", "./", ".\\", "*", "/", "\\" });
        }
        //=========================================================================
        NodeP
        parseUnary()
        {
            if (isOp("-") || isOp("+") || isOp("~")) {
                Token t = take();
                NodeP node = makeNode(Nk::Unary, t.text, t.pos);
                node->args.push_back(parseUnary());
                return node;
            }
            return parsePower();
        }
        //=========================================================================
        // Power and transpose share one level, from left to right: 2^3^2 is
        // (2^3)^2 and -2^2 is -(2^2), as in the standard language.
        NodeP
        parsePower()
        {
            NodeP a = parsePrimary();
            for (;;) {
                if (isOp("'") || isOp(".'")) {
                    Token t = take();
                    NodeP node = makeNode(Nk::Transpose, t.text, t.pos);
                    node->args.push_back(std::move(a));
                    a = std::move(node);
                    continue;
                }
                if (isOp("^") || isOp(".^")) {
                    Token t = take();
                    a = binary(t, std::move(a), parsePowerOperand());
                    continue;
                }
                return a;
            }
        }
        //=========================================================================
        NodeP
        parsePowerOperand()
        {
            if (isOp("-") || isOp("+") || isOp("~")) {
                Token t = take();
                NodeP node = makeNode(Nk::Unary, t.text, t.pos);
                node->args.push_back(parsePowerOperand());
                return node;
            }
            return parsePrimary();
        }
        //=========================================================================
        NodeP
        parseArgument()
        {
            if (isOp(":")
                && (m_toks[m_k + 1].type == Tk::Comma || m_toks[m_k + 1].type == Tk::RParen)) {
                Token t = take();
                return makeNode(Nk::Colon, ":", t.pos);
            }
            return parseOrOr();
        }
        //=========================================================================
        NodeP
        parsePrimary()
        {
            const Token& t = peek();
            if (t.type == Tk::Number) {
                Token num = take();
                NodeP node = makeNode(Nk::Num, num.text, num.pos);
                node->num = num.num;
                return node;
            }
            if (t.type == Tk::Ident) {
                Token name = take();
                if (peek().type == Tk::LParen) {
                    take();
                    NodeP call = makeNode(Nk::Call, name.text, name.pos);
                    ++m_indexDepth;
                    if (peek().type != Tk::RParen) {
                        for (;;) {
                            call->args.push_back(parseArgument());
                            if (peek().type == Tk::Comma) {
                                take();
                                continue;
                            }
                            break;
                        }
                    }
                    --m_indexDepth;
                    if (peek().type != Tk::RParen) {
                        unexpected();
                    }
                    take();
                    return call;
                }
                if (name.text == "end") {
                    if (m_indexDepth == 0) {
                        fail(m_expr, name.pos, "'end' is only allowed inside an index");
                    }
                    return makeNode(Nk::EndKw, name.text, name.pos);
                }
                return makeNode(Nk::Var, name.text, name.pos);
            }
            if (t.type == Tk::LParen) {
                take();
                NodeP inner = parseOrOr();
                if (peek().type != Tk::RParen) {
                    unexpected();
                }
                take();
                return inner;
            }
            if (t.type == Tk::LBracket) {
                Token open = take();
                NodeP matrix = makeNode(Nk::Matrix, "[", open.pos);
                std::vector<NodeP> row;
                for (;;) {
                    if (peek().type == Tk::RBracket) {
                        take();
                        break;
                    }
                    if (peek().type == Tk::Semi) {
                        take();
                        if (!row.empty()) {
                            matrix->rows.push_back(std::move(row));
                            row.clear();
                        }
                        continue;
                    }
                    if (peek().type == Tk::Comma) {
                        if (row.empty()) {
                            unexpected();
                        }
                        take();
                        if (peek().type == Tk::Comma) {
                            unexpected();
                        }
                        continue;
                    }
                    if (!row.empty() && m_toks[m_k - 1].type != Tk::Comma) {
                        unexpected();
                    }
                    row.push_back(parseOrOr());
                }
                if (!row.empty()) {
                    matrix->rows.push_back(std::move(row));
                }
                return matrix;
            }
            unexpected();
        }
    };
    //=============================================================================
    static NodeP
    parseExpression(const std::string& expr)
    {
        Parser parser(expr, lex(expr));
        return parser.parse();
    }
    //=============================================================================
    // Functions
    //=============================================================================
    static double
    sincOf(double x)
    {
        if (x == 0.0) {
            return 1.0;
        }
        const double px = M_PI * x;
        return std::sin(px) / px;
    }
    //=============================================================================
    static double
    signOf(double v)
    {
        return v > 0 ? 1.0 : v < 0 ? -1.0 : (std::isnan(v) ? v : 0.0);
    }
    //=============================================================================
    static double
    modOf(double a, double b)
    {
        if (b == 0.0) {
            return a;
        }
        double r = std::fmod(a, b);
        if (r != 0.0 && ((r < 0.0) != (b < 0.0))) {
            r += b;
        }
        return r;
    }
    //=============================================================================
    using Unary = double (*)(double);
    using Binary2 = double (*)(double, double);
    //=============================================================================
    static const std::unordered_map<std::string, Unary>&
    unaryFunctions()
    {
        static const std::unordered_map<std::string, Unary> table {
            { "abs", [](double x) { return std::fabs(x); } },
            { "fabs", [](double x) { return std::fabs(x); } },
            { "ceil", [](double x) { return std::ceil(x); } },
            { "floor", [](double x) { return std::floor(x); } },
            { "round", [](double x) { return std::round(x); } },
            { "fix", [](double x) { return std::trunc(x); } },
            { "sign", signOf },
            { "sqrt", [](double x) { return std::sqrt(x); } },
            { "exp", [](double x) { return std::exp(x); } },
            { "log", [](double x) { return std::log(x); } },
            { "log10", [](double x) { return std::log10(x); } },
            { "log2", [](double x) { return std::log2(x); } },
            { "acos", [](double x) { return std::acos(x); } },
            { "asin", [](double x) { return std::asin(x); } },
            { "atan", [](double x) { return std::atan(x); } },
            { "cos", [](double x) { return std::cos(x); } },
            { "cosh", [](double x) { return std::cosh(x); } },
            { "sin", [](double x) { return std::sin(x); } },
            { "sinh", [](double x) { return std::sinh(x); } },
            { "tan", [](double x) { return std::tan(x); } },
            { "tanh", [](double x) { return std::tanh(x); } },
            { "sinc", sincOf },
        };
        return table;
    }
    //=============================================================================
    static const std::unordered_map<std::string, Binary2>&
    binaryFunctions()
    {
        static const std::unordered_map<std::string, Binary2> table {
            { "pow", [](double a, double b) { return std::pow(a, b); } },
            { "atan2", [](double a, double b) { return std::atan2(a, b); } },
            { "min", [](double a, double b) { return std::fmin(a, b); } },
            { "fmin", [](double a, double b) { return std::fmin(a, b); } },
            { "max", [](double a, double b) { return std::fmax(a, b); } },
            { "fmax", [](double a, double b) { return std::fmax(a, b); } },
            { "mod", modOf },
            { "rem", [](double a, double b) { return std::fmod(a, b); } },
            { "hypot", [](double a, double b) { return std::hypot(a, b); } },
        };
        return table;
    }
    //=============================================================================
    static bool
    isFunctionName(const std::string& name)
    {
        return unaryFunctions().count(name) > 0 || binaryFunctions().count(name) > 0
            || name == "clamp";
    }
    //=============================================================================
    static bool
    builtinConstant(const std::string& name, double& out)
    {
        if (name == "pi" || name == "PI") {
            out = M_PI;
        } else if (name == "e" || name == "E") {
            out = M_E;
        } else if (name == "inf" || name == "Inf") {
            out = std::numeric_limits<double>::infinity();
        } else if (name == "nan" || name == "NaN") {
            out = std::numeric_limits<double>::quiet_NaN();
        } else if (name == "eps") {
            out = std::numeric_limits<double>::epsilon();
        } else if (name == "true") {
            out = 1.0;
        } else if (name == "false") {
            out = 0.0;
        } else {
            return false;
        }
        return true;
    }
    //=============================================================================
    // Evaluator
    //=============================================================================
    class Evaluator
    {
    public:
        Evaluator(const std::string& expr, const VarMap& vars) : m_expr(expr), m_vars(vars) { }
        //=========================================================================
        ExprArray
        eval(const Node& n)
        {
            switch (n.kind) {
            case Nk::Num:
                return makeScalar(n.num);
            case Nk::Var: {
                // A variable shadows a constant; the array keys are only
                // searched for a name that is not a constant.
                auto direct = m_vars.find(n.text);
                if (direct != m_vars.end()) {
                    return makeScalar(direct->second);
                }
                double constant = 0.0;
                if (builtinConstant(n.text, constant)) {
                    return makeScalar(constant);
                }
                ExprArray value;
                if (lookupVariable(n.text, value)) {
                    return value;
                }
                if (isFunctionName(n.text)) {
                    fail(m_expr, n.pos, "function '" + n.text + "' needs arguments");
                }
                fail(m_expr, n.pos, "undefined variable '" + n.text + "'");
            }
            case Nk::EndKw: {
                const EndContext& ctx = m_end.back();
                if (ctx.count == 1) {
                    return makeScalar(static_cast<double>(numelOf(*ctx.array)));
                }
                return makeScalar(
                    static_cast<double>(ctx.dim == 0 ? ctx.array->rows : ctx.array->cols));
            }
            case Nk::Colon:
                fail(m_expr, n.pos, "':' alone is only allowed as an index");
            case Nk::Call:
                return call(n);
            case Nk::Matrix:
                return matrix(n);
            case Nk::Unary:
                return unary(n);
            case Nk::Binary:
                return binary(n);
            case Nk::Transpose:
                return transpose(eval(*n.args[0]));
            case Nk::Range:
                return range(n);
            }
            fail(m_expr, n.pos, "invalid expression");
        }
        //=========================================================================
    private:
        struct EndContext
        {
            const ExprArray* array;
            std::size_t dim;
            std::size_t count;
        };
        const std::string& m_expr;
        const VarMap& m_vars;
        std::vector<EndContext> m_end;
        //=========================================================================
        // A scalar variable, or an array variable stored as "K(i)" / "K(i,j)".
        bool
        lookupVariable(const std::string& name, ExprArray& out) const
        {
            auto it = m_vars.find(name);
            if (it != m_vars.end()) {
                out = makeScalar(it->second);
                return true;
            }
            const std::string prefix = name + "(";
            struct Element
            {
                std::size_t i;
                std::size_t j;
                double v;
            };
            std::vector<Element> elements;
            int dims = 0;
            std::size_t maxI = 0;
            std::size_t maxJ = 0;
            for (const auto& [key, value] : m_vars) {
                if (key.size() <= prefix.size() + 1 || key.compare(0, prefix.size(), prefix) != 0
                    || key.back() != ')') {
                    continue;
                }
                const std::string inside
                    = key.substr(prefix.size(), key.size() - prefix.size() - 1);
                const std::size_t comma = inside.find(',');
                auto parseIndex = [](const std::string& text, std::size_t& outIndex) {
                    if (text.empty() || !std::all_of(text.begin(), text.end(), isDigit)) {
                        return false;
                    }
                    outIndex = static_cast<std::size_t>(std::stoull(text));
                    return outIndex >= 1;
                };
                std::size_t i = 0;
                std::size_t j = 1;
                int d = 1;
                if (comma == std::string::npos) {
                    if (!parseIndex(inside, i)) {
                        continue;
                    }
                } else {
                    if (!parseIndex(inside.substr(0, comma), i)
                        || !parseIndex(inside.substr(comma + 1), j)) {
                        continue;
                    }
                    d = 2;
                }
                if (dims != 0 && dims != d) {
                    throw std::runtime_error("variable '" + name + "' mixes 1 and 2 indices");
                }
                dims = d;
                maxI = std::max(maxI, i);
                maxJ = std::max(maxJ, j);
                elements.push_back({ i, j, value });
            }
            if (elements.empty()) {
                return false;
            }
            // One index: a row vector, as a one-dimensional array is written.
            const std::size_t rows = dims == 1 ? 1 : maxI;
            const std::size_t cols = dims == 1 ? maxI : maxJ;
            if (elements.size() != rows * cols) {
                throw std::runtime_error("variable '" + name + "' is an incomplete array");
            }
            out = makeArray(rows, cols);
            for (const auto& e : elements) {
                const std::size_t r = dims == 1 ? 0 : e.i - 1;
                const std::size_t c = dims == 1 ? e.i - 1 : e.j - 1;
                out.data[r + c * rows] = e.v;
            }
            return true;
        }
        //=========================================================================
        template <typename F>
        ExprArray
        elementwise(const ExprArray& a, const ExprArray& b, F f, const Node& n) const
        {
            auto extent = [](std::size_t x, std::size_t y) -> std::size_t {
                if (x == y) {
                    return x;
                }
                if (x == 1) {
                    return y;
                }
                if (y == 1) {
                    return x;
                }
                return std::string::npos;
            };
            const std::size_t rows = extent(a.rows, b.rows);
            const std::size_t cols = extent(a.cols, b.cols);
            if (rows == std::string::npos || cols == std::string::npos) {
                fail(m_expr, n.pos,
                    "sizes " + sizeText(a) + " and " + sizeText(b) + " do not agree for '" + n.text
                        + "'");
            }
            ExprArray out = makeArray(rows, cols);
            for (std::size_t c = 0; c < cols; ++c) {
                for (std::size_t r = 0; r < rows; ++r) {
                    const double x = a.data[(a.rows == 1 ? 0 : r) + (a.cols == 1 ? 0 : c) * a.rows];
                    const double y = b.data[(b.rows == 1 ? 0 : r) + (b.cols == 1 ? 0 : c) * b.rows];
                    out.data[r + c * rows] = f(x, y);
                }
            }
            return out;
        }
        //=========================================================================
        template <typename F>
        static ExprArray
        map(const ExprArray& a, F f)
        {
            ExprArray out = a;
            for (double& v : out.data) {
                v = f(v);
            }
            return out;
        }
        //=========================================================================
        static ExprArray
        transpose(const ExprArray& a)
        {
            ExprArray out = makeArray(a.cols, a.rows);
            for (std::size_t c = 0; c < a.cols; ++c) {
                for (std::size_t r = 0; r < a.rows; ++r) {
                    out.data[c + r * a.cols] = a.data[r + c * a.rows];
                }
            }
            return out;
        }
        //=========================================================================
        double
        scalarOf(const ExprArray& a, const Node& n, const std::string& what) const
        {
            if (!isScalarArray(a)) {
                fail(m_expr, n.pos, what + " must be a scalar, not a " + sizeText(a) + " array");
            }
            return a.data[0];
        }
        //=========================================================================
        ExprArray
        unary(const Node& n)
        {
            ExprArray a = eval(*n.args[0]);
            if (n.text == "-") {
                return map(a, [](double x) { return -x; });
            }
            if (n.text == "~") {
                return map(a, [](double x) { return x == 0.0 ? 1.0 : 0.0; });
            }
            return a;
        }
        //=========================================================================
        ExprArray
        binary(const Node& n)
        {
            const std::string& op = n.text;
            if (op == "&&" || op == "||") {
                const double a = scalarOf(eval(*n.args[0]), *n.args[0], "an operand of " + op);
                if (op == "&&" && a == 0.0) {
                    return makeScalar(0.0);
                }
                if (op == "||" && a != 0.0) {
                    return makeScalar(1.0);
                }
                const double b = scalarOf(eval(*n.args[1]), *n.args[1], "an operand of " + op);
                return makeScalar(b != 0.0 ? 1.0 : 0.0);
            }
            ExprArray a = eval(*n.args[0]);
            ExprArray b = eval(*n.args[1]);
            if (op == "+") {
                return elementwise(a, b, [](double x, double y) { return x + y; }, n);
            }
            if (op == "-") {
                return elementwise(a, b, [](double x, double y) { return x - y; }, n);
            }
            if (op == ".*") {
                return elementwise(a, b, [](double x, double y) { return x * y; }, n);
            }
            if (op == "./") {
                return elementwise(a, b, [](double x, double y) { return x / y; }, n);
            }
            if (op == ".\\") {
                return elementwise(a, b, [](double x, double y) { return y / x; }, n);
            }
            if (op == ".^") {
                return elementwise(a, b, [](double x, double y) { return std::pow(x, y); }, n);
            }
            if (op == "*") {
                if (isScalarArray(a) || isScalarArray(b)) {
                    return elementwise(a, b, [](double x, double y) { return x * y; }, n);
                }
                if (a.cols != b.rows) {
                    fail(m_expr, n.pos,
                        "inner dimensions of " + sizeText(a) + " * " + sizeText(b)
                            + " do not agree");
                }
                ExprArray out = makeArray(a.rows, b.cols);
                for (std::size_t c = 0; c < b.cols; ++c) {
                    for (std::size_t r = 0; r < a.rows; ++r) {
                        double sum = 0.0;
                        for (std::size_t k = 0; k < a.cols; ++k) {
                            sum += a.data[r + k * a.rows] * b.data[k + c * b.rows];
                        }
                        out.data[r + c * a.rows] = sum;
                    }
                }
                return out;
            }
            if (op == "/") {
                if (!isScalarArray(b)) {
                    fail(m_expr, n.pos, "matrix division is not supported (use ./)");
                }
                return elementwise(a, b, [](double x, double y) { return x / y; }, n);
            }
            if (op == "\\") {
                if (!isScalarArray(a)) {
                    fail(m_expr, n.pos, "matrix left division is not supported (use .\\)");
                }
                return elementwise(a, b, [](double x, double y) { return y / x; }, n);
            }
            if (op == "^") {
                if (!isScalarArray(a) || !isScalarArray(b)) {
                    fail(m_expr, n.pos, "matrix power is not supported (use .^)");
                }
                return makeScalar(std::pow(a.data[0], b.data[0]));
            }
            auto boolean = [](bool v) { return v ? 1.0 : 0.0; };
            if (op == "==") {
                return elementwise(a, b, [&](double x, double y) { return boolean(x == y); }, n);
            }
            if (op == "~=") {
                return elementwise(a, b, [&](double x, double y) { return boolean(x != y); }, n);
            }
            if (op == "<") {
                return elementwise(a, b, [&](double x, double y) { return boolean(x < y); }, n);
            }
            if (op == "<=") {
                return elementwise(a, b, [&](double x, double y) { return boolean(x <= y); }, n);
            }
            if (op == ">") {
                return elementwise(a, b, [&](double x, double y) { return boolean(x > y); }, n);
            }
            if (op == ">=") {
                return elementwise(a, b, [&](double x, double y) { return boolean(x >= y); }, n);
            }
            if (op == "&") {
                return elementwise(
                    a, b, [&](double x, double y) { return boolean(x != 0.0 && y != 0.0); }, n);
            }
            if (op == "|") {
                return elementwise(
                    a, b, [&](double x, double y) { return boolean(x != 0.0 || y != 0.0); }, n);
            }
            fail(m_expr, n.pos, "unknown operator '" + op + "'");
        }
        //=========================================================================
        ExprArray
        range(const Node& n)
        {
            const double start = scalarOf(eval(*n.args[0]), *n.args[0], "a range bound");
            double step = 1.0;
            double stop = 0.0;
            if (n.args.size() == 3) {
                step = scalarOf(eval(*n.args[1]), *n.args[1], "a range step");
                stop = scalarOf(eval(*n.args[2]), *n.args[2], "a range bound");
            } else {
                stop = scalarOf(eval(*n.args[1]), *n.args[1], "a range bound");
            }
            if (step == 0.0 || std::isnan(start) || std::isnan(step) || std::isnan(stop)
                || (step > 0 && start > stop) || (step < 0 && start < stop)) {
                return makeArray(1, 0);
            }
            const double span = (stop - start) / step;
            if (!std::isfinite(span) || span > 1e8) {
                fail(m_expr, n.pos, "the range has too many elements");
            }
            const std::size_t count = static_cast<std::size_t>(std::floor(span + 1e-10)) + 1;
            ExprArray out = makeArray(1, count);
            for (std::size_t k = 0; k < count; ++k) {
                out.data[k] = start + static_cast<double>(k) * step;
            }
            return out;
        }
        //=========================================================================
        ExprArray
        matrix(const Node& n)
        {
            std::vector<ExprArray> rows;
            for (const auto& rowNodes : n.rows) {
                ExprArray row = makeArray(0, 0);
                bool first = true;
                for (const auto& element : rowNodes) {
                    ExprArray v = eval(*element);
                    if (numelOf(v) == 0) {
                        continue;
                    }
                    if (first) {
                        row = v;
                        first = false;
                        continue;
                    }
                    if (v.rows != row.rows) {
                        fail(m_expr, element->pos,
                            "horizontal concatenation of " + sizeText(row) + " and " + sizeText(v)
                                + " needs the same number of rows");
                    }
                    row.data.insert(row.data.end(), v.data.begin(), v.data.end());
                    row.cols += v.cols;
                }
                if (numelOf(row) > 0) {
                    rows.push_back(std::move(row));
                }
            }
            if (rows.empty()) {
                return makeArray(0, 0);
            }
            const std::size_t cols = rows.front().cols;
            std::size_t total = 0;
            for (const auto& row : rows) {
                if (row.cols != cols) {
                    fail(m_expr, n.pos,
                        "vertical concatenation of rows with " + std::to_string(cols) + " and "
                            + std::to_string(row.cols) + " columns");
                }
                total += row.rows;
            }
            ExprArray out = makeArray(total, cols);
            std::size_t offset = 0;
            for (const auto& row : rows) {
                for (std::size_t c = 0; c < cols; ++c) {
                    for (std::size_t r = 0; r < row.rows; ++r) {
                        out.data[(offset + r) + c * total] = row.data[r + c * row.rows];
                    }
                }
                offset += row.rows;
            }
            return out;
        }
        //=========================================================================
        // The 0-based positions selected by one index argument.
        std::vector<std::size_t>
        indexPositions(const ExprArray& a, const Node& arg, std::size_t dim, std::size_t count,
            ExprArray* shape)
        {
            const std::size_t extent = count == 1 ? numelOf(a) : (dim == 0 ? a.rows : a.cols);
            std::vector<std::size_t> positions;
            if (arg.kind == Nk::Colon) {
                for (std::size_t k = 0; k < extent; ++k) {
                    positions.push_back(k);
                }
                if (shape != nullptr) {
                    *shape = makeArray(extent, 1);
                }
                return positions;
            }
            m_end.push_back({ &a, dim, count });
            ExprArray value = eval(arg);
            m_end.pop_back();
            for (double x : value.data) {
                if (!(x >= 1.0) || x != std::floor(x)) {
                    fail(m_expr, arg.pos,
                        "an index must be a positive integer, not " + formatNumber(x));
                }
                const std::size_t k = static_cast<std::size_t>(x) - 1;
                if (k >= extent) {
                    fail(m_expr, arg.pos,
                        "index " + formatNumber(x) + " exceeds the " + std::to_string(extent)
                            + " elements of the dimension");
                }
                positions.push_back(k);
            }
            if (shape != nullptr) {
                *shape = value;
            }
            return positions;
        }
        //=========================================================================
        ExprArray
        index(const ExprArray& a, const Node& n)
        {
            if (n.args.empty()) {
                return a;
            }
            if (n.args.size() > 2) {
                fail(m_expr, n.pos, "'" + n.text + "' has 2 dimensions: use one or two indices");
            }
            if (n.args.size() == 1) {
                ExprArray shape;
                std::vector<std::size_t> pos = indexPositions(a, *n.args[0], 0, 1, &shape);
                std::size_t rows = shape.rows;
                std::size_t cols = shape.cols;
                const bool vectorA = a.rows == 1 || a.cols == 1;
                const bool vectorIndex = shape.rows == 1 || shape.cols == 1;
                if (n.args[0]->kind != Nk::Colon && vectorA && vectorIndex) {
                    // A vector indexed by a vector keeps its orientation.
                    rows = a.rows == 1 ? 1 : pos.size();
                    cols = a.rows == 1 ? pos.size() : 1;
                }
                ExprArray out = makeArray(rows, cols);
                for (std::size_t k = 0; k < pos.size(); ++k) {
                    out.data[k] = a.data[pos[k]];
                }
                return out;
            }
            std::vector<std::size_t> ri = indexPositions(a, *n.args[0], 0, 2, nullptr);
            std::vector<std::size_t> ci = indexPositions(a, *n.args[1], 1, 2, nullptr);
            ExprArray out = makeArray(ri.size(), ci.size());
            for (std::size_t c = 0; c < ci.size(); ++c) {
                for (std::size_t r = 0; r < ri.size(); ++r) {
                    out.data[r + c * ri.size()] = a.data[ri[r] + ci[c] * a.rows];
                }
            }
            return out;
        }
        //=========================================================================
        ExprArray
        call(const Node& n)
        {
            // A variable shadows a function; the array keys are only searched
            // for a name that is not a function.
            auto direct = m_vars.find(n.text);
            if (direct != m_vars.end()) {
                return index(makeScalar(direct->second), n);
            }
            ExprArray variable;
            if (!isFunctionName(n.text) && lookupVariable(n.text, variable)) {
                return index(variable, n);
            }
            std::vector<ExprArray> args;
            for (const auto& arg : n.args) {
                args.push_back(eval(*arg));
            }
            auto arity = [&](std::size_t expected) {
                if (args.size() != expected) {
                    fail(m_expr, n.pos,
                        "'" + n.text + "' takes " + std::to_string(expected) + " argument"
                            + (expected > 1 ? "s" : "") + ", not " + std::to_string(args.size()));
                }
            };
            auto u = unaryFunctions().find(n.text);
            if (u != unaryFunctions().end()) {
                arity(1);
                return map(args[0], u->second);
            }
            auto b = binaryFunctions().find(n.text);
            if (b != binaryFunctions().end()) {
                arity(2);
                Binary2 f = b->second;
                return elementwise(
                    args[0], args[1], [f](double x, double y) { return f(x, y); }, n);
            }
            if (n.text == "clamp") {
                arity(3);
                ExprArray low = elementwise(
                    args[0], args[1], [](double x, double lo) { return std::fmax(x, lo); }, n);
                return elementwise(
                    low, args[2], [](double x, double hi) { return std::fmin(x, hi); }, n);
            }
            double constant = 0.0;
            if (builtinConstant(n.text, constant)) {
                fail(m_expr, n.pos, "'" + n.text + "' is a constant, not a function");
            }
            fail(m_expr, n.pos, "undefined function or variable '" + n.text + "'");
        }
    };
    //=============================================================================
    // Code-generation emitter (syntax tree -> C / Rust scalar expression).
    // Reconstructs an infix expression from the tree so the emitted code
    // matches the interpreter's semantics: notably "^" becomes pow() (in C/Rust
    // "^" is XOR), comparisons and logical operators give 1.0 or 0.0, and every
    // function/constant is mapped to its C or Rust form. Returns "" when the
    // expression uses something that cannot be emitted (unknown function, wrong
    // arity, matrices, ranges, indexing, transpose) so callers reject it.
    //=============================================================================
    static std::string
    emitNumberLit(const std::string& text, bool rust)
    {
        std::string s = text;
        if (!s.empty() && s[0] == '.') {
            s = "0" + s;
        }
        const std::size_t ePos = s.find_first_of("eE");
        const std::string mantissa = s.substr(0, ePos);
        if (!mantissa.empty() && mantissa.back() == '.') {
            s.insert(mantissa.size(), "0");
        }
        if (!rust) {
            return s;
        }
        if (s.find('.') == std::string::npos && s.find('e') == std::string::npos
            && s.find('E') == std::string::npos) {
            s += ".0";
        }
        return s + "_f64";
    }
    //=============================================================================
    static std::string
    emitCall(const std::string& fn, const std::vector<std::string>& a, bool rust)
    {
        const std::string p = rust ? "libm::" : "";
        auto one = [&](const std::string& name) { return p + name + "(" + a[0] + ")"; };
        auto two
            = [&](const std::string& name) { return p + name + "(" + a[0] + ", " + a[1] + ")"; };
        static const std::vector<std::string> unary { "sin", "cos", "tan", "asin", "acos", "atan",
            "sinh", "cosh", "tanh", "sqrt", "exp", "log", "log10", "log2", "floor", "ceil", "round",
            "fabs" };
        if (a.size() == 1 && std::find(unary.begin(), unary.end(), fn) != unary.end()) {
            return one(fn);
        }
        if (a.size() == 1 && fn == "abs") {
            return one("fabs");
        }
        if (a.size() == 1 && fn == "fix") {
            return one("trunc");
        }
        if (a.size() == 2 && (fn == "atan2" || fn == "pow" || fn == "hypot")) {
            return two(fn);
        }
        if (a.size() == 2 && fn == "rem") {
            return two("fmod");
        }
        if (a.size() == 2 && (fn == "fmin" || fn == "min")) {
            return two("fmin");
        }
        if (a.size() == 2 && (fn == "fmax" || fn == "max")) {
            return two("fmax");
        }
        if (a.size() == 2 && fn == "mod") {
            // mod(a, b) = a - floor(a / b) * b, and a when b is 0.
            if (rust) {
                return "(if " + a[1] + " == 0.0_f64 { " + a[0] + " } else { " + a[0]
                    + " - libm::floor(" + a[0] + " / " + a[1] + ") * " + a[1] + " })";
            }
            return "((" + a[1] + ") == 0.0 ? (" + a[0] + ") : (" + a[0] + ") - floor((" + a[0]
                + ") / (" + a[1] + ")) * (" + a[1] + "))";
        }
        if (a.size() == 3 && fn == "clamp") {
            return p + "fmin(" + p + "fmax(" + a[0] + ", " + a[1] + "), " + a[2] + ")";
        }
        if (a.size() == 1 && fn == "sign") {
            if (rust) {
                return "(if " + a[0] + " > 0.0_f64 { 1.0_f64 } else if " + a[0]
                    + " < 0.0_f64 { -1.0_f64 } else { 0.0_f64 })";
            }
            return "((" + a[0] + ") > 0.0 ? 1.0 : ((" + a[0] + ") < 0.0 ? -1.0 : 0.0))";
        }
        if (a.size() == 1 && fn == "sinc") {
            // sinc(x) = x==0 ? 1 : sin(pi*x)/(pi*x)
            if (rust) {
                return "(if " + a[0] + " == 0.0_f64 { 1.0_f64 } else { libm::sin("
                    + "core::f64::consts::PI * " + a[0] + ") / (core::f64::consts::PI * " + a[0]
                    + ") })";
            }
            return "((" + a[0] + ") == 0.0 ? 1.0 : sin(M_PI * (" + a[0] + ")) / (M_PI * (" + a[0]
                + ")))";
        }
        return ""; // unknown / unsupported function -> reject
    }
    //=============================================================================
    static std::string
    emitTruth(const std::string& condition, bool rust)
    {
        if (rust) {
            return "(if " + condition + " { 1.0_f64 } else { 0.0_f64 })";
        }
        return "((" + condition + ") ? 1.0 : 0.0)";
    }
    //=============================================================================
    static std::string
    emitNode(const Node& n, bool rust, const std::string& uReplacement)
    {
        const std::string zero = rust ? "0.0_f64" : "0.0";
        switch (n.kind) {
        case Nk::Num:
            return emitNumberLit(n.text, rust);
        case Nk::Var: {
            const std::string& t = n.text;
            if (t == "u") {
                return uReplacement;
            }
            if (t == "pi" || t == "PI") {
                return rust ? "core::f64::consts::PI" : "M_PI";
            }
            if (t == "e" || t == "E") {
                return rust ? "core::f64::consts::E" : "M_E";
            }
            if (t == "inf" || t == "Inf") {
                return rust ? "f64::INFINITY" : "INFINITY";
            }
            if (t == "nan" || t == "NaN") {
                return rust ? "f64::NAN" : "NAN";
            }
            if (t == "eps") {
                return rust ? "f64::EPSILON" : "2.220446049250313e-16";
            }
            if (t == "true") {
                return rust ? "1.0_f64" : "1.0";
            }
            if (t == "false") {
                return zero;
            }
            return t; // t, dt, diagram variables
        }
        case Nk::Unary: {
            const std::string a = emitNode(*n.args[0], rust, uReplacement);
            if (a.empty()) {
                return "";
            }
            if (n.text == "-") {
                return "(-" + a + ")";
            }
            if (n.text == "~") {
                return emitTruth(a + " == " + zero, rust);
            }
            return a;
        }
        case Nk::Binary: {
            const std::string a = emitNode(*n.args[0], rust, uReplacement);
            const std::string b = emitNode(*n.args[1], rust, uReplacement);
            if (a.empty() || b.empty()) {
                return "";
            }
            const std::string& op = n.text;
            if (op == "+" || op == "-" || op == "*" || op == "/") {
                return "(" + a + " " + op + " " + b + ")";
            }
            if (op == ".*" || op == "./") {
                return "(" + a + " " + op.substr(1) + " " + b + ")";
            }
            if (op == "\\" || op == ".\\") {
                return "(" + b + " / " + a + ")";
            }
            if (op == "^" || op == ".^") {
                return std::string(rust ? "libm::pow(" : "pow(") + a + ", " + b + ")";
            }
            if (op == "==" || op == "<" || op == "<=" || op == ">" || op == ">=") {
                return emitTruth(a + " " + op + " " + b, rust);
            }
            if (op == "~=") {
                return emitTruth(a + " != " + b, rust);
            }
            if (op == "&" || op == "&&") {
                return emitTruth(a + " != " + zero + " && " + b + " != " + zero, rust);
            }
            if (op == "|" || op == "||") {
                return emitTruth(a + " != " + zero + " || " + b + " != " + zero, rust);
            }
            return "";
        }
        case Nk::Call: {
            if (!isFunctionName(n.text)) {
                return ""; // indexing of an array variable
            }
            std::vector<std::string> args;
            for (const auto& arg : n.args) {
                std::string s = emitNode(*arg, rust, uReplacement);
                if (s.empty()) {
                    return "";
                }
                args.push_back(s);
            }
            return emitCall(n.text, args, rust);
        }
        default:
            return "";
        }
    }
    //=============================================================================
    std::string
    emitMathExpression(const std::string& expr, bool rust, const std::string& uReplacement)
    {
        try {
            NodeP tree = parseExpression(expr);
            return emitNode(*tree, rust, uReplacement);
        } catch (const std::exception&) {
            return "";
        }
    }
    //=============================================================================
    ExprArray
    evalExpressionArray(const std::string& expr, const VarMap& variables)
    {
        NodeP tree = parseExpression(expr);
        Evaluator evaluator(expr, variables);
        return evaluator.eval(*tree);
    }
    //=============================================================================
    double
    evalExpressionValue(const std::string& expr, const VarMap& variables)
    {
        ExprArray value = evalExpressionArray(expr, variables);
        if (!isScalarArray(value)) {
            throw std::runtime_error("the expression '" + expr + "' gives a " + sizeText(value)
                + " array where a scalar is expected");
        }
        return value.data[0];
    }
    //=============================================================================
    std::string
    emitMathExpressionCodegen(
        const std::string& expr, const std::string& lang, const std::string& uReplacement)
    {
        return emitMathExpression(expr, lang == "rust", uReplacement);
    }
    //=============================================================================
    // A JSON number or (nested) array of numbers, stored under the keys of the
    // diagram variables: "K" for a scalar, "K(i)" or "K(i,j)" for an array.
    static void
    storeJsonVariable(const std::string& name, const json& value, VarMap& variables)
    {
        if (value.is_number()) {
            variables[name] = value.get<double>();
            return;
        }
        if (value.is_boolean()) {
            variables[name] = value.get<bool>() ? 1.0 : 0.0;
            return;
        }
        if (!value.is_array()) {
            return;
        }
        for (std::size_t i = 0; i < value.size(); ++i) {
            const json& item = value[i];
            if (item.is_number()) {
                variables[name + "(" + std::to_string(i + 1) + ")"] = item.get<double>();
            } else if (item.is_array()) {
                for (std::size_t j = 0; j < item.size(); ++j) {
                    if (item[j].is_number()) {
                        variables[name + "(" + std::to_string(i + 1) + "," + std::to_string(j + 1)
                            + ")"]
                            = item[j].get<double>();
                    }
                }
            }
        }
    }
    //=============================================================================
    static json
    arrayToJson(const ExprArray& value)
    {
        if (isScalarArray(value)) {
            return value.data[0];
        }
        if (value.rows == 1) {
            return json(value.data);
        }
        json rows = json::array();
        for (std::size_t r = 0; r < value.rows; ++r) {
            json row = json::array();
            for (std::size_t c = 0; c < value.cols; ++c) {
                row.push_back(value.data[r + c * value.rows]);
            }
            rows.push_back(row);
        }
        return rows;
    }
    //=============================================================================
    std::string
    evalExpressionJson(const std::string& jsonStr)
    {
        json input;
        try {
            input = json::parse(jsonStr);
        } catch (...) {
            return R"({"ok":false,"error":"JSON parse error"})";
        }
        if (!input.is_object()) {
            return R"({"ok":false,"error":"JSON object expected"})";
        }
        std::string expr = input.value("expr", std::string());
        if (expr.empty()) {
            return R"({"ok":false,"error":"missing expr"})";
        }
        VarMap variables;
        if (input.contains("variables") && input["variables"].is_object()) {
            for (auto& [k, v] : input["variables"].items()) {
                storeJsonVariable(k, v, variables);
            }
        }
        try {
            json out;
            out["ok"] = true;
            out["value"] = arrayToJson(evalExpressionArray(expr, variables));
            return out.dump();
        } catch (const std::exception& ex) {
            json out;
            out["ok"] = false;
            out["error"] = std::string(ex.what());
            return out.dump();
        }
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
