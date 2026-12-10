//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include <cstdio>
#include <unordered_map>
#include <vector>
#include "GpuExprCompiler.hpp"
#include "AnonymousMacroFunctionDef.hpp"
#include "AbstractSyntaxTree.hpp"
#include "MacroFunctionDef.hpp"
#include <memory>
#include <set>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    // Elementwise arithmetic ops -> "(L op R)". In an anonymous body every element
    // is a scalar, so `*` and `.*` are equivalent (both emit "*").
    const std::unordered_map<int, const char*> arithmeticBinary = {
        { OP_PLUS, "+" }, { OP_SUBTRACT, "-" }, { OP_TIMES, "*" }, { OP_DOT_TIMES, "*" },
        { OP_RDIV, "/" }, { OP_DOT_RDIV, "/" }
        // OP_LDIV / OP_DOT_LDIV and power are handled specially below.
    };
    //=============================================================================
    // Relational ops -> "f32((L) op (R))".
    const std::unordered_map<int, const char*> relationalBinary = { { OP_LT, "<" },
        { OP_LEQ, "<=" }, { OP_GT, ">" }, { OP_GEQ, ">=" }, { OP_EQ, "==" }, { OP_NEQ, "!=" } };
    //=============================================================================
    // Unary scalar math functions with a direct WGSL builtin.
    const std::unordered_map<std::string, const char*> unaryFunctions
        = { { "sin", "sin" }, { "cos", "cos" }, { "tan", "tan" }, { "asin", "asin" },
              { "acos", "acos" }, { "atan", "atan" }, { "sinh", "sinh" }, { "cosh", "cosh" },
              { "tanh", "tanh" }, { "exp", "exp" }, { "log", "log" }, { "log2", "log2" },
              { "sqrt", "sqrt" }, { "abs", "abs" }, { "floor", "floor" }, { "ceil", "ceil" },
              { "round", "round" }, { "sign", "sign" }, { "trunc", "trunc" }, { "fix", "trunc" } };
    //=============================================================================
    // Binary scalar math functions with a direct WGSL builtin.
    const std::unordered_map<std::string, const char*> binaryFunctions
        = { { "min", "min" }, { "max", "max" }, { "atan2", "atan2" }, { "pow", "pow" } };
    //=============================================================================
    // float kernels call the accurate library instead of the hardware approximations
    const std::unordered_map<std::string, const char*> accurateFunctions
        = { { "sin", "nlsSin" }, { "cos", "nlsCos" }, { "tan", "nlsTan" }, { "asin", "nlsAsin" },
              { "acos", "nlsAcos" }, { "atan", "nlsAtan" }, { "sinh", "nlsSinh" },
              { "cosh", "nlsCosh" }, { "tanh", "nlsTanh" }, { "atan2", "nlsAtan2" },
              { "pow", "nlsPower" }, { "round", "nlsRound" }, { "sign", "nlsSign" } };
    //=============================================================================
    class ExprCompiler
    {
    public:
        ExprCompiler(const stringVector& parameters,
            const std::unordered_map<std::string, double>& capturedScalars)
            : m_capturedScalars(capturedScalars)
        {
            for (size_t k = 0; k < parameters.size(); ++k) {
                m_parameterIndex[parameters[k]] = k;
            }
        }

        // Function mode: the scalar variables of the function are the locals v_<name>, and rand /
        // randn may be called (they draw from the per-thread stream of the kernel).
        void
        setLocals(const std::set<std::string>& locals)
        {
            m_locals = locals;
            m_functionMode = true;
        }

        bool
        usesRandom() const
        {
            return m_usesRandom;
        }

        // Switch to the saturating-integer emission mode for a small integer class.
        void
        setIntegerMode(long lo, long hi)
        {
            m_integerMode = true;
            m_lo = std::to_string(lo);
            m_hi = std::to_string(hi);
        }

        const char*
        accurateName(const std::string& name, const char* builtin) const
        {
            auto found = accurateFunctions.find(name);
            return (m_integerMode || found == accurateFunctions.end()) ? builtin : found->second;
        }

        bool
        emit(AbstractSyntaxTreePtr node, std::string& out)
        {
            if (node == nullptr) {
                m_reason = "empty node";
                return false;
            }
            if (isNumericConstant(node->type)) {
                if (m_integerMode) {
                    return emitIntegerLiteral(textToDouble(node->text), out);
                }
                out += formatLiteral(textToDouble(node->text));
                return true;
            }
            if (node->type == id_node) {
                return emitIdentifier(node, out);
            }
            if (node->type == non_terminal) {
                // OP_RHS wraps a variable / call reference in an expression; unwrap it
                if (node->opNum == OP_RHS) {
                    if (node->down == nullptr) {
                        m_reason = "empty rhs reference";
                        return false;
                    }
                    return emit(node->down, out);
                }
                return emitOperator(node, out);
            }
            if (node->type == const_character_array_node || node->type == const_string_node) {
                m_reason = "a text constant";
                return false;
            }
            m_reason = "unsupported node type";
            return false;
        }

        const std::vector<float>&
        constants() const
        {
            return m_constants;
        }

        const std::string&
        reason() const
        {
            return m_reason;
        }

    private:
        static bool
        isNumericConstant(NODE_TYPE t)
        {
            return t == const_double_node || t == const_float_node || t == const_int_node
                || t == const_int8_node || t == const_uint8_node || t == const_int16_node
                || t == const_uint16_node || t == const_int32_node || t == const_uint32_node
                || t == const_int64_node || t == const_uint64_node;
        }

        static double
        textToDouble(const std::string& text)
        {
            try {
                return std::stod(text);
            } catch (...) {
                return 0.0;
            }
        }

        static std::string
        formatLiteral(double value)
        {
            char buffer[64];
            std::snprintf(buffer, sizeof(buffer), "%.9g", value);
            std::string s(buffer);
            // WGSL needs a float literal: ensure a decimal point or exponent.
            if (s.find('.') == std::string::npos && s.find('e') == std::string::npos
                && s.find('E') == std::string::npos && s.find("inf") == std::string::npos
                && s.find("nan") == std::string::npos) {
                s += ".0";
            }
            return "f32(" + s + ")";
        }

        // integer-mode literal: only integer values are accepted (a fractional
        // constant would need the host's rounding-on-conversion semantics)
        bool
        emitIntegerLiteral(double value, std::string& out)
        {
            if (value != std::floor(value) || value > 2147483647.0 || value < -2147483648.0) {
                m_reason = "non-integer constant in an integer expression";
                return false;
            }
            out += "i32(" + std::to_string((long)value) + ")";
            return true;
        }

        bool
        emitIdentifier(AbstractSyntaxTreePtr node, std::string& out)
        {
            if (node->down == nullptr && m_functionMode) {
                if (m_locals.count(node->text) != 0) {
                    out += "v_" + node->text;
                    return true;
                }
                if (node->text == "rand" || node->text == "randn") {
                    m_usesRandom = true;
                    out += (node->text == "rand") ? "nlsRand()" : "nlsRandn()";
                    return true;
                }
            }
            if (node->down == nullptr) {
                auto pit = m_parameterIndex.find(node->text);
                if (pit != m_parameterIndex.end()) {
                    out += "p" + std::to_string(pit->second);
                    return true;
                }
                auto cit = m_capturedScalars.find(node->text);
                if (cit != m_capturedScalars.end()) {
                    if (m_integerMode) {
                        return emitIntegerLiteral(cit->second, out);
                    }
                    auto known = m_constantIndex.find(node->text);
                    if (known == m_constantIndex.end()) {
                        known = m_constantIndex.emplace(node->text, m_constants.size()).first;
                        m_constants.push_back((float)cit->second);
                    }
                    out += "params.c" + std::to_string(known->second);
                    return true;
                }
                if (!m_integerMode) {
                    // constants of the language, after the variables that may hide them
                    if (node->text == "pi") {
                        out += "f32(3.14159265358979)";
                        return true;
                    }
                    if (node->text == "eps") {
                        out += "f32(2.220446049250313e-16)";
                        return true;
                    }
                    if (node->text == "Inf" || node->text == "inf") {
                        out += "nlsInf()";
                        return true;
                    }
                    if (node->text == "NaN" || node->text == "nan") {
                        out += "nlsNaN()";
                        return true;
                    }
                    if (node->text == "true") {
                        out += "f32(1.0)";
                        return true;
                    }
                    if (node->text == "false") {
                        out += "f32(0.0)";
                        return true;
                    }
                }
                m_reason = "unknown identifier '" + node->text + "'";
                return false;
            }
            if (node->down->type == non_terminal && node->down->opNum == OP_PARENS) {
                return emitFunctionCall(node, out);
            }
            m_reason = "unsupported postfix on '" + node->text + "'";
            return false;
        }

        bool
        emitFunctionCall(AbstractSyntaxTreePtr node, std::string& out)
        {
            const std::string& name = node->text;
            // a parameter used as f(x) means indexing p(x): unsupported
            if (m_parameterIndex.count(name) != 0 || m_locals.count(name) != 0) {
                m_reason = "indexing a parameter ('" + name + "(...)') is not supported";
                return false;
            }
            std::vector<AbstractSyntaxTreePtr> args;
            for (AbstractSyntaxTreePtr a = node->down->down; a != nullptr; a = a->right) {
                args.push_back(a);
            }
            if (m_integerMode) {
                // only min / max / abs stay integer-exact; everything else falls back
                if ((name == "min" || name == "max") && args.size() == 2) {
                    std::string l;
                    std::string r;
                    if (!emit(args[0], l) || !emit(args[1], r)) {
                        return false;
                    }
                    out += name + "((" + l + "), (" + r + "))";
                    return true;
                }
                if (name == "abs" && args.size() == 1) {
                    std::string a;
                    if (!emit(args[0], a)) {
                        return false;
                    }
                    out += clampExpr("abs(" + a + ")");
                    return true;
                }
                m_reason = "function '" + name + "' not supported for integer arrayfun";
                return false;
            }
            if (m_functionMode && (name == "rand" || name == "randn") && args.empty()) {
                m_usesRandom = true;
                out += (name == "rand") ? "nlsRand()" : "nlsRandn()";
                return true;
            }
            if ((name == "isnan" || name == "isinf") && args.size() == 1) {
                out += (name == "isnan") ? "f32(nlsIsNan(" : "f32(nlsIsInf(";
                if (!emit(args[0], out)) {
                    return false;
                }
                out += "))";
                return true;
            }
            auto u = unaryFunctions.find(name);
            if (u != unaryFunctions.end()) {
                if (args.size() != 1) {
                    m_reason = name + " expects 1 argument";
                    return false;
                }
                out += accurateName(name, u->second);
                out += "(";
                if (!emit(args[0], out)) {
                    return false;
                }
                out += ")";
                return true;
            }
            auto b = binaryFunctions.find(name);
            if (b != binaryFunctions.end()) {
                if (args.size() != 2) {
                    m_reason = name + " expects 2 arguments";
                    return false;
                }
                out += accurateName(name, b->second);
                out += "(";
                if (!emit(args[0], out)) {
                    return false;
                }
                out += ", ";
                if (!emit(args[1], out)) {
                    return false;
                }
                out += ")";
                return true;
            }
            // special-cased functions without a direct 1:1 WGSL builtin
            if (name == "hypot" && args.size() == 2) {
                return emitCall2(args, out, "sqrt((", ")*(", ")+(", ")*(", "))");
            }
            if ((name == "mod" || name == "rem") && args.size() == 2) {
                // mod uses floor, rem uses trunc; the two differ on sign
                const char* rounder = (name == "mod") ? "floor" : "trunc";
                out += "((";
                if (!emit(args[0], out)) {
                    return false;
                }
                out += ") - (";
                if (!emit(args[1], out)) {
                    return false;
                }
                out += ") * ";
                out += rounder;
                out += "((";
                if (!emit(args[0], out)) {
                    return false;
                }
                out += ") / (";
                if (!emit(args[1], out)) {
                    return false;
                }
                out += ")))";
                return true;
            }
            m_reason = "unsupported function '" + name + "'";
            return false;
        }

        // emit "prefix arg0 mid1 arg0 mid2 arg1 mid3 arg1 suffix" (used for hypot)
        bool
        emitCall2(const std::vector<AbstractSyntaxTreePtr>& args, std::string& out,
            const char* prefix, const char* mid1, const char* mid2, const char* mid3,
            const char* suffix)
        {
            out += prefix;
            if (!emit(args[0], out)) {
                return false;
            }
            out += mid1;
            if (!emit(args[0], out)) {
                return false;
            }
            out += mid2;
            if (!emit(args[1], out)) {
                return false;
            }
            out += mid3;
            if (!emit(args[1], out)) {
                return false;
            }
            out += suffix;
            return true;
        }

        // wrap an i32 expression so it saturates to the class range
        std::string
        clampExpr(const std::string& inner) const
        {
            return "clamp(" + inner + ", " + m_lo + ", " + m_hi + ")";
        }

        // integer-mode operator emission (saturating i32). Returns false for any op
        // outside the safe subset so the caller can fall back to the host.
        bool
        emitIntegerOperator(
            int op, AbstractSyntaxTreePtr left, AbstractSyntaxTreePtr right, std::string& out)
        {
            if (op == OP_UMINUS || op == OP_UPLUS || op == OP_NOT) {
                std::string inner;
                if (!emit(left, inner)) {
                    return false;
                }
                if (op == OP_NOT) {
                    out += "i32((" + inner + ") == 0)";
                } else if (op == OP_UMINUS) {
                    out += clampExpr("-(" + inner + ")");
                } else {
                    out += "(" + inner + ")";
                }
                return true;
            }
            if (right == nullptr) {
                m_reason = "malformed binary operator";
                return false;
            }
            std::string l;
            std::string r;
            if (!emit(left, l) || !emit(right, r)) {
                return false;
            }
            const char* arith = nullptr;
            if (op == OP_PLUS) {
                arith = "+";
            } else if (op == OP_SUBTRACT) {
                arith = "-";
            } else if (op == OP_TIMES || op == OP_DOT_TIMES) {
                arith = "*";
            }
            if (arith != nullptr) {
                out += clampExpr("(" + l + ") " + arith + " (" + r + ")");
                return true;
            }
            const std::unordered_map<int, const char*> rel = { { OP_LT, "<" }, { OP_LEQ, "<=" },
                { OP_GT, ">" }, { OP_GEQ, ">=" }, { OP_EQ, "==" }, { OP_NEQ, "!=" } };
            auto rit = rel.find(op);
            if (rit != rel.end()) {
                out += "i32((" + l + ") " + rit->second + " (" + r + "))";
                return true;
            }
            if (op == OP_AND || op == OP_SAND || op == OP_OR || op == OP_SOR) {
                const char* logic = (op == OP_AND || op == OP_SAND) ? " && " : " || ";
                out += "i32(((" + l + ") != 0)" + logic + "((" + r + ") != 0))";
                return true;
            }
            m_reason = "operator not supported for integer arrayfun (only +, -, .*, "
                       "comparisons, logical, min, max, abs)";
            return false;
        }

        bool
        emitOperator(AbstractSyntaxTreePtr node, std::string& out)
        {
            int op = node->opNum;
            AbstractSyntaxTreePtr left = node->down;
            AbstractSyntaxTreePtr right = (left != nullptr) ? left->right : nullptr;

            const char* unsupported = nullptr;
            switch (op) {
            case OP_BRACKETS:
                unsupported = "a matrix or vector literal ('[...]')";
                break;
            case OP_BRACES:
            case OP_EMPTY_CELL:
                unsupported = "a cell array";
                break;
            case OP_EMPTY:
                unsupported = "an empty array";
                break;
            case OP_COLON:
                unsupported = "a range outside a 'for'";
                break;
            case OP_TRANSPOSE:
            case OP_DOT_TRANSPOSE:
                unsupported = "a transpose";
                break;
            case OP_DOT:
            case OP_DOTDYN:
                unsupported = "a field access";
                break;
            case OP_FUNCTION_HANDLE_ANONYMOUS:
            case OP_FUNCTION_HANDLE_NAMED:
                unsupported = "a function handle";
                break;
            default:
                break;
            }
            if (unsupported != nullptr) {
                m_reason = unsupported;
                return false;
            }
            if (m_integerMode) {
                if (left == nullptr) {
                    m_reason = "malformed operator";
                    return false;
                }
                return emitIntegerOperator(op, left, right, out);
            }

            // unary
            if (op == OP_UMINUS || op == OP_UPLUS || op == OP_NOT) {
                if (left == nullptr) {
                    m_reason = "malformed unary operator";
                    return false;
                }
                if (op == OP_NOT) {
                    out += "f32((";
                    if (!emit(left, out)) {
                        return false;
                    }
                    out += ") == 0.0)";
                    return true;
                }
                out += (op == OP_UMINUS) ? "(-(" : "((";
                if (!emit(left, out)) {
                    return false;
                }
                out += "))";
                return true;
            }
            if (left == nullptr || right == nullptr) {
                m_reason = "malformed binary operator";
                return false;
            }
            auto ar = arithmeticBinary.find(op);
            if (ar != arithmeticBinary.end()) {
                out += "((";
                if (!emit(left, out)) {
                    return false;
                }
                out += ") ";
                out += ar->second;
                out += " (";
                if (!emit(right, out)) {
                    return false;
                }
                out += "))";
                return true;
            }
            if (op == OP_LDIV || op == OP_DOT_LDIV) {
                // a \ b == b / a
                out += "((";
                if (!emit(right, out)) {
                    return false;
                }
                out += ") / (";
                if (!emit(left, out)) {
                    return false;
                }
                out += "))";
                return true;
            }
            if (op == OP_POWER || op == OP_MPOWER) {
                out += m_integerMode ? "pow((" : "nlsPower((";
                if (!emit(left, out)) {
                    return false;
                }
                out += "), (";
                if (!emit(right, out)) {
                    return false;
                }
                out += "))";
                return true;
            }
            auto rel = relationalBinary.find(op);
            if (rel != relationalBinary.end()) {
                out += "f32((";
                if (!emit(left, out)) {
                    return false;
                }
                out += ") ";
                out += rel->second;
                out += " (";
                if (!emit(right, out)) {
                    return false;
                }
                out += "))";
                return true;
            }
            if (op == OP_AND || op == OP_SAND || op == OP_OR || op == OP_SOR) {
                const char* logic = (op == OP_AND || op == OP_SAND) ? " && " : " || ";
                out += "f32(((";
                if (!emit(left, out)) {
                    return false;
                }
                out += ") != 0.0)";
                out += logic;
                out += "((";
                if (!emit(right, out)) {
                    return false;
                }
                out += ") != 0.0))";
                return true;
            }
            m_reason = "unsupported operator";
            return false;
        }

        std::set<std::string> m_locals;
        bool m_functionMode = false;
        bool m_usesRandom = false;
        std::unordered_map<std::string, size_t> m_parameterIndex;
        std::unordered_map<std::string, double> m_capturedScalars;
        std::unordered_map<std::string, size_t> m_constantIndex;
        std::vector<float> m_constants;
        std::string m_reason;
        bool m_integerMode = false;
        std::string m_lo;
        std::string m_hi;
    };
    //=============================================================================
    // Descend the parsed body (OP_BLOCK -> statement -> OP_ASSIGN) to the RHS.
    static AbstractSyntaxTreePtr
    findAssignmentRhs(AbstractSyntaxTreePtr node)
    {
        if (node == nullptr) {
            return nullptr;
        }
        if (node->type == non_terminal && node->opNum == OP_ASSIGN) {
            return (node->down != nullptr) ? node->down->right : nullptr;
        }
        AbstractSyntaxTreePtr fromDown = findAssignmentRhs(node->down);
        if (fromDown != nullptr) {
            return fromDown;
        }
        return findAssignmentRhs(node->right);
    }
    //=============================================================================
    static bool
    isBooleanRootOp(AbstractSyntaxTreePtr node)
    {
        if (node == nullptr || node->type != non_terminal) {
            return false;
        }
        switch (node->opNum) {
        case OP_LT:
        case OP_LEQ:
        case OP_GT:
        case OP_GEQ:
        case OP_EQ:
        case OP_NEQ:
        case OP_AND:
        case OP_SAND:
        case OP_OR:
        case OP_SOR:
        case OP_NOT:
            return true;
        default:
            return false;
        }
    }
    //=============================================================================
} // namespace
//=============================================================================
// Shared body: locate the RHS expression, collect scalar captures, then emit
// through `compiler` (already set to the float or integer mode by the caller).
static GpuExprCompileResult
compileWith(AnonymousMacroFunctionDef* def, bool integerMode, long lo, long hi)
{
    GpuExprCompileResult result;
    if (def == nullptr || def->isFunctionHandle()) {
        result.failureReason = "named function handle (no translatable body)";
        return result;
    }
    def->updateCode();
    if (def->code == nullptr) {
        result.failureReason = "body not available as AST";
        return result;
    }
    AbstractSyntaxTreePtr rhs = findAssignmentRhs(def->code);
    if (rhs == nullptr) {
        result.failureReason = "could not locate body expression";
        return result;
    }
    // eligible captured variables: real numeric scalars, inlined as constants
    std::unordered_map<std::string, double> capturedScalars;
    stringVector names = def->getVariableNames();
    std::vector<ArrayOf> values = def->getVariables();
    for (size_t k = 0; k < names.size() && k < values.size(); ++k) {
        const ArrayOf& v = values[k];
        if (v.isScalar() && !v.isComplex() && !v.isSparse()
            && (v.isNumeric() || v.dataClass() == NLS_LOGICAL)) {
            capturedScalars[names[k]] = v.asDoubleScalar();
        }
    }

    ExprCompiler compiler(def->getArguments(), capturedScalars);
    if (integerMode) {
        compiler.setIntegerMode(lo, hi);
    }
    std::string wgsl;
    if (!compiler.emit(rhs, wgsl)) {
        result.failureReason = compiler.reason();
        return result;
    }
    result.ok = true;
    result.wgslExpr = wgsl;
    result.constants = compiler.constants();
    result.parameterCount = def->getArguments().size();
    result.logicalResult = isBooleanRootOp(rhs);
    return result;
}
//=============================================================================
GpuExprCompileResult
GpuCompileAnonymousBody(AnonymousMacroFunctionDef* def)
{
    return compileWith(def, false, 0, 0);
}
//=============================================================================
GpuExprCompileResult
GpuCompileAnonymousBodyInteger(AnonymousMacroFunctionDef* def, long lo, long hi)
{
    return compileWith(def, true, lo, hi);
}
//=============================================================================
// Whole functions: scalar statements translated to a WGSL function.
//=============================================================================
namespace {
    //=============================================================================
    class FunctionCompiler
    {
    public:
        explicit FunctionCompiler(MacroFunctionDef* def) : m_def(def) { }

        GpuFunctionCompileResult
        compile()
        {
            GpuFunctionCompileResult result;
            if (m_def == nullptr || m_def->code == nullptr) {
                result.failureReason = L"the function has no body";
                return result;
            }
            for (const std::string& name : m_def->arguments) {
                if (name == "varargin") {
                    result.failureReason = L"'varargin'";
                    return result;
                }
                m_locals.insert(name);
            }
            for (const std::string& name : m_def->returnVals) {
                if (name == "varargout") {
                    result.failureReason = L"'varargout'";
                    return result;
                }
                m_locals.insert(name);
            }
            if (m_def->returnVals.empty()) {
                result.failureReason = L"a function without output";
                return result;
            }
            if (!collectLocals(m_def->code)) {
                result.failureReason = widen(m_reason);
                return result;
            }
            m_expr = std::make_unique<ExprCompiler>(
                stringVector(), std::unordered_map<std::string, double>());
            m_expr->setLocals(m_locals);
            std::string body;
            if (!emitBlock(m_def->code, 1, body)) {
                result.failureReason = widen(m_reason.empty() ? m_expr->reason() : m_reason);
                return result;
            }
            // every output must be assigned somewhere
            for (const std::string& name : m_def->returnVals) {
                if (m_assignments[name] == 0) {
                    result.failureReason = widen("the output '" + name + "' is never assigned");
                    return result;
                }
            }
            std::string outputs;
            std::string structure = "struct NlsOut {\n";
            for (size_t k = 0; k < m_def->returnVals.size(); ++k) {
                const std::string& name = m_def->returnVals[k];
                structure += "    o" + std::to_string(k) + " : f32,\n";
                outputs += (k == 0 ? "" : ", ") + std::string("v_") + name;
                result.logicalOutputs.push_back(m_assignments[name] == m_logicalAssignments[name]);
            }
            structure += "};\n";
            std::string function = "fn nlsBody(";
            for (size_t k = 0; k < m_def->arguments.size(); ++k) {
                function += (k == 0 ? "" : ", ") + std::string("a") + std::to_string(k) + " : f32";
            }
            function += ") -> NlsOut {\n";
            for (const std::string& name : m_locals) {
                std::string initial = "0.0";
                for (size_t k = 0; k < m_def->arguments.size(); ++k) {
                    if (m_def->arguments[k] == name) {
                        initial = "a" + std::to_string(k);
                    }
                }
                function += "    var v_" + name + " : f32 = " + initial + ";\n";
            }
            function += body;
            function += "    return NlsOut(" + outputs + ");\n}\n";
            result.ok = true;
            result.wgslFunction = structure + function;
            result.inputCount = m_def->arguments.size();
            result.outputCount = m_def->returnVals.size();
            result.usesRandom = m_expr->usesRandom();
            return result;
        }

    private:
        // the reasons are built from ASCII text and identifiers: widened here, once
        static std::wstring
        widen(const std::string& text)
        {
            return std::wstring(text.begin(), text.end());
        }

        static std::string
        indentation(int depth)
        {
            return std::string((size_t)depth * 4, ' ');
        }

        // the variables of the function: the arguments, the outputs and everything it assigns
        bool
        collectLocals(AbstractSyntaxTreePtr node)
        {
            for (; node != nullptr; node = node->right) {
                if (node->type == non_terminal && node->opNum == OP_ASSIGN && node->down != nullptr
                    && node->down->type == id_node && node->down->down == nullptr) {
                    m_locals.insert(node->down->text);
                }
                if (node->type == reserved_node && node->tokenNumber == NLS_KEYWORD_FOR
                    && node->down != nullptr && node->down->type == id_node) {
                    m_locals.insert(node->down->text);
                }
                if (!collectLocals(node->down)) {
                    return false;
                }
            }
            return true;
        }

        bool
        fail(const std::string& reason)
        {
            if (m_reason.empty()) {
                m_reason = reason;
            }
            return false;
        }

        bool
        condition(AbstractSyntaxTreePtr node, std::string& out)
        {
            std::string value;
            if (!m_expr->emit(node, value)) {
                return fail(m_expr->reason());
            }
            out += "(" + value + ") != 0.0";
            return true;
        }

        bool
        emitBlock(AbstractSyntaxTreePtr block, int depth, std::string& out)
        {
            if (block == nullptr) {
                return true;
            }
            if (block->opNum != OP_BLOCK) {
                return fail("an unexpected statement layout");
            }
            for (AbstractSyntaxTreePtr statement = block->down; statement != nullptr;
                statement = statement->right) {
                if (statement->isEmpty()) {
                    continue;
                }
                if (!emitStatement(statement->down, depth, out)) {
                    return false;
                }
            }
            return true;
        }

        bool
        emitStatement(AbstractSyntaxTreePtr node, int depth, std::string& out)
        {
            if (node == nullptr || node->isEmpty()) {
                return true;
            }
            std::string pad = indentation(depth);
            if (node->type == non_terminal && node->opNum == OP_ASSIGN) {
                AbstractSyntaxTreePtr lhs = node->down;
                if (lhs == nullptr || lhs->type != id_node || lhs->right == nullptr) {
                    return fail("an assignment form");
                }
                if (lhs->down != nullptr) {
                    return fail("an indexed assignment ('" + lhs->text + "(...) = ...')");
                }
                std::string value;
                if (!m_expr->emit(lhs->right, value)) {
                    return fail(m_expr->reason());
                }
                ++m_assignments[lhs->text];
                if (isBooleanRootOp(lhs->right) || isBooleanName(lhs->right)) {
                    ++m_logicalAssignments[lhs->text];
                }
                out += pad + "v_" + lhs->text + " = " + value + ";\n";
                return true;
            }
            if (node->type == non_terminal && node->opNum == OP_MULTICALL) {
                return fail("a multiple assignment ('[a, b] = ...')");
            }
            if (node->type != reserved_node) {
                return fail("a statement that is not an assignment");
            }
            switch (node->tokenNumber) {
            case NLS_KEYWORD_IF:
                return emitIf(node->down, depth, out);
            case NLS_KEYWORD_WHILE: {
                AbstractSyntaxTreePtr conditionNode = node->down;
                if (conditionNode == nullptr) {
                    return fail("an empty while");
                }
                std::string test;
                if (!condition(conditionNode, test)) {
                    return false;
                }
                out += pad + "while (" + test + ") {\n";
                if (!emitBlock(conditionNode->right, depth + 1, out)) {
                    return false;
                }
                out += pad + "}\n";
                return true;
            }
            case NLS_KEYWORD_FOR:
                return emitFor(node->down, depth, out);
            case NLS_KEYWORD_BREAK:
                out += pad + "break;\n";
                return true;
            case NLS_KEYWORD_CONTINUE:
                out += pad + "continue;\n";
                return true;
            case NLS_KEYWORD_RETURN: {
                std::string outputs;
                for (size_t k = 0; k < m_def->returnVals.size(); ++k) {
                    outputs += (k == 0 ? "" : ", ") + std::string("v_") + m_def->returnVals[k];
                }
                out += pad + "return NlsOut(" + outputs + ");\n";
                return true;
            }
            case NLS_KEYWORD_SWITCH:
                return fail("'switch'");
            case NLS_KEYWORD_TRY:
                return fail("'try'");
            default:
                return fail("a reserved statement");
            }
        }

        bool
        emitIf(AbstractSyntaxTreePtr conditioned, int depth, std::string& out)
        {
            if (conditioned == nullptr || conditioned->opNum != OP_CSTAT
                || conditioned->down == nullptr) {
                return fail("an if layout");
            }
            std::string pad = indentation(depth);
            std::string test;
            if (!condition(conditioned->down, test)) {
                return false;
            }
            out += pad + "if (" + test + ") {\n";
            if (!emitBlock(conditioned->down->right, depth + 1, out)) {
                return false;
            }
            out += pad + "}";
            AbstractSyntaxTreePtr elseBlock = nullptr;
            AbstractSyntaxTreePtr rest = conditioned->right;
            if (rest != nullptr && rest->opNum == OP_ELSEIFBLOCK) {
                for (AbstractSyntaxTreePtr current = rest->down; current != nullptr;
                    current = current->right) {
                    std::string elseTest;
                    if (current->down == nullptr || !condition(current->down, elseTest)) {
                        return false;
                    }
                    out += " else if (" + elseTest + ") {\n";
                    if (!emitBlock(current->down->right, depth + 1, out)) {
                        return false;
                    }
                    out += pad + "}";
                }
                elseBlock = rest->right;
            } else {
                elseBlock = rest;
            }
            if (elseBlock != nullptr && elseBlock->opNum == OP_BLOCK) {
                out += " else {\n";
                if (!emitBlock(elseBlock, depth + 1, out)) {
                    return false;
                }
                out += pad + "}";
            }
            out += "\n";
            return true;
        }

        // for k = a:b, a:s:b with scalar bounds: the count of iterations is computed once
        bool
        emitFor(AbstractSyntaxTreePtr variable, int depth, std::string& out)
        {
            if (variable == nullptr || variable->type != id_node || variable->down == nullptr
                || variable->down->opNum != OP_COLON || variable->down->down == nullptr) {
                return fail("a 'for' that does not loop over a range a:b or a:s:b");
            }
            AbstractSyntaxTreePtr range = variable->down;
            AbstractSyntaxTreePtr start = nullptr;
            AbstractSyntaxTreePtr step = nullptr;
            AbstractSyntaxTreePtr stop = nullptr;
            if (range->down->opNum == OP_COLON && range->down->type == non_terminal) {
                start = range->down->down;
                step = (start != nullptr) ? start->right : nullptr;
                stop = range->down->right;
            } else {
                start = range->down;
                stop = start->right;
            }
            if (start == nullptr || stop == nullptr) {
                return fail("a 'for' range form");
            }
            std::string startText;
            std::string stepText;
            std::string stopText;
            if (!m_expr->emit(start, startText) || !m_expr->emit(stop, stopText)
                || (step != nullptr && !m_expr->emit(step, stepText))) {
                return fail(m_expr->reason());
            }
            if (step == nullptr) {
                stepText = "f32(1.0)";
            }
            std::string pad = indentation(depth);
            std::string id = std::to_string(m_loopCount++);
            out += pad + "{\n";
            out += pad + "    let lo" + id + " : f32 = " + startText + ";\n";
            out += pad + "    let st" + id + " : f32 = " + stepText + ";\n";
            out += pad + "    let n" + id + " : u32 = nlsRangeCount(lo" + id + ", st" + id + ", "
                + stopText + ");\n";
            out += pad + "    for (var k" + id + " = 0u; k" + id + " < n" + id + "; k" + id + " = k"
                + id + " + 1u) {\n";
            out += pad + "        v_" + variable->text + " = lo" + id + " + f32(k" + id + ") * st"
                + id + ";\n";
            ++m_assignments[variable->text];
            if (!emitBlock(variable->right, depth + 2, out)) {
                return false;
            }
            out += pad + "    }\n";
            out += pad + "}\n";
            return true;
        }

        static bool
        isBooleanName(AbstractSyntaxTreePtr node)
        {
            if (node != nullptr && node->type == non_terminal && node->opNum == OP_RHS
                && node->down != nullptr) {
                node = node->down;
            }
            return node != nullptr && node->type == id_node && node->down == nullptr
                && (node->text == "true" || node->text == "false");
        }

        MacroFunctionDef* m_def;
        std::set<std::string> m_locals;
        std::unique_ptr<ExprCompiler> m_expr;
        std::unordered_map<std::string, int> m_assignments;
        std::unordered_map<std::string, int> m_logicalAssignments;
        std::string m_reason;
        int m_loopCount = 0;
    };
    //=============================================================================
} // namespace
//=============================================================================
GpuFunctionCompileResult
GpuCompileFunction(MacroFunctionDef* def)
{
    FunctionCompiler compiler(def);
    return compiler.compile();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
