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
// One spelling only: the historic NFlow blocks accept the parameter names and
// values of the de facto standard, and nothing else. There is no alias and no
// internal normalisation.
//
// The historic spellings listed here serve one purpose only: a model that
// still carries a historic spelling is refused before it runs (simulation,
// code generation, NFlow.validate) with an error that names the expected
// value. There is no conversion.
//=============================================================================
#include <string>
#include <utility>
#include <vector>
#include <nlohmann/json.hpp>
#include "FieldNames.hpp"
//=============================================================================
namespace nflow {
//=============================================================================
struct HistoricParamValue
{
    const char* type; // block type (current name)
    const char* param; // parameter name
    const char* from; // historic value
    const char* to; // value of the de facto standard
};
//=============================================================================
inline const std::vector<HistoricParamValue>&
historicParamValues()
{
    static const std::vector<HistoricParamValue> table = {
        // Switch Criteria. 'ne' compared the control input with Threshold;
        // 'u2 ~= 0' compares it with 0 (see standardSpellingHint).
        { "Switch", kCondition, "ge", kCriteriaGe },
        { "Switch", kCondition, "gt", kCriteriaGt },
        { "Switch", kCondition, "ne", kCriteriaNe },
        // Comparison operators.
        { "RelationalOperator", kOperator, "ge", kRelopGe },
        { "RelationalOperator", kOperator, "gt", kRelopGt },
        { "RelationalOperator", kOperator, "le", kRelopLe },
        { "RelationalOperator", kOperator, "lt", kRelopLt },
        { "RelationalOperator", kOperator, "eq", kRelopEq },
        { "RelationalOperator", kOperator, "ne", kRelopNe },
        { "RelationalOperator", kOperator, "!=", kRelopNe },
        { "CompareToConstant", kRelop, "ge", kRelopGe },
        { "CompareToConstant", kRelop, "gt", kRelopGt },
        { "CompareToConstant", kRelop, "le", kRelopLe },
        { "CompareToConstant", kRelop, "lt", kRelopLt },
        { "CompareToConstant", kRelop, "eq", kRelopEq },
        { "CompareToConstant", kRelop, "ne", kRelopNe },
        { "CompareToConstant", kRelop, "!=", kRelopNe },
        { "CompareToZero", kRelop, "ge", kRelopGe },
        { "CompareToZero", kRelop, "gt", kRelopGt },
        { "CompareToZero", kRelop, "le", kRelopLe },
        { "CompareToZero", kRelop, "lt", kRelopLt },
        { "CompareToZero", kRelop, "eq", kRelopEq },
        { "CompareToZero", kRelop, "ne", kRelopNe },
        { "CompareToZero", kRelop, "!=", kRelopNe },
        // Logical operator.
        { "Logic", kOperator, "XNOR", "NXOR" },
    };
    return table;
}
//=============================================================================
// The value of the de facto standard for a historic value, or "".
inline std::string
standardParamValue(const std::string& type, const std::string& param, const std::string& value)
{
    for (const auto& e : historicParamValues()) {
        if (type == e.type && param == e.param && value == e.from) {
            return e.to;
        }
    }
    return {};
}
//=============================================================================
struct HistoricParamName
{
    const char* type;
    const char* from;
    const char* to;
};
//=============================================================================
inline const std::vector<HistoricParamName>&
historicParamNames()
{
    static const std::vector<HistoricParamName> table = {
        { "Relay", "uHigh", kOnSwitchValue },
        { "Relay", "uLow", kOffSwitchValue },
        { "Relay", "yHigh", kOnOutputValue },
        { "Relay", "yLow", kOffOutputValue },
    };
    return table;
}
//=============================================================================
// The parameter name of the de facto standard for a historic name, or "".
inline std::string
standardParamName(const std::string& type, const std::string& param)
{
    for (const auto& e : historicParamNames()) {
        if (type == e.type && param == e.from) {
            return e.to;
        }
    }
    return {};
}
//=============================================================================
// Math functions that NFlow offered and that are other blocks in the de facto
// standard: the block type to use ("Trigonometry", "Sqrt" or "Signum"), or ""
// for any other name.
inline std::string
mathFunctionBlock(const std::string& fn)
{
    static const char* trig[]
        = { "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh" };
    for (const char* t : trig) {
        if (fn == t) {
            return "Trigonometry";
        }
    }
    if (fn == "sqrt") {
        return "Sqrt";
    }
    if (fn == "sign") {
        return "Signum";
    }
    return {};
}
//=============================================================================
// The comparison blocks name their operator Operator (RelationalOperator) or
// relop (CompareToConstant, CompareToZero); "" for another type.
inline const char*
comparisonOperatorParam(const std::string& type)
{
    if (type == "RelationalOperator") {
        return kOperator;
    }
    if (type == "CompareToConstant" || type == "CompareToZero") {
        return kRelop;
    }
    return "";
}
//=============================================================================
// The enumerated parameters whose value is checked before a run against the
// values of the library manifest (paramSpecs).
inline const std::vector<std::pair<const char*, const char*>>&
standardEnumParams()
{
    static const std::vector<std::pair<const char*, const char*>> table = {
        { "Switch", kCondition },
        { "RelationalOperator", kOperator },
        { "CompareToConstant", kRelop },
        { "CompareToZero", kRelop },
        { "Logic", kOperator },
        { "Math", "Function" },
        { "Trigonometry", "Function" },
        { "Sqrt", "Function" },
        { "Rounding", kOperator },
        { "MinMax", "Function" },
        { "Lookup_n-D", "InterpMethod" },
        { "Lookup_n-D", "ExtrapMethod" },
    };
    return table;
}
//=============================================================================
// How to write a value that is not one of the standard: "use 'u2 >= Threshold'"
// for a historic value, "use a Trigonometry block (Function 'sin')" for a
// function that is another block of the standard, or "".
inline std::string
standardSpellingHint(const std::string& type, const std::string& param, const std::string& value)
{
    if (type == "Math" && param == "Function") {
        const std::string block = mathFunctionBlock(value);
        if (block == "Trigonometry") {
            return "it is not a Math function of the de facto standard: use a Trigonometry block "
                   "with Function '"
                + value + "'";
        }
        if (block == "Sqrt") {
            return "it is not a Math function of the de facto standard: use a Sqrt block";
        }
        if (block == "Signum") {
            return "it is not a Math function of the de facto standard: use a Signum block";
        }
    }
    const std::string to = standardParamValue(type, param, value);
    if (to.empty()) {
        return {};
    }
    if (type == "Switch" && value == "ne") {
        return "use '" + to
            + "' (it compares the control input with 0, not with Threshold: with a Threshold "
              "other than 0, subtract it from the control input first)";
    }
    return "use '" + to + "'";
}
//=============================================================================
// The first parameter of a block that is not spelled as in the de facto
// standard, as a message, or "" when the block is fine. paramSpecs is the
// block's entry of the library manifest (the allowed values of its
// enumerated parameters); id names the block in the message.
inline std::string
standardSpellingError(const std::string& id, const std::string& type, const nlohmann::json& params,
    const nlohmann::json& paramSpecs)
{
    if (!params.is_object()) {
        return {};
    }
    const std::string subject = "block '" + id + "' (" + type + ")";
    for (const auto& e : historicParamNames()) {
        if (type == e.type && params.contains(e.from)) {
            return "parameter '" + std::string(e.from) + "' of " + subject
                + " is not a parameter of the de facto standard: use '" + e.to + "'.";
        }
    }
    const std::string opParam = comparisonOperatorParam(type);
    if (!opParam.empty() && params.contains(kCondition)) {
        return "parameter '" + std::string(kCondition) + "' of " + subject
            + " is not a parameter of this block: give the comparison in '" + opParam + "'.";
    }
    for (const auto& [t, p] : standardEnumParams()) {
        if (type != t) {
            continue;
        }
        auto it = params.find(p);
        if (it == params.end() || !it->is_string()) {
            continue;
        }
        const std::string value = it->get<std::string>();
        if (!paramSpecs.is_object() || !paramSpecs.contains(p)) {
            continue;
        }
        const nlohmann::json& spec = paramSpecs[p];
        if (!spec.is_object() || !spec.contains("values") || !spec["values"].is_array()) {
            continue;
        }
        std::string list;
        bool known = false;
        for (const auto& v : spec["values"]) {
            if (!v.is_string()) {
                continue;
            }
            if (v.get<std::string>() == value) {
                known = true;
                break;
            }
            list += (list.empty() ? "'" : ", '") + v.get<std::string>() + "'";
        }
        if (known) {
            continue;
        }
        const std::string hint = standardSpellingHint(type, p, value);
        return "parameter '" + std::string(p) + "' of " + subject + " is '" + value + "'"
            + (hint.empty() ? std::string() : ": " + hint) + ". Expected one of " + list + ".";
    }
    return {};
}
//=============================================================================
} // namespace nflow
//=============================================================================
