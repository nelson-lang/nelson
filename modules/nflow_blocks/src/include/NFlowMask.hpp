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
// The mask of a block (a subsystem, a model reference once resolved):
//
//   params.mask = { type, description,
//                   parameters: [ { name, prompt, type, evaluate, tunable,
//                                   value, options } ],
//                   initialization, display }
//
// A block is masked when it has params.mask. Each mask parameter is a variable
// of the content of the block, scoped over the variables of its parent.
// The engine handles the evaluated "edit" parameters with a numeric value (a
// number, or a text that is a number). The other parameter types, a parameter
// that is not evaluated, a non-numeric value, the initialization code and the
// icon drawing keep their place in the format but stop the run with
// maskFeatureUnsupported.
//=============================================================================
#include <cerrno>
#include <cstdlib>
#include <string>
#include <utility>
#include <vector>
#include <nlohmann/json.hpp>
#include "FieldNames.hpp"
//=============================================================================
namespace nflow {
//=============================================================================
inline constexpr const char* kMask = "mask";
inline constexpr const char* kMaskParametersKey = "parameters";
inline constexpr const char* kMaskPrompt = "prompt";
inline constexpr const char* kMaskEvaluate = "evaluate";
inline constexpr const char* kMaskTunable = "tunable";
inline constexpr const char* kMaskValue = "value";
inline constexpr const char* kMaskOptions = "options";
inline constexpr const char* kMaskInitialization = "initialization";
inline constexpr const char* kMaskDisplay = "display";
inline constexpr const char* kMaskEdit = "edit";
//=============================================================================
inline const nlohmann::json*
blockMask(const nlohmann::json& params)
{
    if (!params.is_object()) {
        return nullptr;
    }
    auto it = params.find(kMask);
    if (it == params.end() || !it->is_object()) {
        return nullptr;
    }
    return &(*it);
}
//=============================================================================
// The numeric value of a mask parameter: a number, or a text that is a number.
inline bool
maskNumericValue(const nlohmann::json& value, double& out)
{
    if (value.is_number()) {
        out = value.get<double>();
        return true;
    }
    if (value.is_boolean()) {
        out = value.get<bool>() ? 1.0 : 0.0;
        return true;
    }
    if (value.is_string()) {
        const std::string text = value.get<std::string>();
        const char* begin = text.c_str();
        while (*begin == ' ' || *begin == '\t') {
            ++begin;
        }
        if (*begin == '\0') {
            return false;
        }
        char* end = nullptr;
        errno = 0;
        const double v = std::strtod(begin, &end);
        while (end != nullptr && (*end == ' ' || *end == '\t')) {
            ++end;
        }
        if (end == nullptr || *end != '\0' || errno == ERANGE) {
            return false;
        }
        out = v;
        return true;
    }
    return false;
}
//=============================================================================
// The (name, value) pairs of the mask parameters the engine handles; the others
// are left out (maskUnsupported names them).
inline std::vector<std::pair<std::string, double>>
maskValues(const nlohmann::json& params)
{
    std::vector<std::pair<std::string, double>> out;
    const nlohmann::json* mask = blockMask(params);
    if (mask == nullptr) {
        return out;
    }
    auto it = mask->find(kMaskParametersKey);
    if (it == mask->end() || !it->is_array()) {
        return out;
    }
    for (const nlohmann::json& p : *it) {
        if (!p.is_object() || !p.contains(kName) || !p[kName].is_string()) {
            continue;
        }
        if (p.contains(kType) && p[kType].is_string() && p[kType].get<std::string>() != kMaskEdit) {
            continue;
        }
        if (p.contains(kMaskEvaluate) && p[kMaskEvaluate].is_boolean()
            && !p[kMaskEvaluate].get<bool>()) {
            continue;
        }
        double v = 0.0;
        if (p.contains(kMaskValue) && maskNumericValue(p[kMaskValue], v)) {
            out.emplace_back(p[kName].get<std::string>(), v);
        }
    }
    return out;
}
//=============================================================================
// Empty when the engine handles the whole mask of the block, else the
// maskFeatureUnsupported diagnostic naming the first feature it does not.
inline std::string
maskUnsupported(const nlohmann::json& params, const std::string& blockId)
{
    const nlohmann::json* mask = blockMask(params);
    if (mask == nullptr) {
        return std::string();
    }
    const std::string head = "maskFeatureUnsupported: the mask of block '" + blockId + "' ";
    auto text = [&](const char* key) {
        auto it = mask->find(key);
        return (it != mask->end() && it->is_string()) ? it->get<std::string>() : std::string();
    };
    if (text(kMaskInitialization).find_first_not_of(" \t\r\n") != std::string::npos) {
        return head + "has initialization code, which this version does not run.";
    }
    if (text(kMaskDisplay).find_first_not_of(" \t\r\n") != std::string::npos) {
        return head + "draws its icon (display), which this version does not support.";
    }
    auto it = mask->find(kMaskParametersKey);
    if (it == mask->end() || !it->is_array()) {
        return std::string();
    }
    for (const nlohmann::json& p : *it) {
        if (!p.is_object()) {
            continue;
        }
        const std::string name
            = (p.contains(kName) && p[kName].is_string()) ? p[kName].get<std::string>() : "";
        const std::string what = head + "has the parameter '" + name + "', ";
        if (p.contains(kType) && p[kType].is_string() && p[kType].get<std::string>() != kMaskEdit) {
            return what + "of type '" + p[kType].get<std::string>()
                + "'; this version supports the 'edit' parameters only.";
        }
        if (p.contains(kMaskEvaluate) && p[kMaskEvaluate].is_boolean()
            && !p[kMaskEvaluate].get<bool>()) {
            return what
                + "which is not evaluated; this version supports evaluated parameters only.";
        }
        double v = 0.0;
        if (!p.contains(kMaskValue) || !maskNumericValue(p[kMaskValue], v)) {
            return what + "whose value is not a number; this version supports numeric values only.";
        }
    }
    return std::string();
}
//=============================================================================
// A mask of evaluated "edit" parameters, one for each (name, value) of scope
// (an object): the mask a resolved model reference gets for its arguments.
inline nlohmann::json
makeEditMask(const nlohmann::json& scope)
{
    nlohmann::json parameters = nlohmann::json::array();
    if (scope.is_object()) {
        for (const auto& [name, value] : scope.items()) {
            parameters.push_back({ { kName, name }, { kMaskPrompt, name }, { kType, kMaskEdit },
                { kMaskEvaluate, true }, { kMaskTunable, true }, { kMaskValue, value } });
        }
    }
    return nlohmann::json { { kMaskParametersKey, std::move(parameters) } };
}
//=============================================================================
} // namespace nflow
//=============================================================================
