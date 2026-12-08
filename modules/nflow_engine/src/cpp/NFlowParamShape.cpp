//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NFlowParamShape.hpp"
#include "NFlowBlockCatalog.hpp"
#include "ExprEngine.hpp"
#include "NFlowCodegenHelpers.hpp"
#include <cmath>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
using json = nlohmann::json;
using VarMap = std::unordered_map<std::string, double>;
//=============================================================================
bool
isExpressionParam(const std::string& type, const std::string& name)
{
    const BlockCatalogEntry* entry = NFlowBlockCatalog::instance().find(type);
    if (entry == nullptr) {
        return false;
    }
    if (entry->paramSpecs.is_object() && !entry->paramSpecs.empty()) {
        auto spec = entry->paramSpecs.find(name);
        return spec != entry->paramSpecs.end() && spec->is_object()
            && spec->value("kind", std::string()) == "expression";
    }
    if (!entry->defaultParams.is_object()) {
        return false;
    }
    auto def = entry->defaultParams.find(name);
    return def != entry->defaultParams.end() && def->is_number();
}
//=============================================================================
bool
expressionResolves(const std::string& text, const VarMap& variables)
{
    // A scalar first, as the scalar readers resolve it (pi, e, inf, a
    // variable, an expression); then an array value. NaN is not a value.
    if (nflow::resolvesNumeric(json(text), variables)) {
        return true;
    }
    if (text.find_first_not_of(" \t\r\n") == std::string::npos) {
        return false;
    }
    try {
        const ExprArray a = evalExpressionArray(text, variables);
        for (double v : a.data) {
            if (std::isnan(v)) {
                return false;
            }
        }
        return !a.data.empty();
    } catch (const std::exception&) {
        return false;
    }
}
//=============================================================================
bool
isAutomaticParamText(const std::string& text)
{
    std::string compact;
    for (char c : text) {
        if (c != ' ' && c != '\t' && c != '\r' && c != '\n') {
            compact.push_back(c);
        }
    }
    return compact.empty() || compact == "[]";
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
