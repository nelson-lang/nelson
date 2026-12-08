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
#include "FieldNames.hpp"
#include "NFlowCodegenHelpers.hpp"
#include <string>
//=============================================================================
namespace nflow {
//=============================================================================
// Sum, Product and MinMax with a single input reduce over the elements of that
// input and give a scalar, as in the de facto standard: Sum with Inputs "+"
// (or "|+", or 1), Product with Inputs "*" (or 1, element-wise multiplication),
// MinMax with Inputs 1. With two or more inputs they work element-wise.
inline bool
isElementReduction(const std::string& type, const json& params)
{
    if (type != "Sum" && type != "Product" && type != "MinMax") {
        return false;
    }
    if (!params.is_object()) {
        return false;
    }
    auto it = params.find(kSumInputs);
    if (it == params.end()) {
        return false;
    }
    if (it->is_number()) {
        return it->get<double>() == 1.0;
    }
    if (!it->is_string()) {
        return false;
    }
    std::string text;
    for (char c : it->get<std::string>()) {
        if (c != ' ' && c != '\t') {
            text.push_back(c);
        }
    }
    if (text == "1") {
        return true;
    }
    if (type == "MinMax") {
        return false;
    }
    if (type == "Product") {
        const std::string mode = jstr(params, "Multiplication");
        if (mode == "Matrix(*)" || mode == "matrix") {
            return false;
        }
        return operatorList(params) == "*";
    }
    return operatorList(params) == "+";
}
//=============================================================================
} // namespace nflow
//=============================================================================
