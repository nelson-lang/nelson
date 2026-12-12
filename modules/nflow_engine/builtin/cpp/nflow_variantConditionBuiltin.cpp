//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nflow_variantConditionBuiltin.hpp"
#include "SimEngineStructural.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include <nlohmann/json.hpp>
#include <string>
#include <unordered_map>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
// [tf, message] = nelson.nflow.internal.variantCondition(condition, variablesJson)
//   Evaluates a variant control condition over the numeric variables of a
//   JSON object (name -> value). tf is false with a message when the
//   condition is invalid.
ArrayOfVector
nflow_variantConditionBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 2);
    const std::string condition = argIn[0].asUtf8String();
    const std::string text = argIn[1].asUtf8String();
    std::unordered_map<std::string, double> vars;
    std::string message;
    bool tf = false;
    try {
        const nlohmann::json j
            = text.empty() ? nlohmann::json::object() : nlohmann::json::parse(text);
        if (j.is_object()) {
            for (const auto& [k, v] : j.items()) {
                if (v.is_number()) {
                    vars[k] = v.get<double>();
                } else if (v.is_boolean()) {
                    vars[k] = v.get<bool>() ? 1.0 : 0.0;
                }
            }
        }
        tf = NFlow::evalVariantCondition(condition, vars);
    } catch (const std::exception& ex) {
        tf = false;
        message = ex.what();
        if (message.empty()) {
            message = "invalid condition";
        }
    }
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(tf);
    retval << ArrayOf::characterArray(message);
    return retval;
}
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
