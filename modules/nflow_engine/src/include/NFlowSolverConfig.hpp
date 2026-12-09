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
#include <cmath>
#include <string>
#include <vector>
#include <nlohmann/json.hpp>
//=============================================================================
// Solver configuration parameters of the de facto standard that a model stores
// as optional root fields (absent = default). One table drives set_param /
// get_param (parameter name <-> JSON key, text -> JSON value) and the run-time
// validation (a wrong value is an error naming the field, never a silent
// default). The older keys (relTol, absTol, maxStep, minStep, initialStep,
// zeroCrossControl) keep their dedicated code.
//=============================================================================
namespace Nelson {
//=============================================================================
namespace NFlow {
    //=============================================================================
    enum class SolverConfigKind
    {
        Integer, // integer in [minValue, maxValue]
        PositiveNumber, // finite number > 0
        Choice, // one of `choices`
        TimeVector // array of finite numbers (a scalar is accepted as one value)
    };
    //=============================================================================
    struct SolverConfigKey
    {
        const char* param; // set_param / get_param name
        const char* json; // model root field
        SolverConfigKind kind;
        double minValue;
        double maxValue;
        std::vector<std::string> choices;
        const char* defaultText; // get_param value when the field is absent
    };
    //=============================================================================
    inline const std::vector<SolverConfigKey>&
    solverConfigKeys()
    {
        static const std::vector<SolverConfigKey> keys = {
            // Maximum order of the variable-order BDF solver (ode15s).
            { "MaxOrder", "maxOrder", SolverConfigKind::Integer, 1, 5, {}, "5" },
            // Jacobian of the implicit solvers: dense or sparse (KLU) finite
            // differences. The analytical variants need block Jacobians.
            { "SolverJacobianMethodControl", "solverJacobianMethodControl",
                SolverConfigKind::Choice, 0, 0,
                { "auto", "SparsePerturbation", "FullPerturbation" }, "auto" },
            // Zero crossings: consecutive crossings closer than
            // ConsecutiveZCsStepRelTol * max(1, |t|) count as one chattering
            // sequence; more than MaxConsecutiveZCs of them trigger the
            // MaxConsecutiveZCsMsg diagnostic.
            { "MaxConsecutiveZCs", "maxConsecutiveZCs", SolverConfigKind::Integer, 1, 1e9, {},
                "1000" },
            { "ConsecutiveZCsStepRelTol", "consecutiveZCsStepRelTol",
                SolverConfigKind::PositiveNumber, 0, 0, {}, "2.8421709430404007e-13" },
            { "MaxConsecutiveZCsMsg", "maxConsecutiveZCsMsg", SolverConfigKind::Choice, 0, 0,
                { "none", "warning", "error" }, "error" },
            // Steps taken at MinStep although the error control wanted less:
            // accepted up to this many in a row, then the run stops. Absent: the
            // first such step stops the run.
            { "MaxConsecutiveMinStep", "maxConsecutiveMinStep", SolverConfigKind::Integer, 1, 1e9,
                {}, "1" },
            // Zero-crossing location by the fixed-step solvers.
            { "EnableFixedStepZeroCrossing", "enableFixedStepZeroCrossing",
                SolverConfigKind::Choice, 0, 0, { "on", "off" }, "on" },
            // Output points of a variable-step run.
            { "OutputOption", "outputOption", SolverConfigKind::Choice, 0, 0,
                { "RefineOutputTimes", "AdditionalOutputTimes", "SpecifiedOutputTimes" },
                "SpecifiedOutputTimes" },
            { "OutputTimes", "outputTimes", SolverConfigKind::TimeVector, 0, 0, {}, "[]" },
            { "Refine", "refine", SolverConfigKind::Integer, 1, 1e6, {}, "1" },
        };
        return keys;
    }
    //=============================================================================
    inline const SolverConfigKey*
    findSolverConfigKeyByParam(const std::string& param)
    {
        for (const SolverConfigKey& k : solverConfigKeys()) {
            if (param == k.param) {
                return &k;
            }
        }
        return nullptr;
    }
    //=============================================================================
    inline std::string
    solverConfigChoicesText(const SolverConfigKey& k)
    {
        std::string text;
        for (size_t i = 0; i < k.choices.size(); ++i) {
            if (i > 0) {
                text += (i + 1 == k.choices.size()) ? " or " : ", ";
            }
            text += "'" + k.choices[i] + "'";
        }
        return text;
    }
    //=============================================================================
    // Expected-value text of a key, for the diagnostics.
    inline std::string
    solverConfigExpectation(const SolverConfigKey& k)
    {
        switch (k.kind) {
        case SolverConfigKind::Integer: {
            std::string text = "an integer greater than or equal to "
                + std::to_string(static_cast<long long>(k.minValue));
            if (k.maxValue < 1e9) {
                text = "an integer from " + std::to_string(static_cast<long long>(k.minValue))
                    + " to " + std::to_string(static_cast<long long>(k.maxValue));
            }
            return text;
        }
        case SolverConfigKind::PositiveNumber:
            return "a number greater than 0";
        case SolverConfigKind::Choice:
            return solverConfigChoicesText(k);
        default:
            return "a vector of times";
        }
    }
    //=============================================================================
    // True when `v` is a valid stored value of key `k`.
    inline bool
    isValidSolverConfigValue(const SolverConfigKey& k, const nlohmann::json& v)
    {
        switch (k.kind) {
        case SolverConfigKind::Integer: {
            if (!v.is_number()) {
                return false;
            }
            const double d = v.get<double>();
            return std::isfinite(d) && d == std::floor(d) && d >= k.minValue && d <= k.maxValue;
        }
        case SolverConfigKind::PositiveNumber:
            return v.is_number() && std::isfinite(v.get<double>()) && v.get<double>() > 0.0;
        case SolverConfigKind::Choice:
            if (!v.is_string()) {
                return false;
            }
            for (const std::string& c : k.choices) {
                if (v.get<std::string>() == c) {
                    return true;
                }
            }
            return false;
        default:
            if (v.is_number()) {
                return std::isfinite(v.get<double>());
            }
            if (!v.is_array()) {
                return false;
            }
            for (const auto& e : v) {
                if (!e.is_number() || !std::isfinite(e.get<double>())) {
                    return false;
                }
            }
            return true;
        }
    }
    //=============================================================================
    // Run-time check of every present key: "" when valid, else the error text.
    inline std::string
    solverConfigError(const nlohmann::json& diagram)
    {
        for (const SolverConfigKey& k : solverConfigKeys()) {
            if (!diagram.contains(k.json) || diagram[k.json].is_null()) {
                continue;
            }
            if (!isValidSolverConfigValue(k, diagram[k.json])) {
                return std::string("'") + k.json + "' must be " + solverConfigExpectation(k);
            }
        }
        return std::string();
    }
    //=============================================================================
    // set_param text -> stored JSON value; false with `err` when invalid.
    inline bool
    parseSolverConfigText(
        const SolverConfigKey& k, const std::string& text, nlohmann::json& out, std::string& err)
    {
        const std::string invalid = "Model parameter '" + std::string(k.param) + "' must be "
            + solverConfigExpectation(k) + ".";
        if (k.kind == SolverConfigKind::Choice) {
            out = text;
        } else if (k.kind == SolverConfigKind::TimeVector) {
            // "[0 0.5 1]", "[0, 0.5, 1]", "0.5" or "[]".
            std::string s = text;
            for (char& c : s) {
                if (c == '[' || c == ']' || c == ',' || c == ';') {
                    c = ' ';
                }
            }
            out = nlohmann::json::array();
            size_t pos = 0;
            while (pos < s.size()) {
                while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t')) {
                    ++pos;
                }
                if (pos >= s.size()) {
                    break;
                }
                size_t used = 0;
                double d = 0.0;
                try {
                    d = std::stod(s.substr(pos), &used);
                } catch (...) {
                    err = invalid;
                    return false;
                }
                if (used == 0) {
                    err = invalid;
                    return false;
                }
                out.push_back(d);
                pos += used;
            }
        } else {
            try {
                size_t used = 0;
                const double d = std::stod(text, &used);
                if (used != text.size()) {
                    err = invalid;
                    return false;
                }
                if (k.kind == SolverConfigKind::Integer && d == std::floor(d)) {
                    out = static_cast<long long>(d);
                } else {
                    out = d;
                }
            } catch (...) {
                err = invalid;
                return false;
            }
        }
        if (!isValidSolverConfigValue(k, out)) {
            err = invalid;
            return false;
        }
        return true;
    }
    //=============================================================================
    // Typed readers (absent or invalid -> fallback).
    inline double
    solverConfigNumber(const nlohmann::json& diagram, const char* json, double fallback)
    {
        if (diagram.contains(json) && diagram[json].is_number()) {
            return diagram[json].get<double>();
        }
        return fallback;
    }
    inline std::string
    solverConfigString(const nlohmann::json& diagram, const char* json, const std::string& fallback)
    {
        if (diagram.contains(json) && diagram[json].is_string()) {
            return diagram[json].get<std::string>();
        }
        return fallback;
    }
    inline std::vector<double>
    solverConfigTimes(const nlohmann::json& diagram, const char* json)
    {
        std::vector<double> out;
        if (!diagram.contains(json)) {
            return out;
        }
        const nlohmann::json& v = diagram[json];
        if (v.is_number()) {
            out.push_back(v.get<double>());
        } else if (v.is_array()) {
            for (const auto& e : v) {
                if (e.is_number()) {
                    out.push_back(e.get<double>());
                }
            }
        }
        return out;
    }
    //=============================================================================
} // namespace NFlow
//=============================================================================
} // namespace Nelson
//=============================================================================
