//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NFlowFormatMigration.hpp"
#include "FieldNames.hpp"
#include <string>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
using json = nlohmann::json;
//=============================================================================
namespace {
    //=========================================================================
    // nflow-2 frequencies (Hz) to nflow-3, at every subsystem level.
    void
    migrateSineFrequency(json& diagram)
    {
        if (!diagram.is_object() || !diagram.contains(nflow::kBlocks)
            || !diagram[nflow::kBlocks].is_array()) {
            return;
        }
        constexpr double twoPi = 2.0 * 3.14159265358979323846;
        for (auto& b : diagram[nflow::kBlocks]) {
            if (!b.is_object() || !b.contains("params") || !b["params"].is_object()) {
                continue;
            }
            json& params = b["params"];
            const bool isSine = b.contains("type") && b["type"].is_string()
                && b["type"].get<std::string>() == "sine";
            if (isSine && params.contains(nflow::kFreq)) {
                json& f = params[nflow::kFreq];
                if (f.is_number()) {
                    f = twoPi * f.get<double>();
                } else if (f.is_string()
                    && f.get<std::string>().find_first_not_of(" \t") != std::string::npos) {
                    f = "2*pi*(" + f.get<std::string>() + ")";
                }
            }
            // A Signal Generator gives its Frequency in Hz in nflow-2: nflow-3
            // keeps the value and states the unit (Units, "rad/sec" by default).
            const bool isSignalGenerator = b.contains("type") && b["type"].is_string()
                && b["type"].get<std::string>() == "signalGenerator";
            if (isSignalGenerator && !params.contains("Units")) {
                params["Units"] = "Hertz";
            }
            if (params.contains("subsystem")) {
                migrateSineFrequency(params["subsystem"]);
            }
            if (params.contains("Variants") && params["Variants"].is_array()) {
                for (auto& choice : params["Variants"]) {
                    if (choice.is_object() && choice.contains("subsystem")) {
                        migrateSineFrequency(choice["subsystem"]);
                    }
                }
            }
        }
    }
    //=========================================================================
} // namespace
//=============================================================================
bool
migrateLegacyDiagram(json& diagram)
{
    if (!diagram.is_object()) {
        return false;
    }
    std::string fmt;
    if (diagram.contains("format")) {
        if (!diagram["format"].is_string()) {
            return false;
        }
        fmt = diagram["format"].get<std::string>();
    }
    if (!fmt.empty() && fmt != "nflow-2") {
        return false;
    }
    migrateSineFrequency(diagram);
    diagram["format"] = "nflow-3";
    return true;
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
