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
#include <vector>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
using json = nlohmann::json;
//=============================================================================
namespace {
    //=========================================================================
    // One step of the version table: a document of format `from` becomes a
    // document of format `to`.
    struct MigrationStep
    {
        const char* from;
        const char* to;
        void (*apply)(json& document);
    };
    //=========================================================================
    // The version table, oldest step first. Empty: nflow-3 is the first
    // format generation NFlow reads (the development formats nflow-1 and
    // nflow-2 are refused). The next generation adds here its step
    // { "nflow-3", "nflow-4", migrateNflow3ToNflow4 }, tested on the frozen
    // nflow-3 golden files (nflow_engine/tests/golden_format).
    const std::vector<MigrationStep>&
    migrationSteps()
    {
        static const std::vector<MigrationStep> steps;
        return steps;
    }
    //=========================================================================
    const MigrationStep*
    stepFrom(const std::string& format)
    {
        for (const MigrationStep& step : migrationSteps()) {
            if (format == step.from) {
                return &step;
            }
        }
        return nullptr;
    }
    //=========================================================================
} // namespace
//=============================================================================
DiagramFormatRefusal
diagramFormatRefusal(const json& document, std::string& format)
{
    format.clear();
    if (!document.is_object() || !document.contains("format")) {
        return DiagramFormatRefusal::None;
    }
    const json& value = document["format"];
    if (!value.is_string()) {
        format = value.dump();
        return DiagramFormatRefusal::Unknown;
    }
    format = value.get<std::string>();
    if (format == kCurrentDiagramFormat || stepFrom(format) != nullptr) {
        return DiagramFormatRefusal::None;
    }
    if (format == "nflow-1" || format == "nflow-2" || format == "nblock-1") {
        return DiagramFormatRefusal::Retired;
    }
    if (format == "nblock-2") {
        return DiagramFormatRefusal::ReusableBlock;
    }
    return DiagramFormatRefusal::Unknown;
}
//=============================================================================
std::string
diagramFormatRefusalMessage(DiagramFormatRefusal refusal, const std::string& format)
{
    switch (refusal) {
    case DiagramFormatRefusal::Retired:
        return "Format '" + format + "' is no longer read: NFlow reads " + kCurrentDiagramFormat
            + " files.";
    case DiagramFormatRefusal::ReusableBlock:
        return "'" + format
            + "' describes a reusable block (.nblock), not a model; use it from the block "
              "library instead.";
    case DiagramFormatRefusal::Unknown:
        return "Format '" + format + "' is not read by this version of NFlow, which reads "
            + kCurrentDiagramFormat + " files; the file was probably written by a newer version.";
    case DiagramFormatRefusal::None:
    default:
        return {};
    }
}
//=============================================================================
bool
migrateDiagram(json& document, std::string& error)
{
    std::string format;
    const DiagramFormatRefusal refusal = diagramFormatRefusal(document, format);
    if (refusal != DiagramFormatRefusal::None) {
        error = diagramFormatRefusalMessage(refusal, format);
        return false;
    }
    if (format.empty()) {
        return true;
    }
    while (format != kCurrentDiagramFormat) {
        const MigrationStep* step = stepFrom(format);
        if (step == nullptr) {
            error = diagramFormatRefusalMessage(DiagramFormatRefusal::Unknown, format);
            return false;
        }
        step->apply(document);
        format = step->to;
        document["format"] = format;
    }
    return true;
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
