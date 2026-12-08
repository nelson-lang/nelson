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
#include "nlsNflow_engine_exports.h"
#include <nlohmann/json.hpp>
#include <string>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// The format generation this version reads and writes. nflow-3 is the format
// of Nelson 2.0.0 and is frozen: a later generation reads it through a
// migration step (see migrateDiagram).
inline constexpr const char* kCurrentDiagramFormat = "nflow-3";
//=============================================================================
// Why the "format" of a document is not read.
enum class DiagramFormatRefusal
{
    None, // the current format, a format with a migration step, or no format
    Retired, // a development format of NFlow (nflow-1, nflow-2, nblock-1)
    ReusableBlock, // nblock-2: a reusable block (.nblock), not a model
    Unknown // any other value, for example a format of a later version
};
//=============================================================================
// The refusal for the "format" of a document; format receives its value (the
// JSON text when it is not a string, empty when the document has none).
NLSNFLOW_ENGINE_IMPEXP DiagramFormatRefusal
diagramFormatRefusal(const nlohmann::json& document, std::string& format);
//=============================================================================
// The English message of a refusal (empty for DiagramFormatRefusal::None).
NLSNFLOW_ENGINE_IMPEXP std::string
diagramFormatRefusalMessage(DiagramFormatRefusal refusal, const std::string& format);
//=============================================================================
// The single entry point of format migration. Brings a document to the
// current format, in place, by the steps of the version table (none yet:
// nflow-3 is the current format; the next generation adds its
// nflow-3 -> nflow-4 step there). A document without "format" (a structure
// built by a script, an importer) is a current document, left as it is.
// Returns false, with the message in error, when the format is refused
// (see diagramFormatRefusal); the document is then unchanged.
NLSNFLOW_ENGINE_IMPEXP bool
migrateDiagram(nlohmann::json& document, std::string& error);
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
