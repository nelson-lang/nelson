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
#include "Error.hpp"
#include "ErrorID.hpp"
#include "NFlowFormatMigration.hpp"
#include <nlohmann/json.hpp>
#include <string>
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
// Raises the error of a model document whose "format" NFlow does not read
// (see NFlow::diagramFormatRefusal); returns when the format is read.
inline void
raiseIfUnsupportedFormat(const nlohmann::json& document)
{
    std::string format;
    switch (NFlow::diagramFormatRefusal(document, format)) {
    case NFlow::DiagramFormatRefusal::Retired:
        Error("Nelson:nflow_engine:unsupportedFormatVersion",
            "Format '%s' is no longer read: NFlow reads nflow-3 files.", format);
        break;
    case NFlow::DiagramFormatRefusal::ReusableBlock:
        Error("Nelson:nflow_engine:unsupportedFormatVersion:reusableBlock",
            "'%s' describes a reusable block (.nblock), not a model; use it from the block "
            "library instead.",
            format);
        break;
    case NFlow::DiagramFormatRefusal::Unknown:
        Error("Nelson:nflow_engine:unsupportedFormatVersion:newer",
            "Format '%s' is not read by this version of NFlow, which reads nflow-3 files; the "
            "file was probably written by a newer version.",
            format);
        break;
    case NFlow::DiagramFormatRefusal::None:
    default:
        break;
    }
}
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
