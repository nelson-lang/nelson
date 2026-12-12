//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nflow_migrateFormatBuiltin.hpp"
#include "NFlowFormatErrors.hpp"
#include "NFlowFormatMigration.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include <nlohmann/json.hpp>
#include <string>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
// documentText = nelson.nflow.internal.migrateFormat(documentText)
//   Brings a model document (JSON text) to the current format, as loading it
//   does (NFlow::migrateDiagram). A format NFlow does not read raises
//   Nelson:nflow_engine:unsupportedFormatVersion (or its :reusableBlock /
//   :newer variants). A current document, one without "format", and text that
//   is not JSON are returned as they are.
ArrayOfVector
nflow_migrateFormatBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    const std::string documentText = argIn[0].asUtf8String();
    nlohmann::json document;
    try {
        document = nlohmann::json::parse(documentText);
    } catch (const std::exception&) {
        retval << argIn[0];
        return retval;
    }
    raiseIfUnsupportedFormat(document);
    const std::string format
        = document.is_object() && document.contains("format") && document["format"].is_string()
        ? document["format"].get<std::string>()
        : std::string();
    if (format.empty() || format == NFlow::kCurrentDiagramFormat) {
        retval << argIn[0];
        return retval;
    }
    std::string error;
    if (!NFlow::migrateDiagram(document, error)) {
        raiseIfUnsupportedFormat(document);
    }
    retval << ArrayOf::characterArray(document.dump());
    return retval;
}
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
