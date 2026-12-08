//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nflow_validateBuiltin.hpp"
#include "NFlowSchemaValidator.hpp"
#include "NFlowBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include <nlohmann/json.hpp>
#include <string>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
// findingsJson = __nflow_validate__(documentText, schemaText)
//   Checks an NFlow model document (JSON text) against a schema (JSON text)
//   and the structure of its diagram levels. Returns a JSON array of
//   {"path", "message"} objects, empty for a valid document. A document that
//   is not JSON gives one finding; a schema outside the supported subset is
//   an error.
ArrayOfVector
nflow_validateBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 1);
    const std::string documentText = argIn[0].asUtf8String();
    const std::string schemaText = argIn[1].asUtf8String();
    nlohmann::json schema;
    try {
        schema = nlohmann::json::parse(schemaText);
    } catch (const std::exception& ex) {
        Error("Nelson:nflow_engine:invalidSchema", std::string("invalid schema: ") + ex.what());
    }
    nlohmann::json out = nlohmann::json::array();
    nlohmann::json document;
    bool parsed = true;
    try {
        document = nlohmann::json::parse(documentText);
    } catch (const std::exception& ex) {
        parsed = false;
        out.push_back({ { "path", "" }, { "message", std::string("invalid JSON: ") + ex.what() } });
    }
    if (parsed) {
        // Block parameters are checked against the library manifests (paramSpecs).
        ensureCatalogLoaded();
        try {
            for (const auto& f : NFlow::validateModelDocument(document, schema)) {
                out.push_back({ { "path", f.path }, { "message", f.message } });
            }
        } catch (const std::invalid_argument& ex) {
            Error("Nelson:nflow_engine:invalidSchema", std::string("invalid schema: ") + ex.what());
        }
    }
    ArrayOfVector retval;
    retval << ArrayOf::characterArray(out.dump());
    return retval;
}
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
