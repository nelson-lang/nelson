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
#include "BlockRegistry.hpp"
#include "ModulePath.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include <nlohmann/json.hpp>
#include <filesystem>
#include <fstream>
#include <mutex>
#include <string>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::NFlowGateway {
//=============================================================================
static nlohmann::json
parseSchemaArgument(const std::string& schemaText)
{
    nlohmann::json schema;
    try {
        schema = nlohmann::json::parse(schemaText);
    } catch (const std::exception& ex) {
        Error("Nelson:nflow_engine:invalidSchema", std::string("invalid schema: ") + ex.what());
    }
    return schema;
}
//=============================================================================
static ArrayOf
findingsToJsonText(const std::vector<NFlow::ModelFinding>& findings, nlohmann::json out)
{
    for (const auto& f : findings) {
        out.push_back({ { "path", f.path }, { "message", f.message } });
    }
    return ArrayOf::characterArray(out.dump());
}
//=============================================================================
// findingsJson = nelson.nflow.internal.validate(documentText, schemaText)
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
    const nlohmann::json schema = parseSchemaArgument(argIn[1].asUtf8String());
    nlohmann::json out = nlohmann::json::array();
    std::vector<NFlow::ModelFinding> findings;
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
            findings = NFlow::validateModelDocument(document, schema);
        } catch (const std::invalid_argument& ex) {
            Error("Nelson:nflow_engine:invalidSchema", std::string("invalid schema: ") + ex.what());
        }
    }
    ArrayOfVector retval;
    retval << findingsToJsonText(findings, out);
    return retval;
}
//=============================================================================
// findingsJson = nelson.nflow.internal.validateLibrary(manifestText, schemaText)
//   Checks a block library manifest (library.json text) against the library
//   schema and the rules a schema cannot express. Same result as
//   nelson.nflow.internal.validate.
ArrayOfVector
nflow_validateLibraryBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 1);
    const std::string manifestText = argIn[0].asUtf8String();
    const nlohmann::json schema = parseSchemaArgument(argIn[1].asUtf8String());
    nlohmann::json out = nlohmann::json::array();
    std::vector<NFlow::ModelFinding> findings;
    nlohmann::json manifest;
    bool parsed = true;
    try {
        manifest = nlohmann::json::parse(manifestText);
    } catch (const std::exception& ex) {
        parsed = false;
        out.push_back({ { "path", "" }, { "message", std::string("invalid JSON: ") + ex.what() } });
    }
    if (parsed) {
        try {
            findings = NFlow::validateLibraryManifest(manifest, schema);
        } catch (const std::invalid_argument& ex) {
            Error("Nelson:nflow_engine:invalidSchema", std::string("invalid schema: ") + ex.what());
        }
    }
    ArrayOfVector retval;
    retval << findingsToJsonText(findings, out);
    return retval;
}
//=============================================================================
// The library schema of the module, read once. On failure, the reason is
// returned and every external library is refused with it: a manifest is
// never loaded unchecked.
static const nlohmann::json*
libraryManifestSchema(std::string& error)
{
    static std::once_flag s_once;
    static nlohmann::json s_schema;
    static std::string s_error;
    std::call_once(s_once, []() {
        const std::filesystem::path file
            = std::filesystem::path(ModulePath(L"nflow_engine", GET_ROOT_PATH)) / "resources"
            / "schema" / "nflow-3.library.schema.json";
        std::ifstream in(file, std::ios::binary);
        if (!in.is_open()) {
            s_error = "the library schema " + file.generic_string() + " cannot be read";
            return;
        }
        try {
            s_schema = nlohmann::json::parse(in);
        } catch (const std::exception& ex) {
            s_error = std::string("the library schema is not valid JSON: ") + ex.what();
        }
    });
    error = s_error;
    return s_error.empty() ? &s_schema : nullptr;
}
//=============================================================================
static std::vector<std::string>
checkLibraryManifest(const nlohmann::json& manifest)
{
    std::string error;
    const nlohmann::json* schema = libraryManifestSchema(error);
    if (schema == nullptr) {
        return { error };
    }
    std::vector<std::string> problems;
    try {
        for (const auto& f : NFlow::validateLibraryManifest(manifest, *schema)) {
            problems.push_back((f.path.empty() ? std::string("/") : f.path) + ": " + f.message);
        }
    } catch (const std::invalid_argument& ex) {
        problems.push_back(std::string("invalid library schema: ") + ex.what());
    }
    return problems;
}
//=============================================================================
void
installLibraryManifestCheck()
{
    NFlow::BlockRegistry::instance().setManifestValidator(&checkLibraryManifest);
}
//=============================================================================
void
removeLibraryManifestCheck()
{
    NFlow::BlockRegistry::instance().setManifestValidator(nullptr);
}
//=============================================================================
} // namespace Nelson::NFlowGateway
//=============================================================================
