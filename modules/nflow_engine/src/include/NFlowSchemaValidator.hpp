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
#include <vector>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// One finding of a model check: where (a JSON pointer, "" for the document) and
// what is wrong.
struct ModelFinding
{
    std::string path;
    std::string message;
};
//=============================================================================
// Checks a JSON document against a JSON Schema (draft 2020-12). The subset the
// NFlow schemas use is supported: $ref to "#/$defs/...", type, const, enum,
// oneOf, required, properties, additionalProperties, items, minItems, maxItems,
// minLength, minimum, exclusiveMinimum, maximum and pattern. When a value
// matches no branch of a oneOf whose branches are told apart by a const
// property ("type", "kind"), the findings are those of the branch that
// property selects. Annotations
// ($schema, $id, title, description) are ignored. At most maxFindings findings
// are returned. Throws std::invalid_argument for a keyword outside this subset,
// so a schema never relies on a check that is not made.
NLSNFLOW_ENGINE_IMPEXP std::vector<ModelFinding>
validateJsonSchema(
    const nlohmann::json& document, const nlohmann::json& schema, size_t maxFindings = 200);
//=============================================================================
// The keywords of a schema that validateJsonSchema does not support (empty
// when the schema stays in the subset).
NLSNFLOW_ENGINE_IMPEXP std::vector<std::string>
unsupportedSchemaKeywords(const nlohmann::json& schema);
//=============================================================================
// Checks an NFlow model file: the schema, then the structure of every diagram
// level (unique block ids, wires naming existing blocks and ports, Goto/From
// pairing), which a schema cannot express, and the parameters of each block
// against the kinds its library manifest declares (paramSpecs), when the
// block catalog is loaded.
NLSNFLOW_ENGINE_IMPEXP std::vector<ModelFinding>
validateModelDocument(const nlohmann::json& document, const nlohmann::json& schema);
//=============================================================================
// Checks a block library manifest (library.json): the schema, then what it
// cannot express: block types unique in the library, port and pin names unique
// in their block, physical pins exactly on the acausal blocks, and each default
// parameter value of the kind its paramSpecs declare.
NLSNFLOW_ENGINE_IMPEXP std::vector<ModelFinding>
validateLibraryManifest(const nlohmann::json& manifest, const nlohmann::json& schema);
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
