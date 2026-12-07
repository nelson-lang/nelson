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
#include <string>
#include <vector>
#include "nlsNflow_ssp_exports.h"
//=============================================================================
namespace Nelson::NFlowSsp {
//=============================================================================
struct ValidationIssue
{
    // "error" or "warning".
    std::string level;
    int line = 0;
    int column = 0;
    std::string message;
};
//=============================================================================
// Validates an XML file against an XSD schema file. Returns true when the
// document is valid. Issues found in the document are appended to issues;
// a failure to open or parse the schema or the document sets errorMessage and
// returns false.
NLSNFLOW_SSP_IMPEXP bool
validateXmlFile(const std::wstring& xmlFilename, const std::wstring& xsdFilename,
    std::vector<ValidationIssue>& issues, std::string& errorMessage);
//=============================================================================
} // namespace Nelson::NFlowSsp
//=============================================================================
