//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nflow_sspBuiltins.hpp"
#include "SspXsdValidator.hpp"
#include "Error.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// [valid, issues] = nelson.nflow.internal.sspXsdvalidate(xmlFilename, xsdFilename)
// issues is a struct array with the fields level, line, column and message.
//=============================================================================
ArrayOfVector
Nelson::NFlowSspGateway::nflow_ssp_xsdvalidateBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 2);
    const std::wstring xmlFilename = argIn[0].asWideString();
    const std::wstring xsdFilename = argIn[1].asWideString();
    std::vector<Nelson::NFlowSsp::ValidationIssue> issues;
    std::string errorMessage;
    const bool valid
        = Nelson::NFlowSsp::validateXmlFile(xmlFilename, xsdFilename, issues, errorMessage);
    if (!errorMessage.empty()) {
        RaiseError(errorMessage, "Nelson:nflow_ssp:xsdValidate");
    }
    stringVector fieldnames = { "level", "line", "column", "message" };
    Dimensions dims(issues.size(), 1);
    ArrayOf issuesArray;
    if (issues.empty()) {
        Dimensions emptyDims(0, 1);
        issuesArray = ArrayOf::emptyStruct(fieldnames, emptyDims);
    } else {
        ArrayOfVector levels;
        ArrayOfVector lines;
        ArrayOfVector columns;
        ArrayOfVector messages;
        for (const auto& issue : issues) {
            levels << ArrayOf::characterArray(utf8_to_wstring(issue.level));
            lines << ArrayOf::doubleScalar(static_cast<double>(issue.line));
            columns << ArrayOf::doubleScalar(static_cast<double>(issue.column));
            messages << ArrayOf::characterArray(utf8_to_wstring(issue.message));
        }
        auto* elements = static_cast<ArrayOf*>(
            ArrayOf::allocateArrayOf(NLS_STRUCT_ARRAY, issues.size(), fieldnames, false));
        issuesArray = ArrayOf(NLS_STRUCT_ARRAY, dims, elements, false, fieldnames);
        issuesArray.setFieldAsList("level", levels);
        issuesArray.setFieldAsList("line", lines);
        issuesArray.setFieldAsList("column", columns);
        issuesArray.setFieldAsList("message", messages);
    }
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(valid);
    if (nLhs > 1) {
        retval << issuesArray;
    }
    return retval;
}
//=============================================================================
