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
#include "SspNodeArrayOf.hpp"
#include "SspXmlTree.hpp"
#include "Error.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// node = nelson.nflow.internal.sspXmlparse(xmlText)
//=============================================================================
ArrayOfVector
Nelson::NFlowSspGateway::nflow_ssp_xmlparseBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    const std::string content = wstring_to_utf8(argIn[0].asWideString());
    Nelson::NFlowSsp::XmlNode root;
    std::string errorMessage;
    if (!Nelson::NFlowSsp::readXmlString(content, root, errorMessage)) {
        RaiseError(errorMessage, "Nelson:nflow_ssp:xmlRead");
    }
    ArrayOfVector retval;
    retval << xmlNodeToArrayOf(root);
    return retval;
}
//=============================================================================
