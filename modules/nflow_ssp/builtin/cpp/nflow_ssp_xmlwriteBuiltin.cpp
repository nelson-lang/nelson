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
// nelson.nflow.internal.sspXmlwrite(node, filename)
// xmlText = nelson.nflow.internal.sspXmlwrite(node)
//=============================================================================
ArrayOfVector
Nelson::NFlowSspGateway::nflow_ssp_xmlwriteBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    Nelson::NFlowSsp::XmlNode root;
    std::string errorMessage;
    if (!arrayOfToXmlNode(argIn[0], root, errorMessage)) {
        RaiseError(errorMessage, "Nelson:nflow_ssp:xmlWrite");
    }
    ArrayOfVector retval;
    if (argIn.size() == 2) {
        const std::wstring filename = argIn[1].asWideString();
        if (!Nelson::NFlowSsp::writeXmlFile(root, filename, errorMessage)) {
            RaiseError(errorMessage, "Nelson:nflow_ssp:xmlWrite");
        }
        return retval;
    }
    std::string content;
    if (!Nelson::NFlowSsp::writeXmlString(root, content, errorMessage)) {
        RaiseError(errorMessage, "Nelson:nflow_ssp:xmlWrite");
    }
    retval << ArrayOf::characterArray(utf8_to_wstring(content));
    return retval;
}
//=============================================================================
