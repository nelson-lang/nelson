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
#include "ArrayOf.hpp"
#include "SspXmlTree.hpp"
//=============================================================================
namespace Nelson::NFlowSspGateway {
//=============================================================================
// An XML node is exchanged with Nelson as a scalar struct with the fields
//   tag        qualified name ("ssd:System"), '#text' or '#comment'
//   ns         namespace URI of the element
//   attributes N-by-2 cell {name, value}
//   nsdecl     N-by-2 cell {prefix, uri}
//   children   1-by-N cell of nodes
//   text       text of a '#text' or '#comment' node
//   line       source line (0 when unknown)
//=============================================================================
ArrayOf
xmlNodeToArrayOf(const Nelson::NFlowSsp::XmlNode& node);
//=============================================================================
bool
arrayOfToXmlNode(const ArrayOf& value, Nelson::NFlowSsp::XmlNode& node, std::string& errorMessage);
//=============================================================================
} // namespace Nelson::NFlowSspGateway
//=============================================================================
