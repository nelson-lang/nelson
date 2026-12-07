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
#include <utility>
#include <vector>
#include "nlsNflow_ssp_exports.h"
//=============================================================================
namespace Nelson::NFlowSsp {
//=============================================================================
// Lossless in-memory form of an XML document, as needed by the SSP reader and
// writer. Element names keep the prefix used in the source document
// ("ssd:System"), attributes keep their order and their prefix, namespace
// declarations stay on the element that carries them, and mixed content is
// represented by text and comment children, so unknown content (tool specific
// annotations, extra elements) is rewritten unchanged.
//=============================================================================
enum class XmlNodeKind
{
    Element,
    Text,
    Comment
};
//=============================================================================
struct XmlNode
{
    XmlNodeKind kind = XmlNodeKind::Element;
    // Qualified name as written ("ssd:Component"); empty for text and comments.
    std::string tag;
    // Namespace URI of the element (empty when the element has none).
    std::string ns;
    // Attributes in document order, names qualified as written.
    std::vector<std::pair<std::string, std::string>> attributes;
    // Namespace declarations carried by this element: (prefix, uri). An empty
    // prefix is the default namespace.
    std::vector<std::pair<std::string, std::string>> nsdecl;
    std::vector<XmlNode> children;
    // Text of a text or comment node.
    std::string text;
    // Source line of the element (0 when unknown).
    int line = 0;
};
//=============================================================================
// Parses an XML file. Returns false and sets errorMessage on failure. Text
// nodes made only of white space between elements are dropped.
NLSNFLOW_SSP_IMPEXP bool
readXmlFile(const std::wstring& filename, XmlNode& root, std::string& errorMessage);
//=============================================================================
NLSNFLOW_SSP_IMPEXP bool
readXmlString(const std::string& content, XmlNode& root, std::string& errorMessage);
//=============================================================================
// Serializes a tree (UTF-8, indented). The root element must be an element.
NLSNFLOW_SSP_IMPEXP bool
writeXmlString(const XmlNode& root, std::string& content, std::string& errorMessage);
//=============================================================================
NLSNFLOW_SSP_IMPEXP bool
writeXmlFile(const XmlNode& root, const std::wstring& filename, std::string& errorMessage);
//=============================================================================
} // namespace Nelson::NFlowSsp
//=============================================================================
