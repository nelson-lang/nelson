//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SspNodeArrayOf.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson::NFlowSspGateway {
//=============================================================================
using Nelson::NFlowSsp::XmlNode;
using Nelson::NFlowSsp::XmlNodeKind;
//=============================================================================
static ArrayOf
pairsToCell(const std::vector<std::pair<std::string, std::string>>& pairs)
{
    const size_t n = pairs.size();
    if (n == 0) {
        Dimensions dims(0, 2);
        return ArrayOf(NLS_CELL_ARRAY, dims, nullptr);
    }
    ArrayOf* elements = static_cast<ArrayOf*>(
        ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, n * 2, stringVector(), false));
    // column-major storage: first column holds the names, second the values
    for (size_t i = 0; i < n; ++i) {
        elements[i] = ArrayOf::characterArray(utf8_to_wstring(pairs[i].first));
        elements[i + n] = ArrayOf::characterArray(utf8_to_wstring(pairs[i].second));
    }
    Dimensions dims(n, 2);
    return ArrayOf(NLS_CELL_ARRAY, dims, elements);
}
//=============================================================================
ArrayOf
xmlNodeToArrayOf(const XmlNode& node)
{
    std::string tag = node.tag;
    if (node.kind == XmlNodeKind::Text) {
        tag = "#text";
    } else if (node.kind == XmlNodeKind::Comment) {
        tag = "#comment";
    }
    const size_t nChildren = node.children.size();
    ArrayOf childrenCell;
    if (nChildren == 0) {
        Dimensions dims(1, 0);
        childrenCell = ArrayOf(NLS_CELL_ARRAY, dims, nullptr);
    } else {
        ArrayOf* elements = static_cast<ArrayOf*>(
            ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, nChildren, stringVector(), false));
        for (size_t i = 0; i < nChildren; ++i) {
            elements[i] = xmlNodeToArrayOf(node.children[i]);
        }
        Dimensions dims(1, nChildren);
        childrenCell = ArrayOf(NLS_CELL_ARRAY, dims, elements);
    }
    stringVector fieldnames
        = { "tag", "ns", "attributes", "nsdecl", "children", "text", "line" };
    ArrayOfVector values;
    values << ArrayOf::characterArray(utf8_to_wstring(tag));
    values << ArrayOf::characterArray(utf8_to_wstring(node.ns));
    values << pairsToCell(node.attributes);
    values << pairsToCell(node.nsdecl);
    values << childrenCell;
    values << ArrayOf::characterArray(utf8_to_wstring(node.text));
    values << ArrayOf::doubleScalar(static_cast<double>(node.line));
    return ArrayOf::structScalar(fieldnames, values);
}
//=============================================================================
static bool
readText(const ArrayOf& value, std::string& out)
{
    if (value.isEmpty()) {
        out.clear();
        return true;
    }
    if (!(value.isRowVectorCharacterArray() || value.isScalarStringArray())) {
        return false;
    }
    out = wstring_to_utf8(value.asWideString());
    return true;
}
//=============================================================================
static bool
readPairs(const ArrayOf& value, std::vector<std::pair<std::string, std::string>>& out,
    const std::string& what, std::string& errorMessage)
{
    out.clear();
    if (value.isEmpty()) {
        return true;
    }
    if (!value.isCell()) {
        errorMessage = "The '" + what + "' field must be an N-by-2 cell array.";
        return false;
    }
    Dimensions dims = value.dimensions();
    const indexType rows = dims.rows();
    const indexType cols = dims.columns();
    if (cols != 2 || dims.length() > 2) {
        errorMessage = "The '" + what + "' field must be an N-by-2 cell array.";
        return false;
    }
    const auto* elements = static_cast<const ArrayOf*>(value.dataPointer());
    for (indexType i = 0; i < rows; ++i) {
        std::string name;
        std::string text;
        if (!readText(elements[i], name) || !readText(elements[i + rows], text)) {
            errorMessage = "The '" + what + "' field must contain character vectors.";
            return false;
        }
        out.emplace_back(name, text);
    }
    return true;
}
//=============================================================================
bool
arrayOfToXmlNode(const ArrayOf& value, XmlNode& node, std::string& errorMessage)
{
    node = XmlNode();
    if (!value.isStruct() || !value.isScalar()) {
        errorMessage = "An XML node must be a scalar struct.";
        return false;
    }
    if (!value.isField("tag")) {
        errorMessage = "An XML node must have a 'tag' field.";
        return false;
    }
    std::string tag;
    if (!readText(value.field("tag"), tag)) {
        errorMessage = "The 'tag' field must be a character vector.";
        return false;
    }
    if (tag == "#text" || tag == "#comment") {
        node.kind = (tag == "#text") ? XmlNodeKind::Text : XmlNodeKind::Comment;
        if (value.isField("text") && !readText(value.field("text"), node.text)) {
            errorMessage = "The 'text' field must be a character vector.";
            return false;
        }
        return true;
    }
    node.kind = XmlNodeKind::Element;
    node.tag = tag;
    if (value.isField("ns") && !readText(value.field("ns"), node.ns)) {
        errorMessage = "The 'ns' field must be a character vector.";
        return false;
    }
    if (value.isField("attributes")
        && !readPairs(value.field("attributes"), node.attributes, "attributes", errorMessage)) {
        return false;
    }
    if (value.isField("nsdecl")
        && !readPairs(value.field("nsdecl"), node.nsdecl, "nsdecl", errorMessage)) {
        return false;
    }
    if (value.isField("children")) {
        ArrayOf children = value.field("children");
        if (!children.isEmpty()) {
            if (!children.isCell()) {
                errorMessage = "The 'children' field must be a cell array.";
                return false;
            }
            const auto* elements = static_cast<const ArrayOf*>(children.dataPointer());
            const indexType n = children.elementCount();
            node.children.reserve(static_cast<size_t>(n));
            for (indexType i = 0; i < n; ++i) {
                XmlNode child;
                if (!arrayOfToXmlNode(elements[i], child, errorMessage)) {
                    return false;
                }
                node.children.push_back(std::move(child));
            }
        }
    }
    return true;
}
//=============================================================================
} // namespace Nelson::NFlowSspGateway
//=============================================================================
