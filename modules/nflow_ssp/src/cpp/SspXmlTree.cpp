//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <libxml/parser.h>
#include <libxml/tree.h>
#include <libxml/xmlerror.h>
#include <filesystem>
#include <fstream>
#include <sstream>
#include "SspXmlTree.hpp"
//=============================================================================
namespace Nelson::NFlowSsp {
//=============================================================================
namespace {
    //=========================================================================
    struct ErrorSink
    {
        std::string message;
    };
    //=========================================================================
#if LIBXML_VERSION >= 21200
    void
    collectError(void* ctx, const xmlError* error)
#else
    void
    collectError(void* ctx, xmlError* error)
#endif
    {
        auto* sink = static_cast<ErrorSink*>(ctx);
        if (sink == nullptr || error == nullptr || error->level == XML_ERR_WARNING) {
            return;
        }
        if (!sink->message.empty()) {
            sink->message += "\n";
        }
        std::string text = error->message ? error->message : "XML error";
        while (!text.empty() && (text.back() == '\n' || text.back() == '\r')) {
            text.pop_back();
        }
        sink->message += "line " + std::to_string(error->line) + ": " + text;
    }
    //=========================================================================
    std::string
    pathToUtf8(const std::wstring& filename)
    {
        const auto u8 = std::filesystem::path(filename).u8string();
        return std::string(u8.begin(), u8.end());
    }
    //=========================================================================
    std::string
    toStdString(const xmlChar* s)
    {
        return s ? std::string(reinterpret_cast<const char*>(s)) : std::string();
    }
    //=========================================================================
    bool
    isBlank(const std::string& s)
    {
        for (char c : s) {
            if (c != ' ' && c != '\t' && c != '\n' && c != '\r') {
                return false;
            }
        }
        return true;
    }
    //=========================================================================
    std::string
    qualifiedName(const xmlChar* name, const xmlNs* ns)
    {
        std::string local = toStdString(name);
        if (ns != nullptr && ns->prefix != nullptr && *ns->prefix != 0) {
            return toStdString(ns->prefix) + ":" + local;
        }
        return local;
    }
    //=========================================================================
    void
    convertElement(xmlNodePtr element, XmlNode& out)
    {
        out.kind = XmlNodeKind::Element;
        out.tag = qualifiedName(element->name, element->ns);
        out.ns = element->ns ? toStdString(element->ns->href) : std::string();
        out.line = static_cast<int>(xmlGetLineNo(element));
        for (xmlNsPtr ns = element->nsDef; ns != nullptr; ns = ns->next) {
            out.nsdecl.emplace_back(toStdString(ns->prefix), toStdString(ns->href));
        }
        for (xmlAttrPtr attr = element->properties; attr != nullptr; attr = attr->next) {
            xmlChar* value = xmlNodeGetContent(reinterpret_cast<xmlNodePtr>(attr));
            out.attributes.emplace_back(qualifiedName(attr->name, attr->ns), toStdString(value));
            if (value != nullptr) {
                xmlFree(value);
            }
        }
        for (xmlNodePtr child = element->children; child != nullptr; child = child->next) {
            switch (child->type) {
            case XML_ELEMENT_NODE: {
                XmlNode node;
                convertElement(child, node);
                out.children.push_back(std::move(node));
            } break;
            case XML_TEXT_NODE:
            case XML_CDATA_SECTION_NODE: {
                std::string text = toStdString(child->content);
                if (!out.children.empty() && out.children.back().kind == XmlNodeKind::Text) {
                    out.children.back().text += text;
                } else {
                    XmlNode node;
                    node.kind = XmlNodeKind::Text;
                    node.text = text;
                    out.children.push_back(std::move(node));
                }
            } break;
            case XML_COMMENT_NODE: {
                XmlNode node;
                node.kind = XmlNodeKind::Comment;
                node.text = toStdString(child->content);
                out.children.push_back(std::move(node));
            } break;
            default:
                break;
            }
        }
        // White space between elements is formatting, not content.
        std::vector<XmlNode> kept;
        kept.reserve(out.children.size());
        for (auto& child : out.children) {
            if (child.kind == XmlNodeKind::Text && isBlank(child.text)) {
                continue;
            }
            kept.push_back(std::move(child));
        }
        out.children = std::move(kept);
    }
    //=========================================================================
    void
    splitName(const std::string& qname, std::string& prefix, std::string& local)
    {
        const size_t pos = qname.find(':');
        if (pos == std::string::npos) {
            prefix.clear();
            local = qname;
        } else {
            prefix = qname.substr(0, pos);
            local = qname.substr(pos + 1);
        }
    }
    //=========================================================================
    const xmlChar*
    xc(const std::string& s)
    {
        return reinterpret_cast<const xmlChar*>(s.c_str());
    }
    //=========================================================================
    bool
    buildElement(xmlDocPtr doc, xmlNodePtr parent, const XmlNode& node, std::string& errorMessage)
    {
        if (node.tag.empty()) {
            errorMessage = "An XML element has an empty name.";
            return false;
        }
        std::string prefix;
        std::string local;
        splitName(node.tag, prefix, local);
        xmlNodePtr element = xmlNewDocNode(doc, nullptr, xc(local), nullptr);
        if (element == nullptr) {
            errorMessage = "Cannot create the XML element '" + node.tag + "'.";
            return false;
        }
        if (parent == nullptr) {
            xmlDocSetRootElement(doc, element);
        } else {
            xmlAddChild(parent, element);
        }
        for (const auto& decl : node.nsdecl) {
            xmlNewNs(element, xc(decl.second), decl.first.empty() ? nullptr : xc(decl.first));
        }
        xmlNsPtr ns = xmlSearchNs(doc, element, prefix.empty() ? nullptr : xc(prefix));
        const bool nsMismatch
            = (ns != nullptr && !node.ns.empty() && toStdString(ns->href) != node.ns);
        if ((ns == nullptr && (!node.ns.empty() || !prefix.empty())) || nsMismatch) {
            if (node.ns.empty()) {
                errorMessage = "The namespace prefix '" + prefix + "' of element '" + node.tag
                    + "' is not declared.";
                return false;
            }
            ns = xmlNewNs(element, xc(node.ns), prefix.empty() ? nullptr : xc(prefix));
        }
        if (ns != nullptr) {
            xmlSetNs(element, ns);
        }
        for (const auto& attribute : node.attributes) {
            std::string attrPrefix;
            std::string attrLocal;
            splitName(attribute.first, attrPrefix, attrLocal);
            if (attrPrefix == "xmlns" || (attrPrefix.empty() && attrLocal == "xmlns")) {
                continue;
            }
            if (attrPrefix.empty()) {
                xmlNewProp(element, xc(attrLocal), xc(attribute.second));
            } else {
                xmlNsPtr attrNs = xmlSearchNs(doc, element, xc(attrPrefix));
                if (attrNs == nullptr) {
                    errorMessage = "The namespace prefix '" + attrPrefix + "' of attribute '"
                        + attribute.first + "' is not declared.";
                    return false;
                }
                xmlNewNsProp(element, attrNs, xc(attrLocal), xc(attribute.second));
            }
        }
        for (const auto& child : node.children) {
            switch (child.kind) {
            case XmlNodeKind::Element:
                if (!buildElement(doc, element, child, errorMessage)) {
                    return false;
                }
                break;
            case XmlNodeKind::Text:
                xmlAddChild(element, xmlNewDocText(doc, xc(child.text)));
                break;
            case XmlNodeKind::Comment:
                xmlAddChild(element, xmlNewDocComment(doc, xc(child.text)));
                break;
            }
        }
        return true;
    }
    //=========================================================================
} // namespace
//=============================================================================
bool
readXmlString(const std::string& content, XmlNode& root, std::string& errorMessage)
{
    root = XmlNode();
    ErrorSink sink;
    xmlSetStructuredErrorFunc(&sink, collectError);
    xmlDocPtr doc = xmlReadMemory(content.data(), static_cast<int>(content.size()), "document.xml",
        nullptr, XML_PARSE_NONET | XML_PARSE_HUGE);
    xmlSetStructuredErrorFunc(nullptr, nullptr);
    if (doc == nullptr) {
        errorMessage = sink.message.empty() ? std::string("Invalid XML document.") : sink.message;
        return false;
    }
    xmlNodePtr element = xmlDocGetRootElement(doc);
    if (element == nullptr) {
        xmlFreeDoc(doc);
        errorMessage = "The XML document has no root element.";
        return false;
    }
    convertElement(element, root);
    xmlFreeDoc(doc);
    return true;
}
//=============================================================================
bool
readXmlFile(const std::wstring& filename, XmlNode& root, std::string& errorMessage)
{
    std::ifstream stream(std::filesystem::path(filename), std::ios::binary);
    if (!stream) {
        errorMessage = "Cannot open the file '" + pathToUtf8(filename) + "'.";
        return false;
    }
    std::ostringstream buffer;
    buffer << stream.rdbuf();
    return readXmlString(buffer.str(), root, errorMessage);
}
//=============================================================================
bool
writeXmlString(const XmlNode& root, std::string& content, std::string& errorMessage)
{
    content.clear();
    if (root.kind != XmlNodeKind::Element) {
        errorMessage = "The root of an XML document must be an element.";
        return false;
    }
    xmlDocPtr doc = xmlNewDoc(xc("1.0"));
    if (doc == nullptr) {
        errorMessage = "Cannot create an XML document.";
        return false;
    }
    if (!buildElement(doc, nullptr, root, errorMessage)) {
        xmlFreeDoc(doc);
        return false;
    }
    xmlChar* buffer = nullptr;
    int size = 0;
    xmlDocDumpFormatMemoryEnc(doc, &buffer, &size, "UTF-8", 1);
    if (buffer != nullptr) {
        content.assign(reinterpret_cast<const char*>(buffer), static_cast<size_t>(size));
        xmlFree(buffer);
    }
    xmlFreeDoc(doc);
    if (content.empty()) {
        errorMessage = "Cannot serialize the XML document.";
        return false;
    }
    return true;
}
//=============================================================================
bool
writeXmlFile(const XmlNode& root, const std::wstring& filename, std::string& errorMessage)
{
    std::string content;
    if (!writeXmlString(root, content, errorMessage)) {
        return false;
    }
    std::ofstream stream(std::filesystem::path(filename), std::ios::binary | std::ios::trunc);
    if (!stream) {
        errorMessage = "Cannot write the file '" + pathToUtf8(filename) + "'.";
        return false;
    }
    stream.write(content.data(), static_cast<std::streamsize>(content.size()));
    return static_cast<bool>(stream);
}
//=============================================================================
} // namespace Nelson::NFlowSsp
//=============================================================================
