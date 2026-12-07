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
#include <libxml/xmlschemas.h>
#include <filesystem>
#include <fstream>
#include <sstream>
#include "SspXsdValidator.hpp"
//=============================================================================
namespace Nelson::NFlowSsp {
//=============================================================================
namespace {
    //=========================================================================
    struct IssueSink
    {
        std::vector<ValidationIssue>* issues = nullptr;
    };
    //=========================================================================
#if LIBXML_VERSION >= 21200
    void
    collectIssue(void* ctx, const xmlError* error)
#else
    void
    collectIssue(void* ctx, xmlError* error)
#endif
    {
        auto* sink = static_cast<IssueSink*>(ctx);
        if (sink == nullptr || sink->issues == nullptr || error == nullptr) {
            return;
        }
        ValidationIssue issue;
        issue.level = (error->level == XML_ERR_WARNING) ? "warning" : "error";
        issue.line = error->line;
        issue.column = error->int2;
        issue.message = error->message ? error->message : "XML schema error";
        while (!issue.message.empty()
            && (issue.message.back() == '\n' || issue.message.back() == '\r')) {
            issue.message.pop_back();
        }
        sink->issues->push_back(issue);
    }
    //=========================================================================
    std::string
    pathToUtf8(const std::wstring& filename)
    {
        const auto u8 = std::filesystem::path(filename).u8string();
        return std::string(u8.begin(), u8.end());
    }
    //=========================================================================
} // namespace
//=============================================================================
bool
validateXmlFile(const std::wstring& xmlFilename, const std::wstring& xsdFilename,
    std::vector<ValidationIssue>& issues, std::string& errorMessage)
{
    std::ifstream stream(std::filesystem::path(xmlFilename), std::ios::binary);
    if (!stream) {
        errorMessage = "Cannot open the file '" + pathToUtf8(xmlFilename) + "'.";
        return false;
    }
    std::ostringstream buffer;
    buffer << stream.rdbuf();
    const std::string content = buffer.str();
    const std::string xmlName = pathToUtf8(xmlFilename);
    const std::string xsdName = pathToUtf8(xsdFilename);

    std::vector<ValidationIssue> schemaIssues;
    IssueSink schemaSink;
    schemaSink.issues = &schemaIssues;
    xmlSetStructuredErrorFunc(&schemaSink, collectIssue);
    xmlSchemaParserCtxtPtr parserCtxt = xmlSchemaNewParserCtxt(xsdName.c_str());
    xmlSchemaPtr schema = parserCtxt ? xmlSchemaParse(parserCtxt) : nullptr;
    xmlSetStructuredErrorFunc(nullptr, nullptr);
    if (schema == nullptr) {
        if (parserCtxt != nullptr) {
            xmlSchemaFreeParserCtxt(parserCtxt);
        }
        errorMessage = "Cannot load the XML schema '" + xsdName + "'.";
        if (!schemaIssues.empty()) {
            errorMessage += " " + schemaIssues.front().message;
        }
        return false;
    }

    IssueSink sink;
    sink.issues = &issues;
    xmlSetStructuredErrorFunc(&sink, collectIssue);
    xmlDocPtr doc = xmlReadMemory(content.data(), static_cast<int>(content.size()), xmlName.c_str(),
        nullptr, XML_PARSE_NONET | XML_PARSE_HUGE);
    bool valid = false;
    if (doc != nullptr) {
        xmlSchemaValidCtxtPtr validCtxt = xmlSchemaNewValidCtxt(schema);
        if (validCtxt != nullptr) {
            valid = (xmlSchemaValidateDoc(validCtxt, doc) == 0);
            xmlSchemaFreeValidCtxt(validCtxt);
        }
        xmlFreeDoc(doc);
    }
    xmlSetStructuredErrorFunc(nullptr, nullptr);
    xmlSchemaFree(schema);
    xmlSchemaFreeParserCtxt(parserCtxt);
    if (doc == nullptr && issues.empty()) {
        ValidationIssue issue;
        issue.level = "error";
        issue.message = "The document is not well-formed XML.";
        issues.push_back(issue);
    }
    for (const auto& issue : issues) {
        if (issue.level == "error") {
            valid = false;
        }
    }
    return valid;
}
//=============================================================================
} // namespace Nelson::NFlowSsp
//=============================================================================
