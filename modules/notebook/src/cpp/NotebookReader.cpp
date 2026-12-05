//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cctype>
#include <charconv>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cwctype>
#include <chrono>
#include <filesystem>
#include <fstream>
#include <regex>
#include <sstream>
#include <nlohmann/json.hpp>
#include "NotebookReader.hpp"
#include "Unzip.hpp"
#include "Error.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::string
controlAssignment(const nlohmann::json& block);
static std::string
markerPayload(const std::string& line);
static void
collectControl(const nlohmann::json& block, std::vector<std::string>& assignments,
    std::vector<std::string>& aliases);
static void
appendCodeCell(const std::string& code, wstringVector& codes, std::vector<std::string>& aliases);
static wstringVector
withControlPrelude(const std::vector<std::string>& assignments, const wstringVector& codes);
static std::string
propString(const nlohmann::json& props, const char* key);
static double
propNumber(const nlohmann::json& props, const char* key);
static bool
propTruthy(const nlohmann::json& props, const char* key);
static std::string
formatNumber(double value);
static std::string
formatScalarOrString(const std::string& value);
static std::string
stringLiteral(const std::string& value);
static std::string
hexToRgb(const std::string& hex);
static bool
isIdentifier(const std::string& text);
static std::string
trimmed(const std::string& text);
//=============================================================================
static std::wstring
fileExtensionLower(const std::wstring& filename)
{
    const size_t dot = filename.find_last_of(L'.');
    if (dot == std::wstring::npos) {
        return L"";
    }
    std::wstring ext = filename.substr(dot);
    std::transform(ext.begin(), ext.end(), ext.begin(),
        [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
    return ext;
}
//=============================================================================
bool
isNotebookFile(const std::wstring& filename)
{
    return fileExtensionLower(filename) == L".nlx";
}
//=============================================================================
static std::string
readWholeFile(const std::filesystem::path& path)
{
    std::ifstream stream(path, std::ios::binary);
    if (!stream) {
        Error(L"Cannot read Notebook document: " + path.wstring());
    }
    std::ostringstream contents;
    contents << stream.rdbuf();
    return contents.str();
}
//=============================================================================
// The `%% [kind]` marker a Notebook .m line opens, or "" when it is not one.
static std::string
lineMarkerKind(const std::string& line)
{
    size_t i = 0;
    while (i < line.size() && (line[i] == ' ' || line[i] == '\t')) {
        i++;
    }
    if (i + 1 >= line.size() || line[i] != '%' || line[i + 1] != '%') {
        return "";
    }
    i += 2;
    while (i < line.size() && (line[i] == ' ' || line[i] == '\t')) {
        i++;
    }
    if (i >= line.size() || line[i] != '[') {
        return "";
    }
    i++;
    std::string kind;
    while (
        i < line.size() && (std::isalnum(static_cast<unsigned char>(line[i])) || line[i] == '_')) {
        kind += line[i];
        i++;
    }
    if (i >= line.size() || line[i] != ']') {
        return "";
    }
    return kind;
}
//=============================================================================
static std::vector<std::string>
splitLines(const std::string& text)
{
    std::vector<std::string> lines;
    std::string line;
    for (const char c : text) {
        if (c == '\n') {
            lines.push_back(line);
            line.clear();
        } else if (c != '\r') {
            line += c;
        }
    }
    lines.push_back(line);
    return lines;
}
//=============================================================================
static wstringVector
codeCellsFromM(const std::string& text)
{
    wstringVector codes;
    std::vector<std::string> assignments;
    std::vector<std::string> aliases;
    const std::vector<std::string> lines = splitLines(text);
    bool hasMarker = false;
    for (const auto& l : lines) {
        if (!lineMarkerKind(l).empty()) {
            hasMarker = true;
            break;
        }
    }
    if (!hasMarker) {
        // An ordinary script: run the whole file as a single cell.
        codes.push_back(utf8_to_wstring(text));
        return codes;
    }
    size_t i = 0;
    while (i < lines.size()) {
        const std::string kind = lineMarkerKind(lines[i]);
        i++;
        if (kind.empty()) {
            continue;
        }
        if (kind == "code") {
            std::string code;
            while (i < lines.size() && lineMarkerKind(lines[i]).empty()) {
                if (!code.empty()) {
                    code += "\n";
                }
                code += lines[i];
                i++;
            }
            appendCodeCell(code, codes, aliases);
        } else {
            if (kind == "block") {
                // A control saved as `%% [block] {json}` contributes its variable assignment.
                collectControl(nlohmann::json::parse(markerPayload(lines[i - 1]), nullptr, false),
                    assignments, aliases);
            }
            while (i < lines.size() && lineMarkerKind(lines[i]).empty()) {
                i++;
            }
        }
    }
    return withControlPrelude(assignments, codes);
}
//=============================================================================
static wstringVector
codeCellsFromNlx(const std::wstring& filename)
{
    const auto unique = std::to_string(std::chrono::steady_clock::now().time_since_epoch().count());
    std::filesystem::path tempDir
        = std::filesystem::temp_directory_path() / ("nelson_nlx_" + unique);
    std::error_code ec;
    std::filesystem::create_directories(tempDir, ec);
    wstringVector entries;
    UnZip(filename, tempDir.wstring(), entries);
    std::string content;
    const std::filesystem::path docPath = tempDir / "document.json";
    if (std::filesystem::exists(docPath)) {
        content = readWholeFile(docPath);
    }
    std::filesystem::remove_all(tempDir, ec);
    if (content.empty()) {
        Error(L"Not a valid Notebook (.nlx) document: missing document.json.");
    }
    nlohmann::json doc = nlohmann::json::parse(content, nullptr, false);
    if (doc.is_discarded() || !doc.contains("blocks") || !doc["blocks"].is_array()) {
        Error(L"Not a valid Notebook (.nlx) document: malformed document.json.");
    }
    wstringVector codes;
    std::vector<std::string> assignments;
    std::vector<std::string> aliases;
    for (const auto& block : doc["blocks"]) {
        if (!block.is_object() || !block.contains("props") || !block["props"].is_object()) {
            continue;
        }
        if (block.value("type", std::string()) != "codecell") {
            collectControl(block, assignments, aliases);
            continue;
        }
        const auto& props = block["props"];
        if (props.contains("code") && props["code"].is_string()) {
            appendCodeCell(props["code"].get<std::string>(), codes, aliases);
        }
    }
    return withControlPrelude(assignments, codes);
}
//=============================================================================
wstringVector
ReadNotebookCode(const std::wstring& filename)
{
    if (!std::filesystem::exists(filename)) {
        Error(L"Notebook document not found: " + filename);
    }
    if (fileExtensionLower(filename) == L".nlx") {
        return codeCellsFromNlx(filename);
    }
    return codeCellsFromM(readWholeFile(filename));
}
//=============================================================================
// The assignment a control block gives its variable, or "" for other blocks.
// The rules are those of controlAssignment in the web Notebook (runMode.ts).
static std::string
controlAssignment(const nlohmann::json& block)
{
    if (!block.is_object() || !block.contains("props") || !block["props"].is_object()) {
        return "";
    }
    const std::string type = block.value("type", std::string());
    const nlohmann::json& props = block["props"];
    const std::string name = trimmed(propString(props, "varName"));
    if (!isIdentifier(name)) {
        return "";
    }
    std::string value;
    if (type == "slider" || type == "numberfield") {
        value = formatNumber(propNumber(props, "value"));
    } else if (type == "checkbox") {
        value = propTruthy(props, "checked") ? "true" : "false";
    } else if (type == "statebutton") {
        value = propTruthy(props, "on") ? "true" : "false";
    } else if (type == "dropdown") {
        value = formatScalarOrString(propString(props, "value"));
    } else if (type == "textfield" || type == "datepicker" || type == "filebrowser") {
        value = stringLiteral(propString(props, "value"));
    } else if (type == "varselect") {
        value = trimmed(propString(props, "value"));
        if (!isIdentifier(value)) {
            return "";
        }
    } else if (type == "rangeslider") {
        value = "[" + formatNumber(propNumber(props, "low")) + " "
            + formatNumber(propNumber(props, "high")) + "]";
    } else if (type == "colorpicker") {
        value = hexToRgb(propString(props, "value"));
    } else {
        return "";
    }
    return name + " = " + value;
}
//=============================================================================
// A variable selector reads a variable a cell may create: it waits for the next code cell.
static void
collectControl(const nlohmann::json& block, std::vector<std::string>& assignments,
    std::vector<std::string>& aliases)
{
    const std::string assignment = controlAssignment(block);
    if (assignment.empty()) {
        return;
    }
    if (block.value("type", std::string()) == "varselect") {
        aliases.push_back(assignment);
    } else {
        assignments.push_back(assignment);
    }
}
//=============================================================================
static void
appendCodeCell(const std::string& code, wstringVector& codes, std::vector<std::string>& aliases)
{
    for (const auto& a : aliases) {
        codes.push_back(utf8_to_wstring(a + ";"));
    }
    aliases.clear();
    codes.push_back(utf8_to_wstring(code));
}
//=============================================================================
static std::string
markerPayload(const std::string& line)
{
    const size_t close = line.find(']');
    return close == std::string::npos ? std::string() : line.substr(close + 1);
}
//=============================================================================
// Control assignments run first, as one silent cell, like a run of the web editor.
static wstringVector
withControlPrelude(const std::vector<std::string>& assignments, const wstringVector& codes)
{
    if (assignments.empty()) {
        return codes;
    }
    std::string prelude;
    for (const auto& a : assignments) {
        prelude += a + ";\n";
    }
    wstringVector result;
    result.push_back(utf8_to_wstring(prelude));
    result.insert(result.end(), codes.begin(), codes.end());
    return result;
}
//=============================================================================
static std::string
propString(const nlohmann::json& props, const char* key)
{
    if (!props.contains(key)) {
        return "";
    }
    const nlohmann::json& v = props[key];
    if (v.is_string()) {
        return v.get<std::string>();
    }
    if (v.is_boolean()) {
        return v.get<bool>() ? "true" : "false";
    }
    if (v.is_number()) {
        return formatNumber(v.get<double>());
    }
    return "";
}
//=============================================================================
static double
propNumber(const nlohmann::json& props, const char* key)
{
    if (!props.contains(key)) {
        return std::nan("");
    }
    const nlohmann::json& v = props[key];
    if (v.is_number()) {
        return v.get<double>();
    }
    if (v.is_boolean()) {
        return v.get<bool>() ? 1.0 : 0.0;
    }
    if (v.is_null()) {
        return 0.0;
    }
    if (v.is_string()) {
        const std::string s = trimmed(v.get<std::string>());
        if (s.empty()) {
            return 0.0;
        }
        char* end = nullptr;
        const double d = std::strtod(s.c_str(), &end);
        return (end != nullptr && *end == '\0') ? d : std::nan("");
    }
    return std::nan("");
}
//=============================================================================
static bool
propTruthy(const nlohmann::json& props, const char* key)
{
    if (!props.contains(key)) {
        return false;
    }
    const nlohmann::json& v = props[key];
    if (v.is_boolean()) {
        return v.get<bool>();
    }
    if (v.is_number()) {
        const double d = v.get<double>();
        return d != 0.0 && !std::isnan(d);
    }
    if (v.is_string()) {
        return !v.get<std::string>().empty();
    }
    return !v.is_null();
}
//=============================================================================
static std::string
formatNumber(double value)
{
    if (std::isnan(value)) {
        return "NaN";
    }
    if (std::isinf(value)) {
        return value > 0 ? "Inf" : "-Inf";
    }
    if (value == 0.0) {
        return "0";
    }
    char buffer[64];
    const auto res = std::to_chars(buffer, buffer + sizeof(buffer), value);
    return std::string(buffer, res.ptr);
}
//=============================================================================
static std::string
formatScalarOrString(const std::string& value)
{
    static const std::regex numericLiteral(R"(^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?$)");
    const std::string s = trimmed(value);
    if (std::regex_match(s, numericLiteral)) {
        return formatNumber(std::strtod(s.c_str(), nullptr));
    }
    return stringLiteral(value);
}
//=============================================================================
// A double-quoted literal: quotes are doubled, line breaks become newline calls.
static std::string
stringLiteral(const std::string& value)
{
    std::string out = "\"";
    for (size_t i = 0; i < value.size(); ++i) {
        const char c = value[i];
        if (c == '"') {
            out += "\"\"";
        } else if (c == '\r' || c == '\n') {
            if (c == '\r' && i + 1 < value.size() && value[i + 1] == '\n') {
                ++i;
            }
            out += "\" + newline + \"";
        } else {
            out += c;
        }
    }
    return out + "\"";
}
//=============================================================================
static std::string
hexToRgb(const std::string& hex)
{
    static const std::regex hexColor(R"(^#?([0-9a-fA-F]{2})([0-9a-fA-F]{2})([0-9a-fA-F]{2})$)");
    std::smatch m;
    if (!std::regex_match(hex, m, hexColor)) {
        return "[0 0 0]";
    }
    std::string out = "[";
    for (int k = 1; k <= 3; ++k) {
        const double c = std::strtol(m[k].str().c_str(), nullptr, 16) / 255.0;
        char buffer[32];
        std::snprintf(buffer, sizeof(buffer), "%.3f", c);
        out += (k > 1 ? " " : "") + std::string(buffer);
    }
    return out + "]";
}
//=============================================================================
static bool
isIdentifier(const std::string& text)
{
    if (text.empty() || !(std::isalpha(static_cast<unsigned char>(text[0])) || text[0] == '_')) {
        return false;
    }
    return std::all_of(text.begin(), text.end(),
        [](char c) { return std::isalnum(static_cast<unsigned char>(c)) || c == '_'; });
}
//=============================================================================
static std::string
trimmed(const std::string& text)
{
    const size_t first = text.find_first_not_of(" \t\r\n");
    if (first == std::string::npos) {
        return "";
    }
    const size_t last = text.find_last_not_of(" \t\r\n");
    return text.substr(first, last - first + 1);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
