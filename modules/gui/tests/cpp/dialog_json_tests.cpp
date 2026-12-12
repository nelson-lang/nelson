//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The dialog.show / dialog.reply contract shared by the desktop server and the browser engine.
#undef NDEBUG // the checks below must run in Release builds too
#include "GuiDialogJson.hpp"
#include "characters_encoding.hpp"
#include "nlohmann/json.hpp"
#include <cassert>
#include <string>
//=============================================================================
namespace Nelson {
//=============================================================================
// Stand-ins for the encoding library (characters below U+10000 only).
std::string
wstring_to_utf8(const std::wstring& text)
{
    std::string out;
    for (wchar_t c : text) {
        const unsigned int u = static_cast<unsigned int>(c);
        if (u < 0x80) {
            out += static_cast<char>(u);
        } else if (u < 0x800) {
            out += static_cast<char>(0xC0 | (u >> 6));
            out += static_cast<char>(0x80 | (u & 0x3F));
        } else {
            out += static_cast<char>(0xE0 | (u >> 12));
            out += static_cast<char>(0x80 | ((u >> 6) & 0x3F));
            out += static_cast<char>(0x80 | (u & 0x3F));
        }
    }
    return out;
}
//=============================================================================
std::wstring
utf8_to_wstring(const std::string& text)
{
    std::wstring out;
    for (size_t i = 0; i < text.size();) {
        const unsigned char c = static_cast<unsigned char>(text[i]);
        if (c < 0x80) {
            out += static_cast<wchar_t>(c);
            i += 1;
        } else if ((c & 0xE0) == 0xC0) {
            out += static_cast<wchar_t>(((c & 0x1F) << 6) | (text[i + 1] & 0x3F));
            i += 2;
        } else {
            out += static_cast<wchar_t>(
                ((c & 0x0F) << 12) | ((text[i + 1] & 0x3F) << 6) | (text[i + 2] & 0x3F));
            i += 3;
        }
    }
    return out;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
static void
requestCarriesEveryField()
{
    Nelson::GuiDialogRequest request;
    request.kind = L"file";
    request.title = L"Ouvrir un fichier é";
    request.fileMode = L"open";
    request.fileFilters = { L"Data (*.csv);;All Files (*)" };
    request.defaultPath = L"/workspace";
    request.suggestedName = L"out.csv";
    request.historyKey = L"desktop.open";
    request.fields = { { L"Name", L"x", 2 } };
    request.buttons = { L"Yes", L"No" };
    request.initialSelection = { 1, 3 };
    request.fontSize = 12.5;

    const nlohmann::json payload
        = nlohmann::json::parse(Nelson::guiDialogRequestToJson(request, 42));
    assert(payload["id"] == 42);
    assert(payload["kind"] == "file");
    assert(payload["title"] == "Ouvrir un fichier \xC3\xA9");
    assert(payload["fileMode"] == "open");
    assert(payload["fileFilters"].size() == 1);
    assert(payload["fileFilters"][0] == "Data (*.csv);;All Files (*)");
    assert(payload["defaultPath"] == "/workspace");
    assert(payload["suggestedName"] == "out.csv");
    assert(payload["historyKey"] == "desktop.open");
    assert(payload["fields"][0]["prompt"] == "Name");
    assert(payload["fields"][0]["lines"] == 2);
    assert(payload["buttons"][1] == "No");
    assert(payload["initialSelection"][1] == 3);
    assert(payload["fontSize"] == 12.5);
    assert(payload["multiSelect"] == false);
}
//=============================================================================
static void
replyFillsTheResponse()
{
    Nelson::GuiDialogResponse response;
    const bool parsed = Nelson::guiDialogResponseFromJson(
        R"({"id": 3, "ok": true, "path": "/workspace/café.csv", "values": ["a", 1, "b"],
            "selectedIndices": [2, "x", 4], "button": "Yes", "checkboxChecked": true})",
        response);
    assert(parsed);
    assert(response.ok);
    assert(response.path == L"/workspace/café.csv");
    assert(response.values.size() == 2 && response.values[1] == L"b");
    assert(response.selectedIndices.size() == 2 && response.selectedIndices[1] == 4);
    assert(response.button == L"Yes");
    assert(response.checkboxChecked);
    assert(!response.helpRequested);
}
//=============================================================================
static void
canceledOrInvalidReplies()
{
    Nelson::GuiDialogResponse response;
    response.ok = true;
    assert(Nelson::guiDialogResponseFromJson(R"({"id": 3, "ok": false})", response));
    assert(!response.ok);
    assert(response.path.empty());
    assert(!Nelson::guiDialogResponseFromJson("", response));
    assert(!Nelson::guiDialogResponseFromJson("[true]", response));
    assert(!Nelson::guiDialogResponseFromJson("{not json", response));
}
//=============================================================================
int
main()
{
    requestCarriesEveryField();
    replyFillsTheResponse();
    canceledOrInvalidReplies();
    return 0;
}
//=============================================================================
