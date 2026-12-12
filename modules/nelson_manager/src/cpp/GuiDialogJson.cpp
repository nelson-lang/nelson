//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GuiDialogJson.hpp"
#include "characters_encoding.hpp"
#include "nlohmann/json.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static nlohmann::json
textArray(const std::vector<std::wstring>& texts);
static std::vector<std::wstring>
textVector(const nlohmann::json& reply, const char* name);
//=============================================================================
std::string
guiDialogRequestToJson(const GuiDialogRequest& request, long long id)
{
    nlohmann::json payload;
    payload["id"] = id;
    payload["kind"] = wstring_to_utf8(request.kind);
    payload["title"] = wstring_to_utf8(request.title);
    payload["message"] = wstring_to_utf8(request.message);
    payload["icon"] = wstring_to_utf8(request.icon);
    payload["defaultButton"] = wstring_to_utf8(request.defaultButton);
    nlohmann::json fields = nlohmann::json::array();
    for (const GuiDialogField& field : request.fields) {
        fields.push_back({ { "prompt", wstring_to_utf8(field.prompt) },
            { "value", wstring_to_utf8(field.value) }, { "lines", field.lines } });
    }
    payload["fields"] = fields;
    payload["buttons"] = textArray(request.buttons);
    payload["buttonValues"] = textArray(request.buttonValues);
    payload["extraButtons"] = textArray(request.extraButtons);
    payload["checkboxVisible"] = request.checkboxVisible;
    payload["checkboxText"] = wstring_to_utf8(request.checkboxText);
    payload["checkboxState"] = request.checkboxState;
    payload["helpString"] = wstring_to_utf8(request.helpString);
    payload["items"] = textArray(request.items);
    payload["multiSelect"] = request.multiSelect;
    payload["initialSelection"] = request.initialSelection;
    payload["fileMode"] = wstring_to_utf8(request.fileMode);
    payload["fileFilters"] = textArray(request.fileFilters);
    payload["defaultPath"] = wstring_to_utf8(request.defaultPath);
    payload["suggestedName"] = wstring_to_utf8(request.suggestedName);
    payload["historyKey"] = wstring_to_utf8(request.historyKey);
    payload["fontFamily"] = wstring_to_utf8(request.fontFamily);
    payload["fontSize"] = request.fontSize;
    payload["fontBold"] = request.fontBold;
    payload["fontItalic"] = request.fontItalic;
    return payload.dump(-1, ' ', false, nlohmann::json::error_handler_t::replace);
}
//=============================================================================
bool
guiDialogResponseFromJson(const std::string& text, GuiDialogResponse& response)
{
    const nlohmann::json reply = nlohmann::json::parse(text, nullptr, false);
    if (reply.is_discarded() || !reply.is_object()) {
        return false;
    }
    auto flag = [&reply](const char* name) {
        return reply.contains(name) && reply[name].is_boolean() && reply[name].get<bool>();
    };
    auto string = [&reply](const char* name) {
        return reply.contains(name) && reply[name].is_string()
            ? utf8_to_wstring(reply[name].get<std::string>())
            : std::wstring();
    };
    response.ok = flag("ok");
    response.button = string("button");
    response.checkboxChecked = flag("checkboxChecked");
    response.helpRequested = flag("help");
    response.values = textVector(reply, "values");
    response.selectedIndices.clear();
    if (reply.contains("selectedIndices") && reply["selectedIndices"].is_array()) {
        for (const auto& index : reply["selectedIndices"]) {
            if (index.is_number()) {
                response.selectedIndices.push_back(index.get<int>());
            }
        }
    }
    response.path = string("path");
    return true;
}
//=============================================================================
nlohmann::json
textArray(const std::vector<std::wstring>& texts)
{
    nlohmann::json array = nlohmann::json::array();
    for (const std::wstring& text : texts) {
        array.push_back(wstring_to_utf8(text));
    }
    return array;
}
//=============================================================================
std::vector<std::wstring>
textVector(const nlohmann::json& reply, const char* name)
{
    std::vector<std::wstring> texts;
    if (reply.contains(name) && reply[name].is_array()) {
        for (const auto& value : reply[name]) {
            if (value.is_string()) {
                texts.push_back(utf8_to_wstring(value.get<std::string>()));
            }
        }
    }
    return texts;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
