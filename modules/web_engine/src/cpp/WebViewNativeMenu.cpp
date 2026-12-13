//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "WebViewNativeMenu.hpp"
#include <cctype>
#include <nlohmann/json.hpp>
//=============================================================================
namespace Nelson {
//=============================================================================
// Submenus deeper than this are dropped: no real menu goes that far.
static const int MAX_MENU_DEPTH = 8;
//=============================================================================
static std::string
textOf(const nlohmann::json& object, const char* key);
static bool
flagOf(const nlohmann::json& object, const char* key, bool fallback);
static std::vector<NativeMenuItem>
itemsOf(const nlohmann::json& list, int depth);
static bool
sameItems(const std::vector<NativeMenuItem>& a, const std::vector<NativeMenuItem>& b);
static std::string
keyName(const std::string& key);
//=============================================================================
bool
parseNativeMenuMessage(const std::string& json, NativeMenuBar& bar)
{
    const nlohmann::json message = nlohmann::json::parse(json, nullptr, false);
    if (!message.is_object()) {
        return false;
    }
    const auto found = message.find("webuiNativeMenu");
    if (found == message.end() || !found->is_object() || textOf(*found, "type") != "set") {
        return false;
    }
    const auto menus = found->find("menus");
    if (menus == found->end() || !menus->is_array()) {
        return false;
    }
    bar = NativeMenuBar();
    bar.dark = textOf(*found, "scheme") == "dark";
    bar.keepPageSize = flagOf(*found, "keepPageSize", false);
    for (const auto& menu : *menus) {
        if (!menu.is_object()) {
            continue;
        }
        const auto items = menu.find("items");
        NativeMenuItem top;
        top.label = textOf(menu, "label");
        if (top.label.empty() || items == menu.end() || !items->is_array()) {
            continue;
        }
        top.submenu = true;
        top.items = itemsOf(*items, 1);
        bar.menus.push_back(std::move(top));
    }
    return true;
}
//=============================================================================
std::string
nativeMenuShortcutText(const std::string& shortcut)
{
    bool ctrl = false;
    bool alt = false;
    bool shift = false;
    std::string key;
    size_t start = 0;
    while (start <= shortcut.size()) {
        size_t end = shortcut.find('+', start);
        if (end == std::string::npos) {
            end = shortcut.size();
        }
        std::string part = shortcut.substr(start, end - start);
        // a '+' key: "cmd++"
        if (part.empty() && end < shortcut.size() && end + 1 == shortcut.size()) {
            part = "+";
            end = shortcut.size();
        }
        std::string lower = part;
        for (char& c : lower) {
            c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
        }
        if (lower == "cmd" || lower == "command" || lower == "ctrl" || lower == "control") {
            ctrl = true;
        } else if (lower == "alt" || lower == "option") {
            alt = true;
        } else if (lower == "shift") {
            shift = true;
        } else if (!part.empty()) {
            key = part;
        }
        start = end + 1;
    }
    if (key.empty()) {
        return std::string();
    }
    std::string text;
    if (ctrl) {
        text += "Ctrl+";
    }
    if (alt) {
        text += "Alt+";
    }
    if (shift) {
        text += "Shift+";
    }
    return text + keyName(key);
}
//=============================================================================
std::string
nativeMenuItemText(const NativeMenuItem& item)
{
    std::string text;
    text.reserve(item.label.size() + 16);
    for (const char c : item.label) {
        // a tab would start the shortcut column
        if (c == '\t') {
            text += ' ';
            continue;
        }
        text += c;
        if (c == '&') {
            text += '&';
        }
    }
    const std::string shortcut
        = item.submenu ? std::string() : nativeMenuShortcutText(item.shortcut);
    if (!shortcut.empty()) {
        text += '\t';
        text += shortcut;
    }
    return text;
}
//=============================================================================
std::string
nativeMenuActionScript(const std::string& action)
{
    // the JSON text of a string is also its JavaScript text, but for these two separators
    std::string literal
        = nlohmann::json(action).dump(-1, ' ', false, nlohmann::json::error_handler_t::replace);
    static const std::string separators[] = { "\xE2\x80\xA8", "\xE2\x80\xA9" };
    static const char* const escaped[] = { "\\u2028", "\\u2029" };
    for (int k = 0; k < 2; ++k) {
        size_t at = 0;
        while ((at = literal.find(separators[k], at)) != std::string::npos) {
            literal.replace(at, separators[k].size(), escaped[k]);
        }
    }
    return "window.dispatchEvent(new CustomEvent('webui:native-menu-action',{detail:{action:"
        + literal + "}}));";
}
//=============================================================================
bool
sameNativeMenuBar(const NativeMenuBar& a, const NativeMenuBar& b)
{
    return a.dark == b.dark && a.keepPageSize == b.keepPageSize && sameItems(a.menus, b.menus);
}
//=============================================================================
std::string
textOf(const nlohmann::json& object, const char* key)
{
    const auto found = object.find(key);
    return found != object.end() && found->is_string() ? found->get<std::string>() : std::string();
}
//=============================================================================
bool
flagOf(const nlohmann::json& object, const char* key, bool fallback)
{
    const auto found = object.find(key);
    return found != object.end() && found->is_boolean() ? found->get<bool>() : fallback;
}
//=============================================================================
std::vector<NativeMenuItem>
itemsOf(const nlohmann::json& list, int depth)
{
    std::vector<NativeMenuItem> items;
    for (const auto& entry : list) {
        if (!entry.is_object()) {
            continue;
        }
        NativeMenuItem item;
        if (flagOf(entry, "separator", false)) {
            item.separator = true;
            items.push_back(std::move(item));
            continue;
        }
        item.label = textOf(entry, "label");
        if (item.label.empty()) {
            continue;
        }
        item.action = textOf(entry, "action");
        item.role = textOf(entry, "role");
        item.shortcut = textOf(entry, "shortcut");
        item.enabled = flagOf(entry, "enabled", true);
        item.checked = flagOf(entry, "checked", false);
        const auto children = entry.find("items");
        if (children != entry.end() && children->is_array()) {
            item.submenu = true;
            if (depth < MAX_MENU_DEPTH) {
                item.items = itemsOf(*children, depth + 1);
            }
        }
        items.push_back(std::move(item));
    }
    return items;
}
//=============================================================================
bool
sameItems(const std::vector<NativeMenuItem>& a, const std::vector<NativeMenuItem>& b)
{
    if (a.size() != b.size()) {
        return false;
    }
    for (size_t k = 0; k < a.size(); ++k) {
        const NativeMenuItem& x = a[k];
        const NativeMenuItem& y = b[k];
        if (x.label != y.label || x.action != y.action || x.role != y.role
            || x.shortcut != y.shortcut || x.enabled != y.enabled || x.checked != y.checked
            || x.separator != y.separator || x.submenu != y.submenu
            || !sameItems(x.items, y.items)) {
            return false;
        }
    }
    return true;
}
//=============================================================================
std::string
keyName(const std::string& key)
{
    // one character: shown in upper case when it is a letter of the ASCII range
    if (key.size() == 1) {
        return std::string(1, static_cast<char>(std::toupper(static_cast<unsigned char>(key[0]))));
    }
    std::string lower = key;
    for (char& c : lower) {
        c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
    }
    // a named key: "enter" -> "Enter", "f5" -> "F5"
    std::string name = lower;
    name[0] = static_cast<char>(std::toupper(static_cast<unsigned char>(name[0])));
    return name;
}
//=============================================================================
}
//=============================================================================
