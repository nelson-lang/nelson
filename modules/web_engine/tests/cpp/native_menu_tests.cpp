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
#include <iostream>
#include <string>
//=============================================================================
using namespace Nelson;
//=============================================================================
static bool
expect(bool condition, const std::string& message)
{
    if (!condition) {
        std::cerr << message << '\n';
    }
    return condition;
}
//=============================================================================
// the message of a figure window: two menus, every kind of item
static const char* const FIGURE_MESSAGE
    = R"({"webuiNativeMenu":{"type":"set","scheme":"dark","keepPageSize":true,"menus":[
  {"label":"File","items":[
    {"label":"Open...","action":"11","shortcut":"cmd+o","enabled":true},
    {"separator":true},
    {"label":"Save & Close","action":"12","enabled":false},
    {"label":"Recent","enabled":true,"items":[{"label":"a.fig","action":"14","checked":true}]},
    {"label":"Minimize","role":"minimize"},
    {"action":"no label"},
    "not an item"
  ]},
  {"label":"Mine","items":[{"label":"Mine","action":"20"}]},
  {"label":"No list"},
  {"items":[]}
]}})";
//=============================================================================
static bool
testParse()
{
    NativeMenuBar bar;
    bool ok = expect(parseNativeMenuMessage(FIGURE_MESSAGE, bar), "the message must be read");
    ok = expect(bar.dark, "the scheme must be dark") && ok;
    ok = expect(bar.keepPageSize, "the page of a figure keeps its size") && ok;
    ok = expect(bar.menus.size() == 2, "menus without a name or a list are dropped") && ok;
    if (bar.menus.size() != 2) {
        return false;
    }
    const NativeMenuItem& file = bar.menus[0];
    ok = expect(file.label == "File" && file.submenu, "first menu must be File") && ok;
    ok = expect(file.items.size() == 5, "File must have five items") && ok;
    if (file.items.size() != 5) {
        return false;
    }
    ok = expect(file.items[0].label == "Open..." && file.items[0].action == "11"
                 && file.items[0].shortcut == "cmd+o" && file.items[0].enabled
                 && !file.items[0].checked && !file.items[0].submenu,
             "Open... must keep its action and its shortcut")
        && ok;
    ok = expect(file.items[1].separator, "second item must be a separator") && ok;
    ok = expect(!file.items[2].enabled, "Save & Close must be disabled") && ok;
    ok = expect(file.items[3].submenu && file.items[3].items.size() == 1
                 && file.items[3].items[0].checked,
             "Recent must open a list with one checked item")
        && ok;
    ok = expect(file.items[4].role == "minimize" && file.items[4].enabled,
             "an item is enabled unless said otherwise")
        && ok;
    ok = expect(bar.menus[1].items.size() == 1 && bar.menus[1].items[0].action == "20",
             "second menu must list itself")
        && ok;
    return ok;
}
//=============================================================================
static bool
testParseOtherMessages()
{
    NativeMenuBar bar;
    bool ok = true;
    ok = expect(!parseNativeMenuMessage("", bar), "an empty message is not for the menus") && ok;
    ok = expect(!parseNativeMenuMessage("{not json", bar), "broken JSON is refused") && ok;
    ok = expect(!parseNativeMenuMessage("[1,2]", bar), "an array is refused") && ok;
    ok = expect(!parseNativeMenuMessage(R"({"other":{"type":"set","menus":[]}})", bar),
             "a message of another channel is refused")
        && ok;
    ok = expect(!parseNativeMenuMessage(R"({"webuiNativeMenu":{"type":"get","menus":[]}})", bar),
             "another type is refused")
        && ok;
    ok = expect(!parseNativeMenuMessage(R"({"webuiNativeMenu":{"type":"set"}})", bar),
             "menus are required")
        && ok;
    // no menu at all removes the bar: a valid message
    ok = expect(parseNativeMenuMessage(R"({"webuiNativeMenu":{"type":"set","menus":[]}})", bar),
             "an empty list of menus is read")
        && ok;
    ok = expect(bar.menus.empty() && !bar.dark, "an empty bar, light by default") && ok;
    ok = expect(!bar.keepPageSize, "the window keeps its size by default") && ok;
    return ok;
}
//=============================================================================
static bool
testDeepMenusStop()
{
    // a list nested without end must not be followed to its end
    std::string nested = R"({"label":"x","action":"a"})";
    for (int k = 0; k < 40; ++k) {
        nested = R"({"label":"m","items":[)" + nested + "]}";
    }
    NativeMenuBar bar;
    bool ok = expect(parseNativeMenuMessage(
                         R"({"webuiNativeMenu":{"type":"set","menus":[)" + nested + "]}}", bar),
        "nested menus must be read");
    int depth = 0;
    const NativeMenuItem* item = bar.menus.empty() ? nullptr : &bar.menus[0];
    while (item != nullptr && !item->items.empty()) {
        item = &item->items[0];
        ++depth;
    }
    return expect(depth > 0 && depth <= 8, "nested menus must stop at a fixed depth") && ok;
}
//=============================================================================
static bool
testShortcutText()
{
    bool ok = true;
    ok = expect(nativeMenuShortcutText("cmd+k") == "Ctrl+K", "cmd+k is Ctrl+K") && ok;
    ok = expect(nativeMenuShortcutText("ctrl+k") == "Ctrl+K", "ctrl+k is Ctrl+K") && ok;
    ok = expect(nativeMenuShortcutText("shift+cmd+s") == "Ctrl+Shift+S",
             "modifiers come in the order Ctrl, Alt, Shift")
        && ok;
    ok = expect(nativeMenuShortcutText("alt+cmd+h") == "Ctrl+Alt+H", "alt+cmd+h is Ctrl+Alt+H")
        && ok;
    ok = expect(nativeMenuShortcutText("cmd+,") == "Ctrl+,", "cmd+, is Ctrl+,") && ok;
    ok = expect(nativeMenuShortcutText("cmd++") == "Ctrl++", "cmd++ is Ctrl++") && ok;
    ok = expect(nativeMenuShortcutText("cmd+f5") == "Ctrl+F5", "a named key starts upper case")
        && ok;
    ok = expect(nativeMenuShortcutText("cmd+enter") == "Ctrl+Enter", "cmd+enter is Ctrl+Enter")
        && ok;
    ok = expect(nativeMenuShortcutText("").empty(), "no shortcut gives no text") && ok;
    ok = expect(nativeMenuShortcutText("cmd").empty(), "a modifier alone is no shortcut") && ok;
    return ok;
}
//=============================================================================
static bool
testItemText()
{
    bool ok = true;
    NativeMenuItem item;
    item.label = "Save & Close";
    ok = expect(nativeMenuItemText(item) == "Save && Close", "'&' is shown, not a mnemonic") && ok;
    item.label = "Go";
    item.shortcut = "cmd+k";
    ok = expect(nativeMenuItemText(item) == "Go\tCtrl+K", "the shortcut follows a tab") && ok;
    item.label = "a\tb";
    item.shortcut.clear();
    ok = expect(nativeMenuItemText(item) == "a b", "a tab in a name is a space") && ok;
    // an item that opens a list shows no shortcut
    item.label = "Recent";
    item.shortcut = "cmd+r";
    item.submenu = true;
    ok = expect(nativeMenuItemText(item) == "Recent", "a list shows no shortcut") && ok;
    return ok;
}
//=============================================================================
static bool
testActionScript()
{
    bool ok = true;
    ok = expect(nativeMenuActionScript("42")
                 == "window.dispatchEvent(new CustomEvent('webui:native-menu-action',"
                    "{detail:{action:\"42\"}}));",
             "the script must send the action to the page")
        && ok;
    const std::string quoted = nativeMenuActionScript("a\"b\\c\nd");
    ok = expect(quoted.find("\"a\\\"b\\\\c\\nd\"") != std::string::npos,
             "quotes, backslashes and new lines must be escaped")
        && ok;
    // these two end a line in a script
    const std::string separators = nativeMenuActionScript("x\xE2\x80\xA8y\xE2\x80\xA9z");
    ok = expect(separators.find("x\\u2028y\\u2029z") != std::string::npos,
             "line and paragraph separators must be escaped")
        && ok;
    return ok;
}
//=============================================================================
static bool
testSameBar()
{
    NativeMenuBar first;
    NativeMenuBar second;
    bool ok = expect(parseNativeMenuMessage(FIGURE_MESSAGE, first)
            && parseNativeMenuMessage(FIGURE_MESSAGE, second),
        "the message must be read twice");
    ok = expect(sameNativeMenuBar(first, second), "the same message gives the same bar") && ok;
    second.menus[0].items[3].items[0].checked = false;
    ok = expect(!sameNativeMenuBar(first, second), "a check mark deep in a list is a change") && ok;
    second = first;
    second.dark = false;
    ok = expect(!sameNativeMenuBar(first, second), "another scheme is a change") && ok;
    second = first;
    second.keepPageSize = false;
    ok = expect(!sameNativeMenuBar(first, second), "another way to take the height is a change")
        && ok;
    return ok;
}
//=============================================================================
int
main()
{
    bool ok = testParse();
    ok = testParseOtherMessages() && ok;
    ok = testDeepMenusStop() && ok;
    ok = testShortcutText() && ok;
    ok = testItemText() && ok;
    ok = testActionScript() && ok;
    ok = testSameBar() && ok;
    return ok ? 0 : 1;
}
//=============================================================================
