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
#include <vector>
#include "nlsWeb_engine_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// One item of a menu a page publishes for the menu bar of its window. Text is UTF-8.
struct NativeMenuItem
{
    std::string label;
    std::string action;
    std::string role;
    std::string shortcut;
    bool enabled = true;
    bool checked = false;
    bool separator = false;
    // opens a list of items, even an empty one
    bool submenu = false;
    std::vector<NativeMenuItem> items;
};
//=============================================================================
struct NativeMenuBar
{
    std::vector<NativeMenuItem> menus;
    bool dark = false;
    // the window grows by the height of the bar, for a page that sizes its window;
    // otherwise the window keeps its size and the page gives the bar its height
    bool keepPageSize = false;
};
//=============================================================================
// Reads the message a page posts to set its menus. False for any other message.
NLSWEB_ENGINE_IMPEXP bool
parseNativeMenuMessage(const std::string& json, NativeMenuBar& bar);
//=============================================================================
// "cmd+k" as a bar of the window shows it: "Ctrl+K". Empty for an empty shortcut.
NLSWEB_ENGINE_IMPEXP std::string
nativeMenuShortcutText(const std::string& shortcut);
//=============================================================================
// The text of an item of a Win32 menu: '&' doubled, then a tab and the shortcut.
NLSWEB_ENGINE_IMPEXP std::string
nativeMenuItemText(const NativeMenuItem& item);
//=============================================================================
// The script that tells the page which action the user selected.
NLSWEB_ENGINE_IMPEXP std::string
nativeMenuActionScript(const std::string& action);
//=============================================================================
NLSWEB_ENGINE_IMPEXP bool
sameNativeMenuBar(const NativeMenuBar& a, const NativeMenuBar& b);
//=============================================================================
}
//=============================================================================
