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
#ifdef _WIN32
#include <functional>
#include <string>
#include <windows.h>
#include "WebViewNativeMenu.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// What a window does for its page once a menu is used. Both run on the thread of the window.
struct NativeMenuHost
{
    // the user selected the item of this action
    std::function<void(const std::string& action)> runAction;
    // the menus closed: the page takes the keyboard back
    std::function<void()> focusPage;
};
//=============================================================================
// Shows these menus in a bar of the window, or removes the bar when there are none.
// The client area keeps its size and its place on screen. Thread of the window only.
void
setWindowNativeMenu(HWND hwnd, const NativeMenuBar& bar, const NativeMenuHost& host);
//=============================================================================
// True when the key opens a menu of the bar (F10, Alt+letter): the page must not get it.
bool
windowNativeMenuTakesKey(HWND hwnd, UINT virtualKey, bool altDown);
//=============================================================================
// The messages of the window the bar needs. True when `result` is the answer.
bool
windowNativeMenuProc(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam, LRESULT* result);
//=============================================================================
}
//=============================================================================
#endif
//=============================================================================
