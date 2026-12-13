//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "WebViewNativeMenuWin32.hpp"
#include <iostream>
#include <string>
#include <vector>
//=============================================================================
using namespace Nelson;
//=============================================================================
// what the page of the window would hear: moves and sizes of its area
static int pageMoves = 0;
static int pageSizes = 0;
static std::vector<std::string> actions;
static int focusBack = 0;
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
static LRESULT CALLBACK
testWindowProc(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam)
{
    LRESULT result = 0;
    if (windowNativeMenuProc(hwnd, message, wParam, lParam, &result)) {
        return result;
    }
    if (message == WM_MOVE) {
        ++pageMoves;
    }
    if (message == WM_SIZE) {
        ++pageSizes;
    }
    return DefWindowProcW(hwnd, message, wParam, lParam);
}
//=============================================================================
static HWND
createWindow(DWORD style, int x, int y)
{
    static const wchar_t* const CLASS_NAME = L"NelsonNativeMenuTest";
    static bool registered = false;
    if (!registered) {
        WNDCLASSW windowClass = {};
        windowClass.lpfnWndProc = testWindowProc;
        windowClass.hInstance = GetModuleHandleW(nullptr);
        windowClass.lpszClassName = CLASS_NAME;
        registered = RegisterClassW(&windowClass) != 0;
    }
    // never shown: a bar is installed and read the same way
    return CreateWindowExW(0, CLASS_NAME, L"native menu test", style, x, y, 420, 320, nullptr,
        nullptr, GetModuleHandleW(nullptr), nullptr);
}
//=============================================================================
static NativeMenuHost
testHost()
{
    NativeMenuHost host;
    host.runAction = [](const std::string& action) { actions.push_back(action); };
    host.focusPage = []() { ++focusBack; };
    return host;
}
//=============================================================================
static NativeMenuItem
item(const std::string& label, const std::string& action)
{
    NativeMenuItem entry;
    entry.label = label;
    entry.action = action;
    return entry;
}
//=============================================================================
static NativeMenuItem
menu(const std::string& label, const std::vector<NativeMenuItem>& items)
{
    NativeMenuItem entry;
    entry.label = label;
    entry.submenu = true;
    entry.items = items;
    return entry;
}
//=============================================================================
// File and Mine, with every kind of item, as a figure window publishes them
static NativeMenuBar
figureBar()
{
    NativeMenuItem separator;
    separator.separator = true;
    NativeMenuItem close = item("Close", "");
    close.role = "closeWindow";
    NativeMenuItem unknown = item("Services", "");
    unknown.role = "services";
    NativeMenuItem hello = item("Say & hello", "20");
    hello.shortcut = "cmd+k";
    hello.checked = true;
    NativeMenuItem off = item("Off", "21");
    off.enabled = false;
    NativeMenuBar bar;
    bar.menus.push_back(menu("File", { item("New", "10"), separator, close, unknown }));
    bar.menus.push_back(menu("Mine", { hello, off, menu("More", { item("Deep", "22") }) }));
    bar.keepPageSize = true;
    return bar;
}
//=============================================================================
// no menu left, as a figure window publishes it
static NativeMenuBar
noFigureBar()
{
    NativeMenuBar none;
    none.keepPageSize = true;
    return none;
}
//=============================================================================
static std::wstring
menuText(HMENU list, int position)
{
    wchar_t text[128] = {};
    GetMenuStringW(list, static_cast<UINT>(position), text, 127, MF_BYPOSITION);
    return text;
}
//=============================================================================
static RECT
clientOnScreen(HWND hwnd)
{
    RECT client = { 0, 0, 0, 0 };
    GetClientRect(hwnd, &client);
    MapWindowPoints(hwnd, nullptr, reinterpret_cast<POINT*>(&client), 2);
    return client;
}
//=============================================================================
static bool
sameRect(const RECT& a, const RECT& b)
{
    return a.left == b.left && a.top == b.top && a.right == b.right && a.bottom == b.bottom;
}
//=============================================================================
static bool
testBarShowsMenus(HWND hwnd)
{
    setWindowNativeMenu(hwnd, figureBar(), testHost());
    HMENU bar = GetMenu(hwnd);
    bool ok = expect(bar != nullptr, "the window must have a menu bar");
    if (bar == nullptr) {
        return false;
    }
    ok = expect(GetMenuItemCount(bar) == 2, "the bar must have two menus") && ok;
    ok = expect(menuText(bar, 0) == L"File" && menuText(bar, 1) == L"Mine",
             "the bar must show File then Mine")
        && ok;
    HMENU file = GetSubMenu(bar, 0);
    HMENU mine = GetSubMenu(bar, 1);
    ok = expect(file != nullptr && mine != nullptr, "each menu must open a list") && ok;
    if (file == nullptr || mine == nullptr) {
        return false;
    }
    ok = expect(GetMenuItemCount(file) == 4, "File must have four items") && ok;
    ok = expect((GetMenuState(file, 1, MF_BYPOSITION) & MF_SEPARATOR) != 0,
             "the second item of File must be a separator")
        && ok;
    ok = expect((GetMenuState(file, 2, MF_BYPOSITION) & MF_GRAYED) == 0,
             "an item the window runs itself must be enabled")
        && ok;
    ok = expect((GetMenuState(file, 3, MF_BYPOSITION) & MF_GRAYED) != 0,
             "an item nothing can run must be grayed")
        && ok;
    ok = expect(menuText(mine, 0) == L"Say && hello\tCtrl+K",
             "an item must show its name as written, then its shortcut")
        && ok;
    ok = expect((GetMenuState(mine, 0, MF_BYPOSITION) & MF_CHECKED) != 0,
             "a checked item must have its mark")
        && ok;
    ok = expect((GetMenuState(mine, 1, MF_BYPOSITION) & MF_GRAYED) != 0,
             "a disabled item must be grayed")
        && ok;
    HMENU more = GetSubMenu(mine, 2);
    ok = expect(more != nullptr && GetMenuItemCount(more) == 1 && menuText(more, 0) == L"Deep",
             "a menu in a menu must open its own list")
        && ok;
    return ok;
}
//=============================================================================
static bool
testCommands(HWND hwnd)
{
    setWindowNativeMenu(hwnd, figureBar(), testHost());
    HMENU bar = GetMenu(hwnd);
    if (!expect(bar != nullptr, "the window must have a menu bar")) {
        return false;
    }
    HMENU file = GetSubMenu(bar, 0);
    HMENU mine = GetSubMenu(bar, 1);
    actions.clear();
    SendMessageW(hwnd, WM_COMMAND, GetMenuItemID(mine, 0), 0);
    SendMessageW(hwnd, WM_COMMAND, GetMenuItemID(GetSubMenu(mine, 2), 0), 0);
    bool ok = expect(actions.size() == 2 && actions[0] == "20" && actions[1] == "22",
        "selecting an item must give its action to the page");
    // not a command of the bar: a control notification, an unknown number
    SendMessageW(hwnd, WM_COMMAND, MAKEWPARAM(GetMenuItemID(mine, 0), 1), 0);
    SendMessageW(hwnd, WM_COMMAND, 0xE000, 0);
    ok = expect(actions.size() == 2, "only the commands of the bar run an action") && ok;
    // Close is run by the window itself
    MSG posted;
    while (PeekMessageW(&posted, hwnd, WM_CLOSE, WM_CLOSE, PM_REMOVE)) { }
    SendMessageW(hwnd, WM_COMMAND, GetMenuItemID(file, 2), 0);
    ok = expect(PeekMessageW(&posted, hwnd, WM_CLOSE, WM_CLOSE, PM_REMOVE) != FALSE,
             "Close must ask the window to close")
        && ok;
    ok = expect(actions.size() == 2, "Close must not run an action of the page") && ok;
    return ok;
}
//=============================================================================
static bool
testClientAreaStays(HWND hwnd)
{
    const NativeMenuBar none = noFigureBar();
    setWindowNativeMenu(hwnd, none, testHost());
    bool ok = expect(GetMenu(hwnd) == nullptr, "no menu: the window must have no bar");
    const RECT before = clientOnScreen(hwnd);
    pageMoves = 0;
    pageSizes = 0;
    setWindowNativeMenu(hwnd, figureBar(), testHost());
    ok = expect(GetMenu(hwnd) != nullptr, "the bar must be back") && ok;
    ok = expect(sameRect(before, clientOnScreen(hwnd)),
             "the client area must keep its size and its place when the bar appears")
        && ok;
    ok = expect(pageMoves == 0 && pageSizes == 0,
             "the page must not hear of a move or a size when the bar appears")
        && ok;
    setWindowNativeMenu(hwnd, none, testHost());
    ok = expect(GetMenu(hwnd) == nullptr, "the bar must go") && ok;
    ok = expect(sameRect(before, clientOnScreen(hwnd)),
             "the client area must keep its size and its place when the bar goes")
        && ok;
    ok = expect(pageMoves == 0 && pageSizes == 0,
             "the page must not hear of a move or a size when the bar goes")
        && ok;
    return ok;
}
//=============================================================================
// a window that is not sized from its page: the desktop
static bool
testWindowKeepsItsSize(HWND hwnd)
{
    const NativeMenuBar none;
    setWindowNativeMenu(hwnd, none, testHost());
    bool ok = expect(GetMenu(hwnd) == nullptr, "no menu: the window must have no bar");
    RECT windowBefore;
    GetWindowRect(hwnd, &windowBefore);
    const RECT before = clientOnScreen(hwnd);
    pageSizes = 0;
    NativeMenuBar bar = figureBar();
    bar.keepPageSize = false;
    setWindowNativeMenu(hwnd, bar, testHost());
    RECT window;
    GetWindowRect(hwnd, &window);
    const RECT with = clientOnScreen(hwnd);
    ok = expect(GetMenu(hwnd) != nullptr, "the bar must show") && ok;
    ok = expect(sameRect(windowBefore, window), "the window must keep its size when the bar shows")
        && ok;
    ok = expect(with.top > before.top && with.bottom == before.bottom,
             "the bar must take its height from the page")
        && ok;
    ok = expect(pageSizes > 0, "the page must hear of its new height") && ok;
    pageSizes = 0;
    setWindowNativeMenu(hwnd, none, testHost());
    GetWindowRect(hwnd, &window);
    ok = expect(sameRect(windowBefore, window), "the window must keep its size when the bar goes")
        && ok;
    ok = expect(sameRect(before, clientOnScreen(hwnd)) && pageSizes > 0,
             "the page must get its height back")
        && ok;
    return ok;
}
//=============================================================================
static bool
testTopOfScreen()
{
    MONITORINFO monitor;
    monitor.cbSize = sizeof(monitor);
    const POINT origin = { 0, 0 };
    if (!GetMonitorInfoW(MonitorFromPoint(origin, MONITOR_DEFAULTTOPRIMARY), &monitor)) {
        return true;
    }
    HWND hwnd = createWindow(WS_OVERLAPPEDWINDOW, monitor.rcWork.left + 40, monitor.rcWork.top);
    if (hwnd == nullptr) {
        return true;
    }
    const RECT before = clientOnScreen(hwnd);
    pageMoves = 0;
    pageSizes = 0;
    setWindowNativeMenu(hwnd, figureBar(), testHost());
    RECT window;
    GetWindowRect(hwnd, &window);
    const RECT after = clientOnScreen(hwnd);
    bool ok = expect(window.top >= monitor.rcWork.top,
        "a window at the top of the screen must keep its title bar on screen");
    ok = expect(after.bottom - after.top == before.bottom - before.top
                 && after.right - after.left == before.right - before.left,
             "the client area must keep its size at the top of the screen")
        && ok;
    ok = expect(after.top > before.top && pageMoves > 0 && pageSizes == 0,
             "the page must hear that its area moved down, not that it changed size")
        && ok;
    DestroyWindow(hwnd);
    return ok;
}
//=============================================================================
static bool
testRepublish(HWND hwnd)
{
    NativeMenuBar bar = figureBar();
    setWindowNativeMenu(hwnd, bar, testHost());
    HMENU shown = GetMenu(hwnd);
    if (!expect(shown != nullptr, "the window must have a menu bar")) {
        return false;
    }
    HMENU mine = GetSubMenu(shown, 1);
    setWindowNativeMenu(hwnd, bar, testHost());
    bool ok = expect(GetMenu(hwnd) == shown && GetSubMenu(shown, 1) == mine,
        "the same menus published again must change nothing");
    // an item changes, not the names of the bar: the bar itself stays
    bar.menus[1].items[0].checked = false;
    bar.menus[1].items[1].enabled = true;
    setWindowNativeMenu(hwnd, bar, testHost());
    ok = expect(GetMenu(hwnd) == shown, "a change in a list must keep the bar") && ok;
    mine = GetSubMenu(shown, 1);
    ok = expect(mine != nullptr && (GetMenuState(mine, 0, MF_BYPOSITION) & MF_CHECKED) == 0
                 && (GetMenuState(mine, 1, MF_BYPOSITION) & MF_GRAYED) == 0,
             "a change in a list must show")
        && ok;
    actions.clear();
    SendMessageW(hwnd, WM_COMMAND, GetMenuItemID(mine, 1), 0);
    ok = expect(actions.size() == 1 && actions[0] == "21", "the changed list must run its items")
        && ok;
    // the dark scheme draws the same bar otherwise
    bar.dark = true;
    setWindowNativeMenu(hwnd, bar, testHost());
    ok = expect(GetMenu(hwnd) == shown, "another scheme must keep the bar") && ok;
    // another menu in the bar: the bar is built again
    bar.menus.push_back(menu("Help", { item("About", "30") }));
    setWindowNativeMenu(hwnd, bar, testHost());
    ok = expect(GetMenu(hwnd) != nullptr && GetMenuItemCount(GetMenu(hwnd)) == 3,
             "a new menu must show in the bar")
        && ok;
    return ok;
}
//=============================================================================
static bool
testKeys(HWND hwnd)
{
    setWindowNativeMenu(hwnd, figureBar(), testHost());
    MSG posted;
    while (PeekMessageW(&posted, hwnd, WM_SYSCOMMAND, WM_SYSCOMMAND, PM_REMOVE)) { }
    bool ok = expect(windowNativeMenuTakesKey(hwnd, VK_F10, false), "F10 must go to the bar");
    ok = expect(PeekMessageW(&posted, hwnd, WM_SYSCOMMAND, WM_SYSCOMMAND, PM_REMOVE) != FALSE
                 && posted.wParam == SC_KEYMENU && posted.lParam == 0,
             "F10 must open the bar")
        && ok;
    ok = expect(windowNativeMenuTakesKey(hwnd, 'M', true), "Alt+M must go to the menu Mine") && ok;
    ok = expect(PeekMessageW(&posted, hwnd, WM_SYSCOMMAND, WM_SYSCOMMAND, PM_REMOVE) != FALSE
                 && posted.wParam == SC_KEYMENU && posted.lParam == 'M',
             "Alt+M must open the menu Mine")
        && ok;
    ok = expect(!windowNativeMenuTakesKey(hwnd, 'Z', true), "Alt+Z is the name of no menu") && ok;
    ok = expect(!windowNativeMenuTakesKey(hwnd, 'M', false), "M alone must stay with the page")
        && ok;
    ok = expect(PeekMessageW(&posted, hwnd, WM_SYSCOMMAND, WM_SYSCOMMAND, PM_REMOVE) == FALSE,
             "a key left to the page must open nothing")
        && ok;
    NativeMenuBar none;
    setWindowNativeMenu(hwnd, none, testHost());
    ok = expect(!windowNativeMenuTakesKey(hwnd, VK_F10, false),
             "without a bar F10 must stay with the page")
        && ok;
    return ok;
}
//=============================================================================
static bool
testNoTitleBar()
{
    HWND hwnd = createWindow(WS_POPUP, 300, 300);
    if (hwnd == nullptr) {
        return true;
    }
    setWindowNativeMenu(hwnd, figureBar(), testHost());
    const bool ok
        = expect(GetMenu(hwnd) == nullptr, "a window without a title bar has no menu bar");
    DestroyWindow(hwnd);
    return ok;
}
//=============================================================================
int
main()
{
    HWND hwnd = createWindow(WS_OVERLAPPEDWINDOW, 300, 300);
    if (hwnd == nullptr) {
        // no desktop to create a window on: nothing can be checked here
        std::cout << "skipped: no window can be created\n";
        return 0;
    }
    bool ok = testBarShowsMenus(hwnd);
    ok = testCommands(hwnd) && ok;
    ok = testClientAreaStays(hwnd) && ok;
    ok = testWindowKeepsItsSize(hwnd) && ok;
    ok = testRepublish(hwnd) && ok;
    ok = testKeys(hwnd) && ok;
    DestroyWindow(hwnd);
    ok = testTopOfScreen() && ok;
    ok = testNoTitleBar() && ok;
    // a window that is gone is ignored
    setWindowNativeMenu(hwnd, figureBar(), testHost());
    return ok ? 0 : 1;
}
//=============================================================================
