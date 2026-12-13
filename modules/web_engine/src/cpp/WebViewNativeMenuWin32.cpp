//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#ifdef _WIN32
//=============================================================================
#include "WebViewNativeMenuWin32.hpp"
#include <unordered_map>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
// Identifiers of the menu commands of a window: FIRST_COMMAND + index of the item.
static const UINT FIRST_COMMAND = 0x1000;
static const UINT LAST_COMMAND = 0xEFFF;
//=============================================================================
// Colors of a dark bar: those of the dark page under it.
static const COLORREF DARK_BAR = RGB(0x25, 0x25, 0x26);
static const COLORREF DARK_BAR_HOT = RGB(0x3C, 0x3C, 0x3F);
static const COLORREF DARK_BAR_TEXT = RGB(0xD4, 0xD4, 0xD4);
static const COLORREF DARK_BAR_DISABLED = RGB(0x85, 0x85, 0x85);
static const COLORREF DARK_BAR_LINE = RGB(0x33, 0x33, 0x33);
//=============================================================================
// Messages and structures the system sends a window to draw its themed menu bar.
static const UINT WM_UAHDRAWMENU = 0x0091;
static const UINT WM_UAHDRAWMENUITEM = 0x0092;
struct UahMenu
{
    HMENU hmenu;
    HDC hdc;
    DWORD flags;
};
struct UahMenuItem
{
    int position;
    DWORD itemSizes[8];
    DWORD popupWidths[4];
    DWORD updateMaxWidths;
};
struct UahDrawMenuItem
{
    DRAWITEMSTRUCT dis;
    UahMenu menu;
    UahMenuItem item;
};
//=============================================================================
// What the item of a command does.
struct MenuCommand
{
    std::string action;
    std::string role;
};
//=============================================================================
struct WindowMenu
{
    HMENU bar = nullptr;
    NativeMenuBar shown;
    std::vector<MenuCommand> commands;
    NativeMenuHost host;
    bool dark = false;
    bool inMenuLoop = false;
    // menus published while a menu was open: shown when it closes
    bool hasPending = false;
    NativeMenuBar pending;
    // the bar is being installed: move and size messages are not for the page yet
    bool layout = false;
    int appModeBefore = 0;
    HFONT font = nullptr;
    UINT fontDpi = 0;
};
//=============================================================================
// Every window that has published menus. Used on the thread of the windows only.
static std::unordered_map<HWND, WindowMenu> windowMenus;
//=============================================================================
static std::wstring
wide(const std::string& utf8);
static bool
knownRole(const std::string& role);
static HMENU
buildPopup(const std::vector<NativeMenuItem>& items, std::vector<MenuCommand>& commands);
static HMENU
buildBar(const NativeMenuBar& bar, std::vector<MenuCommand>& commands);
static bool
sameBarLabels(const NativeMenuBar& a, const NativeMenuBar& b);
static void
showBar(HWND hwnd, WindowMenu& menu, const NativeMenuBar& bar);
static void
replaceBar(HWND hwnd, WindowMenu& menu, HMENU bar, bool keepPageSize);
static RECT
clientOnScreen(HWND hwnd);
static void
runCommand(HWND hwnd, WindowMenu& menu, UINT id);
static bool
darkMenusAvailable();
static int
setAppMode(int mode);
static void
flushMenuThemes();
static UINT
windowDpi(HWND hwnd);
static HFONT
menuFont(HWND hwnd, WindowMenu& menu);
static void
drawDarkBar(HWND hwnd, const UahMenu* draw);
static void
drawDarkBarItem(HWND hwnd, WindowMenu& menu, const UahDrawMenuItem* draw);
static void
drawDarkBarLine(HWND hwnd);
//=============================================================================
void
setWindowNativeMenu(HWND hwnd, const NativeMenuBar& bar, const NativeMenuHost& host)
{
    if (hwnd == nullptr || !IsWindow(hwnd)) {
        return;
    }
    // a window without a title bar has no place for a menu bar
    if ((GetWindowLongPtrW(hwnd, GWL_STYLE) & WS_CAPTION) != WS_CAPTION) {
        return;
    }
    WindowMenu& menu = windowMenus[hwnd];
    menu.host = host;
    if (menu.inMenuLoop) {
        menu.pending = bar;
        menu.hasPending = true;
        return;
    }
    showBar(hwnd, menu, bar);
}
//=============================================================================
bool
windowNativeMenuTakesKey(HWND hwnd, UINT virtualKey, bool altDown)
{
    const auto found = windowMenus.find(hwnd);
    if (found == windowMenus.end() || found->second.bar == nullptr) {
        return false;
    }
    if (virtualKey == VK_F10 && !altDown) {
        // Shift+F10 opens the context menu of the page
        if (GetKeyState(VK_SHIFT) < 0 || GetKeyState(VK_CONTROL) < 0) {
            return false;
        }
        PostMessageW(hwnd, WM_SYSCOMMAND, SC_KEYMENU, 0);
        return true;
    }
    if (!altDown) {
        return false;
    }
    // Alt+letter opens the menu whose name starts with that letter
    const UINT typed = MapVirtualKeyW(virtualKey, MAPVK_VK_TO_CHAR) & 0x7FFF;
    if (typed < L' ' + 1) {
        return false;
    }
    wchar_t key[2] = { static_cast<wchar_t>(typed), 0 };
    CharUpperBuffW(key, 1);
    for (const NativeMenuItem& top : found->second.shown.menus) {
        std::wstring label = wide(top.label);
        if (label.empty()) {
            continue;
        }
        CharUpperBuffW(&label[0], 1);
        if (label[0] == key[0]) {
            PostMessageW(hwnd, WM_SYSCOMMAND, SC_KEYMENU, typed);
            return true;
        }
    }
    return false;
}
//=============================================================================
bool
windowNativeMenuProc(HWND hwnd, UINT message, WPARAM wParam, LPARAM lParam, LRESULT* result)
{
    switch (message) {
    case WM_COMMAND:
    case WM_MOVE:
    case WM_SIZE:
    case WM_ENTERMENULOOP:
    case WM_EXITMENULOOP:
    case WM_NCPAINT:
    case WM_NCACTIVATE:
    case WM_NCDESTROY:
    case WM_UAHDRAWMENU:
    case WM_UAHDRAWMENUITEM:
        break;
    default:
        return false;
    }
    const auto found = windowMenus.find(hwnd);
    if (found == windowMenus.end()) {
        return false;
    }
    WindowMenu& menu = found->second;
    switch (message) {
    case WM_COMMAND: {
        const UINT id = LOWORD(wParam);
        if (lParam != 0 || HIWORD(wParam) != 0 || id < FIRST_COMMAND
            || id - FIRST_COMMAND >= menu.commands.size()) {
            return false;
        }
        runCommand(hwnd, menu, id);
        *result = 0;
        return true;
    }
    case WM_MOVE:
    case WM_SIZE: {
        if (!menu.layout) {
            return false;
        }
        *result = 0;
        return true;
    }
    case WM_ENTERMENULOOP: {
        menu.inMenuLoop = true;
        // the page is a window of another process: without the focus here its keys
        // would not reach the open menu
        if (GetFocus() != hwnd) {
            SetFocus(hwnd);
        }
        if (menu.dark && darkMenusAvailable()) {
            // the lists that open are dark while this window shows them: 2 forces dark
            menu.appModeBefore = setAppMode(2);
            flushMenuThemes();
        }
        return false;
    }
    case WM_EXITMENULOOP: {
        menu.inMenuLoop = false;
        if (menu.dark && darkMenusAvailable()) {
            setAppMode(menu.appModeBefore);
            flushMenuThemes();
        }
        if (menu.hasPending) {
            menu.hasPending = false;
            const NativeMenuBar pending = std::move(menu.pending);
            showBar(hwnd, menu, pending);
        }
        // the keyboard goes back to the page when the window took it for its menus
        if (GetFocus() == hwnd && menu.host.focusPage) {
            menu.host.focusPage();
        }
        return false;
    }
    case WM_NCPAINT:
    case WM_NCACTIVATE: {
        if (!menu.dark || menu.bar == nullptr) {
            return false;
        }
        *result = DefWindowProcA(hwnd, message, wParam, lParam);
        drawDarkBarLine(hwnd);
        return true;
    }
    case WM_UAHDRAWMENU: {
        if (!menu.dark || lParam == 0) {
            return false;
        }
        drawDarkBar(hwnd, reinterpret_cast<const UahMenu*>(lParam));
        *result = 0;
        return true;
    }
    case WM_UAHDRAWMENUITEM: {
        if (!menu.dark || lParam == 0) {
            return false;
        }
        drawDarkBarItem(hwnd, menu, reinterpret_cast<const UahDrawMenuItem*>(lParam));
        *result = 0;
        return true;
    }
    case WM_NCDESTROY: {
        // the system destroys the bar of a window with it
        if (menu.font != nullptr) {
            DeleteObject(menu.font);
        }
        windowMenus.erase(found);
        return false;
    }
    default:
        return false;
    }
}
//=============================================================================
std::wstring
wide(const std::string& utf8)
{
    if (utf8.empty()) {
        return std::wstring();
    }
    const int length
        = MultiByteToWideChar(CP_UTF8, 0, utf8.data(), static_cast<int>(utf8.size()), nullptr, 0);
    if (length <= 0) {
        return std::wstring();
    }
    std::wstring text(static_cast<size_t>(length), L'\0');
    MultiByteToWideChar(CP_UTF8, 0, utf8.data(), static_cast<int>(utf8.size()), &text[0], length);
    return text;
}
//=============================================================================
bool
knownRole(const std::string& role)
{
    return role == "closeWindow" || role == "minimize" || role == "zoom";
}
//=============================================================================
HMENU
buildPopup(const std::vector<NativeMenuItem>& items, std::vector<MenuCommand>& commands)
{
    HMENU popup = CreatePopupMenu();
    if (popup == nullptr) {
        return nullptr;
    }
    for (const NativeMenuItem& item : items) {
        if (item.separator) {
            AppendMenuW(popup, MF_SEPARATOR, 0, nullptr);
            continue;
        }
        const std::wstring text = wide(nativeMenuItemText(item));
        UINT flags = MF_STRING | (item.enabled ? MF_ENABLED : MF_GRAYED);
        if (item.submenu) {
            HMENU child = buildPopup(item.items, commands);
            if (child != nullptr) {
                AppendMenuW(
                    popup, flags | MF_POPUP, reinterpret_cast<UINT_PTR>(child), text.c_str());
            }
            continue;
        }
        const bool runs = !item.action.empty() || knownRole(item.role);
        if (!runs || FIRST_COMMAND + commands.size() > LAST_COMMAND) {
            // nothing to run: shown, but not selectable
            AppendMenuW(popup, MF_STRING | MF_GRAYED, 0, text.c_str());
            continue;
        }
        if (item.checked) {
            flags |= MF_CHECKED;
        }
        const UINT id = FIRST_COMMAND + static_cast<UINT>(commands.size());
        commands.push_back({ item.action, item.role });
        AppendMenuW(popup, flags, id, text.c_str());
    }
    return popup;
}
//=============================================================================
HMENU
buildBar(const NativeMenuBar& bar, std::vector<MenuCommand>& commands)
{
    if (bar.menus.empty()) {
        return nullptr;
    }
    HMENU menuBar = CreateMenu();
    if (menuBar == nullptr) {
        return nullptr;
    }
    for (const NativeMenuItem& top : bar.menus) {
        HMENU popup = buildPopup(top.items, commands);
        if (popup != nullptr) {
            AppendMenuW(menuBar, MF_STRING | MF_POPUP, reinterpret_cast<UINT_PTR>(popup),
                wide(nativeMenuItemText(top)).c_str());
        }
    }
    return menuBar;
}
//=============================================================================
bool
sameBarLabels(const NativeMenuBar& a, const NativeMenuBar& b)
{
    if (a.menus.size() != b.menus.size()) {
        return false;
    }
    for (size_t k = 0; k < a.menus.size(); ++k) {
        if (a.menus[k].label != b.menus[k].label) {
            return false;
        }
    }
    return true;
}
//=============================================================================
void
showBar(HWND hwnd, WindowMenu& menu, const NativeMenuBar& bar)
{
    const bool dark = bar.dark && darkMenusAvailable();
    const bool schemeChanged = dark != menu.dark;
    if (sameNativeMenuBar(menu.shown, bar) && !schemeChanged) {
        return;
    }
    menu.dark = dark;
    std::vector<MenuCommand> commands;
    if (menu.bar != nullptr && !bar.menus.empty() && sameBarLabels(menu.shown, bar)) {
        // same bar: only the lists change, so the bar is not drawn again
        for (size_t k = 0; k < bar.menus.size(); ++k) {
            HMENU popup = buildPopup(bar.menus[k].items, commands);
            if (popup != nullptr) {
                ModifyMenuW(menu.bar, static_cast<UINT>(k), MF_BYPOSITION | MF_STRING | MF_POPUP,
                    reinterpret_cast<UINT_PTR>(popup),
                    wide(nativeMenuItemText(bar.menus[k])).c_str());
            }
        }
    } else {
        HMENU built = buildBar(bar, commands);
        if (built != nullptr || menu.bar != nullptr) {
            replaceBar(hwnd, menu, built, bar.keepPageSize);
        }
    }
    menu.commands = std::move(commands);
    menu.shown = bar;
    if (schemeChanged && menu.bar != nullptr) {
        DrawMenuBar(hwnd);
    }
}
//=============================================================================
void
replaceBar(HWND hwnd, WindowMenu& menu, HMENU bar, bool keepPageSize)
{
    const RECT before = clientOnScreen(hwnd);
    HMENU old = menu.bar;
    // the page must not see its area move or change while the bar comes or goes
    menu.layout = keepPageSize;
    SetMenu(hwnd, bar);
    menu.bar = bar;
    if (old != nullptr) {
        DestroyMenu(old);
    }
    if (!keepPageSize) {
        // the window keeps its size: the page was told of its new height
        return;
    }
    const RECT after = clientOnScreen(hwnd);
    const int grown = (before.bottom - before.top) - (after.bottom - after.top);
    if (grown != 0 && !IsZoomed(hwnd) && !IsIconic(hwnd)) {
        // the window takes the height of the bar above itself: the client area stays put
        RECT window;
        GetWindowRect(hwnd, &window);
        LONG top = window.top - grown;
        MONITORINFO monitor;
        monitor.cbSize = sizeof(monitor);
        if (GetMonitorInfoW(MonitorFromWindow(hwnd, MONITOR_DEFAULTTONEAREST), &monitor)
            && window.top >= monitor.rcWork.top && top < monitor.rcWork.top) {
            // no room above: the title bar stays on screen and the window grows down
            top = monitor.rcWork.top;
        }
        SetWindowPos(hwnd, nullptr, window.left, top, window.right - window.left,
            (window.bottom - window.top) + grown, SWP_NOZORDER | SWP_NOACTIVATE);
    }
    menu.layout = false;
    // the page hears only of what changed in the end
    const RECT now = clientOnScreen(hwnd);
    if (now.right - now.left != before.right - before.left
        || now.bottom - now.top != before.bottom - before.top) {
        SendMessageW(hwnd, WM_SIZE, IsZoomed(hwnd) ? SIZE_MAXIMIZED : SIZE_RESTORED,
            MAKELPARAM(now.right - now.left, now.bottom - now.top));
    }
    if (now.left != before.left || now.top != before.top) {
        SendMessageW(hwnd, WM_MOVE, 0, MAKELPARAM(now.left, now.top));
    }
}
//=============================================================================
RECT
clientOnScreen(HWND hwnd)
{
    RECT client = { 0, 0, 0, 0 };
    GetClientRect(hwnd, &client);
    MapWindowPoints(hwnd, nullptr, reinterpret_cast<POINT*>(&client), 2);
    return client;
}
//=============================================================================
void
runCommand(HWND hwnd, WindowMenu& menu, UINT id)
{
    // copied: running it may publish other menus
    const MenuCommand command = menu.commands[id - FIRST_COMMAND];
    if (command.role == "closeWindow") {
        PostMessageW(hwnd, WM_CLOSE, 0, 0);
    } else if (command.role == "minimize") {
        ShowWindow(hwnd, SW_MINIMIZE);
    } else if (command.role == "zoom") {
        ShowWindow(hwnd, IsZoomed(hwnd) ? SW_RESTORE : SW_MAXIMIZE);
    } else if (!command.action.empty() && menu.host.runAction) {
        menu.host.runAction(command.action);
    }
}
//=============================================================================
// Dark lists need two functions of the theme library known by number only, present
// since the build 18362 of Windows 10.
using SetPreferredAppModeFn = int(WINAPI*)(int);
using FlushMenuThemesFn = void(WINAPI*)();
static SetPreferredAppModeFn setPreferredAppMode = nullptr;
static FlushMenuThemesFn flushMenuThemesFn = nullptr;
//=============================================================================
bool
darkMenusAvailable()
{
    static int available = -1;
    if (available >= 0) {
        return available == 1;
    }
    available = 0;
    using VersionFn = void(WINAPI*)(DWORD*, DWORD*, DWORD*);
    HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");
    auto version = ntdll != nullptr
        ? reinterpret_cast<VersionFn>(GetProcAddress(ntdll, "RtlGetNtVersionNumbers"))
        : nullptr;
    if (version == nullptr) {
        return false;
    }
    DWORD major = 0;
    DWORD minor = 0;
    DWORD build = 0;
    version(&major, &minor, &build);
    build &= 0x0FFFFFFF;
    if (major < 10 || (major == 10 && build < 18362)) {
        return false;
    }
    HMODULE uxtheme = LoadLibraryExW(L"uxtheme.dll", nullptr, LOAD_LIBRARY_SEARCH_SYSTEM32);
    if (uxtheme == nullptr) {
        return false;
    }
    setPreferredAppMode
        = reinterpret_cast<SetPreferredAppModeFn>(GetProcAddress(uxtheme, MAKEINTRESOURCEA(135)));
    flushMenuThemesFn
        = reinterpret_cast<FlushMenuThemesFn>(GetProcAddress(uxtheme, MAKEINTRESOURCEA(136)));
    available = setPreferredAppMode != nullptr && flushMenuThemesFn != nullptr ? 1 : 0;
    return available == 1;
}
//=============================================================================
int
setAppMode(int mode)
{
    return setPreferredAppMode != nullptr ? setPreferredAppMode(mode) : 0;
}
//=============================================================================
void
flushMenuThemes()
{
    if (flushMenuThemesFn != nullptr) {
        flushMenuThemesFn();
    }
}
//=============================================================================
UINT
windowDpi(HWND hwnd)
{
    using DpiFn = UINT(WINAPI*)(HWND);
    static DpiFn dpiForWindow = reinterpret_cast<DpiFn>(
        GetProcAddress(GetModuleHandleW(L"user32.dll"), "GetDpiForWindow"));
    const UINT dpi = dpiForWindow != nullptr ? dpiForWindow(hwnd) : 0;
    return dpi != 0 ? dpi : 96;
}
//=============================================================================
HFONT
menuFont(HWND hwnd, WindowMenu& menu)
{
    const UINT dpi = windowDpi(hwnd);
    if (menu.font != nullptr && menu.fontDpi == dpi) {
        return menu.font;
    }
    if (menu.font != nullptr) {
        DeleteObject(menu.font);
        menu.font = nullptr;
    }
    NONCLIENTMETRICSW metrics;
    metrics.cbSize = sizeof(metrics);
    using MetricsFn = BOOL(WINAPI*)(UINT, UINT, PVOID, UINT, UINT);
    static MetricsFn metricsForDpi = reinterpret_cast<MetricsFn>(
        GetProcAddress(GetModuleHandleW(L"user32.dll"), "SystemParametersInfoForDpi"));
    const BOOL read = metricsForDpi != nullptr
        ? metricsForDpi(SPI_GETNONCLIENTMETRICS, sizeof(metrics), &metrics, 0, dpi)
        : SystemParametersInfoW(SPI_GETNONCLIENTMETRICS, sizeof(metrics), &metrics, 0);
    if (read) {
        menu.font = CreateFontIndirectW(&metrics.lfMenuFont);
        menu.fontDpi = dpi;
    }
    return menu.font;
}
//=============================================================================
void
drawDarkBar(HWND hwnd, const UahMenu* draw)
{
    MENUBARINFO info;
    info.cbSize = sizeof(info);
    RECT window;
    if (!GetMenuBarInfo(hwnd, OBJID_MENU, 0, &info) || !GetWindowRect(hwnd, &window)) {
        return;
    }
    // the bar in the coordinates of the window, which the device context uses
    RECT bar = info.rcBar;
    OffsetRect(&bar, -window.left, -window.top);
    bar.top -= 1;
    HBRUSH brush = CreateSolidBrush(DARK_BAR);
    FillRect(draw->hdc, &bar, brush);
    DeleteObject(brush);
}
//=============================================================================
void
drawDarkBarItem(HWND hwnd, WindowMenu& menu, const UahDrawMenuItem* draw)
{
    wchar_t text[256] = { 0 };
    MENUITEMINFOW info;
    ZeroMemory(&info, sizeof(info));
    info.cbSize = sizeof(info);
    info.fMask = MIIM_STRING;
    info.dwTypeData = text;
    info.cch = 255;
    if (!GetMenuItemInfoW(draw->menu.hmenu, static_cast<UINT>(draw->item.position), TRUE, &info)) {
        return;
    }
    const UINT state = draw->dis.itemState;
    const bool disabled = (state & (ODS_GRAYED | ODS_DISABLED)) != 0;
    const bool hot = !disabled && (state & (ODS_HOTLIGHT | ODS_SELECTED)) != 0;
    HDC hdc = draw->menu.hdc;
    RECT box = draw->dis.rcItem;
    HBRUSH brush = CreateSolidBrush(hot ? DARK_BAR_HOT : DARK_BAR);
    FillRect(hdc, &box, brush);
    DeleteObject(brush);
    UINT format = DT_CENTER | DT_SINGLELINE | DT_VCENTER;
    if ((state & ODS_NOACCEL) != 0) {
        format |= DT_HIDEPREFIX;
    }
    HFONT font = menuFont(hwnd, menu);
    HGDIOBJ fontBefore = font != nullptr ? SelectObject(hdc, font) : nullptr;
    const int modeBefore = SetBkMode(hdc, TRANSPARENT);
    const COLORREF colorBefore = SetTextColor(hdc, disabled ? DARK_BAR_DISABLED : DARK_BAR_TEXT);
    DrawTextW(hdc, text, -1, &box, format);
    SetTextColor(hdc, colorBefore);
    SetBkMode(hdc, modeBefore);
    if (fontBefore != nullptr) {
        SelectObject(hdc, fontBefore);
    }
}
//=============================================================================
void
drawDarkBarLine(HWND hwnd)
{
    // the system draws one light line between the bar and the client area
    RECT client;
    RECT window;
    if (!GetClientRect(hwnd, &client) || !GetWindowRect(hwnd, &window)) {
        return;
    }
    MapWindowPoints(hwnd, nullptr, reinterpret_cast<POINT*>(&client), 2);
    OffsetRect(&client, -window.left, -window.top);
    RECT line = client;
    line.bottom = line.top;
    line.top -= 1;
    HDC hdc = GetWindowDC(hwnd);
    if (hdc == nullptr) {
        return;
    }
    HBRUSH brush = CreateSolidBrush(DARK_BAR_LINE);
    FillRect(hdc, &line, brush);
    DeleteObject(brush);
    ReleaseDC(hwnd, hdc);
}
//=============================================================================
}
//=============================================================================
#endif
//=============================================================================
