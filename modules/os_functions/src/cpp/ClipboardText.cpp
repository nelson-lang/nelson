//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ClipboardText.hpp"
#include "characters_encoding.hpp"
#ifdef _MSC_VER
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <chrono>
#include <thread>
#else
#include <cstdio>
#include <cstdlib>
#include <string>
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
#ifdef _MSC_VER
//=============================================================================
// another program may hold the clipboard for a moment
static bool
openClipboardWithRetry()
{
    for (int attempt = 0; attempt < 20; ++attempt) {
        if (OpenClipboard(nullptr)) {
            return true;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(5));
    }
    return false;
}
//=============================================================================
bool
setClipboardText(const std::wstring& text, std::wstring& errorId)
{
    if (!openClipboardWithRetry()) {
        errorId = L"Nelson:clipboard:unavailable";
        return false;
    }
    EmptyClipboard();
    const size_t bytes = (text.size() + 1) * sizeof(wchar_t);
    HGLOBAL memory = GlobalAlloc(GMEM_MOVEABLE, bytes);
    bool done = false;
    if (memory) {
        void* data = GlobalLock(memory);
        if (data) {
            memcpy(data, text.c_str(), bytes);
            GlobalUnlock(memory);
            done = SetClipboardData(CF_UNICODETEXT, memory) != nullptr;
        }
        if (!done) {
            GlobalFree(memory);
        }
    }
    CloseClipboard();
    if (!done) {
        errorId = L"Nelson:clipboard:copyFailed";
    }
    return done;
}
//=============================================================================
bool
getClipboardText(std::wstring& text, std::wstring& errorId)
{
    text.clear();
    if (!openClipboardWithRetry()) {
        errorId = L"Nelson:clipboard:unavailable";
        return false;
    }
    HANDLE memory = GetClipboardData(CF_UNICODETEXT);
    if (memory) {
        const wchar_t* data = static_cast<const wchar_t*>(GlobalLock(memory));
        if (data) {
            text = data;
            GlobalUnlock(memory);
        }
    }
    CloseClipboard();
    return true;
}
//=============================================================================
#else
//=============================================================================
#ifndef __APPLE__
static bool
commandExists(const std::string& name)
{
    const std::string probe = "command -v " + name + " >/dev/null 2>&1";
    return std::system(probe.c_str()) == 0;
}
#endif
//=============================================================================
// the tools of the platform that write and read the clipboard
static bool
clipboardCommands(std::string& copyCommand, std::string& pasteCommand)
{
#ifdef __APPLE__
    copyCommand = "LC_CTYPE=UTF-8 pbcopy";
    pasteCommand = "LC_CTYPE=UTF-8 pbpaste";
    return true;
#else
    const char* wayland = std::getenv("WAYLAND_DISPLAY");
    if (wayland && *wayland && commandExists("wl-copy") && commandExists("wl-paste")) {
        copyCommand = "wl-copy";
        pasteCommand = "wl-paste --no-newline";
        return true;
    }
    if (commandExists("xclip")) {
        copyCommand = "xclip -selection clipboard -in";
        pasteCommand = "xclip -selection clipboard -out";
        return true;
    }
    if (commandExists("xsel")) {
        copyCommand = "xsel --clipboard --input";
        pasteCommand = "xsel --clipboard --output";
        return true;
    }
    return false;
#endif
}
//=============================================================================
bool
setClipboardText(const std::wstring& text, std::wstring& errorId)
{
    std::string copyCommand;
    std::string pasteCommand;
    if (!clipboardCommands(copyCommand, pasteCommand)) {
        errorId = L"Nelson:clipboard:noClipboardTool";
        return false;
    }
    FILE* pipe = popen(copyCommand.c_str(), "w");
    if (!pipe) {
        errorId = L"Nelson:clipboard:copyFailed";
        return false;
    }
    const std::string utf8 = wstring_to_utf8(text);
    const size_t written = fwrite(utf8.data(), 1, utf8.size(), pipe);
    const int status = pclose(pipe);
    if (written != utf8.size() || status != 0) {
        errorId = L"Nelson:clipboard:copyFailed";
        return false;
    }
    return true;
}
//=============================================================================
bool
getClipboardText(std::wstring& text, std::wstring& errorId)
{
    text.clear();
    std::string copyCommand;
    std::string pasteCommand;
    if (!clipboardCommands(copyCommand, pasteCommand)) {
        errorId = L"Nelson:clipboard:noClipboardTool";
        return false;
    }
    const std::string command = pasteCommand + " 2>/dev/null";
    FILE* pipe = popen(command.c_str(), "r");
    if (!pipe) {
        errorId = L"Nelson:clipboard:pasteFailed";
        return false;
    }
    std::string utf8;
    char buffer[4096];
    size_t count = 0;
    while ((count = fread(buffer, 1, sizeof(buffer), pipe)) > 0) {
        utf8.append(buffer, count);
    }
    pclose(pipe);
    // an empty clipboard makes some tools fail: that is no text, not an error
    text = utf8_to_wstring(utf8);
    return true;
}
//=============================================================================
#endif
//=============================================================================
} // namespace Nelson
//=============================================================================
