//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define WIN32_LEAN_AND_MEAN
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <Windows.h>
#include <io.h>
#include <cstdio>
#include <mutex>
#include <utility>
#include "TerminalDevice.hpp"
#include "RuntimeDispatch.hpp"
#include "Evaluator.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace cli {
    //=============================================================================
    namespace {
        //=============================================================================
        BOOL WINAPI
        controlHandler(DWORD event)
        {
            if (event == CTRL_C_EVENT || event == CTRL_BREAK_EVENT) {
                Nelson::sigInterrupt(1);
                return TRUE;
            }
            return FALSE;
        }
        //=============================================================================
        class WindowsTerminalDevice final : public TerminalDevice
        {
        public:
            //=============================================================================
            WindowsTerminalDevice()
                : input_(GetStdHandle(STD_INPUT_HANDLE))
                , output_(GetStdHandle(STD_OUTPUT_HANDLE))
                , error_(GetStdHandle(STD_ERROR_HANDLE))
                , wakeup_(CreateEventW(nullptr, FALSE, FALSE, nullptr))
            {
                SetConsoleCtrlHandler(controlHandler, TRUE);
            }
            //=============================================================================
            ~WindowsTerminalDevice() override
            {
                endInput();
                SetConsoleCtrlHandler(controlHandler, FALSE);
                if (wakeup_) {
                    CloseHandle(wakeup_);
                }
            }
            //=============================================================================
            bool
            interactive() const override
            {
                DWORD mode = 0;
                return input_ && output_ && input_ != INVALID_HANDLE_VALUE
                    && output_ != INVALID_HANDLE_VALUE && GetConsoleMode(input_, &mode)
                    && GetConsoleMode(output_, &mode);
            }
            //=============================================================================
            bool
            beginInput() override
            {
                if (!interactive() || active_) {
                    return false;
                }
                if (!GetConsoleMode(input_, &savedInput_)
                    || !GetConsoleMode(output_, &savedOutput_)) {
                    return false;
                }
                DWORD inputMode = savedInput_;
                inputMode &= ~(ENABLE_ECHO_INPUT | ENABLE_LINE_INPUT | ENABLE_PROCESSED_INPUT);
                inputMode |= ENABLE_EXTENDED_FLAGS | ENABLE_WINDOW_INPUT;
                if (!SetConsoleMode(input_, inputMode)) {
                    return false;
                }
                // Raw key events still allow a basic completion list when the
                // console does not support virtual terminal output.
                SetConsoleMode(output_, savedOutput_ | ENABLE_VIRTUAL_TERMINAL_PROCESSING);
                active_ = true;
                return true;
            }
            //=============================================================================
            void
            endInput() override
            {
                if (!active_) {
                    return;
                }
                SetConsoleMode(input_, savedInput_);
                SetConsoleMode(output_, savedOutput_);
                active_ = false;
            }
            //=============================================================================
            Event
            readEvent(std::chrono::milliseconds timeout) override
            {
                HANDLE handles[] = { input_, wakeup_ };
                const auto count = timeout.count();
                const DWORD wait = WaitForMultipleObjects(
                    2, handles, FALSE, count < 0 ? INFINITE : static_cast<DWORD>(count));
                if (wait == WAIT_OBJECT_0 + 1) {
                    return { Key::Wake, {} };
                }
                if (wait == WAIT_TIMEOUT) {
                    return { Key::Timeout, {} };
                }
                if (wait != WAIT_OBJECT_0) {
                    return { Key::Eof, {} };
                }
                INPUT_RECORD record {};
                DWORD read = 0;
                if (!ReadConsoleInputW(input_, &record, 1, &read) || read != 1) {
                    return { Key::Eof, {} };
                }
                if (record.EventType == WINDOW_BUFFER_SIZE_EVENT) {
                    return { Key::Resize, {} };
                }
                if (record.EventType != KEY_EVENT) {
                    return { Key::Timeout, {} };
                }
                const KEY_EVENT_RECORD& key = record.Event.KeyEvent;
                // Alt+Unicode input (including emoji and combining marks) is
                // delivered by the console on the Alt key-up record.
                if (!key.bKeyDown && (key.wVirtualKeyCode != VK_MENU || !key.uChar.UnicodeChar)) {
                    return { Key::Timeout, {} };
                }
                const bool ctrl
                    = (key.dwControlKeyState & (LEFT_CTRL_PRESSED | RIGHT_CTRL_PRESSED)) != 0;
                const bool alt
                    = (key.dwControlKeyState & (LEFT_ALT_PRESSED | RIGHT_ALT_PRESSED)) != 0;
                if (ctrl) {
                    switch (key.wVirtualKeyCode) {
                    case 'C':
                        return { Key::Interrupt, {} };
                    case 'D':
                        return { Key::Eof, {} };
                    case 'A':
                        return { Key::Home, {} };
                    case 'E':
                        return { Key::End, {} };
                    case 'B':
                        return { Key::Left, {} };
                    case 'F':
                        return { Key::Right, {} };
                    case 'K':
                        return { Key::KillToEnd, {} };
                    case 'U':
                        return { Key::KillToStart, {} };
                    case 'W':
                        return { Key::KillWord, {} };
                    case 'Y':
                        return { Key::Yank, {} };
                    case 'R':
                        return { Key::ReverseSearch, {} };
                    case 'L':
                        return { Key::ClearScreen, {} };
                    case 'J':
                        return { Key::Newline, {} };
                    case VK_LEFT:
                        return { Key::WordLeft, {} };
                    case VK_RIGHT:
                        return { Key::WordRight, {} };
                    default:
                        break;
                    }
                }
                if (alt) {
                    if (key.wVirtualKeyCode == 'B') {
                        return { Key::WordLeft, {} };
                    }
                    if (key.wVirtualKeyCode == 'F') {
                        return { Key::WordRight, {} };
                    }
                    if (key.wVirtualKeyCode == VK_RETURN) {
                        return { Key::Newline, {} };
                    }
                }
                switch (key.wVirtualKeyCode) {
                case VK_RETURN:
                    return { Key::Enter, {} };
                case VK_TAB:
                    return { Key::Tab, {} };
                case VK_BACK:
                    return { Key::Backspace, {} };
                case VK_DELETE:
                    return { Key::Delete, {} };
                case VK_LEFT:
                    return { Key::Left, {} };
                case VK_RIGHT:
                    return { Key::Right, {} };
                case VK_UP:
                    return { Key::Up, {} };
                case VK_DOWN:
                    return { Key::Down, {} };
                case VK_HOME:
                    return { Key::Home, {} };
                case VK_END:
                    return { Key::End, {} };
                case VK_PRIOR:
                    return { Key::PageUp, {} };
                case VK_NEXT:
                    return { Key::PageDown, {} };
                case VK_ESCAPE:
                    return { Key::Escape, {} };
                default:
                    break;
                }
                wchar_t ch = key.uChar.UnicodeChar;
                if (ch < 32) {
                    return { Key::Timeout, {} };
                }
                if (ch >= 0xD800 && ch <= 0xDBFF) {
                    highSurrogate_ = ch;
                    return { Key::Timeout, {} };
                }
                if (ch >= 0xDC00 && ch <= 0xDFFF && highSurrogate_) {
                    const wchar_t pair[2] = { highSurrogate_, ch };
                    highSurrogate_ = 0;
                    char bytes[8];
                    const int count = WideCharToMultiByte(CP_UTF8, 0, pair, 2, bytes,
                        static_cast<int>(sizeof(bytes)), nullptr, nullptr);
                    return count > 0 ? Event { Key::Character, std::string(bytes, count) }
                                     : Event { Key::Timeout, {} };
                }
                highSurrogate_ = 0;
                // A console paste arrives as a burst of queued key records. Fold it
                // into one editor event so pasted newlines do not submit partial code.
                DWORD available = 0;
                if (GetNumberOfConsoleInputEvents(input_, &available) && available >= 4) {
                    std::wstring pasted(static_cast<std::size_t>(key.wRepeatCount), ch);
                    while (available && pasted.size() < 1024 * 1024) {
                        INPUT_RECORD pending {};
                        DWORD count = 0;
                        if (!PeekConsoleInputW(input_, &pending, 1, &count) || !count) {
                            break;
                        }
                        if (pending.EventType != KEY_EVENT) {
                            break;
                        }
                        const KEY_EVENT_RECORD& nextKey = pending.Event.KeyEvent;
                        if (!nextKey.bKeyDown) {
                            ReadConsoleInputW(input_, &pending, 1, &count);
                            if (nextKey.wVirtualKeyCode == VK_MENU
                                && nextKey.uChar.UnicodeChar >= 32) {
                                pasted.append(static_cast<std::size_t>(nextKey.wRepeatCount),
                                    nextKey.uChar.UnicodeChar);
                            }
                        } else {
                            const wchar_t nextChar = nextKey.uChar.UnicodeChar;
                            if (nextKey.wVirtualKeyCode == VK_MENU && !nextChar) {
                                ReadConsoleInputW(input_, &pending, 1, &count);
                                if (!GetNumberOfConsoleInputEvents(input_, &available)) {
                                    break;
                                }
                                continue;
                            }
                            const bool modified = (nextKey.dwControlKeyState
                                                      & (LEFT_CTRL_PRESSED | RIGHT_CTRL_PRESSED
                                                          | LEFT_ALT_PRESSED | RIGHT_ALT_PRESSED))
                                != 0;
                            if (modified || (!nextChar && nextKey.wVirtualKeyCode != VK_RETURN)
                                || (nextChar < 32 && nextChar != L'\r' && nextChar != L'\n'
                                    && nextChar != L'\t')) {
                                break;
                            }
                            ReadConsoleInputW(input_, &pending, 1, &count);
                            pasted.append(static_cast<std::size_t>(nextKey.wRepeatCount),
                                nextChar == L'\r' ? L'\n' : nextChar);
                        }
                        if (!GetNumberOfConsoleInputEvents(input_, &available)) {
                            break;
                        }
                    }
                    if (!pasted.empty() && pasted.back() >= 0xD800 && pasted.back() <= 0xDBFF) {
                        highSurrogate_ = pasted.back();
                        pasted.pop_back();
                    }
                    if (!pasted.empty() && (pasted.size() > 1 || highSurrogate_)) {
                        const int needed = WideCharToMultiByte(CP_UTF8, 0, pasted.data(),
                            static_cast<int>(pasted.size()), nullptr, 0, nullptr, nullptr);
                        if (needed > 0) {
                            std::string utf8(static_cast<std::size_t>(needed), '\0');
                            WideCharToMultiByte(CP_UTF8, 0, pasted.data(),
                                static_cast<int>(pasted.size()), &utf8[0], needed, nullptr,
                                nullptr);
                            return { pasted.size() > 1 ? Key::Paste : Key::Character,
                                std::move(utf8) };
                        }
                    }
                }
                highSurrogate_ = 0;
                char bytes[8];
                const int n = WideCharToMultiByte(
                    CP_UTF8, 0, &ch, 1, bytes, static_cast<int>(sizeof(bytes)), nullptr, nullptr);
                return n > 0 ? Event { Key::Character, std::string(bytes, n) }
                             : Event { Key::Timeout, {} };
            }
            //=============================================================================
            void
            wake() override
            {
                if (wakeup_) {
                    SetEvent(wakeup_);
                }
            }
            //=============================================================================
            Size
            size() const override
            {
                CONSOLE_SCREEN_BUFFER_INFO info {};
                if (GetConsoleScreenBufferInfo(output_, &info)) {
                    return { static_cast<std::size_t>(info.srWindow.Right - info.srWindow.Left + 1),
                        static_cast<std::size_t>(info.srWindow.Bottom - info.srWindow.Top + 1) };
                }
                return {};
            }
            //=============================================================================
            bool
            supportsAnsi(bool error = false) override
            {
                HANDLE handle = error ? error_ : output_;
                DWORD mode = 0;
                return handle && GetConsoleMode(handle, &mode)
                    && (mode & ENABLE_VIRTUAL_TERMINAL_PROCESSING
                        || SetConsoleMode(handle, mode | ENABLE_VIRTUAL_TERMINAL_PROCESSING));
            }
            //=============================================================================
            void
            write(const std::string& utf8, bool error = false) override
            {
                std::lock_guard<std::mutex> lock(writeMutex_);
                HANDLE handle = error ? error_ : output_;
                DWORD mode = 0;
                if (handle && GetConsoleMode(handle, &mode)) {
                    const int count = MultiByteToWideChar(
                        CP_UTF8, 0, utf8.data(), static_cast<int>(utf8.size()), nullptr, 0);
                    if (count > 0) {
                        std::wstring wide(static_cast<std::size_t>(count), L'\0');
                        MultiByteToWideChar(CP_UTF8, 0, utf8.data(), static_cast<int>(utf8.size()),
                            &wide[0], count);
                        DWORD written = 0;
                        if (WriteConsoleW(handle, wide.data(), static_cast<DWORD>(wide.size()),
                                &written, nullptr)) {
                            return;
                        }
                    }
                }
                FILE* stream = error ? stderr : stdout;
                std::fwrite(utf8.data(), 1, utf8.size(), stream);
                std::fflush(stream);
            }
            //=============================================================================
        private:
            HANDLE input_ = INVALID_HANDLE_VALUE;
            HANDLE output_ = INVALID_HANDLE_VALUE;
            HANDLE error_ = INVALID_HANDLE_VALUE;
            HANDLE wakeup_ = nullptr;
            DWORD savedInput_ = 0;
            DWORD savedOutput_ = 0;
            bool active_ = false;
            wchar_t highSurrogate_ = 0;
            std::mutex writeMutex_;
        };
        //=============================================================================
    } // namespace
    //=============================================================================
    std::unique_ptr<TerminalDevice>
    createTerminalDevice()
    {
        return std::unique_ptr<TerminalDevice>(new WindowsTerminalDevice());
    }
    //=============================================================================
} // namespace cli
//=============================================================================
} // namespace Nelson
//=============================================================================
