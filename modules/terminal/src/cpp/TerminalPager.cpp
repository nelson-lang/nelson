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
#ifndef NOMINMAX
#define NOMINMAX
#endif
#define WIN32_LEAN_AND_MEAN
#include <Windows.h>
#include <conio.h>
#include <io.h>
#else
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>
#endif
#include <algorithm>
#include <cstdio>
#include <thread>
#include "TerminalPager.hpp"
#include "OutputPaging.hpp"
#include "AnsiSgr.hpp"
#include "Evaluator.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static const char MORE_PROMPT[] = "-- more --";
static std::thread::id interpreterThread = std::this_thread::get_id();
static size_t printedLines = 0;
static bool skipOutput = false;
static bool readingLine = false;
//=============================================================================
enum class PagerKey
{
    NextPage,
    NextLine,
    Quit,
    Interrupt
};
//=============================================================================
static bool
isInteractiveConsole()
{
#ifdef _WIN32
    return (_isatty(_fileno(stdin)) != 0) && (_isatty(_fileno(stdout)) != 0);
#else
    return (isatty(STDIN_FILENO) != 0) && (isatty(STDOUT_FILENO) != 0);
#endif
}
//=============================================================================
static void
readConsoleSize(size_t& rows, size_t& columns)
{
    rows = 24;
    columns = 80;
#ifdef _WIN32
    CONSOLE_SCREEN_BUFFER_INFO info;
    if (GetConsoleScreenBufferInfo(GetStdHandle(STD_OUTPUT_HANDLE), &info) != 0) {
        rows = static_cast<size_t>(info.srWindow.Bottom - info.srWindow.Top + 1);
        columns = static_cast<size_t>(info.srWindow.Right - info.srWindow.Left + 1);
    }
#else
    winsize size {};
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &size) == 0 && size.ws_row > 0 && size.ws_col > 0) {
        rows = size.ws_row;
        columns = size.ws_col;
    }
#endif
}
//=============================================================================
static int
readKey()
{
#ifdef _WIN32
    wint_t key = _getwch();
    if (key == 0 || key == 0xE0) {
        // arrow and function keys send a second code
        _getwch();
        return ' ';
    }
    return key == WEOF ? -1 : static_cast<int>(key);
#else
    termios saved {};
    if (tcgetattr(STDIN_FILENO, &saved) != 0) {
        return -1;
    }
    termios raw = saved;
    raw.c_lflag &= ~static_cast<tcflag_t>(ICANON | ECHO | ISIG);
    raw.c_cc[VMIN] = 1;
    raw.c_cc[VTIME] = 0;
    tcsetattr(STDIN_FILENO, TCSANOW, &raw);
    unsigned char key = 0;
    int result = read(STDIN_FILENO, &key, 1) == 1 ? key : -1;
    if (result == 27) {
        // drop the end of an escape sequence
        raw.c_cc[VMIN] = 0;
        raw.c_cc[VTIME] = 1;
        tcsetattr(STDIN_FILENO, TCSANOW, &raw);
        while (read(STDIN_FILENO, &key, 1) == 1) { }
        result = ' ';
    }
    tcsetattr(STDIN_FILENO, TCSANOW, &saved);
    return result;
#endif
}
//=============================================================================
static PagerKey
waitPagerKey(const std::function<void(const std::string&)>& writer)
{
    const std::string prompt(MORE_PROMPT);
    writer(prompt);
    int key = readKey();
    writer("\r" + std::string(prompt.size(), ' ') + "\r");
    switch (key) {
    case '\r':
    case '\n':
        return PagerKey::NextLine;
    case 'q':
    case 'Q':
    case -1:
        return PagerKey::Quit;
    case 3:
        return PagerKey::Interrupt;
    default:
        return PagerKey::NextPage;
    }
}
//=============================================================================
static size_t
countRows(const std::string& line, size_t terminalWidth)
{
    std::wstring visible = stripAnsiSgr(utf8_to_wstring(line));
    size_t length = visible.size();
    if (length > 0 && visible.back() == L'\n') {
        length--;
    }
    return terminalWidth == 0 ? 1
                              : std::max<size_t>(1, (length + terminalWidth - 1) / terminalWidth);
}
//=============================================================================
TerminalPagerPause::TerminalPagerPause()
{
    interpreterThread = std::this_thread::get_id();
    readingLine = true;
}
//=============================================================================
TerminalPagerPause::~TerminalPagerPause()
{
    readingLine = false;
    printedLines = 0;
    skipOutput = false;
}
//=============================================================================
void
writePagedText(const std::string& text, const std::function<void(const std::string&)>& writer)
{
    if (!isOutputPagingEnabled() || std::this_thread::get_id() != interpreterThread || readingLine
        || !isInteractiveConsole()) {
        writer(text);
        return;
    }
    size_t terminalHeight = 0;
    size_t terminalWidth = 0;
    readConsoleSize(terminalHeight, terminalWidth);
    size_t pageLines = getOutputPagingLines();
    if (pageLines == 0) {
        // one row is kept for the prompt
        pageLines = terminalHeight > 1 ? terminalHeight - 1 : 1;
    }
    size_t pendingStart = 0;
    size_t position = 0;
    while (position < text.size() && !skipOutput) {
        if (printedLines >= pageLines) {
            if (position > pendingStart) {
                writer(text.substr(pendingStart, position - pendingStart));
                pendingStart = position;
            }
            switch (waitPagerKey(writer)) {
            case PagerKey::NextPage:
                printedLines = 0;
                break;
            case PagerKey::NextLine:
                printedLines = pageLines - 1;
                break;
            case PagerKey::Interrupt:
                skipOutput = true;
                sigInterrupt(1);
                break;
            case PagerKey::Quit:
                skipOutput = true;
                break;
            }
            continue;
        }
        size_t newLine = text.find('\n', position);
        size_t next = newLine == std::string::npos ? text.size() : newLine + 1;
        if (newLine != std::string::npos) {
            printedLines += countRows(text.substr(position, next - position), terminalWidth);
        }
        position = next;
    }
    if (!skipOutput && position > pendingStart) {
        writer(text.substr(pendingStart, position - pendingStart));
    }
}
//=============================================================================
}
//=============================================================================
