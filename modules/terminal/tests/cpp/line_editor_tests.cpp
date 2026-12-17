//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "LineEditor.hpp"
#include <cstdlib>
#include <deque>
#include <functional>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

using namespace Nelson::cli;

static void
check(bool condition)
{
    if (!condition) {
        std::abort();
    }
}

class FakeDevice final : public TerminalDevice
{
public:
    std::deque<Event> events;
    std::string output;
    Size dimensions { 80, 25 };
    Size resizedDimensions { 12, 25 };
    bool running = false;
    bool delayTimeout = false;
    bool ansi = true;
    bool throwOnRead = false;
    std::function<void()> beforeRead;

    bool
    interactive() const override
    {
        return true;
    }
    bool
    beginInput() override
    {
        running = true;
        return true;
    }
    void
    endInput() override
    {
        running = false;
    }
    Event
    readEvent(std::chrono::milliseconds) override
    {
        if (beforeRead) {
            beforeRead();
        }
        if (throwOnRead) {
            throw std::runtime_error("read failed");
        }
        if (events.empty()) {
            return { Key::Eof, {} };
        }
        Event event = events.front();
        events.pop_front();
        if (event.key == Key::Timeout && delayTimeout) {
            std::this_thread::sleep_for(std::chrono::milliseconds(210));
        }
        if (event.key == Key::Resize) {
            dimensions = resizedDimensions;
        }
        return event;
    }
    void
    wake() override
    {
    }
    Size
    size() const override
    {
        return dimensions;
    }
    bool
    supportsAnsi(bool = false) override
    {
        return ansi;
    }
    void
    write(const std::string& text, bool = false) override
    {
        output += text;
    }
};

int
main()
{
    FakeDevice device;
    LineEditor editor(device);
    device.events = { { Key::Character, "a" }, { Key::Character, "b" }, { Key::Left, {} },
        { Key::Character, "x" }, { Key::Enter, {} } };
    auto result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"axb");
    check(!device.running);

    device.output.clear();
    device.events = { { Key::Character, "a" }, { Key::Character, "b" }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"ab");
    check(device.output.find("\x1b[J") == device.output.rfind("\x1b[J"));

    device.output = "red\n";
    device.events = { { Key::Character, "x" }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"x");
    check(device.output.rfind("red\n> x", 0) == 0);

    editor.setHint([](const std::wstring&) { return L"bc"; });
    device.output.clear();
    device.delayTimeout = true;
    device.events = { { Key::Character, "a" }, { Key::Timeout, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"a");
    check(device.output.find("\x1b[90mbc") != std::string::npos);
    check(device.output.find("\x1b[J") == device.output.rfind("\x1b[J"));
    device.delayTimeout = false;
    editor.setHint({});

    editor.setHistory({ L"previous" });
    device.events = { { Key::Up, {} }, { Key::Resize, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"previous");
    check(device.dimensions.columns == 12);

    editor.setCompletion([](const std::wstring&) { return Completions { L"pri", { L"print" } }; });
    device.events = { { Key::Character, "p" }, { Key::Character, "r" }, { Key::Character, "i" },
        { Key::Tab, {} }, { Key::Enter, {} } };
    bool posted = false;
    result = editor.read(
        L"> ",
        [&] {
            if (!posted) {
                editor.writeAbove("notice\n");
                posted = true;
            }
            return false;
        },
        false);
    check(result.status == ReadStatus::Line && result.line == L"print");
    check(device.output.find("notice") != std::string::npos);

    editor.setCompletion(
        [](const std::wstring&) { return Completions { L"p", { L"print", L"plot", L"plus" } }; });
    device.dimensions = { 80, 25 };
    device.output.clear();
    device.events = { { Key::Character, "p" }, { Key::Tab, {} }, { Key::Down, {} },
        { Key::Enter, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"plot");
    check(device.output.find("\x1b[7m> plot\x1b[0m") != std::string::npos);

    device.events = { { Key::Character, "p" }, { Key::Tab, {} }, { Key::Escape, {} },
        { Key::Character, "x" }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"px");

    editor.setCompletion([](const std::wstring&) {
        Completions completions;
        completions.replacement = L"i";
        for (int i = 0; i < 12; ++i) {
            completions.entries.push_back(L"i" + std::to_wstring(i));
        }
        return completions;
    });
    device.output.clear();
    device.events = { { Key::Character, "i" }, { Key::Tab, {} } };
    for (int i = 0; i < 9; ++i) {
        device.events.push_back({ Key::Down, {} });
    }
    device.events.push_back({ Key::Enter, {} });
    device.events.push_back({ Key::Enter, {} });
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"i9");
    check(device.output.find("\x1b[7m> i9\x1b[0m") != std::string::npos);

    editor.setCompletion([](const std::wstring&) {
        return Completions { L"\u6c49", { L"\u6c49\u8bed", L"\u6c49\u5b57" } };
    });
    device.output.clear();
    device.events = { { Key::Character, "\xe6\xb1\x89" }, { Key::Tab, {} }, { Key::Down, {} },
        { Key::Enter, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"\u6c49\u5b57");

    editor.setCompletion(
        [](const std::wstring&) { return Completions { L"p", { L"print", L"plot", L"plus" } }; });
    device.resizedDimensions = { 10, 4 };
    device.output.clear();
    device.events
        = { { Key::Character, "p" }, { Key::Tab, {} }, { Key::Resize, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"p");
    check(device.output.find("print  plot  plus") != std::string::npos);
    check(device.dimensions.columns == 10);

    device.output.clear();
    device.events = { { Key::Character, "p" }, { Key::Tab, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"p");
    check(device.output.find("print  plot  plus") != std::string::npos);
    check(device.output.find("\x1b[7m") == std::string::npos);

    device.ansi = false;
    device.dimensions = { 80, 25 };
    device.output.clear();
    device.events = { { Key::Character, "p" }, { Key::Tab, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"p");
    check(device.output.find("print  plot  plus") != std::string::npos);
    check(device.output.find('\x1b') == std::string::npos);

    editor.setCompletion([](const std::wstring&) { return Completions { L"p", { L"print" } }; });
    device.output.clear();
    device.events = { { Key::Character, "p" }, { Key::Tab, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"print");
    check(device.output.find("\n> print") != std::string::npos);
    check(device.output.find('\x1b') == std::string::npos);

    device.output.clear();
    device.events = { { Key::Character, "p" }, { Key::Character, "x" }, { Key::Backspace, {} },
        { Key::Tab, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"print");
    check(device.output.find("\b \b") != std::string::npos);
    check(device.output.find('\x1b') == std::string::npos);
    device.ansi = true;

    device.events = { { Key::Character, "\xc3\xa9" }, { Key::Left, {} }, { Key::Character, "x" },
        { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"x\u00e9");

    device.events = { { Key::Character, "e" }, { Key::Character, "\xcc\x81" }, { Key::Left, {} },
        { Key::Character, "x" }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"xe\u0301");

    const std::string emoji = "\xf0\x9f\x98\x80";
    device.dimensions = { 4, 8 };
    device.output.clear();
    device.events = { { Key::Character, emoji }, { Key::Left, {} }, { Key::Character, "x" },
        { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"x\U0001f600");
    check(device.output.find(emoji + "\r\n\r\x1b[1A\x1b[J") != std::string::npos);

    device.dimensions = { 8, 8 };
    device.resizedDimensions = { 5, 8 };
    device.output.clear();
    device.events = { { Key::Character, "a" }, { Key::Character, "e" },
        { Key::Character, "\xcc\x81" }, { Key::Character, emoji }, { Key::Resize, {} },
        { Key::Left, {} }, { Key::Backspace, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"a\U0001f600");
    check(device.dimensions.columns == 5);
    check(device.output.find("\x1b[1A\r\x1b[4C") != std::string::npos);

    device.dimensions = { 80, 25 };
    device.events = { { Key::Paste, "\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x92\xbb" },
        { Key::Character, "x" }, { Key::Left, {} }, { Key::Backspace, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"x");

    device.events = { { Key::Paste, "\xf0\x9f\x87\xab\xf0\x9f\x87\xb7" }, { Key::Character, "x" },
        { Key::Left, {} }, { Key::Backspace, {} }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"x");

    device.events = { { Key::Paste, "first\r\nsecond" }, { Key::Enter, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Line && result.line == L"first\nsecond");

    device.events = { { Key::Interrupt, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::Cancelled);

    device.events = { { Key::Eof, {} } };
    result = editor.read(L"> ", {}, false);
    check(result.status == ReadStatus::EndOfInput);

    device.events = { { Key::Wake, {} } };
    int idleCalls = 0;
    result = editor.read(L"> ", [&] { return ++idleCalls == 2; }, false);
    check(result.status == ReadStatus::Interrupted);

    bool waiting = false;
    bool postedFromWorker = false;
    device.beforeRead = [&] {
        check(waiting);
        if (!postedFromWorker) {
            std::thread worker([&] { editor.writeAbove("async\n"); });
            worker.join();
            postedFromWorker = true;
        }
    };
    editor.setCompletion([&](const std::wstring&) {
        check(!waiting);
        return Completions { L"p", { L"print" } };
    });
    device.output.clear();
    device.events = { { Key::Character, "p" }, { Key::Tab, {} }, { Key::Enter, {} } };
    result = editor.read(
        L"> ",
        [&] {
            check(!waiting);
            return false;
        },
        false, [&](bool state) { waiting = state; });
    check(result.status == ReadStatus::Line && result.line == L"print");
    check(postedFromWorker && device.output.find("async\n") != std::string::npos);
    check(!waiting);

    device.throwOnRead = true;
    bool threw = false;
    try {
        editor.read(L"> ", {}, false, [&](bool state) { waiting = state; });
    } catch (const std::runtime_error&) {
        threw = true;
    }
    check(threw && !waiting && !device.running);
    return 0;
}
