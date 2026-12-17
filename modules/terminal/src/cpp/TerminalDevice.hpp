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
#include <chrono>
#include <cstddef>
#include <memory>
#include <string>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace cli {
    //=============================================================================
    enum class Key
    {
        Character,
        Paste,
        Enter,
        Tab,
        Backspace,
        Delete,
        Left,
        Right,
        Up,
        Down,
        Home,
        End,
        PageUp,
        PageDown,
        Escape,
        Interrupt,
        Eof,
        ReverseSearch,
        ClearScreen,
        KillToEnd,
        KillToStart,
        KillWord,
        Yank,
        WordLeft,
        WordRight,
        Newline,
        Resize,
        Wake,
        Timeout
    };
    //=============================================================================
    struct Event
    {
        Key key = Key::Timeout;
        std::string text; // UTF-8 for Character and Paste.
    };
    //=============================================================================
    struct Size
    {
        std::size_t columns = 80;
        std::size_t rows = 25;
    };
    //=============================================================================
    // The only OS boundary used by the Nelson line editor. Exactly one platform
    // implementation supplies createTerminalDevice() in each build.
    class TerminalDevice
    {
    public:
        virtual ~TerminalDevice() = default;
        virtual bool
        interactive() const
            = 0;
        virtual bool
        beginInput()
            = 0;
        virtual void
        endInput()
            = 0;
        virtual Event
        readEvent(std::chrono::milliseconds timeout)
            = 0;
        virtual void
        wake()
            = 0;
        virtual Size
        size() const
            = 0;
        virtual bool
        supportsAnsi(bool error = false)
            = 0;
        virtual void
        write(const std::string& utf8, bool error = false)
            = 0;
    };
    //=============================================================================
    std::unique_ptr<TerminalDevice>
    createTerminalDevice();
    //=============================================================================
} // namespace cli
//=============================================================================
} // namespace Nelson
//=============================================================================
