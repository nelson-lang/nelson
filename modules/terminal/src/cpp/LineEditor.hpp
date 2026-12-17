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

#include "TerminalDevice.hpp"
#include <chrono>
#include <atomic>
#include <functional>
#include <mutex>
#include <string>
#include <vector>

namespace Nelson {
namespace cli {

    struct Completions
    {
        std::wstring replacement;
        std::vector<std::wstring> entries;
    };

    enum class ReadStatus
    {
        Line,
        Interrupted,
        Cancelled,
        EndOfInput,
        Failed
    };

    struct ReadResult
    {
        ReadStatus status = ReadStatus::Failed;
        std::wstring line;
    };

    class LineEditor
    {
    public:
        explicit LineEditor(TerminalDevice& device);
        void
        setHistory(std::vector<std::wstring> history);
        void
        setCompletion(std::function<Completions(const std::wstring&)> callback);
        void
        setHint(std::function<std::wstring(const std::wstring&)> callback);
        ReadResult
        read(const std::wstring& prompt, const std::function<bool()>& onIdle, bool guiServices,
            const std::function<void(bool)>& onWaiting = {});
        void
        writeAbove(const std::string& message, bool error = false);
        void
        clearScreen();
        bool
        active() const
        {
            return active_.load();
        }

    private:
        struct Position
        {
            std::size_t row = 0;
            std::size_t column = 0;
            bool wrapPending = false;
        };
        struct CompletionMenu
        {
            std::vector<std::string> entries;
            std::string replacement;
            std::size_t selected = 0;
            std::size_t first = 0;
        };
        Position
        positionOf(const std::string& text) const;
        std::size_t
        menuRows() const;
        void
        listCompletions(const std::vector<std::string>& entries);
        void
        acceptMenu();
        void
        moveMenu(int direction);
        void
        closeMenu();
        void
        redraw();
        void
        showHint();
        void
        hide();
        void
        resetHint();
        void
        insert(const std::string& text);
        void
        complete();
        void
        historyMove(int direction);
        void
        reverseSearch();
        static std::size_t
        previous(const std::string& text, std::size_t index);
        static std::size_t
        next(const std::string& text, std::size_t index);

        TerminalDevice& device_;
        std::function<Completions(const std::wstring&)> completion_;
        std::function<std::wstring(const std::wstring&)> hint_;
        std::vector<std::string> history_;
        std::string prompt_;
        std::string buffer_;
        std::string savedBuffer_;
        std::string hintText_;
        std::string killBuffer_;
        CompletionMenu menu_;
        std::size_t cursor_ = 0;
        std::size_t historyIndex_ = 0;
        std::size_t cursorRow_ = 0;
        Size size_;
        std::chrono::steady_clock::time_point lastEdit_;
        std::atomic_bool active_ { false };
        bool plain_ = false;
        bool hintAttempted_ = false;
        mutable std::recursive_mutex mutex_;
    };

} // namespace cli
} // namespace Nelson
