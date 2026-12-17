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
#include "characters_encoding.hpp"
#include <algorithm>
#include <cwctype>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace cli {
    //=============================================================================
    namespace {

        // The terminal reports columns, not UTF-8 bytes. Combining marks take no
        // cells; CJK and most emoji take two. The fallback is one cell.
        std::size_t
        cellWidth(char32_t cp)
        {
            if (cp == 0 || cp < 32 || (cp >= 0x7f && cp < 0xa0)) {
                return 0;
            }
            if ((cp >= 0x0300 && cp <= 0x036f) || (cp >= 0x1ab0 && cp <= 0x1aff)
                || (cp >= 0x1dc0 && cp <= 0x1dff) || (cp >= 0x20d0 && cp <= 0x20ff)
                || (cp >= 0xfe00 && cp <= 0xfe0f) || (cp >= 0xfe20 && cp <= 0xfe2f)
                || cp == 0x200d) {
                return 0;
            }
            if ((cp >= 0x1100 && cp <= 0x115f) || (cp >= 0x2e80 && cp <= 0xa4cf)
                || (cp >= 0xac00 && cp <= 0xd7a3) || (cp >= 0xf900 && cp <= 0xfaff)
                || (cp >= 0xfe10 && cp <= 0xfe19) || (cp >= 0xfe30 && cp <= 0xfe6f)
                || (cp >= 0xff00 && cp <= 0xff60) || (cp >= 0xffe0 && cp <= 0xffe6)
                || (cp >= 0x1f300 && cp <= 0x1faff) || (cp >= 0x20000 && cp <= 0x3fffd)) {
                return 2;
            }
            return 1;
        }
        //=============================================================================
        char32_t
        codePointAt(const std::string& text, std::size_t& index)
        {
            const unsigned char first = static_cast<unsigned char>(text[index++]);
            if (first < 0x80) {
                return first;
            }
            const int count = (first & 0xe0) == 0xc0 ? 1
                : (first & 0xf0) == 0xe0             ? 2
                : (first & 0xf8) == 0xf0             ? 3
                                                     : 0;
            if (!count) {
                return 0xfffd;
            }
            char32_t cp = first & (count == 1 ? 0x1f : count == 2 ? 0x0f : 0x07);
            for (int i = 0; i < count; ++i) {
                if (index >= text.size()
                    || (static_cast<unsigned char>(text[index]) & 0xc0) != 0x80) {
                    return 0xfffd;
                }
                cp = (cp << 6) | (static_cast<unsigned char>(text[index++]) & 0x3f);
            }
            return cp;
        }
        //=============================================================================
        std::size_t
        graphemeWidth(const std::string& text, std::size_t start, std::size_t end)
        {
            std::size_t width = 0;
            bool emojiPresentation = false;
            int regionalCount = 0;
            while (start < end) {
                const char32_t cp = codePointAt(text, start);
                emojiPresentation |= cp == 0xfe0f;
                regionalCount += cp >= 0x1f1e6 && cp <= 0x1f1ff ? 1 : 0;
                width = std::max(width, cellWidth(cp));
            }
            if (emojiPresentation || regionalCount >= 2) {
                width = std::max<std::size_t>(width, 2);
            }
            return width;
        }
        //=============================================================================
        bool
        isExtend(char32_t cp)
        {
            return (cp >= 0x0300 && cp <= 0x036f) || (cp >= 0x1ab0 && cp <= 0x1aff)
                || (cp >= 0x1dc0 && cp <= 0x1dff) || (cp >= 0x20d0 && cp <= 0x20ff)
                || (cp >= 0xfe00 && cp <= 0xfe0f) || (cp >= 0xfe20 && cp <= 0xfe2f)
                || (cp >= 0x1f3fb && cp <= 0x1f3ff) || (cp >= 0xe0020 && cp <= 0xe007f);
        }
        //=============================================================================
        bool
        wordAt(const std::string& text, std::size_t index)
        {
            const char32_t cp = codePointAt(text, index);
            if (cp == U'_') {
                return true;
            }
            if (cp < 128) {
                return std::iswalnum(static_cast<wchar_t>(cp)) != 0;
            }
            return cp >= 0xa0 && !isExtend(cp);
        }
        //=============================================================================
        std::size_t
        validUtf8Prefix(const std::string& text)
        {
            std::size_t index = 0;
            while (index < text.size()) {
                const unsigned char first = static_cast<unsigned char>(text[index]);
                const std::size_t length = first < 0x80 ? 1
                    : (first & 0xe0) == 0xc0            ? 2
                    : (first & 0xf0) == 0xe0            ? 3
                    : (first & 0xf8) == 0xf0            ? 4
                                                        : 0;
                if (!length || index + length > text.size()) {
                    break;
                }
                bool valid = true;
                for (std::size_t offset = 1; offset < length; ++offset) {
                    if ((static_cast<unsigned char>(text[index + offset]) & 0xc0) != 0x80) {
                        valid = false;
                        break;
                    }
                }
                if (!valid) {
                    break;
                }
                index += length;
            }
            return index;
        }
        //=============================================================================
        std::string
        safeEntry(const std::string& entry)
        {
            std::string safe;
            for (std::size_t i = 0; i < entry.size();) {
                const std::size_t start = i;
                const char32_t cp = codePointAt(entry, i);
                if (cp < 32 || (cp >= 0x7f && cp < 0xa0)) {
                    safe.push_back('?');
                } else {
                    safe.append(entry, start, i - start);
                }
            }
            return safe;
        }
        //=============================================================================
    } // namespace
    //=============================================================================
    LineEditor::LineEditor(TerminalDevice& device) : device_(device) { }
    //=============================================================================
    void
    LineEditor::setHistory(std::vector<std::wstring> history)
    {
        history_.clear();
        history_.reserve(history.size());
        for (const auto& entry : history) {
            history_.push_back(wstring_to_utf8(entry));
        }
    }
    //=============================================================================
    void
    LineEditor::setCompletion(std::function<Completions(const std::wstring&)> callback)
    {
        completion_ = std::move(callback);
    }
    //=============================================================================
    void
    LineEditor::setHint(std::function<std::wstring(const std::wstring&)> callback)
    {
        hint_ = std::move(callback);
    }
    //=============================================================================
    std::size_t
    LineEditor::previous(const std::string& text, std::size_t index)
    {
        std::size_t before = 0;
        for (std::size_t current = 0; current < index;) {
            before = current;
            current = next(text, current);
        }
        return before;
    }
    //=============================================================================
    std::size_t
    LineEditor::next(const std::string& text, std::size_t index)
    {
        if (index >= text.size()) {
            return text.size();
        }
        char32_t previousCp = codePointAt(text, index);
        int regionalCount = previousCp >= 0x1f1e6 && previousCp <= 0x1f1ff ? 1 : 0;
        while (index < text.size()) {
            std::size_t following = index;
            const char32_t cp = codePointAt(text, following);
            const bool regionalPair = regionalCount == 1 && cp >= 0x1f1e6 && cp <= 0x1f1ff;
            if (!isExtend(cp) && cp != 0x200d && previousCp != 0x200d && !regionalPair) {
                break;
            }
            index = following;
            if (cp >= 0x1f1e6 && cp <= 0x1f1ff) {
                ++regionalCount;
            }
            previousCp = cp;
        }
        return index;
    }
    //=============================================================================
    LineEditor::Position
    LineEditor::positionOf(const std::string& text) const
    {
        Position pos;
        const std::size_t columns = std::max<std::size_t>(size_.columns, 1);
        for (std::size_t i = 0; i < text.size();) {
            if (text[i] == '\n') {
                ++i;
                if (!pos.wrapPending) {
                    ++pos.row;
                }
                pos.column = 0;
                pos.wrapPending = false;
                continue;
            }
            const std::size_t end = next(text, i);
            const std::size_t width = std::min(graphemeWidth(text, i, end), columns);
            i = end;
            if (!width) {
                continue;
            }
            pos.wrapPending = false;
            if (pos.column + width > columns) {
                ++pos.row;
                pos.column = 0;
            }
            pos.column += width;
            if (pos.column == columns) {
                ++pos.row;
                pos.column = 0;
                pos.wrapPending = true;
            }
        }
        return pos;
    }
    //=============================================================================
    std::size_t
    LineEditor::menuRows() const
    {
        if (plain_ || menu_.entries.size() < 2 || size_.columns < 12) {
            return 0;
        }
        const std::size_t editRows = positionOf(prompt_ + buffer_).row + 1;
        if (size_.rows <= editRows + 3) {
            return 0;
        }
        return std::min({ menu_.entries.size(), size_.rows - editRows - 2, std::size_t(8) });
    }
    //=============================================================================
    void
    LineEditor::listCompletions(const std::vector<std::string>& entries)
    {
        std::string listing;
        for (const auto& entry : entries) {
            listing += safeEntry(entry) + "  ";
        }
        writeAbove(listing);
    }
    //=============================================================================
    void
    LineEditor::acceptMenu()
    {
        const std::size_t start = cursor_ - menu_.replacement.size();
        const std::string selected = menu_.entries[menu_.selected];
        buffer_.replace(start, menu_.replacement.size(), selected);
        cursor_ = start + selected.size();
        resetHint();
        redraw();
    }
    //=============================================================================
    void
    LineEditor::moveMenu(int direction)
    {
        const std::size_t count = menu_.entries.size();
        menu_.selected
            = direction < 0 ? (menu_.selected + count - 1) % count : (menu_.selected + 1) % count;
        const std::size_t rows = menuRows();
        if (menu_.selected < menu_.first) {
            menu_.first = menu_.selected;
        } else if (menu_.selected >= menu_.first + rows) {
            menu_.first = menu_.selected - rows + 1;
        }
        redraw();
    }
    //=============================================================================
    void
    LineEditor::closeMenu()
    {
        menu_ = {};
        redraw();
    }
    //=============================================================================
    void
    LineEditor::hide()
    {
        std::lock_guard<std::recursive_mutex> lock(mutex_);
        if (!active_) {
            return;
        }
        if (plain_) {
            return;
        }
        std::string escape = "\r";
        if (cursorRow_) {
            escape += "\x1b[" + std::to_string(cursorRow_) + "A";
        }
        escape += "\x1b[J";
        device_.write(escape);
        cursorRow_ = 0;
    }
    //=============================================================================
    void
    LineEditor::redraw()
    {
        std::lock_guard<std::recursive_mutex> lock(mutex_);
        if (!active_) {
            return;
        }
        if (plain_) {
            device_.write("\n" + prompt_ + buffer_);
            cursorRow_ = positionOf(prompt_ + buffer_).row;
            return;
        }
        std::string output = "\r";
        if (cursorRow_) {
            output += "\x1b[" + std::to_string(cursorRow_) + "A";
        }
        output += "\x1b[J";
        std::string displayed = prompt_ + buffer_;
        output += displayed;
        if (!hintText_.empty()) {
            output += "\x1b[90m" + hintText_ + "\x1b[0m";
            displayed += hintText_;
        }
        const std::size_t rows = menuRows();
        if (rows) {
            if (menu_.selected < menu_.first) {
                menu_.first = menu_.selected;
            } else if (menu_.selected >= menu_.first + rows) {
                menu_.first = menu_.selected - rows + 1;
            }
            for (std::size_t row = 0; row < rows; ++row) {
                const std::size_t index = menu_.first + row;
                const std::string entry = safeEntry(menu_.entries[index]);
                std::string clipped;
                std::size_t width = 0;
                for (std::size_t i = 0; i < entry.size();) {
                    const std::size_t end = next(entry, i);
                    const std::size_t cells = graphemeWidth(entry, i, end);
                    if (width + cells > size_.columns - 3) {
                        break;
                    }
                    clipped.append(entry, i, end - i);
                    width += cells;
                    i = end;
                }
                const std::string line = (index == menu_.selected ? "> " : "  ") + clipped;
                displayed += "\n" + line;
                output += "\n";
                if (index == menu_.selected) {
                    output += "\x1b[7m" + line + "\x1b[0m";
                } else {
                    output += line;
                }
            }
        }
        const Position end = positionOf(displayed);
        if (end.wrapPending) {
            output += "\r\n";
        }
        const Position cursor = positionOf(prompt_ + buffer_.substr(0, cursor_));
        if (end.row > cursor.row) {
            output += "\x1b[" + std::to_string(end.row - cursor.row) + "A";
        }
        if (end.row < cursor.row) {
            output += "\x1b[" + std::to_string(cursor.row - end.row) + "B";
        }
        output += "\r";
        if (cursor.column) {
            output += "\x1b[" + std::to_string(cursor.column) + "C";
        }
        device_.write(output);
        cursorRow_ = cursor.row;
    }
    //=============================================================================
    void
    LineEditor::showHint()
    {
        if (plain_ || !menu_.entries.empty() || hintText_.empty() || cursor_ != buffer_.size()) {
            return;
        }
        const Position cursor = positionOf(prompt_ + buffer_);
        const Position end = positionOf(prompt_ + buffer_ + hintText_);
        std::string output = "\x1b[90m" + hintText_ + "\x1b[0m";
        if (end.wrapPending) {
            output += "\r\n";
        }
        if (end.row > cursor.row) {
            output += "\x1b[" + std::to_string(end.row - cursor.row) + "A";
        }
        if (end.column > cursor.column) {
            output += "\x1b[" + std::to_string(end.column - cursor.column) + "D";
        } else if (cursor.column > end.column) {
            output += "\x1b[" + std::to_string(cursor.column - end.column) + "C";
        }
        device_.write(output);
        cursorRow_ = cursor.row;
    }
    //=============================================================================
    void
    LineEditor::resetHint()
    {
        hintText_.clear();
        hintAttempted_ = false;
        menu_ = {};
        lastEdit_ = std::chrono::steady_clock::now();
    }
    //=============================================================================
    void
    LineEditor::insert(const std::string& text)
    {
        if (text.empty()) {
            return;
        }
        const bool append = active_ && cursor_ == buffer_.size()
            && text.find_first_of("\r\n\t\x1b") == std::string::npos;
        const bool hadHint = !hintText_.empty();
        buffer_.insert(cursor_, text);
        cursor_ += text.size();
        resetHint();
        if (append) {
            const Position end = positionOf(prompt_ + buffer_);
            std::string output = hadHint ? "\x1b[J" + text : text;
            if (end.wrapPending) {
                output += "\r\n";
            }
            device_.write(output);
            cursorRow_ = end.row;
        } else {
            redraw();
        }
    }
    //=============================================================================
    void
    LineEditor::complete()
    {
        if (!menu_.entries.empty()) {
            moveMenu(1);
            return;
        }
        if (!completion_) {
            return;
        }
        const Completions result = completion_(utf8_to_wstring(buffer_.substr(0, cursor_)));
        const std::string replaced = wstring_to_utf8(result.replacement);
        if (result.entries.empty() || replaced.size() > cursor_) {
            return;
        }
        std::vector<std::string> entries;
        entries.reserve(result.entries.size());
        for (const auto& wideEntry : result.entries) {
            entries.push_back(wstring_to_utf8(wideEntry));
        }
        std::string common = entries.front();
        for (const auto& entry : entries) {
            std::size_t n = 0;
            while (n < common.size() && n < entry.size() && common[n] == entry[n]) {
                ++n;
            }
            common.resize(n);
        }
        // A byte prefix may stop inside a UTF-8 code point.
        common.resize(validUtf8Prefix(common));
        if (entries.size() == 1 || common.size() > replaced.size()) {
            const std::string replacement = entries.size() == 1 ? entries.front() : common;
            const std::size_t start = cursor_ - replaced.size();
            buffer_.replace(start, replaced.size(), replacement);
            cursor_ = start + replacement.size();
            resetHint();
            redraw();
        } else {
            menu_.entries = std::move(entries);
            menu_.replacement = replaced;
            menu_.selected = menu_.first = 0;
            if (menuRows()) {
                hintText_.clear();
                hintAttempted_ = true;
                redraw();
            } else {
                auto listing = std::move(menu_.entries);
                menu_ = {};
                listCompletions(listing);
            }
        }
    }
    //=============================================================================
    void
    LineEditor::historyMove(int direction)
    {
        if (history_.empty()) {
            return;
        }
        if (historyIndex_ == history_.size()) {
            savedBuffer_ = buffer_;
        }
        if (direction < 0 && historyIndex_ > 0) {
            --historyIndex_;
        } else if (direction > 0 && historyIndex_ < history_.size()) {
            ++historyIndex_;
        }
        buffer_ = historyIndex_ == history_.size() ? savedBuffer_ : history_[historyIndex_];
        cursor_ = buffer_.size();
        resetHint();
        redraw();
    }
    //=============================================================================
    void
    LineEditor::reverseSearch()
    {
        if (buffer_.empty()) {
            return;
        }
        for (std::size_t i = historyIndex_; i > 0; --i) {
            if (history_[i - 1].find(buffer_) != std::string::npos) {
                historyIndex_ = i - 1;
                buffer_ = history_[historyIndex_];
                cursor_ = buffer_.size();
                resetHint();
                redraw();
                return;
            }
        }
    }
    //=============================================================================
    ReadResult
    LineEditor::read(const std::wstring& prompt, const std::function<bool()>& onIdle,
        bool guiServices, const std::function<void(bool)>& onWaiting)
    {
        if (!device_.beginInput()) {
            return { ReadStatus::Failed, {} };
        }
        const bool plain = !device_.supportsAnsi();
        struct Guard
        {
            std::function<void()> finish;
            ~Guard() { finish(); }
        } guard { [this]() {
            std::lock_guard<std::recursive_mutex> lock(mutex_);
            active_ = false;
            device_.endInput();
        } };
        std::unique_lock<std::recursive_mutex> initialLock(mutex_);
        plain_ = plain;
        active_ = true;
        prompt_ = wstring_to_utf8(prompt);
        buffer_.clear();
        savedBuffer_.clear();
        hintText_.clear();
        menu_ = {};
        hintAttempted_ = false;
        cursor_ = cursorRow_ = 0;
        historyIndex_ = history_.size();
        size_ = device_.size();
        lastEdit_ = std::chrono::steady_clock::now();
        // The previous command may have produced output without a trailing
        // newline. The first paint must never erase that output.
        const Position promptEnd = positionOf(prompt_);
        device_.write(prompt_ + (promptEnd.wrapPending ? "\r\n" : ""));
        cursorRow_ = promptEnd.row;
        initialLock.unlock();
        for (;;) {
            if (onIdle && onIdle()) {
                hide();
                device_.write("\n");
                return { ReadStatus::Interrupted, {} };
            }
            {
                std::lock_guard<std::recursive_mutex> lock(mutex_);
                const Size latest = device_.size();
                if (latest.columns != size_.columns || latest.rows != size_.rows) {
                    size_ = latest;
                    if (!menu_.entries.empty() && !menuRows()) {
                        auto entries = std::move(menu_.entries);
                        menu_ = {};
                        listCompletions(entries);
                    } else {
                        redraw();
                    }
                }
            }
            if (onWaiting) {
                onWaiting(true);
            }
            Event event;
            try {
                event = device_.readEvent(std::chrono::milliseconds(guiServices ? 10 : 200));
            } catch (...) {
                if (onWaiting) {
                    onWaiting(false);
                }
                throw;
            }
            if (onWaiting) {
                onWaiting(false);
            }
            std::lock_guard<std::recursive_mutex> lock(mutex_);
            if (event.key == Key::Timeout || event.key == Key::Wake || event.key == Key::Resize) {
                if (event.key == Key::Resize) {
                    size_ = device_.size();
                    if (!menu_.entries.empty() && !menuRows()) {
                        auto entries = std::move(menu_.entries);
                        menu_ = {};
                        listCompletions(entries);
                    } else {
                        redraw();
                    }
                }
                if (!plain_ && menu_.entries.empty() && hint_ && !hintAttempted_
                    && cursor_ == buffer_.size() && !buffer_.empty()
                    && std::chrono::steady_clock::now() - lastEdit_
                        >= std::chrono::milliseconds(200)) {
                    hintAttempted_ = true;
                    hintText_ = wstring_to_utf8(hint_(utf8_to_wstring(buffer_)));
                    if (!hintText_.empty()) {
                        showHint();
                    }
                }
                continue;
            }
            if (!menu_.entries.empty()) {
                switch (event.key) {
                case Key::Tab:
                case Key::Down:
                    moveMenu(1);
                    continue;
                case Key::Up:
                    moveMenu(-1);
                    continue;
                case Key::Enter:
                    acceptMenu();
                    continue;
                case Key::Escape:
                    closeMenu();
                    continue;
                default:
                    closeMenu();
                    break;
                }
            }
            if (event.key == Key::Enter) {
                device_.write("\n");
                return { ReadStatus::Line, utf8_to_wstring(buffer_) };
            }
            if (event.key == Key::Interrupt) {
                device_.write("^C\n");
                return { ReadStatus::Cancelled, {} };
            }
            if (event.key == Key::Eof) {
                if (buffer_.empty()) {
                    device_.write("\n");
                    return { ReadStatus::EndOfInput, {} };
                }
                if (cursor_ < buffer_.size()) {
                    buffer_.erase(cursor_, next(buffer_, cursor_) - cursor_);
                    resetHint();
                    redraw();
                }
                continue;
            }
            switch (event.key) {
            case Key::Character:
                insert(wstring_to_utf8(utf8_to_wstring(event.text)));
                break;
            case Key::Paste: {
                std::string normalized;
                for (std::size_t i = 0; i < event.text.size(); ++i) {
                    if (event.text[i] == '\r') {
                        normalized.push_back('\n');
                        if (i + 1 < event.text.size() && event.text[i + 1] == '\n') {
                            ++i;
                        }
                    } else {
                        normalized.push_back(event.text[i]);
                    }
                }
                insert(wstring_to_utf8(utf8_to_wstring(normalized)));
                break;
            }
            case Key::Newline:
                insert("\n");
                break;
            case Key::Tab:
                complete();
                break;
            case Key::Backspace:
                if (cursor_) {
                    const std::size_t start = previous(buffer_, cursor_);
                    const Position before = positionOf(prompt_ + buffer_);
                    const Position after = positionOf(prompt_ + buffer_.substr(0, start));
                    const std::size_t width = graphemeWidth(buffer_, start, cursor_);
                    const bool eraseInline = plain_ && cursor_ == buffer_.size() && width
                        && before.row == after.row && before.column == after.column + width;
                    buffer_.erase(start, cursor_ - start);
                    cursor_ = start;
                    resetHint();
                    if (eraseInline) {
                        device_.write(std::string(width, '\b') + std::string(width, ' ')
                            + std::string(width, '\b'));
                        cursorRow_ = after.row;
                    } else {
                        redraw();
                    }
                }
                break;
            case Key::Delete:
                if (cursor_ < buffer_.size()) {
                    buffer_.erase(cursor_, next(buffer_, cursor_) - cursor_);
                    resetHint();
                    redraw();
                }
                break;
            case Key::Left:
                if (plain_) {
                    break;
                }
                cursor_ = previous(buffer_, cursor_);
                resetHint();
                redraw();
                break;
            case Key::Right:
                if (plain_) {
                    break;
                }
                cursor_ = next(buffer_, cursor_);
                resetHint();
                redraw();
                break;
            case Key::Home:
                if (plain_) {
                    break;
                }
                cursor_ = 0;
                resetHint();
                redraw();
                break;
            case Key::End:
                cursor_ = buffer_.size();
                resetHint();
                redraw();
                break;
            case Key::Up:
            case Key::PageUp:
                historyMove(-1);
                break;
            case Key::Down:
            case Key::PageDown:
                historyMove(1);
                break;
            case Key::WordLeft:
                if (plain_) {
                    break;
                }
                while (cursor_ && !wordAt(buffer_, previous(buffer_, cursor_))) {
                    cursor_ = previous(buffer_, cursor_);
                }
                while (cursor_ && wordAt(buffer_, previous(buffer_, cursor_))) {
                    cursor_ = previous(buffer_, cursor_);
                }
                resetHint();
                redraw();
                break;
            case Key::WordRight:
                if (plain_) {
                    break;
                }
                while (cursor_ < buffer_.size() && !wordAt(buffer_, cursor_)) {
                    cursor_ = next(buffer_, cursor_);
                }
                while (cursor_ < buffer_.size() && wordAt(buffer_, cursor_)) {
                    cursor_ = next(buffer_, cursor_);
                }
                resetHint();
                redraw();
                break;
            case Key::KillToEnd:
                killBuffer_ = buffer_.substr(cursor_);
                buffer_.erase(cursor_);
                resetHint();
                redraw();
                break;
            case Key::KillToStart:
                killBuffer_ = buffer_.substr(0, cursor_);
                buffer_.erase(0, cursor_);
                cursor_ = 0;
                resetHint();
                redraw();
                break;
            case Key::KillWord: {
                std::size_t start = cursor_;
                while (start && !wordAt(buffer_, previous(buffer_, start))) {
                    start = previous(buffer_, start);
                }
                while (start && wordAt(buffer_, previous(buffer_, start))) {
                    start = previous(buffer_, start);
                }
                killBuffer_ = buffer_.substr(start, cursor_ - start);
                buffer_.erase(start, cursor_ - start);
                cursor_ = start;
                resetHint();
                redraw();
                break;
            }
            case Key::Yank:
                insert(killBuffer_);
                break;
            case Key::ReverseSearch:
                reverseSearch();
                break;
            case Key::ClearScreen:
                clearScreen();
                break;
            default:
                break;
            }
        }
    }

    void
    LineEditor::writeAbove(const std::string& message, bool error)
    {
        std::lock_guard<std::recursive_mutex> lock(mutex_);
        if (!active_) {
            device_.write(message, error);
            return;
        }
        if (plain_) {
            device_.write("\n", error);
            device_.write(message, error);
            if (message.empty() || message.back() != '\n') {
                device_.write("\n", error);
            }
            device_.write(prompt_ + buffer_);
            return;
        }
        hide();
        device_.write(message, error);
        if (message.empty() || message.back() != '\n') {
            device_.write("\n", error);
        }
        redraw();
    }
    //=============================================================================
    void
    LineEditor::clearScreen()
    {
        std::lock_guard<std::recursive_mutex> lock(mutex_);
        if (plain_ || !device_.supportsAnsi()) {
            if (active_) {
                device_.write("\n" + prompt_ + buffer_);
            }
            return;
        }
        if (active_) {
            hide();
        }
        device_.write("\x1b[2J\x1b[H");
        cursorRow_ = 0;
        if (active_) {
            redraw();
        }
    }
    //=============================================================================
} // namespace cli
//=============================================================================
} // namespace Nelson
//=============================================================================
