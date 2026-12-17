//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "TerminalDevice.hpp"
#include <cerrno>
#include <csignal>
#include <cstdlib>
#include <cstdio>
#include <cstring>
#include <mutex>
#include <sys/ioctl.h>
#include <sys/select.h>
#include <termios.h>
#include <unistd.h>
#include <fcntl.h>
#include <utility>
#include "RuntimeDispatch.hpp"
#include "Evaluator.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace cli {
    //=============================================================================
    namespace {
        //=============================================================================
        void
        interruptHandler(int)
        {
            std::signal(SIGINT, interruptHandler);
            Nelson::sigInterrupt(1);
        }
        //=============================================================================
        class PosixTerminalDevice final : public TerminalDevice
        {
        public:
            //=============================================================================
            PosixTerminalDevice()
            {
                std::signal(SIGINT, interruptHandler);
                std::signal(SIGTSTP, interruptHandler);
                if (::pipe(wakeup_) == 0) {
                    for (int fd : wakeup_) {
                        const int flags = ::fcntl(fd, F_GETFL, 0);
                        if (flags >= 0) {
                            ::fcntl(fd, F_SETFL, flags | O_NONBLOCK);
                        }
                    }
                } else {
                    wakeup_[0] = wakeup_[1] = -1;
                }
            }
            //=============================================================================
            ~PosixTerminalDevice() override
            {
                endInput();
                if (wakeup_[0] >= 0) {
                    ::close(wakeup_[0]);
                }
                if (wakeup_[1] >= 0) {
                    ::close(wakeup_[1]);
                }
            }
            //=============================================================================
            bool
            interactive() const override
            {
                return ::isatty(STDIN_FILENO) && ::isatty(STDOUT_FILENO);
            }
            //=============================================================================
            bool
            beginInput() override
            {
                if (!interactive() || active_) {
                    return false;
                }
                if (::tcgetattr(STDIN_FILENO, &saved_) != 0) {
                    return false;
                }
                struct termios raw = saved_;
                raw.c_iflag &= ~(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
                // Keep output newline translation so a line feed starts at
                // column zero while the editor is active.
                raw.c_cflag |= CS8;
                raw.c_lflag &= ~(ECHO | ICANON | IEXTEN | ISIG);
                raw.c_cc[VMIN] = 1;
                raw.c_cc[VTIME] = 0;
                if (::tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw) != 0) {
                    return false;
                }
                active_ = true;
                bracketedPaste_ = supportsAnsi();
                if (bracketedPaste_) {
                    write("\x1b[?2004h");
                }
                return true;
            }
            //=============================================================================
            void
            endInput() override
            {
                if (!active_) {
                    return;
                }
                if (bracketedPaste_) {
                    write("\x1b[?2004l");
                }
                bracketedPaste_ = false;
                ::tcsetattr(STDIN_FILENO, TCSAFLUSH, &saved_);
                active_ = false;
            }
            //=============================================================================
            Event
            readEvent(std::chrono::milliseconds timeout) override
            {
                if (pasteActive_) {
                    return readPaste(timeout);
                }
                const int first = readByte(timeout);
                if (first == -2) {
                    return { Key::Wake, {} };
                }
                if (first == -3) {
                    return { Key::Eof, {} };
                }
                if (first < 0) {
                    return { Key::Timeout, {} };
                }
                if (first == 27) {
                    return readEscape();
                }
                switch (first) {
                case 3:
                case 26:
                    return { Key::Interrupt, {} };
                case 4:
                    return { Key::Eof, {} };
                case 9:
                    return { Key::Tab, {} };
                case 10:
                case 13:
                    return { Key::Enter, {} };
                case 8:
                case 127:
                    return { Key::Backspace, {} };
                case 1:
                    return { Key::Home, {} };
                case 5:
                    return { Key::End, {} };
                case 2:
                    return { Key::Left, {} };
                case 6:
                    return { Key::Right, {} };
                case 11:
                    return { Key::KillToEnd, {} };
                case 21:
                    return { Key::KillToStart, {} };
                case 23:
                    return { Key::KillWord, {} };
                case 25:
                    return { Key::Yank, {} };
                case 18:
                    return { Key::ReverseSearch, {} };
                case 12:
                    return { Key::ClearScreen, {} };
                case 16:
                    return { Key::Up, {} };
                case 14:
                    return { Key::Down, {} };
                default:
                    break;
                }
                if (first < 32) {
                    return { Key::Timeout, {} };
                }
                std::string utf8(1, static_cast<char>(first));
                int continuation = (first & 0xE0) == 0xC0 ? 1
                    : (first & 0xF0) == 0xE0              ? 2
                    : (first & 0xF8) == 0xF0              ? 3
                                                          : 0;
                for (int i = 0; i < continuation; ++i) {
                    const int next = readByte(std::chrono::milliseconds(30));
                    if (next < 0) {
                        break;
                    }
                    if ((next & 0xC0) != 0x80) {
                        pendingByte_ = next;
                        break;
                    }
                    utf8.push_back(static_cast<char>(next));
                }
                return { Key::Character, std::move(utf8) };
            }
            //=============================================================================
            void
            wake() override
            {
                if (wakeup_[1] >= 0) {
                    const char byte = 'w';
                    static_cast<void>(::write(wakeup_[1], &byte, 1));
                }
            }
            //=============================================================================
            Size
            size() const override
            {
                struct winsize ws {};
                if (::ioctl(STDOUT_FILENO, TIOCGWINSZ, &ws) == 0 && ws.ws_col && ws.ws_row) {
                    return { ws.ws_col, ws.ws_row };
                }
                return {};
            }
            //=============================================================================
            bool
            supportsAnsi(bool error = false) override
            {
                const char* term = std::getenv("TERM");
                return ::isatty(error ? STDERR_FILENO : STDOUT_FILENO)
                    && (!term || std::strcmp(term, "dumb") != 0);
            }
            //=============================================================================
            void
            write(const std::string& utf8, bool error = false) override
            {
                std::lock_guard<std::mutex> lock(writeMutex_);
                const int fd = error ? STDERR_FILENO : STDOUT_FILENO;
                const char* data = utf8.data();
                std::size_t remaining = utf8.size();
                while (remaining) {
                    const ssize_t count = ::write(fd, data, remaining);
                    if (count < 0 && errno == EINTR) {
                        continue;
                    }
                    if (count <= 0) {
                        break;
                    }
                    data += count;
                    remaining -= static_cast<std::size_t>(count);
                }
            }
            //=============================================================================
        private:
            int
            readByte(std::chrono::milliseconds timeout)
            {
                if (pendingByte_ >= 0) {
                    const int value = pendingByte_;
                    pendingByte_ = -1;
                    return value;
                }
                fd_set readSet;
                FD_ZERO(&readSet);
                FD_SET(STDIN_FILENO, &readSet);
                int maxFd = STDIN_FILENO;
                if (wakeup_[0] >= 0) {
                    FD_SET(wakeup_[0], &readSet);
                    if (wakeup_[0] > maxFd) {
                        maxFd = wakeup_[0];
                    }
                }
                const auto countMs = timeout.count();
                struct timeval tv { static_cast<time_t>(countMs / 1000),
                    static_cast<suseconds_t>((countMs % 1000) * 1000) };
                const int ready = ::select(maxFd + 1, &readSet, nullptr, nullptr, &tv);
                if (ready < 0) {
                    return errno == EINTR ? -1 : -3;
                }
                if (ready == 0) {
                    return -1;
                }
                if (wakeup_[0] >= 0 && FD_ISSET(wakeup_[0], &readSet)) {
                    char bytes[64];
                    static_cast<void>(::read(wakeup_[0], bytes, sizeof(bytes)));
                    return -2;
                }
                unsigned char byte = 0;
                return ::read(STDIN_FILENO, &byte, 1) == 1 ? byte : -3;
            }
            //=============================================================================
            Event
            readEscape()
            {
                int next = readByte(std::chrono::milliseconds(25));
                if (next < 0) {
                    return { Key::Escape, {} };
                }
                if (next == 'b') {
                    return { Key::WordLeft, {} };
                }
                if (next == 'f') {
                    return { Key::WordRight, {} };
                }
                if (next == '\r' || next == '\n') {
                    return { Key::Newline, {} };
                }
                if (next != '[' && next != 'O') {
                    pendingByte_ = next;
                    return { Key::Escape, {} };
                }
                std::string sequence;
                for (int i = 0; i < 16; ++i) {
                    next = readByte(std::chrono::milliseconds(25));
                    if (next < 0) {
                        return { Key::Escape, {} };
                    }
                    sequence.push_back(static_cast<char>(next));
                    if (next >= 0x40 && next <= 0x7e) {
                        break;
                    }
                }
                if (sequence == "A") {
                    return { Key::Up, {} };
                }
                if (sequence == "B") {
                    return { Key::Down, {} };
                }
                if (sequence == "C") {
                    return { Key::Right, {} };
                }
                if (sequence == "D") {
                    return { Key::Left, {} };
                }
                if (sequence == "H" || sequence == "1~" || sequence == "7~") {
                    return { Key::Home, {} };
                }
                if (sequence == "F" || sequence == "4~" || sequence == "8~") {
                    return { Key::End, {} };
                }
                if (sequence == "3~") {
                    return { Key::Delete, {} };
                }
                if (sequence == "5~") {
                    return { Key::PageUp, {} };
                }
                if (sequence == "6~") {
                    return { Key::PageDown, {} };
                }
                if (sequence == "1;5D" || sequence == "1;3D") {
                    return { Key::WordLeft, {} };
                }
                if (sequence == "1;5C" || sequence == "1;3C") {
                    return { Key::WordRight, {} };
                }
                if (sequence == "200~") {
                    pasteActive_ = true;
                    pasteTruncated_ = false;
                    pasteBuffer_.clear();
                    pasteTail_.clear();
                    return readPaste(std::chrono::milliseconds(200));
                }
                return { Key::Timeout, {} };
            }
            //=============================================================================
            Event
            readPaste(std::chrono::milliseconds timeout)
            {
                constexpr char endMarker[] = "\x1b[201~";
                for (;;) {
                    const int value = readByte(timeout);
                    if (value == -1) {
                        return { Key::Timeout, {} };
                    }
                    if (value == -2) {
                        return { Key::Wake, {} };
                    }
                    if (value == -3) {
                        pasteActive_ = false;
                        return { Key::Eof, {} };
                    }
                    pasteTail_.push_back(static_cast<char>(value));
                    if (pasteTail_.size() == sizeof(endMarker) - 1 && pasteTail_ == endMarker) {
                        pasteActive_ = false;
                        pasteTail_.clear();
                        if (pasteTruncated_) {
                            return { Key::Interrupt, {} };
                        }
                        return { Key::Paste, std::move(pasteBuffer_) };
                    }
                    if (pasteTail_.size() >= sizeof(endMarker) - 1) {
                        if (pasteBuffer_.size() < 8 * 1024 * 1024) {
                            pasteBuffer_.push_back(pasteTail_.front());
                        } else {
                            pasteTruncated_ = true;
                        }
                        pasteTail_.erase(0, 1);
                    }
                }
            }

            int wakeup_[2] { -1, -1 };
            int pendingByte_ = -1;
            bool pasteActive_ = false;
            bool pasteTruncated_ = false;
            std::string pasteBuffer_;
            std::string pasteTail_;
            struct termios saved_ {};
            bool active_ = false;
            bool bracketedPaste_ = false;
            std::mutex writeMutex_;
        };
        //=============================================================================
    } // namespace
    //=============================================================================
    std::unique_ptr<TerminalDevice>
    createTerminalDevice()
    {
        return std::unique_ptr<TerminalDevice>(new PosixTerminalDevice());
    }
    //=============================================================================
} // namespace cli
//=============================================================================
} // namespace Nelson
//=============================================================================