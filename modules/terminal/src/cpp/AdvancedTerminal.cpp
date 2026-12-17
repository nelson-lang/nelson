//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "AdvancedTerminal.hpp"
#include "LineEditor.hpp"
#include "TerminalDevice.hpp"
#include "AnsiSgr.hpp"
#include "StringHelpers.hpp"
#include "NelsonHistory.hpp"
#include "characters_encoding.hpp"
#include "Evaluator.hpp"
#include "RuntimeDispatch.hpp"
#include "MainThreadTaskQueue.hpp"
#include "CallbackQueue.hpp"
#include "EventQueue.hpp"
#include "NelsonConfiguration.hpp"
#include "NelsonException.hpp"
#include "WebDesktopBridge.hpp"
#include "nlsBuildConfig.h"
#if WITH_TEXT_COMPLETION_MODULE
#include "CompleterHelper.hpp"
#include "BuiltinCompleter.hpp"
#include "MacroCompleter.hpp"
#include "VariableCompleter.hpp"
#endif
#include <algorithm>
#include <cstdio>
#include <unordered_set>
//=============================================================================
namespace {
//=============================================================================
Nelson::cli::Completions
completionHook(const std::wstring& line)
{
    Nelson::cli::Completions result;
#if WITH_TEXT_COMPLETION_MODULE
    std::wstring prefix = line;
    Nelson::wstringVector files, builtin, macros, variables, fields, properties, methods;
    if (!computeCompletion(
            line, prefix, files, builtin, macros, variables, fields, properties, methods)) {
        return result;
    }
    result.replacement = prefix;
    std::unordered_set<std::wstring> seen;
    auto append = [&](const Nelson::wstringVector& source) {
        for (const auto& entry : source) {
            if (seen.insert(entry).second) {
                result.entries.push_back(entry);
            }
        }
    };
    append(variables);
    append(fields);
    append(properties);
    append(methods);
    append(macros);
    append(builtin);
    append(files);
#else
    (void)line;
#endif
    return result;
}
//=============================================================================
std::wstring
hintHook(const std::wstring& line)
{
#if WITH_TEXT_COMPLETION_MODULE
    if (line.empty()) {
        return {};
    }
    std::wstring filepart = getPartialLineAsPath(line);
    std::wstring textpart = getPartialLine(line);
    if (isFileCompletionContext(line, filepart, textpart)) {
        return {};
    }
    std::wstring token = getCompletionTokenToReplace(line, false);
    if (token.empty()) {
        return {};
    }
    const std::size_t start = line.size() - token.size();
    const bool member = start > 0 && line[start - 1] == L'.';
    std::unordered_set<std::wstring> candidates;
    auto collect = [&](const Nelson::wstringVector& entries) {
        for (const auto& entry : entries) {
            if (StringHelpers::istarts_with(entry, token)) {
                candidates.insert(entry);
            }
        }
    };
    if (member) {
        const std::size_t chunkStart = line.find_last_of(L" \t,;=");
        const std::wstring chunk
            = chunkStart == std::wstring::npos ? line : line.substr(chunkStart + 1);
        if (chunk.find_first_of(L"({") != std::wstring::npos) {
            return {};
        }
        const auto result = completionHook(line);
        collect(result.entries);
    } else {
        collect(VariableCompleter(token));
        collect(MacroCompleter(token));
        collect(BuiltinCompleter(token));
    }
    if (candidates.size() == 1) {
        const std::wstring& candidate = *candidates.begin();
        if (candidate.size() > token.size() && StringHelpers::istarts_with(candidate, token)) {
            return candidate.substr(token.size());
        }
    }
#else
    (void)line;
#endif
    return {};
}

std::string
readRedirectedLine()
{
    std::string line;
    for (;;) {
        const int ch = std::fgetc(stdin);
        if (ch == EOF) {
            break;
        }
        line.push_back(static_cast<char>(ch));
        if (ch == '\n') {
            break;
        }
    }
    return line;
}
//=============================================================================
bool
hasPendingInterpreterWork(Nelson::Evaluator* eval)
{
    return eval
        && (!eval->commandQueue.isEmpty() || !Nelson::CallbackQueue::getInstance()->isEmpty()
            || !Nelson::EventQueue::getInstance()->isEmpty());
}
//=============================================================================
} // namespace
//=============================================================================
AdvancedTerminal::AdvancedTerminal()
    : device(Nelson::cli::createTerminalDevice())
    , editor(new Nelson::cli::LineEditor(*device))
    , atPrompt(false)
{
    editor->setCompletion(completionHook);
    editor->setHint(hintHook);
    if (device->interactive()) {
        std::weak_ptr<Nelson::cli::TerminalDevice> terminal = device;
        Nelson::setInterpreterWakeupHook([terminal]() {
            if (const auto current = terminal.lock()) {
                current->wake();
            }
        });
    }
}
//=============================================================================
AdvancedTerminal::~AdvancedTerminal() { Nelson::setInterpreterWakeupHook(nullptr); }
//=============================================================================
void
AdvancedTerminal::syncHistory()
{
    Nelson::wstringVector entries = Nelson::History::get();
    std::vector<std::wstring> history;
    history.reserve(entries.size());
    for (auto& entry : entries) {
        while (!entry.empty() && (entry.back() == L'\n' || entry.back() == L'\r')) {
            entry.pop_back();
        }
        if (!entry.empty()) {
            history.push_back(std::move(entry));
        }
    }
    editor->setHistory(std::move(history));
}
//=============================================================================
std::wstring
AdvancedTerminal::getTextLine(const std::wstring& prompt, bool isInput)
{
    atPrompt = true;
    if (device->interactive() && !outputEndsWithNewline.exchange(true)) {
        device->write("\n");
    }
    if (!prompt.empty()) {
        diary.writeMessage(prompt);
    }
    syncHistory();
    if (!device->interactive()) {
        device->write(wstring_to_utf8(prompt));
        const std::string line = readRedirectedLine();
        atPrompt = false;
        if (line.empty()) {
            return {};
        }
        std::wstring result = utf8_to_wstring(line);
        diary.writeMessage(result);
        if (isInput) {
            if (!result.empty() && result.back() == L'\n') {
                result.pop_back();
            }
            Nelson::History::setToken(L"");
        }
        return result;
    }

    auto* eval = static_cast<Nelson::Evaluator*>(
        Nelson::NelsonConfiguration::getInstance()->getMainEvaluator());
    auto* webBridge = Nelson::WebDesktopBridge::getInstance();
    auto idle = [this, eval, webBridge]() {
        if (eval) {
            Nelson::MainThreadTaskQueue::getInstance()->processTasks(eval);
        }
        if (hasPendingInterpreterWork(eval)) {
            return true;
        }
        if (webBridge->hasWebEventPumpHook()) {
            webBridge->pumpWebEvents();
        }
        if (Nelson::hasGuiServices()) {
            try {
                Nelson::processGuiEvents(false);
            } catch (const Nelson::NelsonException& exception) {
                if (eval) {
                    exception.printMe(this);
                }
                return true;
            }
            if (eval) {
                Nelson::MainThreadTaskQueue::getInstance()->processTasks(eval);
            }
        }
        return hasPendingInterpreterWork(eval) || (eval && eval->isQuitOrForceQuitState());
    };

    Nelson::cli::ReadResult read;
    try {
        read = editor->read(prompt, idle,
            Nelson::hasGuiServices() || webBridge->hasWebEventPumpHook(), [](bool waiting) {
                Nelson::MainThreadTaskQueue::getInstance()->setInterpreterIdle(waiting);
            });
    } catch (...) {
        Nelson::MainThreadTaskQueue::getInstance()->setInterpreterIdle(false);
        atPrompt = false;
        throw;
    }
    Nelson::MainThreadTaskQueue::getInstance()->setInterpreterIdle(false);
    atPrompt = false;
    outputEndsWithNewline = true;
    if (read.status == Nelson::cli::ReadStatus::EndOfInput) {
        return {};
    }
    if (read.status == Nelson::cli::ReadStatus::Interrupted
        || read.status == Nelson::cli::ReadStatus::Cancelled) {
        diary.writeMessage(L"\n");
        return L"\n";
    }
    if (read.status == Nelson::cli::ReadStatus::Failed) {
        device->write(wstring_to_utf8(prompt));
        std::string fallback = readRedirectedLine();
        if (fallback.empty()) {
            return {};
        }
        read.line = utf8_to_wstring(fallback);
        if (!read.line.empty() && read.line.back() == L'\n') {
            read.line.pop_back();
        }
    }
    std::wstring result = read.line + L"\n";
    if (!isInput) {
        Nelson::History::addLine(result);
    } else {
        Nelson::History::setToken(L"");
    }
    diary.writeMessage(result);
    if (isInput) {
        result.pop_back();
    }
    return result;
}
//=============================================================================
std::wstring
AdvancedTerminal::getInput(const std::wstring& prompt)
{
    return getTextLine(prompt, true);
}
//=============================================================================
std::wstring
AdvancedTerminal::getLine(const std::wstring& prompt)
{
    return getTextLine(prompt, false);
}
//=============================================================================
std::string
AdvancedTerminal::getLine(const std::string& prompt)
{
    return wstring_to_utf8(getLine(utf8_to_wstring(prompt)));
}
//=============================================================================
size_t
AdvancedTerminal::getTerminalWidth()
{
    return device->size().columns;
}
//=============================================================================
size_t
AdvancedTerminal::getTerminalHeight()
{
    return device->size().rows;
}
//=============================================================================
void
AdvancedTerminal::outputMessage(const std::wstring& message)
{
    outputMessage(wstring_to_utf8(message));
}
//=============================================================================
void
AdvancedTerminal::outputMessage(const std::string& message)
{
    if (editor->active()) {
        editor->writeAbove(message);
        outputEndsWithNewline = true;
    } else {
        device->write(message);
        if (!message.empty()) {
            outputEndsWithNewline = message.back() == '\n';
        }
    }
    diary.writeMessage(message);
}
//=============================================================================
bool
AdvancedTerminal::outputStyledText(const std::wstring& message, const TextStyle& style)
{
    if (style.isPlain()) {
        outputMessage(message);
        return false;
    }
    const bool ansi = device->supportsAnsi();
    const std::string plain = wstring_to_utf8(message);
    const std::string rendered = ansi ? buildAnsiStyledMessage(plain, style) : plain;
    if (editor->active()) {
        editor->writeAbove(rendered);
        outputEndsWithNewline = true;
    } else {
        device->write(rendered);
        if (!plain.empty()) {
            outputEndsWithNewline = plain.back() == '\n';
        }
    }
    diary.writeMessage(message);
    return ansi;
}
//=============================================================================
bool
AdvancedTerminal::outputAnsiText(const std::wstring& message, bool asError)
{
    if (!containsAnsiEscape(message)) {
        if (asError) {
            errorMessage(message);
        } else {
            outputMessage(message);
        }
        return false;
    }
    const std::wstring text = asError ? message + L"\n" : message;
    const std::wstring plain = stripAnsiSgr(text);
    const bool ansi = device->supportsAnsi(asError);
    const std::string rendered = wstring_to_utf8(ansi ? text : plain);
    if (editor->active()) {
        editor->writeAbove(rendered, asError);
        outputEndsWithNewline = true;
    } else {
        device->write(rendered, asError);
        if (!plain.empty()) {
            outputEndsWithNewline = plain.back() == L'\n';
        }
    }
    diary.writeMessage(plain);
    return ansi;
}
//=============================================================================
void
AdvancedTerminal::errorMessage(const std::wstring& message)
{
    errorMessage(wstring_to_utf8(message));
}
//=============================================================================
void
AdvancedTerminal::errorMessage(const std::string& message)
{
    if (editor->active()) {
        editor->writeAbove(message, true);
        outputEndsWithNewline = true;
    } else {
        device->write(message, true);
        if (!message.empty()) {
            outputEndsWithNewline = message.back() == '\n';
        }
    }
    diary.writeMessage(message);
}
//=============================================================================
void
AdvancedTerminal::warningMessage(const std::wstring& message)
{
    warningMessage(wstring_to_utf8(message));
}
//=============================================================================
void
AdvancedTerminal::warningMessage(const std::string& message)
{
    std::string line = message;
    if (line.empty() || line.back() != '\n') {
        line.push_back('\n');
    }
    outputMessage(line);
}
//=============================================================================
void
AdvancedTerminal::clearTerminal()
{
    if (device->interactive()) {
        editor->clearScreen();
        outputEndsWithNewline = true;
    }
}
//=============================================================================
bool
AdvancedTerminal::isAtPrompt()
{
    return atPrompt;
}
//=============================================================================
void
AdvancedTerminal::interruptGetLineByEvent()
{
    device->wake();
}
//=============================================================================