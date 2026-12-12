//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GuiTerminal.hpp"
#include "AnsiSgr.hpp"
#include "GuiServer.hpp"
#include "characters_encoding.hpp"
#include "CallbackQueue.hpp"
#include "EventQueue.hpp"
#include "MainThreadTaskQueue.hpp"
#include "NelsonConfiguration.hpp"
#include "RuntimeDispatch.hpp"
#include "Evaluator.hpp"
#include "DebuggerJson.hpp"
#include "NelsonHistory.hpp"
#include <nlohmann/json.hpp>
#include <chrono>
//=============================================================================
namespace Nelson {
//=============================================================================
GuiTerminal::GuiTerminal(GuiServer* server) : m_server(server)
{
    if (m_server != nullptr) {
        m_server->setTerminal(this);
    }
    // Wake waitForLine when a cross-thread task is posted, without raising
    // m_interrupt. An interrupt is handled as a synthetic newline so it can
    // never be mistaken for end-of-input by the REPL.
    // notified under the prompt mutex: a wake-up cannot slip between the predicate and the wait
    MainThreadTaskQueue::getInstance()->setWakeupHook([this]() { notifyPrompt(); });
    // Timer ticks, graphics callbacks and posted commands wake the prompt too.
    setInterpreterWakeupHook([this]() { notifyPrompt(); });
}
//=============================================================================
GuiTerminal::~GuiTerminal()
{
    setInterpreterWakeupHook(nullptr);
    MainThreadTaskQueue::getInstance()->setWakeupHook(nullptr);
}
//=============================================================================
void
GuiTerminal::pushDebuggerState()
{
    // every prompt refreshes the editors: paused line, and breakpoints when they changed
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    if (eval == nullptr || m_server == nullptr) {
        return;
    }
    nlohmann::json state = nlohmann::json::parse(debuggerStateJson(eval), nullptr, false);
    if (!state.is_discarded()) {
        m_server->pushJson("debugger.state", state);
    }
    uint64_t revision = eval->getBreakpointsRevision();
    if (revision != m_lastBreakpointsRevision) {
        m_lastBreakpointsRevision = revision;
        m_server->pushJson("debugger.breakpoints",
            nlohmann::json { { "revision", static_cast<long long>(revision) } });
    }
}
//=============================================================================
std::wstring
GuiTerminal::waitForLine(const std::wstring& prompt, bool replPrompt)
{
    bool pushPrompt = true;
    {
        std::lock_guard<std::mutex> lock(m_mutex);
        m_currentPrompt = prompt;
        if (replPrompt) {
            // The blank line handed out to drain graphics callbacks is not a command
            // the user typed. When a typed line already waits behind those callbacks
            // it is consumed right below: re-pushing the prompt here would draw one
            // between the echo of that line and its output, and report the engine
            // Ready while the line is about to run.
            pushPrompt = !(m_drainedCallbacks && !m_pending.empty());
        }
        m_drainedCallbacks = false;
    }
    // Reaching a prompt means the engine finished initialising: open the RPC
    // gate so the frontend's queries can be served.
    m_server->setEngineReady();
    if (pushPrompt) {
        m_server->pushJson("term.prompt", nlohmann::json { { "prompt", wstring_to_utf8(prompt) } });
        pushDebuggerState();
    }
    std::unique_lock<std::mutex> lock(m_mutex);
    m_atPrompt = true;
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    for (;;) {
        m_cv.wait(lock, [this, eval] {
            return !m_pending.empty() || m_interrupt.load() || (m_exitRequested && !m_exitServed)
                || !MainThreadTaskQueue::getInstance()->isEmpty()
                || !CallbackQueue::getInstance()->isEmpty() || !EventQueue::getInstance()->isEmpty()
                || (eval != nullptr && !eval->commandQueue.isEmpty());
        });

        // Serve cross-thread interpreter tasks (RPC handlers marshalled via
        // runOnInterpreterThread) here, at the idle prompt. Returning a synthetic newline
        // instead would churn the REPL on every periodic RPC (the figure.list reconcile),
        // and its term.prompt would trigger another figure.list: a self-sustaining storm.
        if (!MainThreadTaskQueue::getInstance()->isEmpty()) {
            if (eval != nullptr) {
                lock.unlock();
                const bool sessionEnded
                    = MainThreadTaskQueue::getInstance()->processTasksAtPrompt(eval);
                lock.lock();
                // an empty line tells the REPL that a task ended the session
                if (sessionEnded) {
                    m_atPrompt = false;
                    return std::wstring();
                }
            }
            continue;
        }

        // Before typed lines and callbacks, which a timer demo queues without end.
        if (m_exitRequested && !m_exitServed) {
            m_atPrompt = false;
            if (replPrompt) {
                m_exitServed = true;
                return L"exit";
            }
            // input() or a keypress pause: abort the waiting code, the REPL then quits.
            NelsonConfiguration::getInstance()->setInterruptPending(true);
            return std::wstring();
        }

        if (m_interrupt.exchange(false)) {
            m_atPrompt = false;
            return std::wstring(1, L'\n');
        }
        // a command posted by the editor (dbstep, dbcont, run to here) is the next line
        std::wstring queued;
        if (eval != nullptr && eval->commandQueue.get(queued)) {
            m_atPrompt = false;
            return queued;
        }
        // Graphics callbacks (a uicontrol click) were enqueued: return a blank command so
        // the CLI REPL loops back to Evaluator::processCliCallbacks and drains the
        // CallbackQueue, as adv-cli does.
        if (!CallbackQueue::getInstance()->isEmpty() || !EventQueue::getInstance()->isEmpty()) {
            m_atPrompt = false;
            m_drainedCallbacks = true;
            return std::wstring(1, L'\n');
        }
        if (!m_pending.empty()) {
            std::wstring line = m_pending.front();
            m_pending.pop_front();
            m_atPrompt = false;
            return line;
        }
    }
}
//=============================================================================
std::wstring
GuiTerminal::getLine(const std::wstring& prompt)
{
    std::wstring line = waitForLine(prompt, true);
    // Record the command in the history manager, as the CLI and Qt terminals do,
    // skipping interrupts (empty) and the synthetic "\n". history.changed is pushed now
    // so the History panel shows the command while it runs.
    bool sessionExit = false;
    {
        std::lock_guard<std::mutex> lock(m_mutex);
        sessionExit = m_exitServed;
    }
    if (!line.empty() && line != L"\n" && !sessionExit) {
        Nelson::History::addLine(line);
        m_server->pushJson("history.changed", nlohmann::json::object());
    }
    return line;
}
//=============================================================================
std::string
GuiTerminal::getLine(const std::string& prompt)
{
    return wstring_to_utf8(waitForLine(utf8_to_wstring(prompt), true));
}
//=============================================================================
std::wstring
GuiTerminal::getInput(const std::wstring& prompt)
{
    return waitForLine(prompt, false);
}
//=============================================================================
void
GuiTerminal::notifyPrompt()
{
    std::lock_guard<std::mutex> lock(m_mutex);
    m_cv.notify_one();
}
//=============================================================================
void
GuiTerminal::pushInputLine(const std::wstring& line)
{
    {
        std::lock_guard<std::mutex> lock(m_mutex);
        m_pending.push_back(line);
    }
    m_cv.notify_one();
}
//=============================================================================
void
GuiTerminal::requestSessionExit()
{
    {
        std::lock_guard<std::mutex> lock(m_mutex);
        m_exitRequested = true;
    }
    // Running code (a demo loop) never comes back to the prompt alone: stop it as
    // Ctrl+C does. The exit line itself runs with the flag cleared.
    if (!m_atPrompt.load()) {
        NelsonConfiguration::getInstance()->setInterruptPending(true);
    }
    m_cv.notify_one();
}
//=============================================================================
bool
GuiTerminal::runOnInterpreterThread(const std::function<void()>& fn, int timeoutMs)
{
    // Use the shared interpreter-thread task queue. It is drained between the
    // statements of a running script and inside pause()/drawnow()/timer waits, not
    // only at the prompt. RPC handlers then reach the interpreter during a command,
    // so a non-interactive launch such as `-e "run(demo)"`, which never reaches the CLI
    // prompt, still serves figure.list, figure.undock and workspace.list. The wakeup
    // hook set in the constructor wakes waitForLine at the prompt.
    return MainThreadTaskQueue::getInstance()->runOnInterpreterThread(
        [fn](Evaluator*) { fn(); }, timeoutMs);
}
//=============================================================================
void
GuiTerminal::resendPrompt()
{
    std::wstring prompt;
    {
        std::lock_guard<std::mutex> lock(m_mutex);
        if (!m_atPrompt.load()) {
            return;
        }
        prompt = m_currentPrompt;
    }
    m_server->pushJson("term.prompt", nlohmann::json { { "prompt", wstring_to_utf8(prompt) } });
}
//=============================================================================
std::wstring
GuiTerminal::currentPrompt()
{
    std::lock_guard<std::mutex> lock(m_mutex);
    return m_atPrompt.load() ? m_currentPrompt : std::wstring();
}
//=============================================================================
size_t
GuiTerminal::getTerminalWidth()
{
    return m_cols;
}
//=============================================================================
size_t
GuiTerminal::getTerminalHeight()
{
    return m_rows;
}
//=============================================================================
void
GuiTerminal::setTerminalSize(size_t cols, size_t rows)
{
    if (cols > 0) {
        m_cols = cols;
    }
    if (rows > 0) {
        m_rows = rows;
    }
}
//=============================================================================
void
GuiTerminal::outputMessage(const std::wstring& msg)
{
    m_server->pushJson("term.output", nlohmann::json { { "text", wstring_to_utf8(msg) } });
}
//=============================================================================
void
GuiTerminal::outputMessage(const std::string& msg)
{
    m_server->pushJson("term.output", nlohmann::json { { "text", msg } });
}
//=============================================================================
void
GuiTerminal::errorMessage(const std::wstring& msg)
{
    m_server->pushJson("term.output",
        nlohmann::json { { "text", "\x1b[31m" + wstring_to_utf8(msg) + "\x1b[0m\r\n" } });
}
//=============================================================================
void
GuiTerminal::errorMessage(const std::string& msg)
{
    errorMessage(utf8_to_wstring(msg));
}
//=============================================================================
void
GuiTerminal::warningMessage(const std::wstring& msg)
{
    m_server->pushJson("term.output",
        nlohmann::json { { "text", "\x1b[33m" + wstring_to_utf8(msg) + "\x1b[0m\r\n" } });
}
//=============================================================================
void
GuiTerminal::warningMessage(const std::string& msg)
{
    warningMessage(utf8_to_wstring(msg));
}
//=============================================================================
// Map a TextStyle (RGB, bold/italic/underline, e.g. from cprintf) to ANSI SGR escapes.
// xterm supports 24-bit truecolor (38;2;r;g;b foreground, 48;2;r;g;b background).
bool
GuiTerminal::outputStyledText(const std::wstring& msg, const Nelson::TextStyle& style)
{
    if (style.isPlain()) {
        outputMessage(msg);
        return true;
    }
    m_server->pushJson("term.output",
        nlohmann::json { { "text", buildAnsiStyledMessage(wstring_to_utf8(msg), style) } });
    return true;
}
//=============================================================================
// Emit the label as an OSC 8 hyperlink so xterm renders it clickable; the frontend
// reveals the expanded text on click. A static counter keys each expandable: a data
// member would change the object size (ABI).
bool
GuiTerminal::outputExpandableText(const std::wstring& label, const std::wstring& expandedText,
    const std::wstring& plainFallback, const std::wstring& contextName, long long contextValue)
{
    (void)plainFallback;
    (void)contextName;
    (void)contextValue;
    static long long s_expandId = 0;
    const long long id = ++s_expandId;
    m_server->pushJson("term.expandable",
        nlohmann::json { { "id", id }, { "text", wstring_to_utf8(expandedText) } });
    // Inline OSC 8 hyperlink: OSC 8 ; ; <uri> ST <label> OSC 8 ; ; ST, where the
    // string terminator ST is ESC followed by backslash.
    const std::string osc = buildExpandableTextLink(id, wstring_to_utf8(label)) + "\r\n";
    m_server->pushJson("term.output", nlohmann::json { { "text", osc } });
    return true;
}
//=============================================================================
bool
GuiTerminal::insertHtml(const std::wstring& html)
{
    m_server->pushJson("html.show", nlohmann::json { { "html", wstring_to_utf8(html) } });
    return true;
}
//=============================================================================
bool
GuiTerminal::supportsTruncatedMatrixDisplay()
{
    return true;
}
//=============================================================================
bool
GuiTerminal::supportsHyperlinks()
{
    return true;
}
//=============================================================================
// Preview of a large matrix, then the "Display all N rows and M columns" label as a
// link revealing the full text, handled like the expandable texts above.
bool
GuiTerminal::outputTruncatedMatrix(const std::wstring& truncatedText, const std::wstring& label,
    const std::wstring& expandedText, const std::wstring& variableName)
{
    outputMessage(truncatedText);
    return outputExpandableText(label, expandedText, expandedText, variableName, 0);
}
//=============================================================================
void
GuiTerminal::clearTerminal()
{
    m_server->pushJson("term.clear", nlohmann::json::object());
}
//=============================================================================
bool
GuiTerminal::isAtPrompt()
{
    return m_atPrompt.load();
}
//=============================================================================
void
GuiTerminal::interruptGetLineByEvent()
{
    m_interrupt = true;
    notifyPrompt();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
