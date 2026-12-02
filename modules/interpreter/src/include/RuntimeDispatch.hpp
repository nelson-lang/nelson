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
#include <functional>
#include <cstddef>
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
using RuntimeDispatchTask = std::function<void()>;
//=============================================================================
struct RuntimeDispatchBackend
{
    std::function<void(RuntimeDispatchTask)> postToEvaluator;
    std::function<void(RuntimeDispatchTask)> postToGui;
    std::function<void(RuntimeDispatchTask)> callGuiSync;
    std::function<void(size_t)> notifyInterrupt;
    std::function<void(bool)> processGuiEvents;
    // Runs the GUI event loop for at most maxTimeMs milliseconds, waking
    // immediately on any posted event (cross-thread calls, timers, input).
    // Used by the engine main loop so it does not have to poll with a sleep
    // whose granularity is an OS timer tick (~15.6 ms on Windows).
    std::function<void(int)> pumpGuiEventsBlocking;
    std::function<bool()> hasQtRuntime;
    std::function<bool()> hasGuiServices;
    std::function<bool()> hasGraphicsServices;
    std::function<bool()> hasQmlServices;
    std::function<bool()> isGuiThread;
    std::function<bool()> isEvaluatorThread;
};
//=============================================================================
NLSINTERPRETER_IMPEXP void
registerRuntimeDispatchBackend(const RuntimeDispatchBackend& backend);
//=============================================================================
NLSINTERPRETER_IMPEXP void
resetRuntimeDispatchBackend();
//=============================================================================
NLSINTERPRETER_IMPEXP void
postToEvaluator(RuntimeDispatchTask task);
//=============================================================================
NLSINTERPRETER_IMPEXP void
postToGui(RuntimeDispatchTask task);
//=============================================================================
NLSINTERPRETER_IMPEXP void
callGuiSync(RuntimeDispatchTask task);
//=============================================================================
// Marks the calling thread as the one running the main evaluator. While it waits
// in callGuiSync, it runs the work the GUI thread hands back with callEvaluatorSync.
NLSINTERPRETER_IMPEXP void
registerEvaluatorThread();
//=============================================================================
NLSINTERPRETER_IMPEXP void
unregisterEvaluatorThread();
//=============================================================================
// Runs interpreter code (a callback) on the evaluator thread when the GUI thread
// reaches it inside a callGuiSync of that thread (drawnow called by a callback);
// runs it in place otherwise. Run on the GUI thread, it would wait for the locks
// the evaluator holds while the evaluator waits for the GUI thread.
NLSINTERPRETER_IMPEXP void
callEvaluatorSync(RuntimeDispatchTask task);
//=============================================================================
NLSINTERPRETER_IMPEXP void
notifyInterrupt(size_t evaluatorId);
//=============================================================================
NLSINTERPRETER_IMPEXP void
processGuiEvents(bool waitEvents);
//=============================================================================
// Returns false when no backend pump is registered (caller should fall back
// to polling); otherwise runs the GUI event loop for at most maxTimeMs.
NLSINTERPRETER_IMPEXP bool
pumpGuiEventsBlocking(int maxTimeMs);
//=============================================================================
// Wakes a main loop sleeping in waitGuiWork: call after posting GUI work.
NLSINTERPRETER_IMPEXP void
notifyGuiWork();
//=============================================================================
// Queues a task for the main loop and wakes it. The main loop runs it in waitGuiWork.
NLSINTERPRETER_IMPEXP void
postGuiDirectTask(RuntimeDispatchTask task);
//=============================================================================
// Sleeps at most maxTimeMs, returning early as soon as notifyGuiWork is called.
// Runs the tasks queued by postGuiDirectTask, on the calling (main) thread.
NLSINTERPRETER_IMPEXP void
waitGuiWork(int maxTimeMs);
//=============================================================================
NLSINTERPRETER_IMPEXP bool
hasQtRuntime();
//=============================================================================
NLSINTERPRETER_IMPEXP bool
hasGuiServices();
//=============================================================================
NLSINTERPRETER_IMPEXP bool
hasGraphicsServices();
//=============================================================================
NLSINTERPRETER_IMPEXP bool
hasQmlServices();
//=============================================================================
NLSINTERPRETER_IMPEXP bool
isGuiThread();
//=============================================================================
NLSINTERPRETER_IMPEXP bool
isEvaluatorThread();
//=============================================================================
/**
 * True when the calling thread may run an interpreter task in place while the
 * interpreter is parked at the prompt: the host has no GUI thread, or the
 * caller is that thread. In desktop GUI mode the prompt loop runs on the GUI
 * thread (QtTerminal::getLine): a task posted by a background worker that needs
 * that thread (an nflow StopFcn opening a figure) must be queued and drained by
 * the prompt loop instead. Run on the worker, the figure call would wait for a
 * GUI thread itself blocked on the idle hand-off: a deadlock.
 */
NLSINTERPRETER_IMPEXP bool
canRunIdleInterpreterTaskOnCallingThread();
//=============================================================================
// Hook installed by a console front end so queued interpreter work wakes its blocking prompt.
using InterpreterWakeupHook = std::function<void()>;
NLSINTERPRETER_IMPEXP void
setInterpreterWakeupHook(InterpreterWakeupHook hook);
// Called by producers after enqueueing; cheap no-op when no hook is installed.
NLSINTERPRETER_IMPEXP void
notifyInterpreterWakeup();
//=============================================================================
} // namespace Nelson
//=============================================================================
