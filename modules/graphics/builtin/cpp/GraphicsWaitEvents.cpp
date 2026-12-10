//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <chrono>
#include <thread>
#include "GraphicsWaitEvents.hpp"
#include "GraphicsEnvironment.hpp"
#include "NelsonConfiguration.hpp"
#include "QueueProcessing.hpp"
#include "RuntimeDispatch.hpp"
#include "WebDesktopBridge.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// Longest sleep between two turns of a wait: Ctrl+C is seen within this delay.
static constexpr int WAIT_TURN_MAX_MS = 20;
//=============================================================================
void
processGraphicsWaitEvents(Evaluator* eval)
{
#ifdef __EMSCRIPTEN__
    // a single thread: the page events are polled at each turn
    WebDesktopBridge::getInstance()->pumpWebEvents();
    GraphicsEnvironment::processGuiEvents();
    processPendingCallbacksAndTimers(eval);
    std::this_thread::sleep_for(std::chrono::milliseconds(1));
#else
    // Sleeps until a task, a callback or a timer tick is posted after the previous
    // turn, then runs them: the caller checks its condition after each turn.
    static thread_local uint64_t seen = 0;
    waitInterpreterWakeup(seen, WAIT_TURN_MAX_MS);
    seen = interpreterWakeupCount();
    GraphicsEnvironment::processGuiEvents();
    processPendingCallbacksAndTimers(eval);
#endif
}
//=============================================================================
bool
graphicsWaitInterrupted(Evaluator* eval)
{
    return NelsonConfiguration::getInstance()->getInterruptPending(eval->getID());
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
