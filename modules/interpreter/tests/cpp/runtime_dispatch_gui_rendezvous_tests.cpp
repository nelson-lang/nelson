//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Desktop host: the evaluator thread runs a callback that holds a lock and calls
// a GUI builtin (drawnow) through callGuiSync. On the GUI thread that builtin
// drains a queued callback needing the same lock: callEvaluatorSync must run it
// on the evaluator thread, and the GUI calls this callback makes must run on the
// GUI thread, which waits for it. Run in place on the GUI thread, it froze.
//=============================================================================
#include "RuntimeDispatch.hpp"
#include <chrono>
#include <condition_variable>
#include <cstdio>
#include <cstdlib>
#include <deque>
#include <mutex>
#include <stdexcept>
#include <string>
#include <thread>
//=============================================================================
namespace {
//=============================================================================
int failures = 0;
//=============================================================================
void
check(bool condition, const char* what, int line)
{
    if (!condition) {
        std::fprintf(stderr, "FAILED (line %d): %s\n", line, what);
        ++failures;
    }
}
#define CHECK(condition) check((condition), #condition, __LINE__)
//=============================================================================
// Event loop of the simulated GUI thread.
std::mutex loopMutex;
std::condition_variable loopCondition;
std::deque<Nelson::RuntimeDispatchTask> loopTasks;
bool evaluatorFinished = false;
//=============================================================================
void
postToLoop(Nelson::RuntimeDispatchTask task)
{
    {
        std::lock_guard<std::mutex> lock(loopMutex);
        loopTasks.push_back(std::move(task));
    }
    loopCondition.notify_all();
}
//=============================================================================
void
callLoopBlocking(Nelson::RuntimeDispatchTask task)
{
    std::mutex doneMutex;
    std::condition_variable doneCondition;
    bool done = false;
    postToLoop([&]() {
        task();
        {
            std::lock_guard<std::mutex> lock(doneMutex);
            done = true;
        }
        doneCondition.notify_all();
    });
    std::unique_lock<std::mutex> lock(doneMutex);
    doneCondition.wait(lock, [&]() { return done; });
}
//=============================================================================
// Runs the posted tasks until the evaluator ends; false when it hangs.
bool
runLoop(std::chrono::seconds timeout)
{
    const auto deadline = std::chrono::steady_clock::now() + timeout;
    std::unique_lock<std::mutex> lock(loopMutex);
    while (!evaluatorFinished) {
        if (loopTasks.empty()) {
            if (loopCondition.wait_until(lock, deadline) == std::cv_status::timeout) {
                return false;
            }
            continue;
        }
        Nelson::RuntimeDispatchTask task = std::move(loopTasks.front());
        loopTasks.pop_front();
        lock.unlock();
        task();
        lock.lock();
    }
    return true;
}
//=============================================================================
} // namespace
//=============================================================================
int
main()
{
    const std::thread::id guiThread = std::this_thread::get_id();
    Nelson::RuntimeDispatchBackend backend;
    backend.hasGuiServices = []() { return true; };
    backend.isGuiThread = [guiThread]() { return std::this_thread::get_id() == guiThread; };
    backend.postToGui = [](Nelson::RuntimeDispatchTask task) { postToLoop(std::move(task)); };
    backend.callGuiSync = [](Nelson::RuntimeDispatchTask task) { callLoopBlocking(task); };
    Nelson::registerRuntimeDispatchBackend(backend);

    // Outside any wait of the evaluator, the GUI thread runs the work in place.
    std::thread::id ranOn;
    Nelson::callEvaluatorSync([&]() { ranOn = std::this_thread::get_id(); });
    CHECK(ranOn == guiThread);

    std::recursive_mutex callbackLock;
    std::thread::id queuedCallbackThread;
    std::thread::id nestedGuiCallThread;
    std::thread::id drawnowThread;
    std::string handedBackError;
    std::string guiCallError;
    std::thread evaluator([&]() {
        Nelson::registerEvaluatorThread();
        const std::thread::id evaluatorThread = std::this_thread::get_id();
        {
            // the running callback holds its lock while drawnow waits for the GUI thread
            std::lock_guard<std::recursive_mutex> running(callbackLock);
            Nelson::callGuiSync([&]() {
                drawnowThread = std::this_thread::get_id();
                // drain on the GUI thread: the queued callback needs the same lock
                Nelson::callEvaluatorSync([&]() {
                    std::lock_guard<std::recursive_mutex> queued(callbackLock);
                    queuedCallbackThread = std::this_thread::get_id();
                    Nelson::callGuiSync(
                        [&]() { nestedGuiCallThread = std::this_thread::get_id(); });
                });
                // a failing callback reports its error to the GUI thread that waited for it
                try {
                    Nelson::callEvaluatorSync([]() { throw std::runtime_error("callback"); });
                } catch (const std::runtime_error& e) {
                    handedBackError = e.what();
                }
            });
        }
        try {
            Nelson::callGuiSync([]() { throw std::runtime_error("builtin"); });
        } catch (const std::runtime_error& e) {
            guiCallError = e.what();
        }
        CHECK(queuedCallbackThread == evaluatorThread);
        Nelson::unregisterEvaluatorThread();
        {
            std::lock_guard<std::mutex> lock(loopMutex);
            evaluatorFinished = true;
        }
        loopCondition.notify_all();
    });

    if (!runLoop(std::chrono::seconds(20))) {
        std::fprintf(stderr, "FAILED: the evaluator and the GUI thread wait for each other\n");
        std::fflush(stderr);
        std::_Exit(1);
    }
    evaluator.join();
    CHECK(drawnowThread == guiThread);
    CHECK(nestedGuiCallThread == guiThread);
    CHECK(queuedCallbackThread != guiThread);
    CHECK(handedBackError == "callback");
    CHECK(guiCallError == "builtin");

    Nelson::resetRuntimeDispatchBackend();
    return failures == 0 ? 0 : 1;
}
//=============================================================================
