//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "RuntimeDispatch.hpp"
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <deque>
#include <exception>
#include <memory>
#include <mutex>
#include <thread>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    std::mutex backendMutex;
    RuntimeDispatchBackend backend;
    bool
    callBool(const std::function<bool()>& fn)
    {
        return fn ? fn() : false;
    }
    //=============================================================================
    // copy one callback under the lock: the backend holds a dozen std::function
    template <typename Callback>
    Callback
    backendCallback(Callback RuntimeDispatchBackend::* member)
    {
        std::lock_guard<std::mutex> lock(backendMutex);
        return backend.*member;
    }
    //=============================================================================
} // namespace
//=============================================================================
void
registerRuntimeDispatchBackend(const RuntimeDispatchBackend& newBackend)
{
    std::lock_guard<std::mutex> lock(backendMutex);
    backend = newBackend;
}
//=============================================================================
void
resetRuntimeDispatchBackend()
{
    std::lock_guard<std::mutex> lock(backendMutex);
    backend = RuntimeDispatchBackend();
}
//=============================================================================
void
postToEvaluator(RuntimeDispatchTask task)
{
    if (!task) {
        return;
    }
    auto postToEvaluatorFn = backendCallback(&RuntimeDispatchBackend::postToEvaluator);
    if (postToEvaluatorFn) {
        postToEvaluatorFn(std::move(task));
    } else {
        task();
    }
}
//=============================================================================
void
postToGui(RuntimeDispatchTask task)
{
    if (!task) {
        return;
    }
    auto postToGuiFn = backendCallback(&RuntimeDispatchBackend::postToGui);
    if (postToGuiFn) {
        postToGuiFn(std::move(task));
    } else {
        task();
    }
}
//=============================================================================
namespace {
    // A call handed from one thread to the other: the caller waits until it is done.
    struct SyncCall
    {
        RuntimeDispatchTask task;
        std::exception_ptr error;
        bool done = false;
        std::atomic<bool> taken { false };
    };
    using SyncCallPtr = std::shared_ptr<SyncCall>;
    //=============================================================================
    std::mutex syncMutex;
    std::condition_variable syncCondition;
    std::thread::id evaluatorThreadId;
    // Waits in progress: the evaluator thread for GUI work, the GUI thread for evaluator work.
    int evaluatorWaits = 0;
    int guiWaits = 0;
    std::deque<SyncCallPtr> callsForEvaluator;
    std::deque<SyncCallPtr> callsForGui;
    //=============================================================================
    void
    runSyncCall(const SyncCallPtr& call)
    {
        try {
            call->task();
        } catch (...) {
            call->error = std::current_exception();
        }
        {
            std::lock_guard<std::mutex> lock(syncMutex);
            call->done = true;
        }
        syncCondition.notify_all();
    }
    //=============================================================================
    // Each side runs the calls the other one makes while it waits: the two
    // threads take turns, as a single thread running nested calls would.
    void
    waitSyncCall(std::unique_lock<std::mutex>& lock, const SyncCallPtr& call,
        std::deque<SyncCallPtr>& handedOver)
    {
        while (!call->done) {
            if (handedOver.empty()) {
                syncCondition.wait(lock);
                continue;
            }
            SyncCallPtr next = handedOver.front();
            handedOver.pop_front();
            lock.unlock();
            runSyncCall(next);
            lock.lock();
        }
    }
    //=============================================================================
} // namespace
//=============================================================================
void
registerEvaluatorThread()
{
    std::lock_guard<std::mutex> lock(syncMutex);
    evaluatorThreadId = std::this_thread::get_id();
}
//=============================================================================
void
unregisterEvaluatorThread()
{
    std::lock_guard<std::mutex> lock(syncMutex);
    evaluatorThreadId = std::thread::id();
}
//=============================================================================
void
callGuiSync(RuntimeDispatchTask task)
{
    if (!task) {
        return;
    }
    auto callGuiSyncFn = backendCallback(&RuntimeDispatchBackend::callGuiSync);
    if (!callGuiSyncFn) {
        task();
        return;
    }
    auto postToGuiFn = backendCallback(&RuntimeDispatchBackend::postToGui);
    bool fromEvaluator = false;
    {
        std::lock_guard<std::mutex> lock(syncMutex);
        fromEvaluator = std::this_thread::get_id() == evaluatorThreadId;
    }
    if (!fromEvaluator || !postToGuiFn || isGuiThread()) {
        callGuiSyncFn(std::move(task));
        return;
    }
    auto call = std::make_shared<SyncCall>();
    call->task = std::move(task);
    std::unique_lock<std::mutex> lock(syncMutex);
    // counted before the post: the GUI thread may hand work back as soon as the call starts
    ++evaluatorWaits;
    if (guiWaits > 0) {
        // the GUI thread waits for this thread: it runs the call from its wait
        callsForGui.push_back(call);
        syncCondition.notify_all();
    } else {
        lock.unlock();
        auto run = [call]() {
            if (!call->taken.exchange(true)) {
                runSyncCall(call);
            }
        };
        postToGuiFn(run);
#ifdef __APPLE__
        // the main loop polls Qt events once per ms: it also runs the call directly
        postGuiDirectTask(run);
#endif
        lock.lock();
    }
    waitSyncCall(lock, call, callsForEvaluator);
    --evaluatorWaits;
    lock.unlock();
    if (call->error) {
        std::rethrow_exception(call->error);
    }
}
//=============================================================================
void
callEvaluatorSync(RuntimeDispatchTask task)
{
    if (!task) {
        return;
    }
    if (!isGuiThread()) {
        task();
        return;
    }
    std::unique_lock<std::mutex> lock(syncMutex);
    if (evaluatorWaits == 0) {
        lock.unlock();
        task();
        return;
    }
    auto call = std::make_shared<SyncCall>();
    call->task = std::move(task);
    callsForEvaluator.push_back(call);
    ++guiWaits;
    syncCondition.notify_all();
    waitSyncCall(lock, call, callsForGui);
    --guiWaits;
    lock.unlock();
    if (call->error) {
        std::rethrow_exception(call->error);
    }
}
//=============================================================================
void
notifyInterrupt(size_t evaluatorId)
{
    auto notifyInterruptFn = backendCallback(&RuntimeDispatchBackend::notifyInterrupt);
    if (notifyInterruptFn) {
        notifyInterruptFn(evaluatorId);
    }
}
//=============================================================================
void
processGuiEvents(bool waitEvents)
{
    auto processGuiEventsFn = backendCallback(&RuntimeDispatchBackend::processGuiEvents);
    if (processGuiEventsFn) {
        processGuiEventsFn(waitEvents);
    }
}
//=============================================================================
bool
pumpGuiEventsBlocking(int maxTimeMs)
{
    auto pumpGuiEventsBlockingFn = backendCallback(&RuntimeDispatchBackend::pumpGuiEventsBlocking);
    if (pumpGuiEventsBlockingFn) {
        pumpGuiEventsBlockingFn(maxTimeMs);
        return true;
    }
    return false;
}
//=============================================================================
namespace {
    std::mutex guiWorkMutex;
    std::condition_variable guiWorkCondition;
    bool guiWorkPending = false;
    std::deque<RuntimeDispatchTask> guiDirectTasks;
}
//=============================================================================
void
notifyGuiWork()
{
    {
        std::lock_guard<std::mutex> lock(guiWorkMutex);
        guiWorkPending = true;
    }
    guiWorkCondition.notify_one();
}
//=============================================================================
void
postGuiDirectTask(RuntimeDispatchTask task)
{
    {
        std::lock_guard<std::mutex> lock(guiWorkMutex);
        guiDirectTasks.push_back(std::move(task));
        guiWorkPending = true;
    }
    guiWorkCondition.notify_one();
}
//=============================================================================
void
waitGuiWork(int maxTimeMs)
{
    std::deque<RuntimeDispatchTask> tasks;
    {
        std::unique_lock<std::mutex> lock(guiWorkMutex);
        guiWorkCondition.wait_for(
            lock, std::chrono::milliseconds(maxTimeMs), [] { return guiWorkPending; });
        guiWorkPending = false;
        tasks.swap(guiDirectTasks);
    }
    for (auto& task : tasks) {
        if (task) {
            task();
        }
    }
}
//=============================================================================
bool
hasQtRuntime()
{
    return callBool(backendCallback(&RuntimeDispatchBackend::hasQtRuntime));
}
//=============================================================================
bool
hasGuiServices()
{
    return callBool(backendCallback(&RuntimeDispatchBackend::hasGuiServices));
}
//=============================================================================
bool
hasGraphicsServices()
{
    return callBool(backendCallback(&RuntimeDispatchBackend::hasGraphicsServices));
}
//=============================================================================
bool
hasQmlServices()
{
    return callBool(backendCallback(&RuntimeDispatchBackend::hasQmlServices));
}
//=============================================================================
bool
isGuiThread()
{
    return callBool(backendCallback(&RuntimeDispatchBackend::isGuiThread));
}
//=============================================================================
bool
isEvaluatorThread()
{
    return callBool(backendCallback(&RuntimeDispatchBackend::isEvaluatorThread));
}
//=============================================================================
bool
canRunIdleInterpreterTaskOnCallingThread()
{
    return !hasGuiServices() || isGuiThread();
}
//=============================================================================
namespace {
    std::mutex wakeupHookMutex;
    InterpreterWakeupHook wakeupHook;
    // Fast path for producers: skip the lock while no front end listens.
    std::atomic<bool> wakeupHookInstalled { false };
} // namespace
//=============================================================================
void
setInterpreterWakeupHook(InterpreterWakeupHook hook)
{
    std::lock_guard<std::mutex> lock(wakeupHookMutex);
    wakeupHook = std::move(hook);
    wakeupHookInstalled.store(static_cast<bool>(wakeupHook), std::memory_order_release);
}
//=============================================================================
void
notifyInterpreterWakeup()
{
    if (!wakeupHookInstalled.load(std::memory_order_acquire)) {
        return;
    }
    InterpreterWakeupHook hook;
    {
        std::lock_guard<std::mutex> lock(wakeupHookMutex);
        hook = wakeupHook;
    }
    if (hook) {
        hook();
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
