//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nlsQtWarnings.h"
#include <chrono>
#include <QtWidgets/QApplication>
#include <QtCore/QException>
#include <QtCore/QThread>
#include <mutex>
#include <atomic>
#include "ProcessEvents.hpp"
#include "Types.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
#define WAIT_20_MS 20
//=============================================================================
class ProcessEventsManager
{
public:
    //=============================================================================
    static ProcessEventsManager&
    getInstance()
    {
        static ProcessEventsManager instance;
        return instance;
    }
    //=============================================================================
    void
    setWaitTime(int _waitTime)
    {
        waitTime.store(static_cast<uint64>(_waitTime));
    }
    //=============================================================================
    void
    restoreWaitTime()
    {
        waitTime.store(WAIT_20_MS);
    }
    //=============================================================================
    void
    processEvents(bool bWaitEvents)
    {
        // Off the GUI thread, skip a pump busy elsewhere: the GUI thread can be pumping
        // while it waits for a callback that runs pause() on the evaluator thread.
        std::unique_lock<std::recursive_mutex> lock(mutex, std::defer_lock);
        QCoreApplication* qtApp = QCoreApplication::instance();
        if (qtApp != nullptr && QThread::currentThread() != qtApp->thread()) {
            if (!lock.try_lock()) {
                return;
            }
        } else {
            lock.lock();
        }

        auto now = getEpoch();
        uint64 delay = bWaitEvents ? waitTime.load() : uint64(1);
        if ((now - timerLoopEvents) >= delay) {
            if (bWaitEvents) {
                QCoreApplication::processEvents(QEventLoop::WaitForMoreEvents);
            } else {
                QCoreApplication::processEvents(QEventLoop::AllEvents);
            }
            timerLoopEvents = now;
        }
    }
    //=============================================================================
private:
    ProcessEventsManager() : timerLoopEvents(getEpoch()), waitTime(WAIT_20_MS) { }
    //=============================================================================
    uint64
    getEpoch()
    {
        auto now = std::chrono::system_clock::now();
        auto duration = now.time_since_epoch();
        return std::chrono::duration_cast<std::chrono::milliseconds>(duration).count();
    }

    //=============================================================================
    std::atomic<uint64> timerLoopEvents;
    std::recursive_mutex mutex;
    std::atomic<uint64> waitTime;
    //=============================================================================
    ProcessEventsManager(const ProcessEventsManager&) = delete;
    ProcessEventsManager&
    operator=(const ProcessEventsManager&)
        = delete;
    //=============================================================================
};
//=============================================================================
void
ProcessEvents(bool bWaitEvents)
{
    ProcessEventsManager::getInstance().processEvents(bWaitEvents);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
// namespace Nelson
//=============================================================================
void
NelSonProcessEvents(bool bWaitEvents)
{
    Nelson::ProcessEvents(bWaitEvents);
}
//=============================================================================
