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
#if _MSC_VER
#pragma warning(disable : 4251)
#endif
//=============================================================================
#include <algorithm>
#include <atomic>
#include <condition_variable>
#include <array>
#include <chrono>
#include <deque>
#include <functional>
#include <map>
#include <memory>
#include <unordered_map>
#include <mutex>
#include <set>
#include <string>
#include <thread>
#include <vector>
#include <nlohmann/json.hpp>
#include "nlsGui_exports.h"
#include "WebUiHelpers.hpp"
#include "WebDesktopBridge.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class GuiRpc;
class GuiTerminal;
class NotebookKernelNFlow;
class HeadlessFigureBrowser;
//=============================================================================
// Owns the WebUI window: serves the bundled frontend (frontend/dist), binds the
// single `rpc` function, and pushes events to the browser. Single-window model.
//=============================================================================
class NLSGUI_IMPEXP GuiServer
{
public:
    // Installs the /uihtml/ file handler the first time a uihtml page needs to
    // be served. Kept lazy on purpose: installing a WebUI file handler turns
    // off cookie based client identification for the window, and a desktop that
    // never shows a uihtml should not pay that.
    void
    ensureUiHtmlFileHandler();

    GuiServer();
    ~GuiServer();

    bool
    start(const std::wstring& rootFolder, const WebUiLaunchOptions& options);

    void
    wait();

    // Called from the process main thread. It performs the deferred launch and
    // pumps native WebView events while the interpreter runs in its worker.
    bool
    processMainThreadEvents();
    bool
    waitUntilLaunched();
    void
    shutdown();
    static GuiServer*
    activeServer();
    std::string
    launchError() const;
    // Figures-only desktop: no browser console window; each figure opens its own
    // native WebView window (nelson-adv-cli web figures).
    bool
    figuresOnly() const
    {
        return m_launchOptions.figuresOnly;
    }
    // Notebook host mode: the Notebook editor alone, closing it never quits Nelson.
    bool
    notebookHost() const
    {
        return m_launchOptions.notebookHost;
    }
    // Headless figure RPC: no window; figure dispatch and pushes are carried by an
    // external transport (the notebook kernel's stdio channel).
    bool
    headlessRpc() const
    {
        return m_launchOptions.headlessRpc;
    }
    // In headless RPC mode, every push is handed to this sink as (channel,
    // payloadJson) instead of being sent to a WebUI page. Set before start().
    void
    setPushSink(
        std::function<void(const std::string& channel, const std::string& payloadJson)> sink)
    {
        m_pushSink = std::move(sink);
    }
    // Open a Notebook document in the frontend; an empty path is a new one. False without a window.
    bool
    openNotebookDocument(const std::wstring& path);

    // Push an event to the frontend: window.__nelsonPush(channel, payloadJson).
    // pushJson targets the main desktop window; pushJsonToWindow targets a
    // specific WebUI window (a separate figure window); frame pushes follow the
    // window hosting the figure.
    void
    pushJson(const std::string& channel, const nlohmann::json& payload);
    // True when the pages are shown in webview windows, so a file chooser is the
    // system one: `owner` is then the native window of `window` (0: the desktop one).
    bool
    nativeDialogOwner(size_t window, void*& owner) const;
    void
    pushJsonToWindow(size_t window, const std::string& channel, const nlohmann::json& payload);
    void
    pushFigureFrameJson(long long handle, const char* displayListJson, int len);
    // Sends a binary figure frame to the window hosting the figure.
    void
    pushFigureFrameBinary(long long handle, const char* frame, int len);
    // Sends a binary frame to the client whose RPC is being served; returns its id, 0 on failure.
    uint32_t
    sendBinaryRpcFrame(long long handle, const std::string& frame);
    // Has the export page draw a binary figure frame; `image` receives a PNG in base64.
    // Called on the interpreter thread; false when no page answered in time.
    bool
    captureFigure(const WebFigureCaptureRequest& request, std::string& image);
    // Flow control of pushed frames: at most FRAME_WINDOW frames wait for the page's ack.
    bool
    figureFrameReady(long long handle);
    void
    noteFigureFrameAck(long long handle, uint32_t sequence);
    void
    resetFigureFrameCredit(long long handle);

    void
    setDispatcher(GuiRpc* dispatcher);
    GuiRpc*
    dispatcher() const;
    // The terminal is registered so the server can inject `exit` when the web
    // window is closed.
    void
    setTerminal(GuiTerminal* terminal);

    // Internal: called by the bound C callback with the request envelope and the
    // WebUI window that issued it (so a standalone figure window can learn which
    // figure it hosts, and dock/undock requests can be routed).
    std::string
    handleRpc(const std::string& envelope, size_t window);

    // Each opens its own WebUI/WebView window on the same served frontend and RPC channel;
    // the standalone page learns its figure through `client.role`. Both are safe
    // to call from any thread: the WebUI work is marshalled to the main thread.
    // width/height (pixels) size the new window; <= 0 uses a default.
    void
    openFigureWindow(long long handle, int x = 0, int y = 0, int width = 0, int height = 0);
    void
    closeFigureWindow(long long handle);
    // Close a figure's window because the figure itself is being destroyed by
    // the engine: no re-dock notification (the figure is gone).
    void
    discardFigureWindow(long long handle);
    // Hide/show a figure's separate native window to match its Visible property.
    // Called on the interpreter thread: a figure without window yet gets one at its
    // current Position.
    void
    setFigureWindowVisible(long long handle, bool visible);
    // Full screen or normal for a figure's separate native window, from its WindowState.
    void
    setFigureWindowFullScreen(long long handle, bool fullScreen);
    // Resize a figure's separate native window so its client (drawable) area is
    // clientWidth x clientHeight physical pixels. Only the frontend knows the device
    // pixel ratio and its toolbar/menu chrome, so it computes the target size.
    // shiftX and shiftY, in logical pixels (y downward), move the window with it: the
    // page gives how far a bar that appeared or went displaced its drawing area.
    void
    setFigureWindowClientSize(long long handle, int clientWidth, int clientHeight,
        double shiftX = 0.0, double shiftY = 0.0);
    bool
    isFigureWindowOpen(long long handle) const;
    // Cache the figure's on-screen drawing area as the frontend just measured it
    // ([left bottom width height], logical pixels, bottom-up from the primary
    // screen). The engine figure host is headless in web mode, so this is how
    // nelson.graphics.internal.figureNativeGeometry reads the real native window.
    void
    setFigureNativeGeometry(long long handle, double x, double y, double width, double height);
    // Report the last cached drawing-area geometry for a figure. Returns false
    // (outputs untouched) when nothing was measured yet.
    bool
    nativeFigureGeometry(
        long long handle, double* x, double* y, double* width, double* height) const;
    // Slide a figure window so its measured drawing area reaches the figure
    // Position recorded at open. Called with the frontend's latest measurement
    // (x left, y bottom; logical pixels); moves by the difference until within a
    // couple pixels, then forgets the request. A delta move needs no screen
    // height, chrome or toolbar height, so one path serves every platform.
    // A window opened hidden is shown once this has placed it. Returns true when
    // the measurement is the opening spot of a window not shown yet: it must
    // not be written back as the figure Position.
    // When the measurement is within that tolerance, settledX/settledBottom
    // receive the requested Position, for the caller to keep it unchanged.
    bool
    nudgeFigureWindowToRequested(long long handle, double measuredX, double measuredBottom,
        int* settledX = nullptr, int* settledBottom = nullptr);
    // A programmatic Position change (f.Position = ...): record the new target and
    // slide the window now from its last measured place, so it follows at runtime.
    // width and height are the size the next frames of the figure carry.
    void
    requestFigureWindowPosition(long long handle, int x, int y, int width = 0, int height = 0);
    // The size a script gave the figure when its page has not shown a frame of that
    // size yet. Returns false (outputs untouched) when the page is up to date.
    bool
    figureScriptedSize(long long handle, int* width, int* height) const;
    // The page shows the figure at the size the script gave it, or at its present size.
    void
    forgetFigureScriptedSize(long long handle, int width, int height);
    // The figure a WebUI window hosts, or -1 for the main desktop window.
    long long
    figureForWindow(size_t window) const;
    // True for a figure the engine keeps hidden (Visible off): its window is off screen.
    bool
    figureEngineHidden(long long handle) const;
    // True for a hidden figure whose window is not open yet (figures-only host).
    bool
    figureWindowDeferred(long long handle) const;
    void
    closeAllFigureWindows();
    // Post a task to run on the process main thread (drained by
    // processMainThreadEvents). WebUI window creation must not run from a WebUI
    // event callback, so it is deferred here.
    void
    postMainThreadTask(std::function<void()> task);
    // Same, for the tasks that create or destroy a window. They run in posting
    // order, a few per pump, after the quick tasks.
    void
    postWindowLifetimeTask(std::function<void()> task);

    // The frontend sends a heartbeat every second. A watchdog quits nelson-webview
    // when no heartbeat has arrived for a few seconds (the browser window was
    // closed); a page reload resumes heartbeats in time, so it survives reloads.
    void
    heartbeat();

    // RPC gate. The `rpc` binding is live as soon as the server starts, the engine
    // is not: a browser tab left open from a previous run would drive interpreter
    // and graphics work during initialisation and crash. Requests are refused until
    // the engine reaches its first prompt.
    void
    setEngineReady();
    bool
    engineReady() const
    {
        return m_engineReady.load();
    }

    // Notebook inline-figure capture window. While active, the engine's
    // figure lifecycle/frame hooks do not push to the desktop, so a cell's
    // figures are rendered inline only and never flash as a panel or window.
    // Nestable and thread-safe; always pair begin/end (RAII in notebookRun).
    void
    beginInlineFigureCapture()
    {
        m_inlineFigureCaptureDepth.fetch_add(1);
    }
    void
    endInlineFigureCapture()
    {
        if (m_inlineFigureCaptureDepth.fetch_sub(1) == 1) {
            std::lock_guard<std::mutex> lock(m_inlineBaselineMutex);
            m_inlineFigureBaseline.clear();
        }
    }
    bool
    inlineFigureCaptureActive() const
    {
        return m_inlineFigureCaptureDepth.load() > 0;
    }
    // The figures that already existed when the current capture began. Figures
    // created during the capture are inline-only, so figure.list hides them (a
    // figure.list reconcile must not surface a cell's figure as a panel).
    void
    setInlineFigureBaseline(std::vector<long long> handles)
    {
        std::lock_guard<std::mutex> lock(m_inlineBaselineMutex);
        m_inlineFigureBaseline = std::move(handles);
    }
    // Figures a Notebook cell keeps alive to render interactively inline. They
    // are owned by the notebook, not the desktop: figure.list hides them and the
    // lifecycle/frame hooks never push them, for their whole life (not only during
    // the capture window), so they never appear as a desktop panel or window.
    void
    registerNotebookFigure(long long handle)
    {
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        m_notebookFigures.insert(handle);
    }
    void
    unregisterNotebookFigure(long long handle)
    {
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        m_notebookFigures.erase(handle);
    }
    // Transfer ownership of all figures kept alive by a previous Notebook
    // frontend session. The browser can reload while the Wasm worker survives,
    // so the new frontend has no handles with which to close those figures.
    std::vector<long long>
    takeNotebookFigures()
    {
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        std::vector<long long> handles(m_notebookFigures.begin(), m_notebookFigures.end());
        m_notebookFigures.clear();
        return handles;
    }
    bool
    isNotebookFigure(long long handle) const
    {
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        return m_notebookFigures.count(handle) != 0;
    }
    // The engine destroyed a figure: a new figure may take its number, so it leaves
    // the capture baseline and the Notebook figures. True when a Notebook owned it.
    bool
    forgetDestroyedFigure(long long handle)
    {
        {
            std::lock_guard<std::mutex> lock(m_inlineBaselineMutex);
            m_inlineFigureBaseline.erase(
                std::remove(m_inlineFigureBaseline.begin(), m_inlineFigureBaseline.end(), handle),
                m_inlineFigureBaseline.end());
        }
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        return m_notebookFigures.erase(handle) != 0;
    }
    // A Notebook RPC closes one of its own figures: the page asked for it, so the
    // closure is not pushed back. Interpreter thread only, around the close call.
    void
    beginNotebookFigureClose()
    {
        m_notebookFigureCloseDepth.fetch_add(1);
    }
    void
    endNotebookFigureClose()
    {
        m_notebookFigureCloseDepth.fetch_sub(1);
    }
    bool
    notebookFigureCloseActive() const
    {
        return m_notebookFigureCloseDepth.load() > 0;
    }
    // The engine destroyed a Notebook figure: tells its page, unless the Notebook
    // closed it itself (see the definition for the channel used).
    void
    notebookFigureDestroyed(long long handle);
    // Notebook figures destroyed by a cell during the capture, for the notebook.run reply.
    std::vector<long long>
    takeNotebookFiguresDestroyedInRun()
    {
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        std::vector<long long> handles;
        handles.swap(m_notebookFiguresDestroyedInRun);
        return handles;
    }
    std::vector<long long>
    notebookFigureHandles() const
    {
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        return std::vector<long long>(m_notebookFigures.begin(), m_notebookFigures.end());
    }
    bool
    isInlineBaselineFigure(long long handle) const
    {
        std::lock_guard<std::mutex> lock(m_inlineBaselineMutex);
        return std::find(m_inlineFigureBaseline.begin(), m_inlineFigureBaseline.end(), handle)
            != m_inlineFigureBaseline.end();
    }

private:
    // Server mode only: serves the NFlow editor under /nflow/ and routes its calls.
    void
    setupServerNFlow();
    nlohmann::json
    dispatchNFlow(NotebookKernelNFlow& nflow, const nlohmann::json& request);
    std::shared_ptr<NotebookKernelNFlow> m_nflow;
    static bool
    webViewCloseHandler(size_t window);
    // WebView close handler for a separate figure window: unregisters the window
    // and notifies the desktop so the figure can return to a docked panel.
    static bool
    figureWindowCloseHandler(size_t window);
    // Close handler of the notebook host window: retires the window id and stops the pushes.
    static bool
    notebookWindowCloseHandler(size_t window);
    // Shows the notebook host window, creating a fresh WebUI window after a close.
    bool
    showNotebookWindow();
    void
    drainMainThreadTasks();
    void
    openFigureWindowOnMainThread(long long handle, int x, int y, int width, int height);
    // The export page lives in a window of its own, never shown, opened at the first capture.
    void
    openExportWindowOnMainThread(bool headless);
    void
    destroyExportWindowOnMainThread(size_t window);
    static bool
    exportWindowCloseHandler(size_t window);
    // Answers the requests of the export page; false for any other request.
    bool
    handleExportRpc(const std::string& method, const nlohmann::json& request, size_t window,
        nlohmann::json& reply);
    // Waits on the capture condition, keeping the windows served on a host without event loop.
    bool
    waitForExportPage(std::unique_lock<std::mutex>& lock, std::chrono::milliseconds timeout,
        const std::function<bool()>& done);
    // Show a figure window opened hidden, now that it is sized and placed.
    // No-op when already shown; a figure with Visible off stays hidden.
    void
    revealFigureWindow(long long handle);
    // Show the desktop window, opened hidden while its page paints.
    void
    revealMainWindow();
    // Tear down a window already taken off screen by discardFigureWindow.
    void
    destroyRetiredWindow(size_t win);
    // Tear down the kept window of the last closed figure once its grace ends.
    void
    releaseWarmWindowIfDue();
    // Safety net: show the figure windows still hidden after a timeout.
    void
    revealFigureWindowsDue();
    void
    requestExit();
    void
    startWatchdog();
    void
    stopWatchdog();
    void
    clearBridgeHooks();
    // Installs the figure frame/lifecycle/title hooks for headless RPC: they route
    // to the push sink and never open a window.
    void
    installFigureRpcHooks();
    void
    startPushWorker();
    void
    stopPushWorker();
    // window == 0 targets the main desktop window (resolved at send time).
    void
    enqueueScript(std::string&& js, size_t window = 0);
    size_t
    windowForFigure(long long handle) const;
    // Open the WebSocket port (deferred until the engine is ready). Idempotent.
    bool
    startListening();
    size_t m_window { 0 };
    bool m_minimized { false };
    GuiRpc* m_dispatcher { nullptr };
    GuiTerminal* m_terminal { nullptr };
    std::atomic<long long> m_lastBeatMs { -1 };
    std::atomic<bool> m_exitRequested { false };
    std::atomic<bool> m_engineReady { false };
    // The WebSocket port is opened only once the engine is ready (see
    // startListening), so a client cannot connect and race the startup.
    std::atomic<bool> m_listening { false };
    std::atomic<bool> m_launchAttempted { false };
    std::atomic<bool> m_shuttingDown { false };
    // While > 0, figures created by the engine are not surfaced to the desktop (no
    // figure.created/frame pushes, figure.list hides them): a Notebook cell
    // captures its figures inline. Closures are always let through. See notebookRun.
    std::atomic<int> m_inlineFigureCaptureDepth { 0 };
    // Handles that existed when the capture began and still exist: the only ones
    // figure.list may report while capturing.
    mutable std::mutex m_inlineBaselineMutex;
    std::vector<long long> m_inlineFigureBaseline;
    // Figures owned by a Notebook cell (kept alive, rendered inline). Hidden
    // from the desktop for their whole life, until closed or destroyed.
    mutable std::mutex m_notebookFiguresMutex;
    std::set<long long> m_notebookFigures;
    // Notebook figures a cell destroyed during the capture (guarded by m_notebookFiguresMutex).
    std::vector<long long> m_notebookFiguresDestroyedInRun;
    // While > 0, a Notebook RPC is closing its own figures (see interactiveCloseFigure).
    std::atomic<int> m_notebookFigureCloseDepth { 0 };
    // Headless RPC push sink; null in every other mode. Receives (channel,
    // payloadJson) for figure.frame and the figure lifecycle channels.
    std::function<void(const std::string&, const std::string&)> m_pushSink;
    WebUiLaunchOptions m_launchOptions;
    bool m_headlessOnly { false };
    WebUiLaunchResult m_launchResult;
    std::string m_launchError;
    mutable std::mutex m_launchMutex;
    std::condition_variable m_launchCv;
    bool m_launchCompleted { false };
    bool m_clientReady { false };
    // Notebook host state: pending documents, retired window id and whether a window is shown.
    std::vector<std::string> m_pendingNotebookOpens;
    size_t m_retiredWindow { 0 };
    std::atomic<bool> m_notebookWindowOpen { false };
    // Push tasks carry their target WebUI window (0 = main desktop window), so
    // figure.frame reaches the separate native window hosting that figure.
    struct PushTask
    {
        size_t window;
        std::string js;
        // A raw task holds binary frame bytes in js and goes out on the raw channel.
        bool raw { false };
    };
    void
    enqueueRawFrame(std::string&& bytes, size_t window);
    std::mutex m_pushMutex;
    std::condition_variable m_pushCv;
    std::atomic<uint32_t> m_binaryRpcFrameId { 0 };
    // Frames pushed and acknowledged per figure; saturated once the page stops keeping up.
    struct FrameCredit
    {
        uint32_t sent { 0 };
        uint32_t acked { 0 };
        bool saturated { false };
        bool skipped { false };
        std::chrono::steady_clock::time_point saturatedSince {};
    };
    std::mutex m_frameCreditMutex;
    std::unordered_map<long long, FrameCredit> m_frameCredits;
    std::deque<PushTask> m_pushQueue;
    std::thread m_pushThread;
    bool m_stopPushWorker { false };
    std::mutex m_watchdogMutex;
    std::condition_variable m_watchdogCv;
    std::thread m_watchdogThread;
    // The served frontend root (absolute, UTF-8), reused by figure windows.
    std::string m_rootUtf8;
    mutable std::mutex m_figureWindowsMutex;
    std::map<long long, size_t> m_figureWindows;
    std::map<size_t, long long> m_windowFigure;
    // Last title pushed for each figure, so a native window is titled before its page loads.
    std::map<long long, std::string> m_figureTitles;
    // Last drawing-area geometry each figure's frontend measured on screen
    // ([left bottom width height], logical pixels, bottom-up from the primary
    // screen), read back by nelson.graphics.internal.figureNativeGeometry (guarded by
    // m_figureWindowsMutex).
    std::map<long long, std::array<double, 4>> m_figureNativeGeometry;
    // Figure Position (x, y bottom-up logical) recorded at window open, consumed
    // by nudgeFigureWindowToRequested once the frontend reports where it landed
    // (guarded by m_figureWindowsMutex).
    std::map<long long, std::pair<int, int>> m_figureRequestedPosition;
    // Size (width, height) a script gave a figure, kept until its page reports from a
    // frame of that size: a report measured on an older frame must not undo the script
    // (guarded by m_figureWindowsMutex).
    std::map<long long, std::pair<int, int>> m_figureScriptedSize;
    // Figure windows opened hidden and not shown yet, with their opening time.
    // revealFigureWindow() shows them once the page has sized and placed them,
    // revealFigureWindowsDue() after a timeout (guarded by m_figureWindowsMutex).
    std::map<long long, std::chrono::steady_clock::time_point> m_figureHiddenAt;
    // Figures whose Visible is off: their window stays hidden when it is
    // revealed (guarded by m_figureWindowsMutex).
    std::set<long long> m_figureEngineHidden;
    // Figures-only host: figures created with Visible off and not shown since. They have
    // no window: pictures come from the export page and the engine lays them out from
    // their Position. The window opens when Visible turns on (guarded by
    // m_figureWindowsMutex).
    std::set<long long> m_figureWindowDeferred;
    // Figures whose WindowState is fullscreen: their window goes to full screen once it is
    // open (guarded by m_figureWindowsMutex).
    std::set<long long> m_figureFullScreen;
    // Figure whose window was opened last: the one that takes the focus when
    // revealed (guarded by m_figureWindowsMutex).
    long long m_newestFigureWindow = -1;
    // Windows of closed figures, off screen and waiting for their teardown:
    // their RPCs are refused (guarded by m_figureWindowsMutex).
    std::set<size_t> m_retiredWindows;
    // The desktop window is opened hidden and shown by revealMainWindow.
    std::atomic<bool> m_mainWindowHidden { false };
    std::chrono::steady_clock::time_point m_mainWindowHiddenAt;
    std::deque<size_t> m_windowTeardowns;
    // Retired window of the last closed figure, kept hidden for a while so the
    // next figure finds the WebView browser processes running (guarded by
    // m_figureWindowsMutex, still in m_retiredWindows).
    size_t m_warmWindow = 0;
    std::chrono::steady_clock::time_point m_warmWindowSince;
    std::mutex m_mainTaskMutex;
    std::deque<std::function<void()>> m_mainTasks;
    // Window creations and destructions (guarded by m_mainTaskMutex).
    std::deque<std::function<void()>> m_windowLifetimeTasks;
    // One picture asked from the export page.
    struct FigureCapture
    {
        bool done = false;
        bool ok = false;
        std::string image;
    };
    // Export window and captures in flight (guarded by m_captureMutex).
    std::mutex m_captureMutex;
    std::condition_variable m_captureCv;
    size_t m_exportWindow = 0;
    bool m_exportWindowHeadless = false;
    std::unique_ptr<HeadlessFigureBrowser> m_exportBrowser;
    // Thread that serves the windows of a host without event loop.
    std::thread::id m_pumpThread;
    bool m_exportWindowRequested = false;
    bool m_exportPageReady = false;
    bool m_exportPageFailed = false;
    bool m_exportFallbackHeadless = false;
    // The export page asked for its role: it loaded and reached the engine.
    bool m_exportRoleAsked = false;
    // Served from a browser, the desktop page draws the pictures itself.
    bool m_desktopExportReady = false;
    uint32_t m_captureId = 0;
    std::map<uint32_t, FigureCapture> m_captures;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
