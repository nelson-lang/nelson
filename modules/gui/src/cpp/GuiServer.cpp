//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GuiServer.hpp"
#include "UiHtmlFileHandler.hpp"
#include "GuiJson.hpp"
#include "GuiRpc.hpp"
#include "GuiTerminal.hpp"
#include "MainThreadTaskQueue.hpp"
#include "WebUiHelpers.hpp"
#include "GuiPreferences.hpp"
#include "WebUiWindowGeometry.hpp"
#include "characters_encoding.hpp"
#include "NelsonConfiguration.hpp"
#include "WebDesktopBridge.hpp"
#include "DynamicLibrary.hpp"
#include "NativeFileDialog.hpp"
#include "NotebookKernelNFlow.hpp"
#include "DialogDirectories.hpp"
#include <filesystem>
#include <algorithm>
#include <cstdio>
#include <cstring>
#include <cmath>
#include <string>
#include <thread>
#include <chrono>
#include <cstdlib>
#ifndef _WIN32
#include <spawn.h>
#include <signal.h>
#include <sys/wait.h>
#include <unistd.h>
extern char** environ;
#endif
//=============================================================================
extern "C"
{
#include "webui.h"
}
//=============================================================================
// After "webui.h": this header needs its declarations, and pulling it in earlier
// would drag the Win32 headers ahead of <windows.h> below.
#include "WebUiConfigScope.hpp"
#ifdef _WIN32
#include <windows.h>
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
// The bound C callback reaches the server through this pointer.
static std::atomic<GuiServer*> s_activeServer { nullptr };
// The WebUI event of the RPC served on this thread, so a handler can answer with a binary frame.
static thread_local webui_event_t* t_rpcEvent = nullptr;
// Page function that receives binary frames; 11 characters keep the payload 4-byte aligned.
static const char* const BINARY_FRAME_FUNCTION = "__nelsonBin";
// Pushed frames a page may hold unacknowledged, and how long without an ack before the
// page is assumed to have lost them.
static constexpr uint32_t FRAME_WINDOW = 2;
static constexpr auto FRAME_CREDIT_RESET = std::chrono::seconds(2);
//=============================================================================
static std::string
binaryFrameEnvelope(
    uint32_t rpcFrameId, long long handle, uint32_t sequence, const char* frame, size_t length);
//=============================================================================
static void
rpcCallback(webui_event_t* e)
{
    try {
        GuiServer* server = s_activeServer.load();
        if (server == nullptr) {
            webui_return_string(e, "{\"error\":{\"message\":\"server not ready\"}}");
            return;
        }
        const char* arg = webui_get_string(e);
        const std::string envelope = (arg != nullptr) ? std::string(arg) : std::string("{}");
        t_rpcEvent = e;
        const std::string response = server->handleRpc(envelope, e->window);
        t_rpcEvent = nullptr;
        webui_return_string(e, response.c_str());
    } catch (...) {
        t_rpcEvent = nullptr;
        webui_return_string(e, "{\"error\":{\"message\":\"RPC dispatch failed\"}}");
    }
}
//=============================================================================
static bool
windowCloseCallback(size_t window)
{
    saveGuiWindowGeometry(window);
    return true;
}
//=============================================================================
static const char*
webFigureWindowStyleName(FigureWindowStyle style)
{
    switch (style) {
    case FigureWindowStyle::Docked:
        return "docked";
    case FigureWindowStyle::Modal:
        return "modal";
    case FigureWindowStyle::AlwaysOnTop:
        return "alwaysontop";
    case FigureWindowStyle::Normal:
    default:
        return "normal";
    }
}
//=============================================================================
// How long a figure window opened hidden waits for its page to size and place
// it before it is shown anyway.
static constexpr std::chrono::milliseconds FIGURE_REVEAL_TIMEOUT(3000);
// The desktop window opens hidden and is shown after this delay, the usual time
// its page needs to paint its splash screen, so no empty frame is seen first.
static constexpr std::chrono::milliseconds MAIN_REVEAL_DELAY(400);
// Time one pump spends creating or destroying windows before it goes back to
// the windows already open.
static constexpr std::chrono::milliseconds WINDOW_LIFETIME_TASK_BUDGET(10);
// How long the window of the last closed figure stays alive, hidden, to keep
// the WebView browser processes for the next figure (figures-only desktop).
static constexpr std::chrono::milliseconds WARM_WINDOW_GRACE(10000);
//=============================================================================
// Read once when the server starts. An already-running desktop can later lose its
// session; the capture request carries that change without touching the normal path.
static bool
headlessFigureSessionAtStartup()
{
#ifdef _WIN32
    wchar_t forced[8] = {};
    if (GetEnvironmentVariableW(L"NELSON_FIGURE_HEADLESS", forced, 8) == 1 && forced[0] == L'1') {
        return true;
    }
    using QuerySessionInformation = BOOL(WINAPI*)(HANDLE, DWORD, int, LPWSTR*, DWORD*);
    using FreeMemory = void(WINAPI*)(PVOID);
    HMODULE library = LoadLibraryW(L"wtsapi32.dll");
    bool headless = false;
    if (library != nullptr) {
        auto query = reinterpret_cast<QuerySessionInformation>(
            GetProcAddress(library, "WTSQuerySessionInformationW"));
        auto release = reinterpret_cast<FreeMemory>(GetProcAddress(library, "WTSFreeMemory"));
        if (query != nullptr && release != nullptr) {
            LPWSTR data = nullptr;
            DWORD bytes = 0;
            if (query(nullptr, static_cast<DWORD>(-1), 8, &data, &bytes) && data != nullptr) {
                // WTSConnectState: WTSActive is 0; every other known state lacks an
                // active user desktop for the process.
                headless = bytes >= sizeof(int) && *reinterpret_cast<const int*>(data) != 0;
                release(data);
            }
        }
        FreeLibrary(library);
    }
    if (!headless) {
        // A service may report WTSActive while attached to a noninteractive
        // window station, where a native WebView cannot display its page.
        const HWINSTA station = GetProcessWindowStation();
        USEROBJECTFLAGS flags {};
        DWORD bytes = 0;
        if (station != nullptr
            && GetUserObjectInformationW(station, UOI_FLAGS, &flags, sizeof(flags), &bytes)
            && bytes >= sizeof(flags)) {
            headless = (flags.dwFlags & WSF_VISIBLE) == 0;
        }
    }
    return headless;
#else
#ifdef __linux__
    const char* forced = std::getenv("NELSON_FIGURE_HEADLESS");
    if (forced != nullptr && std::strcmp(forced, "1") == 0) {
        return true;
    }
    const char* display = std::getenv("DISPLAY");
    const char* wayland = std::getenv("WAYLAND_DISPLAY");
    return (display == nullptr || display[0] == '\0') && (wayland == nullptr || wayland[0] == '\0');
#else
    const char* forced = std::getenv("NELSON_FIGURE_HEADLESS");
    return forced != nullptr && std::strcmp(forced, "1") == 0;
#endif
#endif
}
//=============================================================================
class HeadlessFigureBrowser
{
public:
    ~HeadlessFigureBrowser() { stop(); }

    bool
    start(const std::string& url)
    {
#ifdef _WIN32
        stop();
        std::vector<std::wstring> candidates;
        wchar_t chosen[32768] = {};
        const DWORD chosenLength
            = GetEnvironmentVariableW(L"NELSON_FIGURE_HEADLESS_BROWSER", chosen, 32768);
        if (chosenLength > 0 && chosenLength < 32768) {
            candidates.emplace_back(chosen);
        } else {
            candidates = { L"C:\\Program Files\\Google\\Chrome\\Application\\chrome.exe",
                L"C:\\Program Files (x86)\\Google\\Chrome\\Application\\chrome.exe",
                L"C:\\Program Files (x86)\\Microsoft\\Edge\\Application\\msedge.exe",
                L"C:\\Program Files\\Microsoft\\Edge\\Application\\msedge.exe" };
        }
        std::wstring browser;
        for (const auto& candidate : candidates) {
            std::error_code ec;
            if (std::filesystem::is_regular_file(candidate, ec)) {
                browser = candidate;
                break;
            }
        }
        if (browser.empty()) {
            std::fprintf(stderr, "Nelson figure export: no headless Chromium browser found.\n");
            return false;
        }
        const auto stamp = std::chrono::steady_clock::now().time_since_epoch().count();
        m_profile = std::filesystem::temp_directory_path()
            / ("nelson_figure_headless_" + std::to_string(GetCurrentProcessId()) + "_"
                + std::to_string(stamp));
        std::error_code ec;
        std::filesystem::create_directories(m_profile, ec);
        if (ec) {
            return false;
        }
        const std::wstring command = L"\"" + browser
            + L"\" --headless=new --no-first-run --no-default-browser-check"
              L" --disable-extensions --disable-background-networking --disable-sync"
              L" --use-gl=angle --use-angle=swiftshader --enable-unsafe-swiftshader"
              L" --user-data-dir=\""
            + m_profile.wstring() + L"\" \"" + utf8_to_wstring(url) + L"\"";
        std::vector<wchar_t> mutableCommand(command.begin(), command.end());
        mutableCommand.push_back(L'\0');
        m_job = CreateJobObjectW(nullptr, nullptr);
        if (m_job != nullptr) {
            JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits {};
            limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
            if (!SetInformationJobObject(
                    m_job, JobObjectExtendedLimitInformation, &limits, sizeof(limits))) {
                CloseHandle(m_job);
                m_job = nullptr;
            }
        }
        STARTUPINFOW startup {};
        startup.cb = sizeof(startup);
        PROCESS_INFORMATION process {};
        if (!CreateProcessW(browser.c_str(), mutableCommand.data(), nullptr, nullptr, FALSE,
                CREATE_NO_WINDOW | CREATE_SUSPENDED, nullptr, nullptr, &startup, &process)) {
            std::fprintf(stderr, "Nelson figure export: cannot start headless Chromium.\n");
            stop();
            return false;
        }
        if (m_job != nullptr && !AssignProcessToJobObject(m_job, process.hProcess)) {
            CloseHandle(m_job);
            m_job = nullptr;
        }
        if (ResumeThread(process.hThread) == static_cast<DWORD>(-1)) {
            TerminateProcess(process.hProcess, 0);
            CloseHandle(process.hThread);
            CloseHandle(process.hProcess);
            stop();
            return false;
        }
        CloseHandle(process.hThread);
        m_process = process.hProcess;
        return true;
#else
        stop();
        std::vector<std::string> candidates;
        if (const char* chosen = std::getenv("NELSON_FIGURE_HEADLESS_BROWSER")) {
            candidates.emplace_back(chosen);
        } else {
#ifdef __APPLE__
            candidates = { "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
                "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge" };
#else
            candidates
                = { "google-chrome", "chromium", "chromium-browser", "google-chrome-stable" };
#endif
        }
        const auto stamp = std::chrono::steady_clock::now().time_since_epoch().count();
        m_profile = std::filesystem::temp_directory_path()
            / ("nelson_figure_headless_" + std::to_string(getpid()) + "_" + std::to_string(stamp));
        std::error_code ec;
        std::filesystem::create_directories(m_profile, ec);
        if (ec) {
            return false;
        }
        for (const auto& browser : candidates) {
            std::vector<std::string> args
                = { browser, "--headless=new", "--no-first-run", "--no-default-browser-check",
                      "--disable-extensions", "--disable-background-networking", "--disable-sync",
                      "--use-gl=angle", "--use-angle=swiftshader", "--enable-unsafe-swiftshader",
                      "--user-data-dir=" + m_profile.string(), url };
            std::vector<char*> argv;
            for (auto& arg : args) {
                argv.push_back(arg.data());
            }
            argv.push_back(nullptr);
            pid_t process = -1;
            if (posix_spawnp(&process, browser.c_str(), nullptr, nullptr, argv.data(), environ)
                == 0) {
                m_process = process;
                return true;
            }
        }
        std::fprintf(stderr, "Nelson figure export: no headless Chromium browser found.\n");
        stop();
        return false;
#endif
    }

    void
    stop()
    {
#ifdef _WIN32
        if (m_job != nullptr) {
            CloseHandle(m_job);
            m_job = nullptr;
        }
        if (m_process != nullptr) {
            if (WaitForSingleObject(m_process, 0) == WAIT_TIMEOUT) {
                TerminateProcess(m_process, 0);
                WaitForSingleObject(m_process, 2000);
            }
            CloseHandle(m_process);
            m_process = nullptr;
        }
#else
        if (m_process > 0) {
            int status = 0;
            if (waitpid(m_process, &status, WNOHANG) == 0) {
                kill(m_process, SIGTERM);
                for (int attempt = 0; attempt < 40; ++attempt) {
                    if (waitpid(m_process, &status, WNOHANG) != 0) {
                        break;
                    }
                    std::this_thread::sleep_for(std::chrono::milliseconds(50));
                }
                if (waitpid(m_process, &status, WNOHANG) == 0) {
                    kill(m_process, SIGKILL);
                    waitpid(m_process, &status, 0);
                }
            }
            m_process = -1;
        }
#endif
        if (!m_profile.empty()) {
            std::error_code ec;
            // Chromium can still be releasing profile files after its main process exits.
            // This wait is confined to the headless renderer's shutdown path.
            for (int attempt = 0; attempt < 20; ++attempt) {
                std::filesystem::remove_all(m_profile, ec);
                if (!ec) {
                    break;
                }
                std::this_thread::sleep_for(std::chrono::milliseconds(100));
            }
            if (ec) {
                std::fprintf(stderr,
                    "Nelson figure export: cannot remove headless browser profile: %s\n",
                    ec.message().c_str());
            }
            m_profile.clear();
        }
    }

private:
#ifdef _WIN32
    HANDLE m_process { nullptr };
    HANDLE m_job { nullptr };
#else
    pid_t m_process { -1 };
#endif
    std::filesystem::path m_profile;
};
//=============================================================================
// webui_set_size sizes the whole window, but a figure Position is its client
// area. Grow the window by its chrome so the client area matches, consistent
// with the move/resize write-back. Windows only.
// The shift, in logical pixels, moves the window with the same call: a bar that
// appears or goes above the drawing area then leaves that area in place.
static void
matchFigureWindowClientSize(
    size_t win, int width, int height, double shiftX = 0.0, double shiftY = 0.0)
{
#ifdef _WIN32
    if (width <= 0 || height <= 0) {
        return;
    }
    HWND hwnd = static_cast<HWND>(webui_get_hwnd(win));
    if (hwnd == nullptr) {
        return;
    }
    RECT wr;
    RECT cr;
    if (!GetWindowRect(hwnd, &wr) || !GetClientRect(hwnd, &cr)) {
        return;
    }
    const int chromeW = (wr.right - wr.left) - (cr.right - cr.left);
    const int chromeH = (wr.bottom - wr.top) - (cr.bottom - cr.top);
    if (chromeW <= 0 && chromeH <= 0) {
        return;
    }
    const UINT dpi = GetDpiForWindow(hwnd);
    const double scale = (dpi > 0 ? static_cast<double>(dpi) : 96.0) / 96.0;
    const int dx = static_cast<int>(std::lround(shiftX * scale));
    const int dy = static_cast<int>(std::lround(shiftY * scale));
    // a maximized window keeps its place
    const bool moves = (dx != 0 || dy != 0) && !IsZoomed(hwnd);
    SetWindowPos(hwnd, nullptr, wr.left + dx, wr.top + dy, width + chromeW, height + chromeH,
        (moves ? 0 : SWP_NOMOVE) | SWP_NOZORDER | SWP_NOACTIVATE);
#else
    (void)win;
    (void)width;
    (void)height;
    (void)shiftX;
    (void)shiftY;
#endif
}
//=============================================================================
GuiServer::GuiServer() { s_activeServer.store(this); }
//=============================================================================
GuiServer::~GuiServer() { shutdown(); }
//=============================================================================
void
GuiServer::clearBridgeHooks()
{
    if (m_launchOptions.figuresOnly) {
        MainThreadTaskQueue::getInstance()->setWakeupHook(nullptr);
    }
    WebDesktopBridge::getInstance()->setWebEventPumpHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureFrameHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureFrameBinary(false);
    WebDesktopBridge::getInstance()->setWebFigureFrameReadyHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureCaptureHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureFrameAttachmentHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureLifecycleHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureNativeGeometryHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureWindowStyleHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureVisibleHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureFullScreenHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigureTitleHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebFigurePositionHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebClipboardImageHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebPackageUpdatesHook(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebEditorOpener(nullptr, nullptr);
    WebDesktopBridge::getInstance()->setWebNotebookOpener(nullptr, nullptr);
}
//=============================================================================
bool
GuiServer::start(const std::wstring& rootFolder, const WebUiLaunchOptions& options)
{
    WebDesktopBridge::getInstance()->setWebViewUnavailableAtLaunch(false);
    if (!validateWebUiLaunchOptions(options, m_launchOptions, m_launchError)) {
        return false;
    }
    m_headlessOnly = headlessFigureSessionAtStartup();
    m_exportFallbackHeadless = false;
    if (m_headlessOnly && !m_launchOptions.figuresOnly && !m_launchOptions.notebookHost
        && !m_launchOptions.headlessRpc) {
        // A GUI process started without an interactive desktop still needs an
        // evaluator and a figure server, but cannot create its desktop WebView.
        m_launchOptions.serverMode = true;
    }
    // Headless figure RPC (notebook kernel): no WebUI window and no page. The
    // figure bridge hooks route to the push sink; dispatch is driven by the caller.
    if (m_launchOptions.headlessRpc) {
        installFigureRpcHooks();
        m_listening.store(true);
        return true;
    }
    m_window = webui_new_window();
    if (m_window == 0) {
        return false;
    }
    // Window icon before show: Linux/GTK applies it as the native window icon;
    // elsewhere it is the served favicon (the Windows title-bar icon comes from
    // fibonacci.ico, see prepareNelsonApplicationWindowIcon).
    const std::string applicationIcon = findNelsonApplicationIconPath(
        NelsonConfiguration::getInstance()->getNelsonRootDirectory());
    if (!applicationIcon.empty()) {
        webui_set_icon_file(m_window, applicationIcon.c_str());
    }
    webui_set_close_handler_wv(m_window, windowCloseCallback);
    // The frontend dist lives in the module tree in both the dev build and the
    // installed layout, so resolve it against the Nelson modules directory (known
    // before the evaluator exists). A cwd-relative path is the fallback for unusual
    // layouts. rootFolder is a modules-relative subpath ("gui/dist").
    std::error_code ec;
    std::filesystem::path root;
    const std::wstring modulesDir = NelsonConfiguration::getInstance()->getNelsonModulesDirectory();
    if (!modulesDir.empty()) {
        std::filesystem::path fromModules
            = std::filesystem::path(modulesDir) / std::filesystem::path(rootFolder);
        if (std::filesystem::exists(fromModules / "index.html", ec)) {
            root = fromModules.lexically_normal();
        }
    }
    if (root.empty()) {
        root = std::filesystem::absolute(std::filesystem::path(rootFolder), ec);
        if (ec) {
            root = std::filesystem::path(rootFolder);
        }
    }
    const std::string rootUtf8 = wstring_to_utf8(root.wstring());
    m_rootUtf8 = rootUtf8; // reused when opening separate figure windows
    webui_set_root_folder(m_window, rootUtf8.c_str());
    webui_bind(m_window, "rpc", rpcCallback);
    webui_set_config(multi_client, true);
    webui_set_config(show_wait_connection, false);
    if (m_launchOptions.serverMode) {
        setupServerNFlow();
    }
    const bool publicAccess = m_launchOptions.hasHost && !isWebUiLoopbackHost(m_launchOptions.host);
    webui_set_public(m_window, publicAccess);
    if (m_launchOptions.hasPort && !webui_set_port(m_window, m_launchOptions.port)) {
        m_launchError = "The requested web port is unavailable.";
        return false;
    }
    m_launchResult.publicAccess = publicAccess;
    // figures only: there is no desktop page to host a notebook
    if (!m_launchOptions.figuresOnly) {
        WebDesktopBridge::getInstance()->setWebNotebookOpener(
            [](void* ctx, const wchar_t* path) {
                static_cast<GuiServer*>(ctx)->openNotebookDocument(
                    path != nullptr ? std::wstring(path) : std::wstring());
            },
            this);
    }
    if (m_launchOptions.notebookHost) {
        // The notebook host installs no other desktop hook; the desktop keeps its own windows.
        return true;
    }
    WebDesktopBridge::getInstance()->setWebEditorOpener(
        [](void* ctx, const wchar_t* path, int line, int column) {
            const std::string p
                = (path != nullptr) ? wstring_to_utf8(std::wstring(path)) : std::string();
            nlohmann::json payload { { "path", p } };
            if (line > 0) {
                payload["line"] = line;
            }
            if (column > 0) {
                payload["column"] = column;
            }
            static_cast<GuiServer*>(ctx)->pushJson("editor.show", payload);
        },
        this);
    // The desktop pages read binary frames; the engine then skips base64 and JSON for blobs.
    WebDesktopBridge::getInstance()->setWebFigureFrameBinary(true);
    WebDesktopBridge::getInstance()->setWebFigureFrameReadyHook(
        [](void* ctx, long long handle) {
            return static_cast<GuiServer*>(ctx)->figureFrameReady(handle);
        },
        this);
    // A host that only speaks RPC has no page to draw pictures.
    if (!m_launchOptions.headlessRpc) {
        WebDesktopBridge::getInstance()->setWebFigureCaptureHook(
            [](void* ctx, const WebFigureCaptureRequest& request, std::string& image) {
                return static_cast<GuiServer*>(ctx)->captureFigure(request, image);
            },
            this);
    }
    WebDesktopBridge::getInstance()->setWebFigureFrameHook(
        [](void* ctx, long long handle, const char* json, int len) {
            auto* server = static_cast<GuiServer*>(ctx);
            // Notebook figures render inline: streaming their drawnow frames
            // would open a panel mid-run.
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            if (len >= 4 && std::memcmp(json, "NFB1", 4) == 0) {
                server->pushFigureFrameBinary(handle, json, len);
            } else {
                server->pushFigureFrameJson(handle, json, len);
            }
        },
        this);
    // Figures-only desktop (nelson-adv-cli web figures): the engine has no desktop
    // event loop, so it pumps the native figure windows from the interpreter's
    // event servicing through this hook. The full desktop has its own pump
    // loop and must not register it.
    if (m_launchOptions.figuresOnly) {
        WebDesktopBridge::getInstance()->setWebEventPumpHook(
            [](void* ctx) { static_cast<GuiServer*>(ctx)->processMainThreadEvents(); }, this);
        // Figure RPCs run in place while the terminal is idle and drain at
        // statement boundaries while a command runs, so no prompt wake is needed.
        // A no-op wakeup hook stops MainThreadTaskQueue from injecting an Enter,
        // which would print an empty prompt for every mouse event.
        MainThreadTaskQueue::getInstance()->setWakeupHook([]() { });
    }
    WebDesktopBridge::getInstance()->setWebFigureLifecycleHook(
        [](void* ctx, long long handle, bool created, FigureWindowStyle windowStyle) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (!created) {
                std::lock_guard<std::mutex> lock(server->m_figureWindowsMutex);
                server->m_figureTitles.erase(handle);
                server->m_figureNativeGeometry.erase(handle);
                server->m_figureRequestedPosition.erase(handle);
                server->m_figureScriptedSize.erase(handle);
                server->m_figureHiddenAt.erase(handle);
                server->m_figureEngineHidden.erase(handle);
                server->m_figureFullScreen.erase(handle);
                server->m_figureWindowDeferred.erase(handle);
            }
            // A Notebook figure stays inline for its whole life. Its number is freed when
            // it is destroyed, or the next figure taking it would never reach the desktop.
            if (!created && server->forgetDestroyedFigure(handle)) {
                server->notebookFigureDestroyed(handle);
                return;
            }
            if (server->isNotebookFigure(handle)) {
                return;
            }
            // During inline capture suppress only the CREATION. Always let the
            // CLOSURE through: if something else surfaced the figure (the startup
            // figure.list reconcile), its panel must still be torn down.
            if (created && server->inlineFigureCaptureActive()) {
                return;
            }
            if (server->figuresOnly()) {
                // No desktop console: each figure gets its own native window.
                if (created) {
                    // Open the window at the figure's own size AND place it where
                    // its Position asks, not a fixed default size at the OS default
                    // spot. This lifecycle hook already runs on the interpreter
                    // thread, so the figure property read is in place.
                    int x = 0;
                    int y = 0;
                    int width = 0;
                    int height = 0;
                    GuiRpc* dispatcher = server->dispatcher();
                    if (dispatcher != nullptr) {
                        dispatcher->getFigurePosition(handle, &x, &y, &width, &height);
                    }
                    server->openFigureWindow(handle, x, y, width, height);
                } else {
                    server->discardFigureWindow(handle);
                }
                return;
            }
            server->pushJson(created ? "figure.created" : "figure.closed",
                nlohmann::json { { "handle", handle },
                    // Figures are numbered from 1 for display, while the handle is
                    // the 0-based figure id used for RPCs.
                    { "title", "Figure " + std::to_string(handle + 1) },
                    { "windowStyle", webFigureWindowStyleName(windowStyle) } });
            if (!created) {
                // The engine destroyed the figure: close its native window too,
                // without a re-dock notification.
                server->discardFigureWindow(handle);
            }
        },
        this);
    // nelson.graphics.internal.figureNativeGeometry (engine, interpreter thread) reads the real
    // native window the desktop owns. The value is the frontend's own
    // on-screen measurement, cached per figure, so one code path serves Windows,
    // Linux and macOS without per-OS window queries.
    WebDesktopBridge::getInstance()->setWebFigureNativeGeometryHook(
        [](void* ctx, long long handle, double* x, double* y, double* width,
            double* height) -> bool {
            return static_cast<GuiServer*>(ctx)->nativeFigureGeometry(handle, x, y, width, height);
        },
        this);
    WebDesktopBridge::getInstance()->setWebFigureWindowStyleHook(
        [](void* ctx, long long handle, FigureWindowStyle windowStyle) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            server->pushJson("figure.windowStyle",
                nlohmann::json { { "handle", handle },
                    { "windowStyle", webFigureWindowStyleName(windowStyle) } });
        },
        this);
    WebDesktopBridge::getInstance()->setWebFigureVisibleHook(
        [](void* ctx, long long handle, bool visible) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            server->setFigureWindowVisible(handle, visible);
        },
        this);
    WebDesktopBridge::getInstance()->setWebFigureFullScreenHook(
        [](void* ctx, long long handle, bool fullScreen) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            server->setFigureWindowFullScreen(handle, fullScreen);
        },
        this);
    WebDesktopBridge::getInstance()->setWebFigureTitleHook(
        [](void* ctx, long long handle, const char* title) {
            auto* server = static_cast<GuiServer*>(ctx);
            {
                std::lock_guard<std::mutex> lock(server->m_figureWindowsMutex);
                server->m_figureTitles[handle] = title != nullptr ? title : "";
            }
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            const nlohmann::json payload { { "handle", handle },
                { "title", title != nullptr ? title : "" } };
            server->pushJson("figure.title", payload);
            // A separate native window renames itself through the same push.
            const size_t figureWindow = server->windowForFigure(handle);
            if (figureWindow != 0) {
                webui_set_native_title(figureWindow, title != nullptr ? title : "");
                server->pushJsonToWindow(figureWindow, "figure.title", payload);
            }
        },
        this);
    // Programmatic Position change: slide the figure's separate native window so
    // its drawing area follows the new Position.
    WebDesktopBridge::getInstance()->setWebFigurePositionHook(
        [](void* ctx, long long handle, int x, int y, int width, int height) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            server->requestFigureWindowPosition(handle, x, y, width, height);
        },
        this);
    WebDesktopBridge::getInstance()->setWebClipboardImageHook(
        [](void* ctx, const char* base64, int length) {
            static_cast<GuiServer*>(ctx)->pushJson("clipboard.image",
                nlohmann::json { { "dataUrl",
                    "data:image/png;base64,"
                        + std::string(base64, static_cast<size_t>(length)) } });
        },
        this);
    WebDesktopBridge::getInstance()->setWebPackageUpdatesHook(
        [](void* ctx, int count) {
            static_cast<GuiServer*>(ctx)->pushJson(
                "packages.updates", nlohmann::json { { "count", count } });
        },
        this);
    // ipc(pid, 'minimize', ...) minimizes/restores the native main window.
    WebDesktopBridge::getInstance()->setWebMinimizeHook(
        [](void* ctx, bool minimize) {
            auto* server = static_cast<GuiServer*>(ctx);
            server->m_minimized = minimize;
            if (server->m_window == 0) {
                return;
            }
            if (minimize) {
                webui_minimize(server->m_window);
                return;
            }
#ifdef _WIN32
            HWND hwnd = static_cast<HWND>(webui_get_hwnd(server->m_window));
            if (hwnd != nullptr) {
                ShowWindow(hwnd, SW_RESTORE);
                SetForegroundWindow(hwnd);
            }
#endif
        },
        this);
    WebDesktopBridge::getInstance()->setWebIsMinimizedHook(
        [](void* ctx) -> bool {
            auto* server = static_cast<GuiServer*>(ctx);
#ifdef _WIN32
            if (server->m_window != 0) {
                HWND hwnd = static_cast<HWND>(webui_get_hwnd(server->m_window));
                if (hwnd != nullptr) {
                    return IsIconic(hwnd) != 0;
                }
            }
#endif
            return server->m_minimized;
        },
        this);

    // NOTE: the WebSocket port is NOT opened here but by startListening() once
    // the engine is ready. A browser already pointed at the URL would otherwise
    // send RPC and push traffic to a half-initialised engine and crash it.
    return true;
}
//=============================================================================
bool
GuiServer::startListening()
{
    // Idempotent: only the first call opens the port.
    bool expected = false;
    if (!m_launchAttempted.compare_exchange_strong(expected, true)) {
        return m_listening.load();
    }
    startPushWorker();
    bool ok = false;
    const bool serverOnly = m_launchOptions.serverMode;
    const bool figuresOnly = m_launchOptions.figuresOnly;
    const bool notebookHost = m_launchOptions.notebookHost;
    // Only the full desktop has a console window to close.
    if (!serverOnly && !figuresOnly && !notebookHost) {
        webui_set_close_handler_wv(m_window, GuiServer::webViewCloseHandler);
    }
    if (notebookHost) {
        // One native window on the Notebook editor; no desktop dialog bridge or geometry here.
        ok = showNotebookWindow();
        m_launchResult.mode = WebUiLaunchMode::WebView;
    } else if (figuresOnly) {
        // The WebUI server is started by the first figure window's webui_show_wv
        // (openFigureWindow), like an undocked figure on the full desktop.
        // Starting it here would block the main thread in some WebUI builds.
        ok = true;
        m_launchResult.mode = WebUiLaunchMode::WebView;
    } else if (serverOnly) {
        const char* url = webui_start_server(m_window, "index.html");
        ok = url != nullptr && url[0] != '\0';
        m_launchResult.mode = WebUiLaunchMode::Server;
    } else {
        applyGuiWindowGeometry(m_window);
        prepareNelsonWebUiWindow(m_window, "Nelson");
#ifdef _WIN32
        // Shown once its page has had time to paint (revealMainWindow), not as
        // an empty frame.
        webui_set_hide(m_window, true);
        m_mainWindowHiddenAt = std::chrono::steady_clock::now();
        m_mainWindowHidden.store(true);
#endif
        if (webui_show_wv(m_window, "index.html")) {
            ok = true;
            m_launchResult.mode = WebUiLaunchMode::WebView;
#ifndef _WIN32
            // Only the Win32 window takes its whole geometry at creation.
            applyGuiWindowGeometry(m_window);
#endif
        }
    }
    if (!ok) {
        stopPushWorker();
        {
            std::lock_guard<std::mutex> lock(m_launchMutex);
            m_launchError = serverOnly ? "The requested web port is unavailable."
                                       : "No WebView is available.";
            WebDesktopBridge::getInstance()->setWebViewUnavailableAtLaunch(!serverOnly);
            m_launchCompleted = true;
        }
        m_launchCv.notify_all();
        std::fprintf(stderr, "Nelson web launch failed: %s\n", m_launchError.c_str());
        std::fflush(stderr);
        if (m_terminal != nullptr) {
            m_terminal->pushInputLine(L"exit");
        }
        return false;
    }
    m_listening.store(true);
    m_launchResult.port = webui_get_port(m_window);
    const std::string host = m_launchOptions.host.empty() ? "localhost" : m_launchOptions.host;
    m_launchResult.url = "http://" + host + ":" + std::to_string(m_launchResult.port);
    if (!serverOnly && !figuresOnly && !notebookHost) {
        const std::string indexUrl = m_launchResult.url + "/index.html";
        webui_navigate(m_window, indexUrl.c_str());
    }
    // The notebook host leaves the global launch mode alone, so NFlow still sees the native mode.
    if (!notebookHost) {
        WebDesktopBridge::getInstance()->setWebLaunchMode(webUiLaunchModeName(m_launchResult.mode));
        WebDesktopBridge::getInstance()->setWebLaunchUrlAndPort(
            m_launchResult.url, static_cast<uint64_t>(m_launchResult.port));
    }
    {
        std::lock_guard<std::mutex> lock(m_launchMutex);
        m_launchCompleted = true;
    }
    m_launchCv.notify_all();
    if (m_launchResult.publicAccess) {
        std::fprintf(
            stderr, "Warning: Nelson Web is accessible from the network without authentication.\n");
    }
    const bool shouldPrintUrl
        = !figuresOnly && (serverOnly || m_launchOptions.hasHost || m_launchOptions.hasPort);
    if (shouldPrintUrl) {
        std::fprintf(stdout,
            "\n"
            "  Nelson WebView (preview) is running in %s mode.\n"
            "  URL: %s\n"
            "\n",
            webUiLaunchModeName(m_launchResult.mode), m_launchResult.url.c_str());
        std::fflush(stdout);
    }
    // Closing a figures-only or notebook host window must not quit Nelson, so no watchdog here.
    if (!figuresOnly && !notebookHost) {
        startWatchdog();
    }
    return true;
}
//=============================================================================
void
GuiServer::wait()
{
    webui_wait();
}
//=============================================================================
bool
GuiServer::processMainThreadEvents()
{
    // Headless RPC has no WebUI window to pump; the kernel drives its own I/O and
    // the dispatch drains through the interpreter task queue.
    if (m_launchOptions.headlessRpc) {
        return true;
    }
    if (m_engineReady.load() && !m_launchAttempted.load()) {
        startListening();
    }
    if (m_launchAttempted.load() && m_listening.load()) {
        if (m_launchOptions.figuresOnly) {
            std::lock_guard<std::mutex> lock(m_captureMutex);
            m_pumpThread = std::this_thread::get_id();
        }
        // Deferred WebUI work (figure windows) runs on the main thread, before
        // the WebView event loop is pumped.
        drainMainThreadTasks();
        // Show any figure window opened hidden that its page never placed.
        revealFigureWindowsDue();
        // Show the desktop window once its page has had time to paint.
        if (m_mainWindowHidden.load()
            && std::chrono::steady_clock::now() - m_mainWindowHiddenAt >= MAIN_REVEAL_DELAY) {
            revealMainWindow();
        }
        // The figures-only desktop starts the WebUI event loop only once the first
        // figure window exists. webui_wait_async() with no window can block, which
        // would freeze the interpreter (this pump runs on the interpreter thread).
        if (m_launchOptions.figuresOnly) {
            bool hasWindow;
            {
                std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
                hasWindow = !m_figureWindows.empty();
            }
            if (!hasWindow) {
                std::lock_guard<std::mutex> lock(m_captureMutex);
                hasWindow = m_exportWindow != 0;
            }
            if (!hasWindow) {
                return true;
            }
        }
        const bool result = webui_wait_async();
        return result;
    }
    return true;
}
//=============================================================================
bool
GuiServer::waitUntilLaunched()
{
    setEngineReady();
    std::unique_lock<std::mutex> lock(m_launchMutex);
    m_launchCv.wait(lock, [this]() { return m_launchCompleted; });
    // Figures-only: figure windows connect only when a figure is created.
    if (m_launchOptions.figuresOnly) {
        return m_listening.load();
    }
    if (m_listening.load() && !m_launchOptions.serverMode && !m_clientReady) {
        const bool ready = m_launchCv.wait_for(
            lock, std::chrono::seconds(10), [this]() { return m_clientReady; });
        if (!ready) {
            // Typical cause: a stale frontend dist that never sends client.ready.
            // The launch continues, but the timeout leaves a trace.
            std::fprintf(stderr,
                "Nelson web launch: client.ready not received after 10s, continuing without it.\n");
            std::fflush(stderr);
        }
    }
    return m_listening.load();
}
//=============================================================================
void
GuiServer::shutdown()
{
    if (m_shuttingDown.exchange(true)) {
        return;
    }
    m_listening.store(false);
    stopWatchdog();
    stopPushWorker();
    // stops a running simulation of the server editor
    std::atomic_store(&m_nflow, std::shared_ptr<NotebookKernelNFlow>());
    {
        std::lock_guard<std::mutex> lock(m_mainTaskMutex);
        m_mainTasks.clear();
    }
    closeAllFigureWindows();
    size_t exportWindow = 0;
    {
        std::lock_guard<std::mutex> lock(m_captureMutex);
        exportWindow = m_exportWindow;
        m_exportWindow = 0;
        m_exportPageReady = false;
    }
    m_captureCv.notify_all();
    if (m_exportBrowser) {
        m_exportBrowser->stop();
    }
    if (exportWindow != 0) {
        webui_set_close_handler_wv(exportWindow, nullptr);
        webui_close(exportWindow);
        webui_destroy(exportWindow);
    }
    const size_t window = m_window;
    m_window = 0;
    if (window != 0) {
        // Only the desktop window has a geometry to remember: the figures-only server never
        // shows its main window.
        if (m_launchAttempted.load() && !m_launchOptions.notebookHost
            && !m_launchOptions.figuresOnly) {
            saveGuiWindowGeometry(window);
        }
        webui_close(window);
        webui_destroy(window);
    }
    // The retired window is the one the user closed; never destroy an id twice.
    if (m_retiredWindow != 0 && m_retiredWindow != window) {
        webui_set_close_handler_wv(m_retiredWindow, nullptr);
        webui_destroy(m_retiredWindow);
    }
    m_retiredWindow = 0;
    clearBridgeHooks();
    WebDesktopBridge::getInstance()->setWebLaunchMode("none");
    WebDesktopBridge::getInstance()->setWebLaunchUrlAndPort("", 0);
    GuiServer* expected = this;
    s_activeServer.compare_exchange_strong(expected, nullptr);
}
//=============================================================================
GuiServer*
GuiServer::activeServer()
{
    return s_activeServer.load();
}
//=============================================================================
std::string
GuiServer::launchError() const
{
    std::lock_guard<std::mutex> lock(m_launchMutex);
    return m_launchError;
}
//=============================================================================
static nlohmann::json
nativeFileDialogReply(const nlohmann::json& params, void* owner);
//=============================================================================
static std::string
escapeForJsSingleQuote(const std::string& s)
{
    std::string out;
    out.reserve(s.size() + 8);
    for (char c : s) {
        switch (c) {
        case '\\':
            out += "\\\\";
            break;
        case '\'':
            out += "\\'";
            break;
        case '\n':
            out += "\\n";
            break;
        case '\r':
            out += "\\r";
            break;
        default:
            out += c;
        }
    }
    return out;
}
//=============================================================================
void
GuiServer::pushJson(const std::string& channel, const nlohmann::json& payload)
{
    pushJsonToWindow(0, channel, payload);
}
//=============================================================================
void
GuiServer::notebookFigureDestroyed(long long handle)
{
    // The Notebook closed it itself: its page already knows.
    if (notebookFigureCloseActive()) {
        return;
    }
    // A cell destroyed it: the notebook.run reply tells the page before the figures
    // that cell created, which may reuse the number. A push could arrive after them.
    if (inlineFigureCaptureActive()) {
        std::lock_guard<std::mutex> lock(m_notebookFiguresMutex);
        m_notebookFiguresDestroyedInRun.push_back(handle);
        return;
    }
    // Other code destroyed it (close all at the console): the cell shows its picture.
    pushJson("figure.closed", nlohmann::json { { "handle", handle } });
}
//=============================================================================
void
GuiServer::pushJsonToWindow(
    size_t window, const std::string& channel, const nlohmann::json& payload)
{
    // Headless RPC: hand the push to the sink (the kernel writes it as a JSON-RPC
    // notification) instead of a WebUI page.
    if (m_launchOptions.headlessRpc) {
        if (m_pushSink) {
            m_pushSink(channel, serializeGuiJson(payload));
        }
        return;
    }
    // Never push before the port is open and the engine is ready: startup
    // output must not be sent over a WebSocket to a client racing the init.
    if (m_window == 0 || !m_listening.load()) {
        return;
    }
    const std::string js = "window.__nelsonPush && window.__nelsonPush('" + channel + "', '"
        + escapeForJsSingleQuote(serializeGuiJson(payload)) + "');";
    enqueueScript(std::string(js), window);
}
//=============================================================================
void
GuiServer::pushFigureFrameJson(long long handle, const char* displayListJson, int len)
{
    if (displayListJson == nullptr || len <= 0) {
        return;
    }
    // Headless RPC: the frame payload is {handle,displayList}; the sink writes it
    // as a figure.frame notification. Reuse the display list string as is.
    if (m_launchOptions.headlessRpc) {
        if (m_pushSink) {
            std::string payload = "{\"handle\":" + std::to_string(handle) + ",\"displayList\":";
            payload.append(displayListJson, static_cast<size_t>(len));
            payload += "}";
            m_pushSink("figure.frame", payload);
        }
        return;
    }
    if (m_window == 0 || !m_listening.load() || figureWindowDeferred(handle)) {
        return;
    }
    std::string payload = "{\"handle\":" + std::to_string(handle) + ",\"displayList\":";
    payload.append(displayListJson, static_cast<size_t>(len));
    payload += "}";
    const std::string js = "window.__nelsonPush && window.__nelsonPush('figure.frame', '"
        + escapeForJsSingleQuote(payload) + "');";
    // Frames go to the window that actually hosts the figure: the separate
    // native window when undocked, the desktop (docked panel) otherwise.
    enqueueScript(std::string(js), windowForFigure(handle));
}
//=============================================================================
void
GuiServer::pushFigureFrameBinary(long long handle, const char* frame, int len)
{
    if (frame == nullptr || len <= 0 || m_window == 0 || !m_listening.load()
        || figureWindowDeferred(handle)) {
        return;
    }
    uint32_t sequence = 0;
    {
        std::lock_guard<std::mutex> lock(m_frameCreditMutex);
        sequence = ++m_frameCredits[handle].sent;
    }
    enqueueRawFrame(binaryFrameEnvelope(0, handle, sequence, frame, static_cast<size_t>(len)),
        windowForFigure(handle));
}
//=============================================================================
bool
GuiServer::figureFrameReady(long long handle)
{
    // A hidden figure without window keeps the pace of a page that is never behind:
    // its frames are built as for a window, then dropped (pushFigureFrame*).
    if (m_headlessOnly || figureWindowDeferred(handle)) {
        return true;
    }
    std::lock_guard<std::mutex> lock(m_frameCreditMutex);
    FrameCredit& credit = m_frameCredits[handle];
    auto hasSlot = [&credit] { return credit.sent - credit.acked < FRAME_WINDOW; };
    if (hasSlot()) {
        return true;
    }
    // A page that is behind is not waited for: the script keeps its pace, the frame is
    // dropped and the page fetches the latest state once it has caught up.
    const auto now = std::chrono::steady_clock::now();
    if (!credit.saturated) {
        credit.saturated = true;
        credit.saturatedSince = now;
    } else if (now - credit.saturatedSince > FRAME_CREDIT_RESET) {
        // No ack for a while: the page reloaded or lost its frames, so start over.
        credit.acked = credit.sent;
        credit.saturated = false;
        return true;
    }
    credit.skipped = true;
    return false;
}
//=============================================================================
void
GuiServer::noteFigureFrameAck(long long handle, uint32_t sequence)
{
    bool refresh = false;
    {
        std::lock_guard<std::mutex> lock(m_frameCreditMutex);
        FrameCredit& credit = m_frameCredits[handle];
        if (sequence > credit.acked && sequence <= credit.sent) {
            credit.acked = sequence;
        }
        credit.saturated = false;
        refresh = credit.skipped && credit.sent == credit.acked;
        if (refresh) {
            credit.skipped = false;
        }
    }
    // Frames were skipped while the page was behind: have it fetch the current state.
    if (refresh) {
        pushJson("figure.updated", nlohmann::json { { "handle", handle } });
    }
}
//=============================================================================
void
GuiServer::resetFigureFrameCredit(long long handle)
{
    {
        std::lock_guard<std::mutex> lock(m_frameCreditMutex);
        m_frameCredits.erase(handle);
    }
}
//=============================================================================
uint32_t
GuiServer::sendBinaryRpcFrame(long long handle, const std::string& frame)
{
    if (t_rpcEvent == nullptr || frame.empty()) {
        return 0;
    }
    uint32_t id = ++m_binaryRpcFrameId;
    if (id == 0) {
        id = ++m_binaryRpcFrameId;
    }
    const std::string bytes = binaryFrameEnvelope(id, handle, 0, frame.data(), frame.size());
    // Sent on the RPC thread, before the reply, so the page already holds the frame.
    webui_send_raw_client(t_rpcEvent, BINARY_FRAME_FUNCTION, bytes.data(), bytes.size());
    return id;
}
//=============================================================================
void
GuiServer::installFigureRpcHooks()
{
    // The desktop figure frame/lifecycle/title hooks, but every push is routed to
    // the sink (pushJson / pushFigureFrameJson) and no window ever opens.
    WebDesktopBridge::getInstance()->setWebFigureFrameHook(
        [](void* ctx, long long handle, const char* json, int len) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            server->pushFigureFrameJson(handle, json, len);
        },
        this);
    WebDesktopBridge::getInstance()->setWebFigureLifecycleHook(
        [](void* ctx, long long handle, bool created, FigureWindowStyle windowStyle) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (!created) {
                std::lock_guard<std::mutex> lock(server->m_figureWindowsMutex);
                server->m_figureTitles.erase(handle);
            }
            if (!created && server->forgetDestroyedFigure(handle)) {
                server->notebookFigureDestroyed(handle);
                return;
            }
            if (server->isNotebookFigure(handle)) {
                return;
            }
            if (created && server->inlineFigureCaptureActive()) {
                return;
            }
            server->pushJson(created ? "figure.created" : "figure.closed",
                nlohmann::json { { "handle", handle },
                    { "title", "Figure " + std::to_string(handle + 1) },
                    { "windowStyle", webFigureWindowStyleName(windowStyle) } });
        },
        this);
    WebDesktopBridge::getInstance()->setWebFigureTitleHook(
        [](void* ctx, long long handle, const char* title) {
            auto* server = static_cast<GuiServer*>(ctx);
            {
                std::lock_guard<std::mutex> lock(server->m_figureWindowsMutex);
                server->m_figureTitles[handle] = title != nullptr ? title : "";
            }
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            server->pushJson("figure.title",
                nlohmann::json {
                    { "handle", handle }, { "title", title != nullptr ? title : "" } });
        },
        this);
    // Headless: no native window to hide, so report a figure's Visible change to
    // the RPC client, which shows or hides its figure panel accordingly.
    WebDesktopBridge::getInstance()->setWebFigureVisibleHook(
        [](void* ctx, long long handle, bool visible) {
            auto* server = static_cast<GuiServer*>(ctx);
            if (server->inlineFigureCaptureActive() || server->isNotebookFigure(handle)) {
                return;
            }
            server->pushJson(
                "figure.visible", nlohmann::json { { "handle", handle }, { "visible", visible } });
        },
        this);
}
//=============================================================================
void
GuiServer::startPushWorker()
{
    std::lock_guard<std::mutex> lock(m_pushMutex);
    if (m_pushThread.joinable()) {
        return;
    }
    m_stopPushWorker = false;
    m_pushThread = std::thread([this]() {
        for (;;) {
            PushTask task;
            {
                std::unique_lock<std::mutex> lock(m_pushMutex);
                m_pushCv.wait(lock, [this] { return m_stopPushWorker || !m_pushQueue.empty(); });
                if (m_stopPushWorker && m_pushQueue.empty()) {
                    return;
                }
                task = std::move(m_pushQueue.front());
                m_pushQueue.pop_front();
            }
            const size_t target = task.window != 0 ? task.window : m_window;
            if (target != 0) {
                if (task.raw) {
                    webui_send_raw(target, BINARY_FRAME_FUNCTION, task.js.data(), task.js.size());
                } else {
                    webui_run(target, task.js.c_str());
                }
            }
        }
    });
}
//=============================================================================
void
GuiServer::stopPushWorker()
{
    {
        std::lock_guard<std::mutex> lock(m_pushMutex);
        m_stopPushWorker = true;
        m_pushQueue.clear();
    }
    m_pushCv.notify_all();
    if (m_pushThread.joinable()) {
        m_pushThread.join();
    }
}
//=============================================================================
void
GuiServer::enqueueRawFrame(std::string&& bytes, size_t window)
{
    {
        std::lock_guard<std::mutex> lock(m_pushMutex);
        if (m_stopPushWorker) {
            return;
        }
        PushTask task { window, std::move(bytes) };
        task.raw = true;
        m_pushQueue.push_back(std::move(task));
    }
    m_pushCv.notify_one();
}
//=============================================================================
void
GuiServer::enqueueScript(std::string&& js, size_t window)
{
    {
        std::lock_guard<std::mutex> lock(m_pushMutex);
        if (m_stopPushWorker) {
            return;
        }
        m_pushQueue.push_back(PushTask { window, std::move(js) });
    }
    m_pushCv.notify_one();
}
//=============================================================================
size_t
GuiServer::windowForFigure(long long handle) const
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    auto it = m_figureWindows.find(handle);
    return it != m_figureWindows.end() ? it->second : 0;
}
//=============================================================================
void
GuiServer::setDispatcher(GuiRpc* dispatcher)
{
    m_dispatcher = dispatcher;
}
//=============================================================================
void
GuiServer::setTerminal(GuiTerminal* terminal)
{
    m_terminal = terminal;
}
//=============================================================================
bool
GuiServer::webViewCloseHandler(size_t window)
{
    GuiServer* server = s_activeServer.load();
    if (server != nullptr && server->m_window == window) {
        // The window is still there: remember its geometry now, shutdown() runs
        // once it is destroyed.
        saveGuiWindowGeometry(window);
        server->requestExit();
    }
    return true;
}
//=============================================================================
bool
GuiServer::notebookWindowCloseHandler(size_t window)
{
    GuiServer* server = s_activeServer.load();
    if (server != nullptr && server->m_window == window) {
        // No push reaches a closed window; the next open shows a fresh one.
        server->m_listening.store(false);
        server->m_notebookWindowOpen.store(false);
        {
            std::lock_guard<std::mutex> lock(server->m_launchMutex);
            server->m_clientReady = false;
            server->m_pendingNotebookOpens.clear();
        }
        // webui_destroy is unsafe inside the close callback, so the id is released later.
        server->m_retiredWindow = window;
        server->m_window = 0;
    }
    return true;
}
//=============================================================================
bool
GuiServer::showNotebookWindow()
{
    if (m_retiredWindow != 0) {
        webui_set_close_handler_wv(m_retiredWindow, nullptr);
        webui_destroy(m_retiredWindow);
        m_retiredWindow = 0;
    }
    const std::wstring nelsonRoot = NelsonConfiguration::getInstance()->getNelsonRootDirectory();
    if (m_window == 0) {
        // After a close, a new WebUI window serves the same frontend and RPC.
        m_window = webui_new_window();
        if (m_window == 0) {
            return false;
        }
        webui_set_root_folder(m_window, m_rootUtf8.c_str());
        webui_bind(m_window, "rpc", rpcCallback);
        const std::string applicationIcon = findNelsonApplicationIconPath(nelsonRoot);
        if (!applicationIcon.empty()) {
            webui_set_icon_file(m_window, applicationIcon.c_str());
        }
    }
    webui_set_close_handler_wv(m_window, GuiServer::notebookWindowCloseHandler);
    webui_set_size(m_window, webUiScaledToDisplay(1080), webUiScaledToDisplay(760));
    // Process-global option restored after show; the interpreter must not wait for the page socket.
    WebUiConfigScope waitForConnection(show_wait_connection, false);
    // Fixed title: keep it while the page (titled "Nelson" until mounted) loads.
    prepareNelsonWebUiWindow(m_window, "Notebook");
    webui_set_native_title_owned(m_window, true);
    if (!webui_show_wv(m_window, "index.html")) {
        return false;
    }
    webui_focus(m_window);
    m_notebookWindowOpen.store(true);
    m_listening.store(true);
    return true;
}
//=============================================================================
bool
GuiServer::openNotebookDocument(const std::wstring& path)
{
    const std::string utf8Path = wstring_to_utf8(path);
    if (!m_launchOptions.notebookHost) {
        pushJson("notebook.open", nlohmann::json { { "path", utf8Path } });
        return true;
    }
    if (!m_notebookWindowOpen.load()) {
        const bool shown = m_launchAttempted.load() ? showNotebookWindow() : startListening();
        if (!shown) {
            return false;
        }
    } else if (m_window != 0) {
        webui_focus(m_window);
    }
    // client.ready flushes the documents requested while the page loads.
    std::lock_guard<std::mutex> lock(m_launchMutex);
    if (m_clientReady) {
        pushJson("notebook.open", nlohmann::json { { "path", utf8Path } });
    } else {
        m_pendingNotebookOpens.push_back(utf8Path);
    }
    return true;
}
//=============================================================================
void
GuiServer::requestExit()
{
    GuiTerminal* terminal = m_terminal;
    if (terminal == nullptr) {
        return;
    }
    bool expected = false;
    if (m_exitRequested.compare_exchange_strong(expected, true)) {
        terminal->requestSessionExit();
    }
}
//=============================================================================
GuiRpc*
GuiServer::dispatcher() const
{
    return m_dispatcher;
}
//=============================================================================
std::string
GuiServer::handleRpc(const std::string& envelope, size_t window)
{
    if (m_dispatcher == nullptr) {
        return "{\"error\":{\"message\":\"no dispatcher\"}}";
    }
    // after shutdown the interpreter drains no tasks: a request here would delay the teardown
    if (m_shuttingDown.load()) {
        return "{\"error\":{\"message\":\"Nelson is shutting down\"}}";
    }
    // The desktop page already runs: its window, opened hidden, can be shown.
    if (window == m_window && m_mainWindowHidden.load()) {
        postMainThreadTask([this]() { revealMainWindow(); });
    }
    // A window whose figure is gone is only waiting for its teardown: its page
    // must not act on a new figure that reuses the handle.
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        if (m_retiredWindows.count(window) != 0) {
            return "{\"error\":{\"message\":\"figure window closed\"}}";
        }
    }
    nlohmann::json request = nlohmann::json::parse(envelope, nullptr, false);
    const std::string method = (!request.is_discarded() && request.contains("method"))
        ? request.value("method", std::string())
        : std::string();
    auto withId = [&](nlohmann::json reply) {
        if (!request.is_discarded() && request.contains("id")) {
            reply["id"] = request["id"];
        }
        return serializeGuiJson(reply);
    };
    // client.role: which figure this window hosts, or the desktop. Answered
    // without the interpreter, so it works during startup.
    if (!request.is_discarded()) {
        nlohmann::json exportReply;
        if (handleExportRpc(method, request, window, exportReply)) {
            return withId(std::move(exportReply));
        }
    }
    // A page in a webview window asks the system for its file chooser; a page in a
    // browser draws its own.
    void* dialogOwner = nullptr;
    if (method == "fs.dialog.native" && nativeDialogOwner(window, dialogOwner)) {
        return withId(nlohmann::json { { "result",
            nativeFileDialogReply(
                request.value("params", nlohmann::json::object()), dialogOwner) } });
    }
    if (method == "client.role") {
        const long long handle = figureForWindow(window);
        // The launch mode is carried here because client.role is answered
        // reliably during startup, unlike the polled app.capabilities. The desktop
        // decides from it whether a new figure opens in a native window, so a
        // missing value would dock every figure.
        const char* launchMode = webUiLaunchModeName(m_launchResult.mode);
        nlohmann::json result;
        if (handle >= 0) {
            // With the interpreter at its prompt the page can fetch its first
            // frame at once, with no wait for a running animation to push one.
            const bool engineIdle = (m_terminal != nullptr && m_terminal->isAtPrompt())
                || MainThreadTaskQueue::getInstance()->isInterpreterIdle();
            result = { { "role", "figure" }, { "handle", handle }, { "launchMode", launchMode },
                { "engineIdle", engineIdle } };
        } else if (m_launchOptions.notebookHost) {
            result = { { "role", "notebook" }, { "launchMode", launchMode } };
        } else {
            result = { { "role", "desktop" }, { "launchMode", launchMode } };
        }
        return withId(nlohmann::json { { "result", result } });
    }
    if (method == "client.ready") {
        if (window == m_window) {
            std::vector<std::string> pending;
            {
                std::lock_guard<std::mutex> lock(m_launchMutex);
                m_clientReady = true;
                pending.swap(m_pendingNotebookOpens);
            }
            m_launchCv.notify_all();
            // Documents requested while the notebook host page was loading.
            for (const std::string& path : pending) {
                pushJson("notebook.open", nlohmann::json { { "path", path } });
            }
        }
        return withId(nlohmann::json { { "result", { { "ok", true } } } });
    }
    if (!m_engineReady.load()) {
        // Still starting up. Only the heartbeat is answered: it keeps the
        // watchdog fed without touching the interpreter or graphics bridge.
        if (method == "app.heartbeat" || method == "ping") {
            heartbeat();
            return withId(
                nlohmann::json { { "result", { { "ok", true }, { "starting", true } } } });
        }
        return withId(
            nlohmann::json { { "error", { { "message", "Nelson is still starting" } } } });
    }
    // a copy keeps the host alive if shutdown() runs during the call
    const std::shared_ptr<NotebookKernelNFlow> nflow = std::atomic_load(&m_nflow);
    if (nflow && nflow->handles(method)) {
        return withId(dispatchNFlow(*nflow, request));
    }
    // figure.undock / figure.dock: the dispatcher owns the graphics bridge (the
    // figure size) and calls back to open/close the native window.
    return m_dispatcher->dispatch(envelope);
}
//=============================================================================
// Reply of the NFlow call running on this thread.
static thread_local nlohmann::json s_nflowReply;
//=============================================================================
// A server has no window to give to nflow(): its editor is a page of this
// server, and its nflow.* calls come back through the desktop RPC binding.
void
GuiServer::setupServerNFlow()
{
    auto push = [this](const std::string& channel, const std::string& payloadJson) {
        if (m_shuttingDown.load()) {
            return;
        }
        const auto quoted = [](const std::string& value) {
            return nlohmann::json(value).dump(-1, ' ', false, nlohmann::json::error_handler_t::replace);
        };
        enqueueScript("if(typeof window.__nelsonPush==='function')window.__nelsonPush("
            + quoted(channel) + "," + quoted(payloadJson) + ");");
    };
    auto writeResult = [](const nlohmann::json&, const nlohmann::json& result) {
        s_nflowReply = { { "result", result } };
    };
    auto writeError = [](const nlohmann::json&, int code, const std::string& message) {
        s_nflowReply = { { "error", { { "code", code }, { "message", message } } } };
    };
    auto nflow = std::make_shared<NotebookKernelNFlow>(push, writeResult, writeError);
    if (!nflow->available()) {
        return;
    }
    // nflow_gui is not loaded yet here, so its own module path cannot be asked.
    UiHtmlSetNFlowDirectory(wstring_to_utf8(
        NelsonConfiguration::getInstance()->getNelsonModulesDirectory() + L"/nflow_gui/dist"));
    ensureUiHtmlFileHandler();
    webui_bind(m_window, "nflow_rpc", rpcCallback);
    std::atomic_store(&m_nflow, std::move(nflow));
}
//=============================================================================
nlohmann::json
GuiServer::dispatchNFlow(NotebookKernelNFlow& nflow, const nlohmann::json& request)
{
    s_nflowReply = nlohmann::json::object();
    nflow.handle(request.value("id", nlohmann::json()), request.value("method", std::string()),
        request.value("params", nlohmann::json::object()));
    return std::move(s_nflowReply);
}
//=============================================================================
void
GuiServer::postMainThreadTask(std::function<void()> task)
{
    std::lock_guard<std::mutex> lock(m_mainTaskMutex);
    m_mainTasks.push_back(std::move(task));
}
//=============================================================================
void
GuiServer::postWindowLifetimeTask(std::function<void()> task)
{
    std::lock_guard<std::mutex> lock(m_mainTaskMutex);
    m_windowLifetimeTasks.push_back(std::move(task));
}
//=============================================================================
void
GuiServer::drainMainThreadTasks()
{
    // Quick window operations first, all of them.
    std::deque<std::function<void()>> tasks;
    {
        std::lock_guard<std::mutex> lock(m_mainTaskMutex);
        tasks.swap(m_mainTasks);
    }
    for (auto& task : tasks) {
        task();
    }
    // Then window creations and destructions, in order, within a short budget.
    // A creation blocks for tens of milliseconds: the rest waits for the next
    // pump, so the windows already open keep being sized, placed and shown.
    const auto start = std::chrono::steady_clock::now();
    for (;;) {
        std::function<void()> task;
        {
            std::lock_guard<std::mutex> lock(m_mainTaskMutex);
            if (m_windowLifetimeTasks.empty()) {
                break;
            }
            task = std::move(m_windowLifetimeTasks.front());
            m_windowLifetimeTasks.pop_front();
        }
        task();
        if (std::chrono::steady_clock::now() - start >= WINDOW_LIFETIME_TASK_BUDGET) {
            return;
        }
    }
    // Last, with nothing else waiting, the windows already taken off screen.
    releaseWarmWindowIfDue();
    while (std::chrono::steady_clock::now() - start < WINDOW_LIFETIME_TASK_BUDGET) {
        size_t win = 0;
        size_t replacedWarmWindow = 0;
        bool keepWarm = false;
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            if (m_windowTeardowns.empty()) {
                return;
            }
            win = m_windowTeardowns.front();
            m_windowTeardowns.pop_front();
            // Destroying the last WebView ends its browser processes, and the
            // next figure pays their start again (300 to 600 ms): close a figure,
            // run a script, open another. The last window waits, hidden.
            keepWarm = m_launchOptions.figuresOnly && m_figureWindows.empty()
                && m_windowTeardowns.empty();
            if (keepWarm) {
                replacedWarmWindow = m_warmWindow;
                m_warmWindow = win;
                m_warmWindowSince = std::chrono::steady_clock::now();
            }
        }
        if (keepWarm) {
            if (replacedWarmWindow != 0) {
                destroyRetiredWindow(replacedWarmWindow);
            }
            continue;
        }
        destroyRetiredWindow(win);
    }
}
//=============================================================================
void
GuiServer::releaseWarmWindowIfDue()
{
    size_t win = 0;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        if (m_warmWindow == 0
            || std::chrono::steady_clock::now() - m_warmWindowSince < WARM_WINDOW_GRACE) {
            return;
        }
        win = m_warmWindow;
        m_warmWindow = 0;
    }
    destroyRetiredWindow(win);
}
//=============================================================================
void
GuiServer::destroyRetiredWindow(size_t win)
{
    // webui_close alone leaves a WebView window on screen: webui_destroy is required.
    webui_close(win);
    webui_destroy(win);
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    m_retiredWindows.erase(win);
}
//=============================================================================
long long
GuiServer::figureForWindow(size_t window) const
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    auto it = m_windowFigure.find(window);
    return it != m_windowFigure.end() ? it->second : -1;
}
//=============================================================================
bool
GuiServer::isFigureWindowOpen(long long handle) const
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    return m_figureWindows.find(handle) != m_figureWindows.end();
}
//=============================================================================
void
GuiServer::setFigureNativeGeometry(
    long long handle, double x, double y, double width, double height)
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    m_figureNativeGeometry[handle] = { x, y, width, height };
}
//=============================================================================
bool
GuiServer::nativeFigureGeometry(
    long long handle, double* x, double* y, double* width, double* height) const
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    auto it = m_figureNativeGeometry.find(handle);
    if (it == m_figureNativeGeometry.end()) {
        return false;
    }
    if (x != nullptr) {
        *x = it->second[0];
    }
    if (y != nullptr) {
        *y = it->second[1];
    }
    if (width != nullptr) {
        *width = it->second[2];
    }
    if (height != nullptr) {
        *height = it->second[3];
    }
    return true;
}
//=============================================================================
void
GuiServer::openFigureWindow(long long handle, int x, int y, int width, int height)
{
    postWindowLifetimeTask([this, handle, x, y, width, height]() {
        openFigureWindowOnMainThread(handle, x, y, width, height);
    });
}
//=============================================================================
void
GuiServer::openFigureWindowOnMainThread(long long handle, int x, int y, int width, int height)
{
    if (m_headlessOnly) {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        m_figureWindowDeferred.insert(handle);
        return;
    }
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        auto it = m_figureWindows.find(handle);
        if (it != m_figureWindows.end()) {
            webui_focus(it->second);
            return;
        }
        // A hidden figure needs no window: its pictures come from the export page
        // and the engine lays it out from its Position. Opening one costs a WebView
        // and its page; setFigureWindowVisible opens it when the figure is shown.
        if (m_launchOptions.figuresOnly && m_figureEngineHidden.count(handle) != 0) {
            m_figureWindowDeferred.insert(handle);
            return;
        }
        m_figureWindowDeferred.erase(handle);
    }
    const size_t win = webui_new_window();
    if (win == 0) {
        return;
    }
    webui_set_root_folder(win, m_rootUtf8.c_str());
    webui_bind(win, "rpc", rpcCallback);
    webui_set_close_handler_wv(win, figureWindowCloseHandler);
    // Window icon and title before show, so the window never appears untitled
    // with a generic icon: on Linux/GTK WebUI applies the favicon as the native
    // window icon, on Windows the .ico is set when the window is created. macOS
    // has no per-window icon.
    {
        const std::wstring modulesDir
            = NelsonConfiguration::getInstance()->getNelsonModulesDirectory();
        if (!modulesDir.empty()) {
            const std::wstring iconBase
                = modulesDir + L"/graphics/resources/icon-mathematical-plot";
            webui_set_icon_file(win, wstring_to_utf8(iconBase + L".png").c_str());
            prepareWebUiWindowIcon(win, iconBase + L".ico");
        }
    }
    {
        std::string title = "Figure " + std::to_string(handle + 1);
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            auto it = m_figureTitles.find(handle);
            if (it != m_figureTitles.end()) {
                title = it->second;
            }
        }
        // The title follows the figure properties, never the page (no flicker while it loads).
        webui_set_native_title(win, title.c_str());
        webui_set_native_title_owned(win, true);
    }
    // The figure size is in logical pixels, the window calls take display pixels.
    width = static_cast<int>(webUiScaledToDisplay(width));
    height = static_cast<int>(webUiScaledToDisplay(height));
    webui_set_size(win, width > 0 ? static_cast<unsigned int>(width) : webUiScaledToDisplay(840),
        height > 0 ? static_cast<unsigned int>(height) : webUiScaledToDisplay(680));
    // Open the window hidden. Only the page knows its toolbar height, so the host
    // cannot size and place the window before the page has loaded. The page then
    // drives the size and reports where the drawing area sits, the window is
    // moved to the figure Position, and only then shown (revealFigureWindow).
    // Only the Win32 WebView honors a hidden open.
#ifdef _WIN32
    const bool openHidden = width > 0 && height > 0;
#else
    const bool openHidden = false;
#endif
    if (openHidden) {
        webui_set_hide(win, true);
    }
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        m_figureWindows[handle] = win;
        m_windowFigure[win] = handle;
        m_newestFigureWindow = handle;
        // a new page loads the figure as it is now
        m_figureScriptedSize.erase(handle);
        if (openHidden) {
            m_figureHiddenAt[handle] = std::chrono::steady_clock::now();
        } else {
            m_figureHiddenAt.erase(handle);
        }
    }
    // A native figure window loads the slim figure page (figure.html), not the
    // full desktop index.html: it pulls in only the figure panel, not the Monaco
    // editor / xterm console / dockview shell, so the window appears far faster.
    // figure.html is deployed next to index.html in the same dist root, and still
    // reads its figure handle from client.role.
    //
    // show_wait_connection is false so webui_show_wv does not block the
    // interpreter waiting for the page's WebSocket. FigurePanel's refresh() on
    // mount recovers a figure.frame pushed before the socket is up.
    //
    // The option is process-global, so it is set explicitly here: an HTML viewer
    // or a Markdown render opened meanwhile sets it to true for its own window.
    WebUiConfigScope waitForConnection(show_wait_connection, false);
    const bool shown = webui_show_wv(win, "figure.html");
    if (!shown) {
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            m_figureWindows.erase(handle);
            m_windowFigure.erase(win);
            m_figureHiddenAt.erase(handle);
        }
        // No transient docked panel exists while the window launches: tell the
        // desktop to re-dock the figure.
        pushJson("figure.window",
            nlohmann::json { { "handle", handle }, { "open", false }, { "reason", "fallback" } });
        return;
    }
    // Showing a WebView window does not reliably make it the key window (notably
    // macOS when the command window started the figure). Focus it so the new
    // figure is visible and receives keyboard and mouse input. A window opened
    // hidden is focused when it is revealed.
    if (!openHidden) {
        webui_focus(win);
    }
    bool openFullScreen = false;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        openFullScreen = m_figureFullScreen.count(handle) != 0;
    }
    if (openFullScreen) {
        webui_set_fullscreen(win, true);
    }
    if (width > 0 && height > 0) {
        matchFigureWindowClientSize(win, width, height);
    }
    // Remember where the figure Position asks its drawing area to sit; once the
    // frontend reports where the window actually landed, nudgeFigureWindowToRequested
    // slides the window by the difference. A delta move needs no screen height,
    // chrome or toolbar height (they cancel), so one path serves every platform.
    if (width > 0 && height > 0) {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        m_figureRequestedPosition[handle] = { x, y };
    }
    pushJson("figure.window", nlohmann::json { { "handle", handle }, { "open", true } });
}
//=============================================================================
bool
GuiServer::nudgeFigureWindowToRequested(
    long long handle, double measuredX, double measuredBottom, int* settledX, int* settledBottom)
{
    int requestedX = 0;
    int requestedBottom = 0;
    size_t win = 0;
    bool hasRequest = false;
    bool pendingReveal = false;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        pendingReveal = m_figureHiddenAt.count(handle) != 0;
        auto req = m_figureRequestedPosition.find(handle);
        if (req != m_figureRequestedPosition.end()) {
            auto w = m_figureWindows.find(handle);
            if (w == m_figureWindows.end()) {
                m_figureRequestedPosition.erase(req);
                return false;
            }
            requestedX = req->second.first;
            requestedBottom = req->second.second;
            win = w->second;
            hasRequest = true;
        }
    }
    const double dX = requestedX - measuredX;
    const double dBottom = requestedBottom - measuredBottom;
    // Converged (within a couple pixels): stop nudging and forget the request.
    const bool converged = hasRequest && std::fabs(dX) <= 2.0 && std::fabs(dBottom) <= 2.0;
    if (converged) {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        m_figureRequestedPosition.erase(handle);
        // In place, give or take the pixel rounding of the display scaling: the
        // Position to keep is the requested one, not a value a pixel off.
        if (settledX != nullptr) {
            *settledX = requestedX;
        }
        if (settledBottom != nullptr) {
            *settledBottom = requestedBottom;
        }
    }
    if (!hasRequest || converged) {
        // The page only reports once it is sized, so a window opened hidden can
        // be shown now.
        if (pendingReveal) {
            postMainThreadTask([this, handle]() { revealFigureWindow(handle); });
        }
        return false;
    }
    postMainThreadTask([this, handle, win, dX, dBottom, pendingReveal]() {
        int gx = 0;
        int gy = 0;
        unsigned int gw = 0;
        unsigned int gh = 0;
        bool maximized = false;
        if (webui_get_window_geometry(win, &gx, &gy, &gw, &gh, &maximized) && !maximized) {
#ifdef _WIN32
            // webui geometry/position is physical pixels on Windows; the figure
            // Position (and so the delta) is logical, so scale by the window DPI.
            HWND hwnd = static_cast<HWND>(webui_get_hwnd(win));
            const UINT dpi = hwnd != nullptr ? GetDpiForWindow(hwnd) : 96;
            const double scale = (dpi > 0 ? static_cast<double>(dpi) : 96.0) / 96.0;
            int nx = gx + static_cast<int>(std::lround(dX * scale));
            int ny = gy - static_cast<int>(std::lround(dBottom * scale));
#else
            // GTK/macOS: webui geometry/position is in logical units, so the delta
            // applies directly. Top-down origin assumed (verify on macOS).
            int nx = gx + static_cast<int>(std::lround(dX));
            int ny = gy - static_cast<int>(std::lround(dBottom));
#endif
            nx = nx < 0 ? 0 : nx;
            ny = ny < 0 ? 0 : ny;
#ifdef _WIN32
            // webui_set_position is applied later by the WebView thread, after a resize
            // the page asks for meanwhile: move the window now, before what follows.
            if (hwnd != nullptr) {
                SetWindowPos(
                    hwnd, nullptr, nx, ny, 0, 0, SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE);
            } else {
                webui_set_position(
                    win, static_cast<unsigned int>(nx), static_cast<unsigned int>(ny));
            }
#else
            webui_set_position(win, static_cast<unsigned int>(nx), static_cast<unsigned int>(ny));
#endif
        }
        // The delta move puts the drawing area at its Position: show the window
        // only now, so it is never seen at its opening spot.
        if (pendingReveal) {
            revealFigureWindow(handle);
        }
    });
    // Not shown yet: this report is the opening spot, not a place to keep.
    return pendingReveal;
}
//=============================================================================
void
GuiServer::revealFigureWindow(long long handle)
{
    size_t win = 0;
    bool hidden = false;
    bool focus = false;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        if (m_figureHiddenAt.erase(handle) == 0) {
            return;
        }
        auto w = m_figureWindows.find(handle);
        if (w == m_figureWindows.end()) {
            return;
        }
        win = w->second;
        hidden = m_figureEngineHidden.count(handle) != 0;
        // Pages do not get ready in opening order: only the newest figure takes
        // the focus, so an older one shown later does not cover it.
        focus = !hidden && handle == m_newestFigureWindow;
    }
    // A figure with Visible off keeps its window hidden.
    webui_set_hidden(win, hidden);
    if (focus) {
        webui_focus(win);
    }
}
//=============================================================================
void
GuiServer::revealMainWindow()
{
    if (!m_mainWindowHidden.exchange(false)) {
        return;
    }
    webui_set_hidden(m_window, false);
    webui_focus(m_window);
}
//=============================================================================
void
GuiServer::revealFigureWindowsDue()
{
    // Safety net for figure windows opened hidden: show any whose page has not
    // reported its geometry in time (busy interpreter, page failed to load), so
    // a figure is never left hidden. Runs on the main thread.
    std::vector<long long> due;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        if (m_figureHiddenAt.empty()) {
            return;
        }
        const auto now = std::chrono::steady_clock::now();
        for (const auto& hidden : m_figureHiddenAt) {
            if (now - hidden.second >= FIGURE_REVEAL_TIMEOUT) {
                due.push_back(hidden.first);
            }
        }
    }
    for (long long handle : due) {
        revealFigureWindow(handle);
    }
}
//=============================================================================
void
GuiServer::requestFigureWindowPosition(long long handle, int x, int y, int width, int height)
{
    double measuredX = 0.0;
    double measuredBottom = 0.0;
    bool hasMeasurement = false;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        if (m_figureWindows.find(handle) == m_figureWindows.end()) {
            return;
        }
        m_figureRequestedPosition[handle] = { x, y };
        if (width > 0 && height > 0) {
            m_figureScriptedSize[handle] = { width, height };
        }
        auto geom = m_figureNativeGeometry.find(handle);
        if (geom != m_figureNativeGeometry.end()) {
            measuredX = geom->second[0];
            measuredBottom = geom->second[1];
            hasMeasurement = true;
        }
    }
    // Slide now from the last place the frontend reported; its next measurement
    // refines the move until the drawing area reaches the new Position.
    if (hasMeasurement) {
        nudgeFigureWindowToRequested(handle, measuredX, measuredBottom);
    }
}
//=============================================================================
bool
GuiServer::figureScriptedSize(long long handle, int* width, int* height) const
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    auto it = m_figureScriptedSize.find(handle);
    if (it == m_figureScriptedSize.end()) {
        return false;
    }
    *width = it->second.first;
    *height = it->second.second;
    return true;
}
//=============================================================================
void
GuiServer::forgetFigureScriptedSize(long long handle, int width, int height)
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    auto it = m_figureScriptedSize.find(handle);
    // a size the script gave since stays
    if (it != m_figureScriptedSize.end() && it->second.first == width
        && it->second.second == height) {
        m_figureScriptedSize.erase(it);
    }
}
//=============================================================================
void
GuiServer::closeFigureWindow(long long handle)
{
    // Dock action: unregister the window, tell the desktop to re-dock, and tear
    // the native window down (webui_close alone leaves a WebView window on
    // screen; webui_destroy is required).
    postWindowLifetimeTask([this, handle]() {
        size_t win = 0;
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            auto it = m_figureWindows.find(handle);
            if (it == m_figureWindows.end()) {
                return;
            }
            win = it->second;
            m_windowFigure.erase(win);
            m_figureWindows.erase(it);
        }
        pushJson("figure.window",
            nlohmann::json { { "handle", handle }, { "open", false }, { "reason", "dock" } });
        webui_close(win);
        webui_destroy(win);
    });
}
//=============================================================================
void
GuiServer::discardFigureWindow(long long handle)
{
    // The figure is gone: no re-dock notification. The window leaves the screen
    // at once; its teardown blocks for tens of milliseconds, so it runs later,
    // when nothing else waits (drainMainThreadTasks).
    size_t win = 0;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        auto it = m_figureWindows.find(handle);
        if (it != m_figureWindows.end()) {
            win = it->second;
            m_windowFigure.erase(win);
            m_figureWindows.erase(it);
            m_figureHiddenAt.erase(handle);
            m_retiredWindows.insert(win);
        }
    }
    if (win != 0) {
        postMainThreadTask([this, win]() {
            webui_set_hidden(win, true);
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            m_windowTeardowns.push_back(win);
        });
        return;
    }
    // No window yet: its creation may still be queued, so the teardown is
    // queued behind it.
    postWindowLifetimeTask([this, handle]() {
        size_t queuedWin = 0;
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            // A creation queued before the figure was destroyed may have deferred it.
            m_figureWindowDeferred.erase(handle);
            auto it = m_figureWindows.find(handle);
            if (it == m_figureWindows.end()) {
                return;
            }
            queuedWin = it->second;
            m_windowFigure.erase(queuedWin);
            m_figureWindows.erase(it);
            m_figureHiddenAt.erase(handle);
        }
        webui_close(queuedWin);
        webui_destroy(queuedWin);
    });
}
//=============================================================================
void
GuiServer::setFigureWindowVisible(long long handle, bool visible)
{
    bool openDeferred = false;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        // Recorded at once, in the order the engine changes it, even before the window
        // exists: a window still queued then opens hidden, or not at all.
        if (visible) {
            m_figureEngineHidden.erase(handle);
            openDeferred = m_figureWindowDeferred.count(handle) != 0;
        } else {
            m_figureEngineHidden.insert(handle);
        }
    }
    if (openDeferred) {
        // Called on the interpreter thread: the figure Position is read in place, so
        // the window opens where the figure is now, not where it was created.
        int x = 0;
        int y = 0;
        int width = 0;
        int height = 0;
        if (m_dispatcher != nullptr) {
            m_dispatcher->getFigurePosition(handle, &x, &y, &width, &height);
        }
        openFigureWindow(handle, x, y, width, height);
    }
    postMainThreadTask([this, handle, visible]() {
        size_t win = 0;
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            auto it = m_figureWindows.find(handle);
            if (it == m_figureWindows.end()) {
                return;
            }
            // Not shown yet, still being placed: revealFigureWindow applies it.
            if (m_figureHiddenAt.count(handle) != 0) {
                return;
            }
            win = it->second;
        }
        // Cross-platform via the WebUI hide/show patch (Win32 ShowWindow, GTK
        // gtk_widget_hide/show, macOS orderOut/makeKeyAndOrderFront).
        webui_set_hidden(win, !visible);
    });
}
//=============================================================================
void
GuiServer::setFigureWindowFullScreen(long long handle, bool fullScreen)
{
    postMainThreadTask([this, handle, fullScreen]() {
        size_t win = 0;
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            // Remembered even before the window exists: it then opens in full screen.
            if (fullScreen) {
                m_figureFullScreen.insert(handle);
            } else {
                m_figureFullScreen.erase(handle);
            }
            auto it = m_figureWindows.find(handle);
            if (it == m_figureWindows.end()) {
                return;
            }
            win = it->second;
        }
        webui_set_fullscreen(win, fullScreen);
    });
}
//=============================================================================
void
GuiServer::setFigureWindowClientSize(
    long long handle, int clientWidth, int clientHeight, double shiftX, double shiftY)
{
    if (clientWidth <= 0 || clientHeight <= 0) {
        return;
    }
    postMainThreadTask([this, handle, clientWidth, clientHeight, shiftX, shiftY]() {
        size_t win = 0;
        {
            std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
            auto it = m_figureWindows.find(handle);
            if (it == m_figureWindows.end()) {
                return;
            }
            win = it->second;
        }
        // Windows: grow the outer window by its chrome. Elsewhere webui_set_size
        // sizes the client area (GTK resize, macOS setContentSize).
#ifdef _WIN32
        matchFigureWindowClientSize(win, clientWidth, clientHeight, shiftX, shiftY);
#else
        webui_set_size(
            win, static_cast<unsigned int>(clientWidth), static_cast<unsigned int>(clientHeight));
        // The same slide as nudgeFigureWindowToRequested: logical units, top-down origin.
        int gx = 0;
        int gy = 0;
        unsigned int gw = 0;
        unsigned int gh = 0;
        bool maximized = false;
        if ((shiftX != 0.0 || shiftY != 0.0)
            && webui_get_window_geometry(win, &gx, &gy, &gw, &gh, &maximized) && !maximized) {
            const int nx = gx + static_cast<int>(std::lround(shiftX));
            const int ny = gy + static_cast<int>(std::lround(shiftY));
            webui_set_position(win, static_cast<unsigned int>(nx < 0 ? 0 : nx),
                static_cast<unsigned int>(ny < 0 ? 0 : ny));
        }
#endif
    });
}
//=============================================================================
void
GuiServer::closeAllFigureWindows()
{
    std::map<long long, size_t> snapshot;
    std::deque<size_t> retired;
    {
        std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
        snapshot.swap(m_figureWindows);
        m_windowFigure.clear();
        m_figureWindowDeferred.clear();
        retired.swap(m_windowTeardowns);
        if (m_warmWindow != 0) {
            retired.push_back(m_warmWindow);
            m_warmWindow = 0;
        }
    }
    for (const auto& kv : snapshot) {
        webui_close(kv.second);
        webui_destroy(kv.second);
    }
    for (size_t win : retired) {
        destroyRetiredWindow(win);
    }
}
//=============================================================================
bool
GuiServer::figureWindowCloseHandler(size_t window)
{
    // The user closed the native figure window: close the figure itself. The dock
    // path (closeFigureWindow) unregisters the window first, so it never gets here.
    GuiServer* server = s_activeServer.load();
    if (server == nullptr) {
        return true;
    }
    long long handle = -1;
    {
        std::lock_guard<std::mutex> lock(server->m_figureWindowsMutex);
        auto it = server->m_windowFigure.find(window);
        if (it != server->m_windowFigure.end()) {
            handle = it->second;
            server->m_figureWindows.erase(handle);
            server->m_windowFigure.erase(it);
        }
    }
    if (handle >= 0) {
        server->pushJson("figure.window",
            nlohmann::json { { "handle", handle }, { "open", false }, { "reason", "close" } });
    }
    return true;
}
//=============================================================================
void
GuiServer::setEngineReady()
{
    m_engineReady.store(true);
}
//=============================================================================
void
GuiServer::ensureUiHtmlFileHandler()
{
    static bool installed = false;
    if (installed || m_window == 0) {
        return;
    }
    // Serves the pages of uihtml components under /uihtml/ and declines every
    // other path, so the frontend keeps being served from the root folder.
    webui_set_file_handler_window(m_window, UiHtmlFileHandler);
    installed = true;
}
//=============================================================================
// Prefix of every binary message: magic, RPC frame id (0 for a pushed frame), figure
// handle, push sequence number to acknowledge, and four reserved bytes.
static std::string
binaryFrameEnvelope(
    uint32_t rpcFrameId, long long handle, uint32_t sequence, const char* frame, size_t length)
{
    const int64_t figure = static_cast<int64_t>(handle);
    const uint32_t reserved = 0;
    std::string bytes;
    bytes.reserve(24 + length);
    bytes.append("NLB1", 4);
    bytes.append(reinterpret_cast<const char*>(&rpcFrameId), sizeof(rpcFrameId));
    bytes.append(reinterpret_cast<const char*>(&figure), sizeof(figure));
    bytes.append(reinterpret_cast<const char*>(&sequence), sizeof(sequence));
    bytes.append(reinterpret_cast<const char*>(&reserved), sizeof(reserved));
    bytes.append(frame, length);
    return bytes;
}
//=============================================================================
bool
GuiServer::figureEngineHidden(long long handle) const
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    return m_figureEngineHidden.count(handle) != 0;
}
//=============================================================================
bool
GuiServer::figureWindowDeferred(long long handle) const
{
    std::lock_guard<std::mutex> lock(m_figureWindowsMutex);
    return m_figureWindowDeferred.count(handle) != 0;
}
//=============================================================================
// How long the export page may take to load, then to draw one picture, and how many times
// a picture is asked for. A machine without GPU and under load can be slow at both. A page
// that is not ready after the first wait is replaced by a new window, given the second wait.
static constexpr std::chrono::milliseconds EXPORT_PAGE_READY_TIMEOUT(25000);
static constexpr std::chrono::milliseconds EXPORT_PAGE_SECOND_TIMEOUT(35000);
static constexpr std::chrono::milliseconds EXPORT_CAPTURE_TIMEOUT(30000);
static constexpr int EXPORT_CAPTURE_ATTEMPTS = 2;
//=============================================================================
bool
GuiServer::captureFigure(const WebFigureCaptureRequest& request, std::string& image)
{
    // A host without pages has nothing to draw with.
    if (m_launchOptions.headlessRpc || m_shuttingDown.load() || request.frame == nullptr
        || request.frameLength <= 0) {
        return false;
    }
    if (m_engineReady.load() && !m_launchAttempted.load()) {
        startListening();
    }
    if (!m_listening.load()) {
        return false;
    }
    std::unique_lock<std::mutex> lock(m_captureMutex);
    bool headless = request.headless || m_headlessOnly || m_exportFallbackHeadless;
    // A connected browser desktop can draw only while a page is attached.
    bool desktopDraws = m_launchOptions.serverMode && !headless;
    if (m_exportWindowRequested && m_exportWindowHeadless != headless) {
        const size_t stale = m_exportWindow;
        m_exportWindow = 0;
        m_exportWindowRequested = false;
        m_exportPageReady = false;
        m_exportPageFailed = false;
        m_exportRoleAsked = false;
        postWindowLifetimeTask([this, stale]() { destroyExportWindowOnMainThread(stale); });
    }
    if (!desktopDraws && !m_exportWindowRequested) {
        m_exportWindowRequested = true;
        m_exportWindowHeadless = headless;
        m_exportPageFailed = false;
        postWindowLifetimeTask([this, headless]() { openExportWindowOnMainThread(headless); });
    }
    auto pageReady = [this, &desktopDraws]() {
        return desktopDraws ? m_desktopExportReady : (m_exportPageReady || m_exportPageFailed);
    };
    auto pageReadyTimeout = headless ? std::chrono::milliseconds(10000) : EXPORT_PAGE_READY_TIMEOUT;
    bool ready = waitForExportPage(lock, pageReadyTimeout, pageReady)
        && (desktopDraws ? m_desktopExportReady : m_exportPageReady);
    if (!ready && !headless && !m_shuttingDown.load()) {
        // A native page that cannot start should not block all raster exports.
        // Keep the normal path unchanged until it has actually failed.
        const size_t stale = m_exportWindow;
        std::fprintf(stderr,
            "Nelson figure export: interactive page not ready; trying headless Chromium.\n");
        std::fflush(stderr);
        m_exportWindow = 0;
        m_exportPageReady = false;
        m_exportPageFailed = false;
        m_exportRoleAsked = false;
        m_exportWindowRequested = true;
        m_exportWindowHeadless = true;
        headless = true;
        desktopDraws = false;
        postWindowLifetimeTask([this, stale]() {
            destroyExportWindowOnMainThread(stale);
            openExportWindowOnMainThread(true);
        });
        pageReadyTimeout = std::chrono::milliseconds(15000);
        ready = waitForExportPage(lock, pageReadyTimeout, pageReady) && m_exportPageReady;
        if (ready) {
            m_exportFallbackHeadless = true;
        }
    }
    if (!ready && !desktopDraws && !m_shuttingDown.load()) {
        // The window or its page did not come up. Retry once even if the headless
        // page reported a startup failure: a new browser process may recover.
        const size_t stale = m_exportWindow;
        std::fprintf(stderr,
            "Nelson figure export: page not ready after %lld ms (window %zu, role asked: %s), "
            "opening a new window.\n",
            static_cast<long long>(pageReadyTimeout.count()), stale,
            m_exportRoleAsked ? "yes" : "no");
        std::fflush(stderr);
        m_exportWindow = 0;
        m_exportPageReady = false;
        m_exportPageFailed = false;
        m_exportRoleAsked = false;
        m_exportWindowRequested = true;
        postWindowLifetimeTask([this, stale, headless]() {
            destroyExportWindowOnMainThread(stale);
            openExportWindowOnMainThread(headless);
        });
        ready = waitForExportPage(lock,
                    headless ? std::chrono::milliseconds(15000) : EXPORT_PAGE_SECOND_TIMEOUT,
                    pageReady)
            && m_exportPageReady;
    }
    if (!ready) {
        if (!desktopDraws) {
            std::fprintf(stderr,
                "Nelson figure export: page still not ready (window %zu, role asked: %s).\n",
                m_exportWindow, m_exportRoleAsked ? "yes" : "no");
            std::fflush(stderr);
        }
        // The window never came up: the next capture tries again.
        if (!desktopDraws && m_exportWindow == 0) {
            m_exportWindowRequested = false;
        }
        return false;
    }
    // A picture the page did not answer in time is asked for again; a late answer to the
    // first request finds no capture under its id and is dropped.
    for (int attempt = 0; attempt < EXPORT_CAPTURE_ATTEMPTS && !m_shuttingDown.load(); ++attempt) {
        const size_t window = desktopDraws ? m_window : m_exportWindow;
        if (window == 0) {
            break;
        }
        const uint32_t id = ++m_captureId;
        m_captures[id] = FigureCapture();
        lock.unlock();
        // The frame travels first, under an id the page then reads in the request.
        uint32_t frameId = ++m_binaryRpcFrameId;
        if (frameId == 0) {
            frameId = ++m_binaryRpcFrameId;
        }
        enqueueRawFrame(binaryFrameEnvelope(
                            frameId, 0, 0, request.frame, static_cast<size_t>(request.frameLength)),
            window);
        pushJsonToWindow(window, "export.capture",
            nlohmann::json { { "id", id }, { "frame", frameId }, { "width", request.width },
                { "height", request.height }, { "outputWidth", request.outputWidth },
                { "outputHeight", request.outputHeight }, { "pixelRatio", request.pixelRatio },
                { "sceneOnly", request.sceneOnly } });
        lock.lock();
        const auto captureTimeout
            = headless ? std::chrono::milliseconds(15000) : EXPORT_CAPTURE_TIMEOUT;
        waitForExportPage(lock, captureTimeout, [this, id]() { return m_captures[id].done; });
        const bool answered = m_captures[id].done;
        const bool ok = answered && m_captures[id].ok;
        if (ok) {
            image = std::move(m_captures[id].image);
        }
        m_captures.erase(id);
        // An answer, even a failed one, is final: only silence is worth a second request.
        if (answered) {
            return ok;
        }
        std::fprintf(stderr, "Nelson figure export: picture %u not answered after %lld ms.\n", id,
            static_cast<long long>(captureTimeout.count()));
        std::fflush(stderr);
        if (attempt + 1 < EXPORT_CAPTURE_ATTEMPTS && !m_shuttingDown.load()) {
            const size_t stale = m_exportWindow;
            std::fprintf(stderr,
                "Nelson figure export: replacing unresponsive window %zu before retrying.\n",
                stale);
            std::fflush(stderr);
            m_exportWindow = 0;
            m_exportPageReady = false;
            m_exportPageFailed = false;
            m_exportRoleAsked = false;
            m_exportWindowRequested = true;
            if (!headless) {
                headless = true;
                desktopDraws = false;
            }
            m_exportWindowHeadless = headless;
            postWindowLifetimeTask([this, stale, headless]() {
                destroyExportWindowOnMainThread(stale);
                openExportWindowOnMainThread(headless);
            });
            if (!waitForExportPage(lock,
                    headless ? std::chrono::milliseconds(15000) : EXPORT_PAGE_SECOND_TIMEOUT,
                    pageReady)
                || !m_exportPageReady) {
                if (m_exportWindow == 0) {
                    m_exportWindowRequested = false;
                }
                return false;
            }
            if (headless) {
                m_exportFallbackHeadless = true;
            }
        }
    }
    return false;
}
//=============================================================================
bool
GuiServer::waitForExportPage(std::unique_lock<std::mutex>& lock, std::chrono::milliseconds timeout,
    const std::function<bool()>& done)
{
    const auto deadline = std::chrono::steady_clock::now() + timeout;
    while (!done()) {
        if (m_shuttingDown.load() || std::chrono::steady_clock::now() >= deadline) {
            return false;
        }
        // Before the first pump the caller is the interpreter thread, which is the one.
        if (m_launchOptions.figuresOnly
            && (m_pumpThread == std::thread::id() || std::this_thread::get_id() == m_pumpThread)) {
            // No event loop here: this thread serves the windows while it waits.
            lock.unlock();
            processMainThreadEvents();
            lock.lock();
            m_captureCv.wait_for(lock, std::chrono::milliseconds(1), done);
        } else {
            m_captureCv.wait_for(lock, std::chrono::milliseconds(20), done);
        }
    }
    return true;
}
//=============================================================================
void
GuiServer::openExportWindowOnMainThread(bool headless)
{
    {
        std::lock_guard<std::mutex> lock(m_captureMutex);
        if (!m_exportWindowRequested || m_exportWindowHeadless != headless) {
            return;
        }
    }
    const size_t win = webui_new_window();
    if (win != 0) {
        webui_set_root_folder(win, m_rootUtf8.c_str());
        webui_bind(win, "rpc", rpcCallback);
        webui_set_close_handler_wv(win, exportWindowCloseHandler);
        if (!headless) {
            webui_set_size(win, 320, 240);
            // Never shown where the window system allows a hidden open.
            webui_set_hide(win, true);
        }
    }
    {
        std::lock_guard<std::mutex> lock(m_captureMutex);
        m_exportWindow = win;
    }
    if (win == 0) {
        return;
    }
    WebUiConfigScope waitForConnection(show_wait_connection, false);
    bool started = false;
    if (headless) {
        const char* url = webui_start_server(win, "figure.html");
        if (url != nullptr && url[0] != '\0') {
            if (!m_exportBrowser) {
                m_exportBrowser = std::make_unique<HeadlessFigureBrowser>();
            }
            started = m_exportBrowser->start(url);
        }
    } else {
        started = webui_show_wv(win, "figure.html");
    }
    if (!started) {
        {
            std::lock_guard<std::mutex> lock(m_captureMutex);
            m_exportWindow = 0;
            m_exportWindowRequested = false;
            m_exportPageFailed = true;
        }
        m_captureCv.notify_all();
        webui_set_close_handler_wv(win, nullptr);
        webui_close(win);
        webui_destroy(win);
    }
}
//=============================================================================
void
GuiServer::destroyExportWindowOnMainThread(size_t window)
{
    if (m_exportBrowser) {
        m_exportBrowser->stop();
    }
    if (window != 0) {
        webui_set_close_handler_wv(window, nullptr);
        webui_close(window);
        webui_destroy(window);
    }
}
//=============================================================================
bool
GuiServer::exportWindowCloseHandler(size_t window)
{
    GuiServer* server = s_activeServer.load();
    if (server != nullptr) {
        std::lock_guard<std::mutex> lock(server->m_captureMutex);
        if (server->m_exportWindow == window) {
            // Closed by hand: the next capture opens a new one.
            server->m_exportWindow = 0;
            server->m_exportWindowRequested = false;
            server->m_exportPageReady = false;
            server->m_exportRoleAsked = false;
        }
    }
    return true;
}
//=============================================================================
bool
GuiServer::handleExportRpc(
    const std::string& method, const nlohmann::json& request, size_t window, nlohmann::json& reply)
{
    const bool roleRequest = method == "client.role";
    if (!roleRequest && method != "export.ready" && method != "export.result") {
        return false;
    }
    std::unique_lock<std::mutex> lock(m_captureMutex);
    const bool desktopPage = m_launchOptions.serverMode && window == m_window && window != 0;
    if (roleRequest && desktopPage) {
        return false;
    }
    if (!desktopPage && (window != m_exportWindow || window == 0)) {
        return false;
    }
    if (roleRequest) {
        m_exportRoleAsked = true;
        reply = { { "result", { { "role", "export" } } } };
        return true;
    }
    reply = { { "result", { { "ok", true } } } };
    if (method == "export.ready") {
        (desktopPage ? m_desktopExportReady : m_exportPageReady) = true;
        m_exportPageFailed = false;
    } else {
        const nlohmann::json params = request.value("params", nlohmann::json::object());
        const auto found = m_captures.find(params.value("id", 0u));
        if (found != m_captures.end()) {
            found->second.done = true;
            found->second.ok = params.value("ok", false);
            if (found->second.ok) {
                found->second.image = params.value("image", std::string());
                found->second.ok = !found->second.image.empty();
            }
        }
    }
    lock.unlock();
    m_captureCv.notify_all();
    return true;
}
//=============================================================================
bool
GuiServer::nativeDialogOwner(size_t window, void*& owner) const
{
    owner = nullptr;
    if (m_launchResult.mode != WebUiLaunchMode::WebView) {
        return false;
    }
    const size_t shown = window != 0 ? window : m_window;
    owner = shown != 0 ? webui_get_hwnd(shown) : nullptr;
    return true;
}
//=============================================================================
// {available, canceled, path} for fs.dialog.native: the chooser starts in the folder
// its history key remembers, and remembers the folder chosen.
static nlohmann::json
nativeFileDialogReply(const nlohmann::json& params, void* owner)
{
    const std::string mode = params.value("mode", std::string("open"));
    std::wstring key = utf8_to_wstring(params.value("historyKey", std::string()));
    if (key.rfind(L"desktop.", 0) != 0) {
        key = mode == "dir" ? L"desktop.directory" : L"desktop." + utf8_to_wstring(mode);
    }
    std::error_code ec;
    const std::filesystem::path current = std::filesystem::current_path(ec);
    const std::wstring directory
        = resolveDialogDirectory(key, utf8_to_wstring(params.value("defaultPath", std::string())),
            ec ? std::wstring() : current.wstring());
    std::vector<std::wstring> filters;
    const auto listed = params.find("filters");
    if (listed != params.end() && listed->is_array()) {
        for (const auto& filter : *listed) {
            if (filter.is_string()) {
                filters.push_back(utf8_to_wstring(filter.get<std::string>()));
            }
        }
    }
    std::wstring selected;
    const NativeFileDialogOutcome outcome = nativeFileDialog(owner, mode,
        utf8_to_wstring(params.value("title", std::string())), directory,
        utf8_to_wstring(params.value("suggestedName", std::string())), filters, selected);
    if (outcome == NativeFileDialogOutcome::Unavailable) {
        return { { "available", false }, { "reason", "native_dialog_unavailable" } };
    }
    if (outcome == NativeFileDialogOutcome::Canceled) {
        return { { "available", true }, { "canceled", true } };
    }
    const std::filesystem::path chosen(selected);
    setDialogDirectory(key, mode == "dir" ? chosen.wstring() : chosen.parent_path().wstring());
    return { { "available", true }, { "canceled", false }, { "path", wstring_to_utf8(selected) } };
}
//=============================================================================
} // namespace Nelson
//=============================================================================
