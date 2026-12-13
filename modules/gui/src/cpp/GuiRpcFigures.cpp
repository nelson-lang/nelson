//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <limits>
#include "GuiRpc.hpp"
#include "ExamplesBridge.hpp"
#include "ExamplesCatalogHost.hpp"
#include "WebToolsHost.hpp"
#include "UiHtmlFileHandler.hpp"
#include "GuiJson.hpp"
#include "GuiServer.hpp"
#include "GuiTerminal.hpp"
#include "MainThreadTaskQueue.hpp"
#include "GuiPreferences.hpp"
#include "CompleterHelper.hpp"
#include "NelsonConfiguration.hpp"
#include "WebDesktopBridge.hpp"
#include "RecentDirectories.hpp"
#include "DialogDirectories.hpp"
#include "ModulesManager.hpp"
#include "DynamicLibrary.hpp"
#include "characters_encoding.hpp"
#include "Evaluator.hpp"
#include "Context.hpp"
#include "Scope.hpp"
#include "ArrayOf.hpp"
#include "ClassToString.hpp"
#include "NelsonHistory.hpp"
#include "HistoryManager.hpp"
#include "SystemCommand.hpp"
#include "GuiDialogProvider.hpp"
#include "DebugStack.hpp"
#include "PositionScript.hpp"
#include "EvaluateCommand.hpp"
#include "CodeAnalyzer.hpp"
#include "PathFunctionIndexerManager.hpp"
#include "Profiler.hpp"
#include "PackageUpdatesCount.hpp"
#include "Nelson_VERSION.h"
#include <string>
#include <vector>
#include <filesystem>
#include <algorithm>
#include <fstream>
#include <sstream>
//=============================================================================
namespace Nelson {
static const char*
figureWindowStyleName(int style)
{
    switch (style) {
    case 2:
        return "docked";
    case 1:
        return "modal";
    case 3:
        return "alwaysontop";
    default:
        return "normal";
    }
}
//=============================================================================
nlohmann::json
GuiRpc::figureList()
{
    nlohmann::json figures = nlohmann::json::array();
    if (!ensureGraphicsBridge() || m_listFiguresFn == nullptr) {
        return { { "figures", figures } };
    }
    std::vector<long long> handles(256);
    std::vector<int> styles(256, 0);
    std::vector<std::string> titles(256);
    int count = 0;
    // Graphics objects live on the interpreter thread; one hop reads everything.
    runOnInterpreterThread([&] {
        count = m_listFiguresFn(handles.data(), static_cast<int>(handles.size()));
        for (int i = 0; i < count; ++i) {
            if (m_getWindowStyleFn != nullptr) {
                styles[i] = m_getWindowStyleFn(handles[i]);
            }
            if (m_getFigureTitleFn != nullptr) {
                char buffer[512];
                m_getFigureTitleFn(handles[i], buffer, static_cast<int>(sizeof(buffer)));
                titles[i] = buffer;
            }
        }
    });
    // Figures a Notebook cell owns stay hidden from figure.list, otherwise the
    // desktop reconcile would open them as panels.
    const bool capturing = (m_server != nullptr) && m_server->inlineFigureCaptureActive();
    for (int i = 0; i < count; ++i) {
        if (m_server != nullptr && m_server->isNotebookFigure(handles[i])) {
            continue;
        }
        if (capturing && !m_server->isInlineBaselineFigure(handles[i])) {
            continue;
        }
        const std::string title
            = titles[i].empty() ? "Figure " + std::to_string(handles[i] + 1) : titles[i];
        figures.push_back({ { "handle", handles[i] }, { "title", title },
            { "windowStyle", figureWindowStyleName(styles[i]) } });
    }
    return { { "figures", figures } };
}
//=============================================================================
nlohmann::json
GuiRpc::figureClose(const nlohmann::json& params)
{
    if (!ensureGraphicsBridge() || m_closeFigureFn == nullptr) {
        throw std::runtime_error("graphics not available");
    }
    const long long handle = params.value("handle", 0LL);
    bool ok = false;
    runOnInterpreterThread([&] { ok = m_closeFigureFn(handle); });
    if (!ok) {
        throw std::runtime_error("figure " + std::to_string(handle) + " not available");
    }
    return { { "handle", handle }, { "ok", true } };
}
//=============================================================================
nlohmann::json
GuiRpc::figureGetImage(const nlohmann::json& params)
{
    if (!ensureGraphicsBridge() || m_renderPngFn == nullptr) {
        throw std::runtime_error("graphics not available");
    }
    const long long handle = params.value("handle", 0LL);
    std::string base64;
    bool ok = false;
    runOnInterpreterThread([&] {
        ok = m_renderPngFn(
            handle,
            [](void* ctx, const char* data, int len) {
                static_cast<std::string*>(ctx)->assign(data, static_cast<size_t>(len));
            },
            &base64);
    });
    if (!ok) {
        throw std::runtime_error("figure " + std::to_string(handle) + " not available");
    }
    return {
        { "handle", handle },
        { "image", "data:image/png;base64," + base64 },
        { "width", 0 },
        { "height", 0 },
    };
}
//=============================================================================
nlohmann::json
GuiRpc::figureSaveAs(const nlohmann::json& params)
{
    if (!ensureGraphicsBridge() || m_saveFigureFn == nullptr) {
        throw std::runtime_error("figure export not available");
    }
    const long long handle = params.value("handle", 0LL);
    const std::string path = params.value("path", std::string());
    if (path.empty()) {
        throw std::runtime_error("no output path");
    }
    bool ok = false;
    runOnInterpreterThread([&] { ok = m_saveFigureFn(handle, path.c_str()); });
    if (!ok) {
        throw std::runtime_error("could not save figure to '" + path + "'");
    }
    return { { "ok", true }, { "path", path } };
}
//=============================================================================
nlohmann::json
GuiRpc::figureGetDisplayList(const nlohmann::json& params)
{
    if (!ensureGraphicsBridge() || m_displayListFn == nullptr) {
        throw std::runtime_error("native figure rendering not available");
    }
    // A "softwareFallback" parameter is accepted and has no effect.
    const long long handle = params.value("handle", 0LL);
    const bool compact = false;
    return figureFrameReply(handle, compact, params.value("binary", false));
}
//=============================================================================
nlohmann::json
GuiRpc::figureFrameReply(long long handle, bool compact, bool binary)
{
    // Same bits as NLS_WEB_FRAME_* in the graphics module.
    constexpr int FRAME_COMPACT = 2;
    constexpr int FRAME_BINARY = 4;
    constexpr int FRAME_LIVE = 32;
    auto assignSink = [](void* ctx, const char* data, int len) {
        static_cast<std::string*>(ctx)->assign(data, static_cast<size_t>(len));
    };
    const int baseFlags = (compact ? FRAME_COMPACT : 0) | FRAME_LIVE;
    if (binary && m_renderFrameFn != nullptr) {
        std::string frame;
        bool rendered = false;
        runOnInterpreterThread([&] {
            rendered = m_renderFrameFn(handle, baseFlags | FRAME_BINARY, assignSink, &frame);
        });
        if (!rendered) {
            throw std::runtime_error("figure " + std::to_string(handle) + " not available");
        }
        const uint32_t frameId = m_server->sendBinaryRpcFrame(handle, frame);
        if (frameId != 0) {
            // A full frame just reached the page: its push window starts fresh.
            if (!compact) {
                m_server->resetFigureFrameCredit(handle);
            }
            return { { "handle", handle }, { "binaryFrame", frameId } };
        }
    }
    RenderDisplayListFn renderFn = m_displayListFn;
    if (compact && m_displayListInteractiveFrameFn != nullptr) {
        renderFn = m_displayListInteractiveFrameFn;
    }
    std::string json;
    bool ok = false;
    runOnInterpreterThread([&] { ok = renderFn(handle, assignSink, &json); });
    if (!ok) {
        throw std::runtime_error("figure " + std::to_string(handle) + " not available");
    }
    nlohmann::json dl = nlohmann::json::parse(json, nullptr, false);
    if (dl.is_discarded()) {
        throw std::runtime_error("malformed display list");
    }
    dl["handle"] = handle;
    return dl;
}
//=============================================================================
nlohmann::json
GuiRpc::figureSetView(const nlohmann::json& params)
{
    if (params.contains("historyGroup")) {
        auto request = params;
        request["action"] = "view";
        return figureAction({ { "handle", params.at("handle") }, { "request", request } })
            .at("displayList");
    }
    if (!ensureGraphicsBridge() || m_setAxesViewFn == nullptr) {
        throw std::runtime_error("native figure rendering not available");
    }
    const long long handle = params.value("handle", 0LL);
    // axesHandle > 0 rotates a single subplot; 0 rotates every axes together.
    const long long axesHandle = params.value("axesHandle", 0LL);
    const double azimuth = params.value("azimuth", 0.0);
    const double elevation = params.value("elevation", 0.0);
    // A "softwareFallback" parameter is accepted and has no effect.
    const bool compactView = params.value("compactView", false);
    bool ok = false;
    runOnInterpreterThread([&] { ok = m_setAxesViewFn(handle, axesHandle, azimuth, elevation); });
    if (!ok) {
        throw std::runtime_error("figure " + std::to_string(handle) + " has no axes to rotate");
    }
    if (compactView && m_displayListInteractiveFrameFn != nullptr
        && m_markViewOnlyFrameFn != nullptr) {
        runOnInterpreterThread([&] { m_markViewOnlyFrameFn(handle); });
        try {
            const bool compact = true;
            return figureFrameReply(handle, compact, params.value("binary", false));
        } catch (const std::runtime_error&) {
            // Fall back to the full display list below.
        }
    }
    // Re-rendered display list in the same round-trip keeps rotation responsive.
    return figureGetDisplayList(params);
}
//=============================================================================
nlohmann::json
GuiRpc::figureSetSize(const nlohmann::json& params)
{
    if (!ensureGraphicsBridge() || m_setFigureSizeFn == nullptr) {
        throw std::runtime_error("native figure rendering not available");
    }
    const long long handle = params.value("handle", 0LL);
    const int width = params.value("width", 0);
    const int height = params.value("height", 0);
    // The page measured its canvas against the frame it had (baseWidth x baseHeight). When
    // the script resized the figure since, that measure is stale: applying it would undo
    // the script and raise SizeChangedFcn twice. The page converges on the frame returned.
    const int baseWidth = params.value("baseWidth", 0);
    const int baseHeight = params.value("baseHeight", 0);
    // A hidden figure has no window on screen: what its page measures there says nothing
    // about the figure, which keeps the size its script gave it.
    const bool hidden = m_server != nullptr && m_server->figureEngineHidden(handle);
    // The window learns that the figure is hidden through a queued task: the page can
    // report its size first, so the figure's own Visible decides too. A notebook figure
    // is drawn inline whatever its Visible.
    const bool checkVisible = m_isFigureVisibleFn != nullptr
        && (m_server == nullptr || !m_server->isNotebookFigure(handle));
    bool ok = false;
    runOnInterpreterThread([&] {
        const bool stale = baseWidth > 0 && baseHeight > 0 && m_isFigureSizeFn != nullptr
            && !m_isFigureSizeFn(handle, baseWidth, baseHeight);
        const bool engineHidden = checkVisible && !m_isFigureVisibleFn(handle);
        ok = hidden || engineHidden || stale || m_setFigureSizeFn(handle, width, height);
    });
    if (!ok) {
        throw std::runtime_error("figure " + std::to_string(handle) + " could not be resized");
    }
    return figureGetDisplayList(params);
}
//=============================================================================
nlohmann::json
GuiRpc::graphicsSetRendererInfo(const nlohmann::json& params)
{
    // The page reports the renderer that draws the figures (WebGL, or a 2D canvas), for
    // rendererinfo. Stored under a lock: no interpreter round-trip needed.
    if (!ensureGraphicsBridge() || m_setRendererInfoFn == nullptr) {
        return { { "ok", false } };
    }
    auto text = [&params](const char* key) {
        const auto it = params.find(key);
        return it != params.end() && it->is_string() ? it->get<std::string>() : std::string();
    };
    const std::string renderer = text("graphicsRenderer");
    const std::string vendor = text("vendor");
    const std::string version = text("version");
    const std::string device = text("rendererDevice");
    const std::string level = text("hardwareSupportLevel");
    const auto smoothing = params.find("supportsGraphicsSmoothing");
    m_setRendererInfoFn(renderer.c_str(), vendor.c_str(), version.c_str(), device.c_str(),
        level.c_str(),
        smoothing != params.end() && smoothing->is_boolean() && smoothing->get<bool>(),
        params.value("maxTextureSize", 0), params.value("maxFrameBufferSize", 0));
    return { { "ok", true } };
}
//=============================================================================
nlohmann::json
GuiRpc::figureSetPosition(const nlohmann::json& params)
{
    // A native figure window was moved/resized: write back the Position property.
    if (!ensureGraphicsBridge() || m_setFigurePositionFn == nullptr) {
        return { { "ok", false } };
    }
    const long long handle = params.value("handle", 0LL);
    const int x = params.value("x", 0);
    const int y = params.value("y", 0);
    const int width = params.value("width", 0);
    const int height = params.value("height", 0);
    // The size of the frame the page showed when it measured.
    const int baseWidth = params.value("baseWidth", 0);
    const int baseHeight = params.value("baseHeight", 0);
    // The page gave its window the size of the figure around a drawing area that kept
    // its place: what it measures there is the rounding of the display scale.
    const bool originKept = params.value("originKept", false);
    // The frontend measured where the drawing area really is on screen: slide
    // the window toward the figure Position recorded at open (x is the left
    // edge, y the bottom edge).
    int positionX = x;
    int positionY = y;
    if (m_server->nudgeFigureWindowToRequested(handle, x, y, &positionX, &positionY)) {
        // Opening spot of a window not shown yet, about to be moved to the
        // figure Position: not a geometry to keep or write back.
        return { { "ok", true } };
    }
    // Keep the measurement so nelson.graphics.internal.figureNativeGeometry can read the native
    // window the engine host (headless in web mode) no longer owns.
    m_server->setFigureNativeGeometry(handle, x, y, width, height);
    int scriptedWidth = 0;
    int scriptedHeight = 0;
    const bool scripted = baseWidth > 0 && baseHeight > 0
        && m_server->figureScriptedSize(handle, &scriptedWidth, &scriptedHeight);
    bool upToDate = false;
    bool ok = false;
    runOnInterpreterThread([&] {
        // A script resized the figure and the page measured the frame it had before:
        // writing that measure back would undo the script.
        const bool behind = scripted && (baseWidth != scriptedWidth || baseHeight != scriptedHeight)
            && m_isFigureSizeFn != nullptr && !m_isFigureSizeFn(handle, baseWidth, baseHeight);
        if (behind) {
            ok = true;
            return;
        }
        upToDate = true;
        if (originKept && m_getFigurePositionFn != nullptr) {
            // the origin the figure has stands
            m_getFigurePositionFn(handle, &positionX, &positionY, nullptr, nullptr);
        }
        ok = m_setFigurePositionFn(handle, positionX, positionY, width, height);
    });
    if (scripted && upToDate) {
        m_server->forgetFigureScriptedSize(handle, scriptedWidth, scriptedHeight);
    }
    return { { "ok", ok } };
}
//=============================================================================
nlohmann::json
GuiRpc::figureSetWindowSize(const nlohmann::json& params)
{
    // Pure window operation (client size computed by the figure page), no
    // interpreter thread involved.
    const long long handle = params.value("handle", 0LL);
    const int width = params.value("width", 0);
    const int height = params.value("height", 0);
    // how far the bars of the page displaced its drawing area since the last request
    const double shiftX = params.value("shiftX", 0.0);
    const double shiftY = params.value("shiftY", 0.0);
    m_server->setFigureWindowClientSize(handle, width, height, shiftX, shiftY);
    return { { "ok", true } };
}
//=============================================================================
bool
GuiRpc::getFigureSize(long long handle, int* outWidth, int* outHeight)
{
    if (!ensureGraphicsBridge() || m_getFigureSizeFn == nullptr) {
        return false;
    }
    return m_getFigureSizeFn(handle, outWidth, outHeight);
}
//=============================================================================
bool
GuiRpc::getFigurePosition(long long handle, int* outX, int* outY, int* outWidth, int* outHeight)
{
    if (!ensureGraphicsBridge() || m_getFigurePositionFn == nullptr) {
        return false;
    }
    return m_getFigurePositionFn(handle, outX, outY, outWidth, outHeight);
}
//=============================================================================
nlohmann::json
GuiRpc::figureUndock(const nlohmann::json& params)
{
    const long long handle = params.value("handle", 0LL);
    int x = 0;
    int y = 0;
    int width = 0;
    int height = 0;
    // An undock RPC runs on the UI thread, so read the figure Position on the
    // interpreter thread. The figure window then opens at its own size and place.
    runOnInterpreterThread([&] { getFigurePosition(handle, &x, &y, &width, &height); });
    m_server->openFigureWindow(handle, x, y, width, height);
    return { { "ok", true } };
}
//=============================================================================
nlohmann::json
GuiRpc::figureDock(const nlohmann::json& params)
{
    const long long handle = params.value("handle", 0LL);
    m_server->closeFigureWindow(handle);
    return { { "ok", true } };
}
//=============================================================================
nlohmann::json
GuiRpc::uicontrolAction(const nlohmann::json& params)
{
    if (!ensureGraphicsBridge() || m_uiControlActionFn == nullptr) {
        throw std::runtime_error("native figure rendering not available");
    }
    const long long handle = params.value("handle", 0LL);
    const double value = params.value("value", 0.0);
    const std::string text = params.value("text", std::string());
    bool ok = false;
    runOnInterpreterThread([&] { ok = m_uiControlActionFn(handle, value, text.c_str()); });
    if (!ok) {
        throw std::runtime_error("uicontrol " + std::to_string(handle) + " not found");
    }
    return { { "handle", handle }, { "ok", true } };
}
//=============================================================================
nlohmann::json
GuiRpc::uihtmlPull(const nlohmann::json& params)
{
    if (!ensureGraphicsBridge() || m_uiHtmlPullFn == nullptr) {
        throw std::runtime_error("native figure rendering not available");
    }
    const long long handle = params.value("handle", 0LL);
    std::string json;
    bool ok = false;
    runOnInterpreterThread([&] {
        ok = m_uiHtmlPullFn(
            handle,
            [](void* ctx, const char* data, int len) {
                static_cast<std::string*>(ctx)->assign(data, static_cast<size_t>(len));
            },
            &json);
    });
    if (!ok) {
        throw std::runtime_error("uihtml " + std::to_string(handle) + " not found");
    }
    nlohmann::json state = nlohmann::json::parse(json, nullptr, false);
    if (state.is_discarded()) {
        throw std::runtime_error("malformed uihtml state");
    }
    // The file route comes from what the ENGINE reports, never from the client.
    const std::string source = state.value("source", std::string());
    if (!source.empty() && m_server != nullptr) {
        m_server->ensureUiHtmlFileHandler();
    }
    UiHtmlRegisterSource(handle, source);
    state["handle"] = handle;
    return state;
}
//=============================================================================
std::vector<long long>
GuiRpc::notebookListFigureHandles()
{
    std::vector<long long> handles;
    if (!ensureGraphicsBridge() || m_listFiguresFn == nullptr) {
        return handles;
    }
    std::vector<long long> buffer(256);
    int count = 0;
    runOnInterpreterThread(
        [&] { count = m_listFiguresFn(buffer.data(), static_cast<int>(buffer.size())); });
    if (count > 0) {
        handles.assign(buffer.begin(), buffer.begin() + std::min<int>(count, 256));
    }
    return handles;
}
//=============================================================================
// Evaluate one Notebook cell against the base workspace; captures the text
// output (or error) and renders the figures it created as data-URL PNGs.
nlohmann::json
GuiRpc::notebookRun(const nlohmann::json& params)
{
    const std::string code = params.value("code", std::string());
    const std::wstring wcode = utf8_to_wstring(code);

    // Notebook figures the page must stop drawing inline once this run returns.
    std::vector<long long> closedFigures;

    // A Wasm page reload creates a new frontend while the shared worker may
    // still hold figures registered by the previous Notebook session. The
    // first run of the new session explicitly transfers and closes those
    // orphaned figures before taking the baseline snapshot.
    if (params.value("resetLiveFigures", false) && m_server != nullptr) {
        for (const long long handle : m_server->notebookFigureHandles()) {
            interactiveCloseFigure(handle);
            closedFigures.push_back(handle);
        }
        m_server->takeNotebookFigures();
    }

    // Close the figures of the previous run BEFORE the baseline snapshot so the
    // cell's figure() calls re-grab the same numbers (stable handles on re-run).
    if (params.contains("reuseHandles") && params.at("reuseHandles").is_array()) {
        for (const auto& item : params.at("reuseHandles")) {
            if (!item.is_number_integer()) {
                continue;
            }
            const long long handle = item.get<long long>();
            if (handle < 0) {
                continue;
            }
            // A figure no longer owned was destroyed: its number may be a desktop figure now.
            if (m_server != nullptr && !m_server->isNotebookFigure(handle)) {
                continue;
            }
            interactiveCloseFigure(handle);
            if (m_server != nullptr) {
                m_server->unregisterNotebookFigure(handle);
            }
        }
    }

    // New figures are shown inline: suppress creation/frame pushes and hide them
    // from figure.list for the whole run so the desktop never opens a panel for
    // them. The guard restores everything on any exit.
    const std::vector<long long> before = notebookListFigureHandles();
    if (m_server != nullptr) {
        m_server->setInlineFigureBaseline(before);
    }
    struct InlineCaptureGuard
    {
        GuiServer* server;
        explicit InlineCaptureGuard(GuiServer* s) : server(s)
        {
            if (server != nullptr) {
                server->beginInlineFigureCapture();
            }
        }
        ~InlineCaptureGuard()
        {
            if (server != nullptr) {
                server->endInlineFigureCapture();
            }
        }
    } inlineCaptureGuard(m_server);

    std::wstring out;
    bool ok = false;
    if (m_evaluator != nullptr) {
        // The cell runs on the interpreter thread, no timeout, inside the headless figure scope.
        const bool scoped = ensureGraphicsBridge() && m_beginHeadlessFigureScopeFn != nullptr
            && m_endHeadlessFigureScopeFn != nullptr;
        runOnInterpreterThread(
            [&] {
                if (scoped) {
                    m_beginHeadlessFigureScopeFn();
                }
                try {
                    ok = EvaluateConsoleCommandToString(m_evaluator, wcode, out);
                } catch (...) {
                    if (scoped) {
                        m_endHeadlessFigureScopeFn();
                    }
                    throw;
                }
                if (scoped) {
                    m_endHeadlessFigureScopeFn();
                }
            },
            (std::numeric_limits<int>::max)());
    }
    const std::string text = wstring_to_utf8(out);

    // Interactive mode keeps the figures alive for the inline figure panel; the
    // PNG is always produced as the fallback of a saved notebook.
    const bool interactive = params.value("interactiveFigures", false) && m_server != nullptr;

    nlohmann::json figures = nlohmann::json::array();
    if (ok && ensureGraphicsBridge() && m_renderPngFn != nullptr) {
        // Figures the cell created (handles absent before it ran) render inline. A figure
        // the cell destroyed left the baseline, so one reusing its number is the cell's.
        for (long long handle : notebookListFigureHandles()) {
            const bool existed = m_server != nullptr
                ? m_server->isInlineBaselineFigure(handle)
                : std::find(before.begin(), before.end(), handle) != before.end();
            if (existed) {
                continue;
            }
            // Own it BEFORE the capture window ends: no gap for a reconcile.
            if (interactive) {
                m_server->registerNotebookFigure(handle);
            }
            std::string base64;
            bool rendered = false;
            runOnInterpreterThread([&] {
                rendered = m_renderPngFn(
                    handle,
                    [](void* ctx, const char* data, int len) {
                        static_cast<std::string*>(ctx)->assign(data, static_cast<size_t>(len));
                    },
                    &base64);
            });
            if (rendered) {
                figures.push_back(
                    { { "handle", handle }, { "image", "data:image/png;base64," + base64 },
                        { "width", 0 }, { "height", 0 }, { "interactive", interactive } });
            } else if (interactive) {
                m_server->unregisterNotebookFigure(handle);
                interactiveCloseFigure(handle);
            }
            if (!interactive && m_closeFigureFn != nullptr) {
                runOnInterpreterThread([&] { m_closeFigureFn(handle); });
            }
        }
    }

    if (interactive && !figures.empty() && m_clearCurrentFigureFn != nullptr) {
        runOnInterpreterThread([&] { m_clearCurrentFigureFn(); });
    }
    if (m_server != nullptr) {
        for (const long long handle : m_server->takeNotebookFiguresDestroyedInRun()) {
            closedFigures.push_back(handle);
        }
    }

    return { { "ok", ok }, { "output", ok ? text : std::string() },
        { "errorId", ok ? std::string() : std::string("Nelson:Notebook:error") },
        { "errorMessage", ok ? std::string() : text }, { "figures", figures },
        { "closedFigures", closedFigures } };
}
//=============================================================================
void
GuiRpc::interactiveCloseFigure(long long handle)
{
    if (m_closeFigureFn == nullptr) {
        return;
    }
    // Marks the close as the Notebook's own, so the server does not echo it to the page.
    struct CloseScope
    {
        GuiServer* server;
        explicit CloseScope(GuiServer* s) : server(s)
        {
            if (server != nullptr) {
                server->beginNotebookFigureClose();
            }
        }
        ~CloseScope()
        {
            if (server != nullptr) {
                server->endNotebookFigureClose();
            }
        }
    };
    runOnInterpreterThread([&] {
        CloseScope scope(m_server);
        m_closeFigureFn(handle);
    });
}
//=============================================================================
// Hand the figure back to the desktop without closing it ("open in figure window").
nlohmann::json
GuiRpc::notebookReleaseFigure(const nlohmann::json& params)
{
    const long long handle = params.value("handle", -1LL);
    if (m_server != nullptr && handle >= 0) {
        m_server->unregisterNotebookFigure(handle);
    }
    return { { "ok", true }, { "handle", handle } };
}
//=============================================================================
// Closing frees the number; unregister anyway for a figure that was already gone.
nlohmann::json
GuiRpc::notebookCloseFigures(const nlohmann::json& params)
{
    nlohmann::json closed = nlohmann::json::array();
    if (!params.contains("handles") || !params.at("handles").is_array()) {
        return { { "closed", closed } };
    }
    for (const auto& item : params.at("handles")) {
        const long long handle = item.get<long long>();
        // A figure no longer owned was destroyed: its number may be a desktop figure now.
        if (m_server != nullptr && !m_server->isNotebookFigure(handle)) {
            continue;
        }
        interactiveCloseFigure(handle);
        if (m_server != nullptr) {
            m_server->unregisterNotebookFigure(handle);
        }
        closed.push_back(handle);
    }
    return { { "closed", closed } };
}
//=============================================================================
} // namespace Nelson
//=============================================================================
