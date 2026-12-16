//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "WebFigureCapture.hpp"
#include "WebFigureBridgeExports.hpp"
#include "WebDesktopBridge.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "RenderWeb.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include <string>
#include <cstdlib>
#include <cstring>
#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif
#define WIN32_LEAN_AND_MEAN
#include <Windows.h>
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
static void
appendFrameBytes(void* ctx, const char* data, int length);
static bool
headlessCaptureRequired();
//=============================================================================
bool
captureWebFigure(GOFigureHost* host, int layoutWidth, int layoutHeight, double pixelRatio,
    int outputWidth, int outputHeight, std::vector<unsigned char>& rgba)
{
    std::string image;
    int width = 0;
    int height = 0;
    return captureWebFigurePng(
               host, layoutWidth, layoutHeight, pixelRatio, outputWidth, outputHeight, image)
        && decodeWebImageBase64(image, rgba, width, height) && width == outputWidth
        && height == outputHeight;
}
//=============================================================================
bool
captureWebFigurePng(GOFigureHost* host, int layoutWidth, int layoutHeight, double pixelRatio,
    int outputWidth, int outputHeight, std::string& pngBase64, bool sceneOnly)
{
    WebDesktopBridge* bridge = WebDesktopBridge::getInstance();
    GOFigure* fig = host != nullptr ? host->hostFigure() : nullptr;
    if (fig == nullptr || !bridge->hasWebFigureCaptureHook() || layoutWidth <= 0
        || layoutHeight <= 0 || outputWidth <= 0 || outputHeight <= 0) {
        return false;
    }
    // The frame is laid out at the logical size, whatever the window shows now.
    const int previousWidth = fig->getWidth();
    const int previousHeight = fig->getHeight();
    const double previousScale = fig->getRenderScale();
    const bool previousStale = fig->childrenLayoutStale();
    fig->setRenderingSize(layoutWidth, layoutHeight, 1.0);
    std::string frame;
    const bool recorded = nlsWebGuiRenderFigureFrame(static_cast<int64_t>(host->hostId()),
        NLS_WEB_FRAME_BINARY | NLS_WEB_FRAME_PRIVATE_STATE, appendFrameBytes, &frame);
    fig->setRenderingSize(previousWidth, previousHeight, previousScale);
    fig->setChildrenLayoutStale(previousStale);
    if (!recorded) {
        return false;
    }
    WebFigureCaptureRequest request;
    request.frame = frame.data();
    request.frameLength = static_cast<int>(frame.size());
    request.width = layoutWidth;
    request.height = layoutHeight;
    request.outputWidth = outputWidth;
    request.outputHeight = outputHeight;
    request.pixelRatio = pixelRatio;
    request.sceneOnly = sceneOnly;
    request.headless = headlessCaptureRequired();
    return bridge->captureWebFigure(request, pngBase64) && !pngBase64.empty();
}
//=============================================================================
FigurePictureSource
figurePictureSource()
{
    return WebDesktopBridge::getInstance()->hasWebFigureCaptureHook() ? FigurePictureSource::Page
                                                                      : FigurePictureSource::None;
}
//=============================================================================
void
figurePictureUnavailable()
{
    if (figurePictureSource() == FigurePictureSource::Page) {
        if (headlessCaptureRequired()) {
            Error(L"Nelson:graphics:figureHeadlessUnavailable",
                L"Cannot draw the figure: its headless renderer is unavailable.");
        }
        Error(L"Nelson:graphics:figurePageUnavailable",
            L"Cannot draw the figure: its page did not answer in time.");
    }
    Error(L"Nelson:graphics:figureDisplayRequired",
        L"Cannot draw the figure: this session has no display.");
}
//=============================================================================
static void
appendFrameBytes(void* ctx, const char* data, int length)
{
    if (ctx != nullptr && data != nullptr && length > 0) {
        static_cast<std::string*>(ctx)->append(data, static_cast<size_t>(length));
    }
}
//=============================================================================
// The connection state of the current session, read through wtsapi32 loaded on demand.
#ifdef _WIN32
static int
windowsSessionState()
{
    using QuerySessionInformation = BOOL(WINAPI*)(HANDLE, DWORD, int, LPWSTR*, DWORD*);
    using FreeMemory = void(WINAPI*)(PVOID);
    static HMODULE wtsapi = LoadLibraryW(L"wtsapi32.dll");
    if (wtsapi == nullptr) {
        return -1;
    }
    static auto query = reinterpret_cast<QuerySessionInformation>(
        GetProcAddress(wtsapi, "WTSQuerySessionInformationW"));
    static auto release = reinterpret_cast<FreeMemory>(GetProcAddress(wtsapi, "WTSFreeMemory"));
    if (query == nullptr || release == nullptr) {
        return -1;
    }
    // current server, current session, WTSConnectState
    const DWORD currentSession = static_cast<DWORD>(-1);
    const int connectStateClass = 8;
    LPWSTR buffer = nullptr;
    DWORD bytes = 0;
    if (!query(nullptr, currentSession, connectStateClass, &buffer, &bytes) || buffer == nullptr) {
        return -1;
    }
    const int state = bytes >= sizeof(int) ? *reinterpret_cast<const int*>(buffer) : -1;
    release(buffer);
    return state;
}
#endif
//=============================================================================
static bool
headlessCaptureRequired()
{
#ifdef _WIN32
    wchar_t forced[8] = {};
    if (GetEnvironmentVariableW(L"NELSON_FIGURE_HEADLESS", forced, 8) == 1 && forced[0] == L'1') {
        return true;
    }
    const int state = windowsSessionState();
    return state >= 0 && state != 0;
#else
#ifdef __EMSCRIPTEN__
    // The WebAssembly host already renders inside its browser page.
    return false;
#else
    const char* forced = std::getenv("NELSON_FIGURE_HEADLESS");
    if (forced != nullptr && std::strcmp(forced, "1") == 0) {
        return true;
    }
#ifdef __linux__
    const char* display = std::getenv("DISPLAY");
    const char* wayland = std::getenv("WAYLAND_DISPLAY");
    return (display == nullptr || display[0] == '\0') && (wayland == nullptr || wayland[0] == '\0');
#else
    return false;
#endif
#endif
#endif
}
//=============================================================================
} // namespace Nelson
//=============================================================================
