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
windowsSessionDisconnected();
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
    // a disconnected Windows session does not draw pages: no need to wait for one
    if (windowsSessionDisconnected()) {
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
        if (windowsSessionDisconnected()) {
            Error(L"Nelson:graphics:figureSessionDisconnected",
                L"Cannot draw the figure: the Windows session is disconnected.");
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
static bool
windowsSessionDisconnected()
{
#ifdef _WIN32
    using QuerySessionInformation = BOOL(WINAPI*)(HANDLE, DWORD, int, LPWSTR*, DWORD*);
    using FreeMemory = void(WINAPI*)(PVOID);
    static HMODULE wtsapi = LoadLibraryW(L"wtsapi32.dll");
    if (wtsapi == nullptr) {
        return false;
    }
    static auto query = reinterpret_cast<QuerySessionInformation>(
        GetProcAddress(wtsapi, "WTSQuerySessionInformationW"));
    static auto release = reinterpret_cast<FreeMemory>(GetProcAddress(wtsapi, "WTSFreeMemory"));
    if (query == nullptr || release == nullptr) {
        return false;
    }
    // current server, current session, WTSConnectState
    const DWORD currentSession = static_cast<DWORD>(-1);
    const int connectStateClass = 8;
    const int disconnectedState = 4;
    LPWSTR buffer = nullptr;
    DWORD bytes = 0;
    if (!query(nullptr, currentSession, connectStateClass, &buffer, &bytes) || buffer == nullptr) {
        return false;
    }
    const int state = bytes >= sizeof(int) ? *reinterpret_cast<const int*>(buffer) : 0;
    release(buffer);
    return state == disconnectedState;
#else
    return false;
#endif
}
//=============================================================================
} // namespace Nelson
//=============================================================================
