//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <mutex>
#include "GraphicsRendererInfo.hpp"
#include "GraphicsEnvironment.hpp"
#include "GOFigureHost.hpp"
#include "WebFigureBridgeExports.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Written by the web bridge (server thread of the web desktop) or by the interpreter
// (WebAssembly), read by the interpreter.
static std::mutex webClientRendererMutex;
static GraphicsRendererInfo webClientRenderer;
//=============================================================================
void
setWebClientRendererInfo(const GraphicsRendererInfo& info)
{
    std::scoped_lock<std::mutex> lock(webClientRendererMutex);
    webClientRenderer = info;
}
//=============================================================================
GraphicsRendererInfo
getWebClientRendererInfo()
{
    std::scoped_lock<std::mutex> lock(webClientRendererMutex);
    return webClientRenderer;
}
//=============================================================================
GraphicsRendererInfo
getFigureHostRendererInfo(GOFigureHost* host)
{
    if (host == nullptr) {
        return GraphicsRendererInfo();
    }
    if (host->isHeadlessHost()) {
        return getWebClientRendererInfo();
    }
    GraphicsRendererInfo info;
    if (GraphicsEnvironment::openGLRendererInfo(info)) {
        return info;
    }
    return GraphicsRendererInfo();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
static std::wstring
utf8OrEmpty(const char* text)
{
    return text != nullptr ? Nelson::utf8_to_wstring(text) : std::wstring();
}
//=============================================================================
extern "C" NLSGRAPHICS_IMPEXP void
nlsWebGuiSetRendererInfo(const char* graphicsRenderer, const char* vendor, const char* version,
    const char* rendererDevice, const char* hardwareSupportLevel, bool supportsGraphicsSmoothing,
    int maxTextureSize, int maxFrameBufferSize)
{
    Nelson::GraphicsRendererInfo info;
    const std::wstring renderer = utf8OrEmpty(graphicsRenderer);
    info.graphicsRenderer = renderer.empty() ? L"None" : renderer;
    info.vendor = utf8OrEmpty(vendor);
    info.version = utf8OrEmpty(version);
    info.rendererDevice = utf8OrEmpty(rendererDevice);
    info.hasDetails
        = info.graphicsRenderer == L"WebGL" || info.graphicsRenderer == L"WebGL Software";
    if (info.hasDetails) {
        const std::wstring level = utf8OrEmpty(hardwareSupportLevel);
        info.hardwareSupportLevel = level.empty() ? L"None" : level;
        info.supportsGraphicsSmoothing = supportsGraphicsSmoothing;
        info.maxTextureSize = maxTextureSize > 0 ? maxTextureSize : 0;
        info.maxFrameBufferSize = maxFrameBufferSize > 0 ? maxFrameBufferSize : 0;
    }
    Nelson::setWebClientRendererInfo(info);
}
//=============================================================================
