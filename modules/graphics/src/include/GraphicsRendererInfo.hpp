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
#include <string>
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class GOFigureHost;
//=============================================================================
// What draws the figures: the OpenGL context of the desktop windows (Qt), or the browser
// page of the web desktop and of WebAssembly (WebGL, or a 2D canvas without it).
// graphicsRenderer is one of:
//   L"OpenGL", L"OpenGL Software" desktop windows, on the GPU or a software rasterizer
//   L"WebGL", L"WebGL Software"   web page, on the GPU or a software rasterizer
//   L"Canvas"                     web page without WebGL
//   L"None"                       nothing can draw the figures (no usable OpenGL, or no
//                                 web page reported its renderer yet)
// The details are filled only for an OpenGL or WebGL renderer (hasDetails).
struct GraphicsRendererInfo
{
    std::wstring graphicsRenderer = L"None";
    std::wstring vendor;
    std::wstring version;
    std::wstring rendererDevice;
    bool hasDetails = false;
    std::wstring hardwareSupportLevel = L"None"; // L"Full", L"Basic" or L"None"
    bool supportsDepthPeelTransparency = false;
    bool supportsAlignVertexCenters = false;
    bool supportsGraphicsSmoothing = false;
    double maxTextureSize = 0;
    double maxFrameBufferSize = 0;
};
//=============================================================================
// The renderer the web page (web desktop, WebAssembly) reported, L"None" until it does.
NLSGRAPHICS_IMPEXP void
setWebClientRendererInfo(const GraphicsRendererInfo& info);
NLSGRAPHICS_IMPEXP GraphicsRendererInfo
getWebClientRendererInfo();
//=============================================================================
// The renderer that draws the figures of this session.
NLSGRAPHICS_IMPEXP GraphicsRendererInfo
getSessionRendererInfo();
//=============================================================================
// The renderer that draws the figure of this host: the web page for a headless host, the
// OpenGL context of the desktop windows otherwise.
NLSGRAPHICS_IMPEXP GraphicsRendererInfo
getFigureHostRendererInfo(GOFigureHost* host);
//=============================================================================
} // namespace Nelson
//=============================================================================
