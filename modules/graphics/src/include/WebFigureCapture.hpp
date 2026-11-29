//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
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
#include <vector>
#include "nlsGraphics_exports.h"
#include "GOFigureHost.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Picture of a figure drawn by the export page, the code that draws it on screen.
// The figure is laid out at `layoutWidth` x `layoutHeight` logical pixels and drawn
// `pixelRatio` times larger on `outputWidth` x `outputHeight` pixels; `rgba` is row-major.
// False when the host has no page or when the page did not answer.
NLSGRAPHICS_IMPEXP bool
captureWebFigure(GOFigureHost* host, int layoutWidth, int layoutHeight, double pixelRatio,
    int outputWidth, int outputHeight, std::vector<unsigned char>& rgba);
// The same picture as the page encodes it: PNG, in base64.
// With `sceneOnly`, only what the GPU draws, on a transparent background.
NLSGRAPHICS_IMPEXP bool
captureWebFigurePng(GOFigureHost* host, int layoutWidth, int layoutHeight, double pixelRatio,
    int outputWidth, int outputHeight, std::string& pngBase64, bool sceneOnly = false);
//=============================================================================
// Who draws the pictures of figures on this host: a page (desktop, figure windows) or
// nobody (no display).
enum class FigurePictureSource
{
    Page,
    None
};
NLSGRAPHICS_IMPEXP FigurePictureSource
figurePictureSource();
// Called when the page gave no picture: always raises the error of the host.
NLSGRAPHICS_IMPEXP void
figurePictureUnavailable();
//=============================================================================
} // namespace Nelson
//=============================================================================
