//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "WebFigureBridgeExports.hpp"
#include "WebFigureCapture.hpp"
#include "WebFigureRenderMutex.hpp"
#include "GOFiguresManager.hpp"
#include "GOFigure.hpp"
//=============================================================================
extern "C"
{
    // Hands the picture of figure `handle`, a PNG in base64, to sink. The export page
    // draws it: false when the figure does not exist or when no page gave the picture.
    NLSGRAPHICS_IMPEXP bool
    nlsWebGuiRenderFigurePngBase64(int64_t handle, void (*sink)(void*, const char*, int), void* ctx)
    {
        const std::lock_guard<std::recursive_mutex> lock(Nelson::webFigureRenderMutex());
        Nelson::GOFigureHost* win = Nelson::getFigure(static_cast<Nelson::int64>(handle));
        if (win == nullptr) {
            return false;
        }
        Nelson::GOFigure* fig = win->hostFigure();
        if (fig == nullptr) {
            return false;
        }
        const int width = fig->getWidth();
        const int height = fig->getHeight();
        if (width <= 0 || height <= 0) {
            return false;
        }
        std::string drawn;
        // the picture the page saves or copies: a copy of the figure
        const Nelson::GOFigureHardcopyScope hardcopy(fig);
        if (!Nelson::captureWebFigurePng(win, width, height, 1.0, width, height, drawn)) {
            return false;
        }
        if (sink != nullptr) {
            sink(ctx, drawn.data(), static_cast<int>(drawn.size()));
        }
        return true;
    }
    //=============================================================================
}
//=============================================================================
