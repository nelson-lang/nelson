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
#include "nlsQtWarnings.h"
#include <memory>
#include <QtCore/QtGlobal>
#include <QtOpenGLWidgets/QOpenGLWidget>
#include <QtGui/QImage>
#include <QtGui/QResizeEvent>
#include <QtGui/QScreen>
#include "GOFigure.hpp"
#include "GraphicsRendererInfo.hpp"
#include <QtCore/QBasicTimer>
#include <QtCore/QTimerEvent>
//=============================================================================
class RenderOpenGL;
//=============================================================================
namespace Nelson {
//=============================================================================
class BaseFigureQt : public QOpenGLWidget
{
    //=============================================================================
private:
    //=============================================================================
    bool firstTime = true;
    bool initializedGL = false;
    GOFigure* hfig = nullptr;
    std::unique_ptr<::RenderOpenGL> glRenderer;
    int glWidth = 0;
    int glHeight = 0;
    quint64 paintSerial = 0;
    //=============================================================================
    QBasicTimer resizeTimer;
    bool resizing = false;
    QImage resizeSnapshot;
    QSize resizeStartSize;
    void
    timerEvent(QTimerEvent* event) override;
    void
    syncFigureSize(int logicalWidth, int logicalHeight);
    bool
    hasExpectedRenderingSize();
    // Reads the already-rendered framebuffer without triggering a new GL render.
    QImage
    grabCurrentFrameWithoutRender();
    // True when a clean frame is already present and can be read back as-is.
    bool
    hasCleanRenderedFrame();
    // Returns the current frame, reusing the last render when one is clean.
    QImage
    grabFrameReusingLastRender();
#if defined(__APPLE__)
    // True when the OpenGL context is served by a software rasterizer (GPU-less
    // host); cached, as the renderer is fixed for the process. 0 = unknown.
    bool
    openglRendererIsSoftware();
    int m_openglSoftwareState { 0 };
#endif
    //=============================================================================
public:
    BaseFigureQt(QWidget* parent, GOFigure* fig);
    ~BaseFigureQt() override;
    void
    initializeGL() override;
    void
    paintGL() override;
    void
    resizeGL(int w, int h) override;
    void
    resizeEvent(QResizeEvent* e) override;
    void
    flushPendingResize();
    bool
    event(QEvent* e) override;
    static bool
    currentScreenResolution(int& w, int& h);
    static int
    getCurrentScreenHeight();
    static int
    getCurrentScreenWidth();
    QImage
    getFrame();
    QImage
    getOpenGLFrame();
    bool
    waitForRenderedFrame(int timeoutMs);
    void
    prerenderFirstFrame();
    bool
    hasRenderedFrame() const
    {
        return initializedGL && paintSerial > 0;
    }
    int
    getRenderWidth() const
    {
        return glWidth;
    }
    int
    getRenderHeight() const
    {
        return glHeight;
    }
};
//=============================================================================
// The OpenGL renderer of the figure widgets (L"None" when no OpenGL 2.0 context can be
// created), probed once. GUI thread only.
const GraphicsRendererInfo&
probeOpenGLRenderer();
//=============================================================================
} // namespace Nelson
//=============================================================================
