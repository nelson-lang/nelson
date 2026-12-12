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
#include <cmath>
#include <cstdint>
#include <map>
#include <string>
#include <vector>
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Default figure Position measured on a 1536x864 screen. Used as the headless fallback and as
// the fraction scaled with the actual screen by defaultFigurePosition().
constexpr int GO_DEFAULT_FIGURE_X = 338;
constexpr int GO_DEFAULT_FIGURE_Y = 144;
constexpr int GO_DEFAULT_FIGURE_WIDTH = 859;
constexpr int GO_DEFAULT_FIGURE_HEIGHT = 517;
constexpr int GO_DEFAULT_FIGURE_REFERENCE_SCREEN_WIDTH = 1536;
constexpr int GO_DEFAULT_FIGURE_REFERENCE_SCREEN_HEIGHT = 864;
//=============================================================================
NLSGRAPHICS_IMPEXP std::vector<double>
defaultFigurePosition();
//=============================================================================
class GOFigureHost;
//=============================================================================
// The exploration mode of a figure (zoom, pan, rotation, data tips or brushing) and the
// options of its mode objects. One mode at a time, shared by the command line and the page.
// What the zoom, pan and rotation modes may do in one axes: setAllowAxesZoom,
// setAxesZoomMotion and the like. An empty motion follows the Motion of the mode.
struct GOAxesModeOptions
{
    bool zoomAllowed = true;
    bool panAllowed = true;
    bool rotateAllowed = true;
    std::wstring zoomMotion;
    std::wstring panMotion;
};
//=============================================================================
// What a selected object shows, in figure pixels: a frame from (x0, y0) to (x1, y1)
// with square handles at its corners (and at the middles of its sides), or a round
// marker centred on (x0, y0). The figure paints them over everything else; the page
// moves and resizes the object of a frame (handle) by it.
struct GOSelectionMark
{
    bool frame = false;
    double x0 = 0.;
    double y0 = 0.;
    double x1 = 0.;
    double y1 = 0.;
    double width = 1.;
    bool sides = true;
    // a text only moves
    bool resizable = true;
    int64 handle = 0;
    // drawn inside a region (a ui container): the part of the frame that shows it
    bool clipped = false;
    double clip[4] = { 0., 0., 0., 0. };
};
//=============================================================================
struct GOFigureInteractionMode
{
    std::wstring mode = L"none";
    std::wstring zoomDirection = L"in";
    std::wstring zoomMotion = L"both";
    std::wstring panMotion = L"both";
    std::wstring rotateStyle = L"orbit";
    // bumped by every mode change so the page follows a change made elsewhere
    std::uint64_t revision = 0;
    // the mode objects with a ButtonDownFilter, ActionPreCallback or ActionPostCallback:
    // the page reports the start and the end of their gestures
    bool zoomHooks = false;
    bool panHooks = false;
    bool rotateHooks = false;
    // the data cursor mode: tips snapped to the data vertices, and its DisplayStyle
    // 'window' showing the newest tip in a corner of the figure rather than beside its point
    bool dataTipSnap = true;
    bool dataTipWindow = false;
    bool
    hooked() const
    {
        return (mode == L"zoom" && zoomHooks) || (mode == L"pan" && panHooks)
            || (mode == L"rotate" && rotateHooks);
    }
    // the axes given their own options, by handle
    std::map<int64, GOAxesModeOptions> axesOptions;
    // The options of an axes (the defaults when it has none).
    GOAxesModeOptions
    optionsOf(int64 axes) const
    {
        auto found = axesOptions.find(axes);
        return found == axesOptions.end() ? GOAxesModeOptions() : found->second;
    }
    // Whether the current mode may act in an axes, and the motion it has there
    // ('horizontal', 'vertical' or 'both'; always 'both' for the other modes).
    bool
    allows(int64 axes) const
    {
        const GOAxesModeOptions options = optionsOf(axes);
        return (mode != L"zoom" || options.zoomAllowed) && (mode != L"pan" || options.panAllowed)
            && (mode != L"rotate" || options.rotateAllowed);
    }
    std::wstring
    motionIn(int64 axes) const
    {
        const GOAxesModeOptions options = optionsOf(axes);
        if (mode == L"zoom") {
            return options.zoomMotion.empty() ? zoomMotion : options.zoomMotion;
        }
        if (mode == L"pan") {
            return options.panMotion.empty() ? panMotion : options.panMotion;
        }
        return L"both";
    }
};
//=============================================================================
// A waitforbuttonpress pending on a figure, and the press that ends it.
enum class GOFigurePressWait
{
    NONE,
    WAITING,
    MOUSE,
    KEY
};
//=============================================================================
// The pointer over a figure, as the engine last saw it: positions in pixels from the
// bottom-left corner of the figure, the press that started the current drag, the objects
// it hit and the default 3-D rotation it drives. One per figure.
struct GOFigurePointerState
{
    double x = 0.0;
    double y = 0.0;
    double previousX = 0.0;
    double previousY = 0.0;
    double pressX = 0.0;
    double pressY = 0.0;
    // button held: 0 none, 1 left, 2 middle, 3 right
    int button = 0;
    bool shift = false;
    bool control = false;
    int clickCount = 0;
    double wheelVertical = 0.0;
    double wheelHorizontal = 0.0;
    // object and axes under the last press, and the object that owns the drag until release
    int64 hitObject = -1;
    int64 hitAxes = -1;
    int64 captureObject = -1;
    // default left-drag rotation of a 3-D axes
    int64 rotateAxes = -1;
    double startAzimuth = 0.0;
    double startElevation = 0.0;
    // the pointer is over the figure (between an 'enter' and a 'leave')
    bool inside = false;
};
//=============================================================================
class NLSGRAPHICS_IMPEXP GOFigure : public GraphicsObject
{
private:
    int m_width, m_height;
    // ratio between the rendering size above and the layout size. Every host lays the
    // figure out in logical pixels (ratio 1) and lets its renderer scale the frame to the
    // device. Layout geometry must always use the layout size.
    double m_renderScale = 1.0;
    bool m_childrenLayoutStale = false;
    // the host applied a size whose resize report is still to come
    bool m_sizeReportExpected = false;
    bool _resized;
    bool renderingStateInvalid = false;
    ArrayOf m_workspaceHistory;
    GOFigureInteractionMode m_interactionMode;
    std::vector<GOSelectionMark> m_selectionMarks;
    GOFigurePressWait m_pressWait = GOFigurePressWait::NONE;
    GOFigurePointerState m_pointerState;
    // functions that read the mouse (ginput, rbbox, dragrect) running on this figure
    int m_blockingInput = 0;
    // rectangles drawn over the figure while rbbox or dragrect track them, in figure units
    std::vector<std::vector<double>> m_inputRectangles;
    go_handle m_currentTiledLayout = -1;
    void
    paintInputRectangles(RenderInterface& gc);
    void
    loadDefaultAlphaMap();
    void
    loadDefaultColorMap();
    GOFigureHost* m_win;
    bool lockResize = false;
    bool m_hasExposedPositionOverride = false;
    std::vector<double> m_positionOverride;
    std::vector<double> m_innerPositionOverride;
    std::vector<double> m_outerPositionOverride;
    std::vector<double> m_paperPositionOverride;
    // paper size in inches, and the units and orientation PaperSize was last given in
    std::vector<double> m_paperSizeInches;
    std::wstring m_paperUnits;
    std::wstring m_paperOrientation;
    void
    refreshDrawLaterProperty(bool forceUpdate);

    void
    repaintInternal(bool immediate);

    void
    refreshPaperPosition();

    void
    refreshPaperProperties();

    double
    transformY(double y, double heightFrame, double screenHeight);

    void
    setOuterPosition(int x, int y, int w, int h);

    void
    getOuterPosition(int& x, int& y, int& w, int& h);

    void
    setInnerPosition(int x, int y, int w, int h);

    void
    getInnerPosition(int& x, int& y, int& w, int& h);

    void
    setPosition(int x, int y, int w, int h);

    void
    getPosition(int& x, int& y, int& w, int& h);

public:
    // Default figure background of each theme (light gray, dark gray). Shared by the theme
    // handling, reset, the Qt pre-clear and the export path.
    static constexpr double LIGHT_BACKGROUND_GRAY = 245.0 / 255.0;
    static constexpr double DARK_BACKGROUND_GRAY = 33.0 / 255.0;
    GOFigure(GOFigureHost* win, int number);
    ~GOFigure() override = default;
    void
    registerProperties() override;
    bool
    resized();
    int
    getWidth()
    {
        return m_width;
    }
    int
    getHeight()
    {
        return m_height;
    }
    void
    setRenderingSize(int width, int height, double renderScale = 1.0)
    {
        if (width != m_width || height != m_height) {
            m_childrenLayoutStale = true;
        }
        m_width = width;
        m_height = height;
        m_renderScale = renderScale > 0 ? renderScale : 1.0;
    }
    // The host applied a new size before its resize report arrives (Cocoa delivers the
    // resize later): that report, although it carries the size already set, must still run
    // the SizeChangedFcn.
    void
    expectSizeReport()
    {
        m_sizeReportExpected = true;
    }
    // The children were last laid out for a previous rendering size: an auto axes
    // Position (pixel insets for ticks, labels, title) must be re-derived before
    // the next paint. Set by setRenderingSize, consumed by updateState.
    bool
    childrenLayoutStale() const
    {
        return m_childrenLayoutStale;
    }
    void
    setChildrenLayoutStale(bool stale)
    {
        m_childrenLayoutStale = stale;
    }
    // Re-derive the children layout now when the rendering size changed, without
    // the host-state side effects of updateState (the web host keeps Position as
    // the script-side logical size, apart from the panel rendering size).
    void
    refreshChildrenLayout();
    // Headless host only: adopt the Position pixel size as the rendering size
    // (m_width/m_height). A headless figure has no window to report a drawing area,
    // so the layout size must track Position. A web panel later reports its own
    // size through setFigureSize/applyWebWindowGeometry and takes over from there.
    void
    adoptPositionAsRenderingSize();
    bool
    applyWebWindowGeometry(int x, int y, int width, int height);
    double
    getRenderScale()
    {
        return m_renderScale;
    }
    int
    getLayoutWidth()
    {
        return static_cast<int>(std::lround(m_width / m_renderScale));
    }
    int
    getLayoutHeight()
    {
        return static_cast<int>(std::lround(m_height / m_renderScale));
    }
    std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_FIGURE_STR;
    }
    void
    updateState(bool forceUpdate);
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;
    void
    paintAnnotations(RenderInterface& gc);
    // size of the host canvas, in device pixels
    virtual void
    resizeGL(int deviceWidth, int deviceHeight);
    void
    initializeProperties();
    void
    repaint();
    void
    repaintNow();
    // An axes edit only flags its axes: computes the ticks and layout of every flagged
    // axes of the figure, in containers too.
    void
    settleDirtyAxes();
    bool
    isDrawLater();
    void
    setFocus();
    void
    setTheme(const std::wstring& theme, bool manualMode);
    void
    setThemeMode(const std::wstring& mode);
    void
    applyTheme();
    void
    applyThemeToObject(GraphicsObject* object);

    void
    refreshPositionProperties(bool forceUpdate);

    void
    setExposedPositionOverride(const std::vector<double>& position,
        const std::vector<double>& innerPosition, const std::vector<double>& outerPosition,
        const std::vector<double>& paperPosition);

    GOFigureHost*
    getHost();

    bool
    isRenderingStateInvalid()
    {
        return renderingStateInvalid;
    };
    void
    setRenderingStateInvalid(bool invalid)
    {
        renderingStateInvalid = invalid;
    }

    ArrayOf&
    workspaceHistory()
    {
        return m_workspaceHistory;
    }

    GOFigureInteractionMode&
    interactionMode()
    {
        return m_interactionMode;
    }

    std::vector<GOSelectionMark>&
    selectionMarks()
    {
        return m_selectionMarks;
    }

    // A mark in the pixels of the region gc draws into, kept in those of the frame.
    void
    addSelectionMark(GOSelectionMark mark, RenderInterface& gc);

    GOFigurePointerState&
    pointerState()
    {
        return m_pointerState;
    }
    GOFigurePressWait&
    pressWait()
    {
        return m_pressWait;
    }
    int&
    blockingInput()
    {
        return m_blockingInput;
    }
    // True while a function waits for the mouse or the keyboard of this figure: the
    // page then sends every press, move and release and runs none of its own gestures.
    bool
    takesBlockingInput() const
    {
        return m_blockingInput > 0 || m_pressWait == GOFigurePressWait::WAITING;
    }
    // A copy of the figure is painted (export, print, clipboard): the marks of the window
    // (selection handles, rectangles of rbbox and dragrect) are left out.
    int&
    hardcopyPaint()
    {
        return m_hardcopyPaint;
    }
    std::vector<std::vector<double>>&
    inputRectangles()
    {
        return m_inputRectangles;
    }

    go_handle
    getCurrentTiledLayout() const
    {
        return m_currentTiledLayout;
    }

    void
    setCurrentTiledLayout(go_handle h)
    {
        m_currentTiledLayout = h;
    }

private:
    // last member: the members before it keep their place
    int m_hardcopyPaint = 0;
};
//=============================================================================
// While it lives, the figure is painted as a copy: without the marks of the window.
class GOFigureHardcopyScope
{
    GOFigure* m_figure;

public:
    explicit GOFigureHardcopyScope(GOFigure* figure) : m_figure(figure)
    {
        if (m_figure != nullptr) {
            m_figure->hardcopyPaint()++;
        }
    }
    GOFigureHardcopyScope(const GOFigureHardcopyScope&) = delete;
    GOFigureHardcopyScope&
    operator=(const GOFigureHardcopyScope&)
        = delete;
    ~GOFigureHardcopyScope()
    {
        if (m_figure != nullptr && m_figure->hardcopyPaint() > 0) {
            m_figure->hardcopyPaint()--;
        }
    }
};
//=============================================================================
} // namespace Nelson
//=============================================================================
