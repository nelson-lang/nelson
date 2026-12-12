//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cstdint>
#include <string>
#include <chrono>
#include <unordered_map>
#include "DrawNow.hpp"
#include "WebDesktopBridge.hpp"
#include "WebFigureFramePush.hpp"
#include "GOFiguresManager.hpp"
#include "GOFigure.hpp"
#include "GOAxis.hpp"
#include "GOSubplotText.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "WebFigureAnimation.hpp"
#include "RenderWeb.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static constexpr long long DRAWNOW_LIMIT_RATE_INTERVAL_MS = 16;
// Frames of one figure leave at least this far apart; a drawnow that comes sooner drops its
// frame without waiting, and the page fetches the final state when the script yields.
static constexpr long long DRAWNOW_WEB_PUSH_INTERVAL_US = 10000;
// A figure painted this recently is not painted again only to settle its layout.
static constexpr long long DRAWNOW_SETTLE_INTERVAL_US = 100000;
static constexpr int DRAWNOW_RENDER_SYNC_TIMEOUT_MS = 250;
//=============================================================================
static void
settleFigureLayout(int64 figureHandle);
//=============================================================================
static void
updateSubplotTextAutoFontSize(GOFigure* goFigure)
{
    if (!goFigure) {
        return;
    }
    GOGObjectsProperty* children = static_cast<GOGObjectsProperty*>(
        goFigure->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    double fontSize = subplotTextAutoFontSize(goFigure);
    for (auto handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (!child || child->getType() != GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR
            || !child->isAuto(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
            continue;
        }
        child->setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, fontSize);
    }
}
//=============================================================================
// A drawnow shows the figure, hidden or not: the labels of its uiaxes are settled.
static void
settleLabelFonts(GraphicsObject* parent)
{
    GOGObjectsProperty* children = static_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    for (auto handle : children->data()) {
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (!child) {
            continue;
        }
        if (GOAxis* axis = dynamic_cast<GOAxis*>(child)) {
            axis->settleShownLabelFonts();
        } else {
            settleLabelFonts(child);
        }
    }
}
//=============================================================================
static bool
skipLimitedDraw()
{
    using clock = std::chrono::steady_clock;
    static clock::time_point lastDraw;
    const clock::time_point now = clock::now();
    if (lastDraw == clock::time_point {}) {
        lastDraw = now;
        return false;
    }
    if (std::chrono::duration_cast<std::chrono::milliseconds>(now - lastDraw).count()
        < DRAWNOW_LIMIT_RATE_INTERVAL_MS) {
        return true;
    }
    lastDraw = now;
    return false;
}
//=============================================================================
void
settleDirtyAxesOfFigures()
{
    for (int64 f : getFigureGraphicsObjects()) {
        GOFigureHost* window = getFigure(f);
        if (window != nullptr && window->hostFigure() != nullptr) {
            window->hostFigure()->settleDirtyAxes();
        }
    }
}
//=============================================================================
void
drawNow(DrawNowMode mode)
{
    if (mode == DrawNowMode::LimitRate && skipLimitedDraw()) {
        return;
    }

    const auto drawStart = std::chrono::steady_clock::now();
    std::vector<int64> figures = getFigureGraphicsObjects();
    // Figures whose rendering state was invalid this drawnow. The web frame hook below
    // streams a frame only for these: a settled figure has nothing new to show, so an
    // idle drawnow neither refreshes object state nor re-renders it.
    std::vector<int64> dirtyFigures;
    for (auto f : figures) {
        GOFigureHost* window = getFigure(f);
        if (!window) {
            return;
        }
        GOFigure* goFigure = window->hostFigure();
        if (!goFigure) {
            return;
        }
        GOOnOffProperty* drawLaterProperty = static_cast<GOOnOffProperty*>(
            goFigure->findProperty(GO_DRAW_LATER_PROPERTY_NAME_STR));
        goFigure->settleDirtyAxes();
        updateSubplotTextAutoFontSize(goFigure);
        settleLabelFonts(goFigure);
        std::wstring value = drawLaterProperty->data();
        bool restoreOffAfter = false;
        if (value == GO_PROPERTY_VALUE_ON_STR) {
            goFigure->setStringDefault(GO_DRAW_LATER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
            goFigure->setRenderingStateInvalid(true);
            restoreOffAfter = true;
        }
        // A figure is processed only when its rendering state is invalid (something
        // changed since the last drawnow). An idle drawnow on a settled figure does
        // nothing: refreshing object state and re-pushing a frame for every drawnow
        // repaints unchanged containers (uipanel/uitab axes) and paces to the frame
        // clock, which the idle-drawnow test measures as cost.
        if (goFigure->isRenderingStateInvalid()) {
            // repaint()/repaintNow() first refreshes object-model state (legend
            // auto-populate, auto limits and modes). With the web frame hook active the
            // host is headless, so repaint() refreshes state without an on-screen paint
            // and the shared frame-push throttle keeps the hook loop below from
            // rendering the figure a second time.
            if (window->isHeadlessHost()) {
                goFigure->repaint();
            } else {
                // Paint synchronously. The coalescing repaint timer costs several Windows
                // timer ticks (~60 ms) per frame and caps animations near 16 fps.
                goFigure->repaintNow();
            }
            dirtyFigures.push_back(f);
        }
        window->syncHostRendering(DRAWNOW_RENDER_SYNC_TIMEOUT_MS);
        if (restoreOffAfter) {
            goFigure->setStringDefault(GO_DRAW_LATER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        }
    }

    // Desktop: stream the current frame so drawnow animations play live. drawNow runs on the
    // interpreter thread and renders the display list directly. An RPC would block until the
    // script yields at the prompt.
    WebDesktopBridge* bridge = WebDesktopBridge::getInstance();
    if (bridge->hasWebFigureFrameHook() && !dirtyFigures.empty()) {
        for (auto f : dirtyFigures) {
            const auto handle = static_cast<int64_t>(f);
            // The repaint above may have streamed this state already.
            const long long sinceStart = std::chrono::duration_cast<std::chrono::microseconds>(
                std::chrono::steady_clock::now() - drawStart)
                                             .count();
            if (webFigureFramePushedWithin(handle, sinceStart + 1)) {
                continue;
            }
            if (webFigureFramePushedWithin(handle, DRAWNOW_WEB_PUSH_INTERVAL_US)) {
                continue;
            }
            if (pushWebFigureAnimationFrame(bridge, handle)) {
                // Feeds the shared throttle so the property-set repaint path does not re-render.
                noteWebFigureFramePushed(handle);
            } else {
                settleFigureLayout(f);
            }
        }
    } else {
        for (auto f : dirtyFigures) {
            settleFigureLayout(f);
        }
    }
}
//=============================================================================
// Paints the figure to a recorder that is dropped. Painting places what depends on the
// drawing itself (titles, labels, automatic insets): after drawnow a script then reads
// the same values whether or not a page took a frame. In a loop a figure painted less than
// DRAWNOW_SETTLE_INTERVAL_US ago is left as is.
static void
settleFigureLayout(int64 figureHandle)
{
    GOFigureHost* window = getFigure(figureHandle);
    GOFigure* figure = window != nullptr ? window->hostFigure() : nullptr;
    if (figure == nullptr) {
        return;
    }
    using clock = std::chrono::steady_clock;
    static std::unordered_map<int64, std::pair<GOFigure*, clock::time_point>> settled;
    const auto now = clock::now();
    const auto found = settled.find(figureHandle);
    const bool settledRecently = found != settled.end() && found->second.first == figure
        && now - found->second.second < std::chrono::microseconds(DRAWNOW_SETTLE_INTERVAL_US);
    if (settledRecently
        || webFigureFramePushedWithin(
            static_cast<int64_t>(figureHandle), DRAWNOW_SETTLE_INTERVAL_US)) {
        return;
    }
    settled[figureHandle] = { figure, now };
    int width = figure->getWidth();
    int height = figure->getHeight();
    if (width <= 0 || height <= 0) {
        const std::vector<double> position = defaultFigurePosition();
        if (position.size() >= 4) {
            width = static_cast<int>(position[2]);
            height = static_cast<int>(position[3]);
        }
    }
    if (width <= 0 || height <= 0) {
        return;
    }
    RenderWeb recorder(0, 0, width, height, false);
    figure->paintMe(recorder);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
