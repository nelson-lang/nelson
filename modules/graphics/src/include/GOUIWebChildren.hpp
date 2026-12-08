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
#include <vector>
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class GraphicsObject;
class GOFigure;
class GOUIComponent;
class RenderWeb;
struct WebUIControl;
//=============================================================================
// Describe the UI children (ui components and uicontrols) of a container to
// the web figure. `position` is the container frame in figure pixels: each
// child is placed in the container content area, then offset into it.
// A container with Scrollable 'on' shifts its children by ScrollableViewportLocation,
// cuts them to its content area and adds a 'scrollbars' entry when they overflow it.
void
uiDescribeChildrenForWeb(
    GraphicsObject* container, RenderWeb& renderer, const std::vector<double>& position);
//=============================================================================
// Cuts `control`, placed at `position` (bottom-left, figure pixels), to the viewport of
// the scrollable containers holding it; `scale` maps those pixels to the control ones.
// False when nothing of it is left to show.
bool
uiClipWebControl(const RenderWeb& renderer, WebUIControl& control,
    const std::vector<double>& position, double scale);
//=============================================================================
// Range of the ScrollableViewportLocation of a scrollable container: {first x, first y,
// last x, last y}. False when it does not scroll.
NLSGRAPHICS_IMPEXP bool
uiScrollableExtent(GraphicsObject* container, std::vector<double>& extent);
//=============================================================================
// A ui child of a figure with Scrollable 'on': shifts `position` (figure pixels) by the
// figure viewport and cuts what is described next to the figure, until
// uiEndFigureScroll. False, with nothing done, when its figure does not scroll.
bool
uiBeginFigureScroll(GraphicsObject* child, RenderWeb& renderer, std::vector<double>& position);
void
uiEndFigureScroll(RenderWeb& renderer);
//=============================================================================
// The graphics content (axes) of a scrollable container, figure included, framed
// `frameWidth` x `frameHeight`: `visible`, the part of its content area the bars leave,
// and the shift of the content inside it, in pixels from the content area origin.
// False when it does not scroll.
bool
uiScrollContentShift(GraphicsObject* container, double frameWidth, double frameHeight,
    std::vector<double>& visible, double& shiftX, double& shiftY);
//=============================================================================
// The scroll bars of a figure whose ui children overflow it.
void
uiAddFigureScrollbars(GOFigure* figure, RenderWeb& renderer);
//=============================================================================
// True when the container has at least one graphics axes child. Such a panel's
// web overlay must be transparent: the axes (and the panel background) are drawn
// on the canvas underneath, so an opaque overlay div would hide them.
bool
uiContainerHasAxesChild(GraphicsObject* container);
//=============================================================================
// Widgetless container: raises SizeChangedFcn when its pixel size changed, nested ones first.
void
uiNotifyWebContainerGeometry(GOUIComponent* container);
//=============================================================================
// Same for the ui containers held by `parent` (a headless figure or a container).
void
uiNotifyWebChildContainers(GraphicsObject* parent);
//=============================================================================
// Same for every ui container of a figure; no-op unless its host is headless.
void
uiNotifyWebContainerSizes(GOFigure* figure);
//=============================================================================
} // namespace Nelson
//=============================================================================
