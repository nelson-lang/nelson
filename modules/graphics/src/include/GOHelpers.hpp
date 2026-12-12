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
#include <cstdint>
#include <string>
#include <vector>
#include <map>
#include <set>
#include <utility>
#include "nlsGraphics_exports.h"
#include "Types.hpp"
#include "GraphicsObject.hpp"
#include "GOFigure.hpp"
#include "GOFigureHost.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
#define MAX_FIGS (int64)(2147483647 - 1)
#define HANDLE_OFFSET_OBJECT (int64)(2147483647)
#define HANDLE_OFFSET_FIGURE 1
#define HANDLE_ROOT_OBJECT -2
#define HANDLE_UNASSIGNED_OBJECT -1
#define NO_FIGURE -1
//=============================================================================
NLSGRAPHICS_IMPEXP void
checkIdValidity(int64 id);
//=============================================================================
NLSGRAPHICS_IMPEXP bool
deleteGraphicsObject(int64 handle, bool repaintParentFigure, bool removeRefInParent);
//=============================================================================
NLSGRAPHICS_IMPEXP GraphicsObject*
findGraphicsObject(int64 handle, bool throwError = true);
//=============================================================================
NLSGRAPHICS_IMPEXP GOFigure*
findGOFigure(int64 handle);
//=============================================================================
NLSGRAPHICS_IMPEXP GOFigureHost*
findGOWindows(int64 handle);
//=============================================================================
NLSGRAPHICS_IMPEXP void
validateGO(int64 handle);
//=============================================================================
NLSGRAPHICS_IMPEXP ArrayOf
uniformizeStringVector(
    const ArrayOf& arg, wstringVector& asWideStringVector, bool pipeDelimited = true);
//=============================================================================
NLSGRAPHICS_IMPEXP void
Tokenize(
    const std::wstring& str, std::vector<std::wstring>& tokens, const std::wstring& delimiters);
//=============================================================================
NLSGRAPHICS_IMPEXP void
freeGraphicsObject(int64 handle);
// Application data of each graphics object (setappdata), dropped with the object.
NLSGRAPHICS_IMPEXP std::map<nelson_handle, std::map<std::wstring, ArrayOf>>&
graphicsAppDataStore();
NLSGRAPHICS_IMPEXP void
forgetGraphicsAppData(int64 handle);
//=============================================================================
NLSGRAPHICS_IMPEXP bool
isDeletedGraphicsObject(int64 handle);
//=============================================================================
// Token naming one state of the geometry of an object; never zero, never given twice.
NLSGRAPHICS_IMPEXP uint64_t
nextGeometryToken();
//=============================================================================
// False when the object has SelectionHighlight set to 'off'.
NLSGRAPHICS_IMPEXP bool
highlightsSelection(GraphicsObject* object);
//=============================================================================
// True when Annotation.LegendInformation.IconDisplayStyle is 'off': the object
// stays out of an automatically built legend.
NLSGRAPHICS_IMPEXP bool
legendIconHidden(GraphicsObject* object);
// True when an automatically built legend lists the object: a plot type whose
// HandleVisibility is not 'off' and whose legend icon is not hidden.
NLSGRAPHICS_IMPEXP bool
isLegendableChild(GraphicsObject* object);
// The name a legend gives an unnamed entry: the first 'dataN' not in used, which
// takes it. The legend writes it to the DisplayName of the object.
NLSGRAPHICS_IMPEXP std::wstring
takeGeneratedLegendLabel(std::set<std::wstring>& used);
//=============================================================================
// True when getframe captures the figure at the device resolution (Position x
// DevicePixelRatio): it shows axes, as its children or through tiled layouts, and no UI
// component (uicontrol, panel, tab group, table...). Any other figure is captured at its
// logical pixel size.
NLSGRAPHICS_IMPEXP bool
figureFrameAtDeviceResolution(GOFigure* figure);
//=============================================================================
// The interactions an axes gives ax.Interactions, in their order: custom is false while
// the axes keeps its default set (InteractionsMode 'auto'); kinds are 'pan', 'rulerpan',
// 'zoom', 'regionzoom', 'rotate', 'datatip' and 'edit'.
struct AxesInteractionSet
{
    bool custom = false;
    std::vector<std::wstring> kinds;
    std::map<std::wstring, std::wstring> dimensions;
    bool snapToDataVertex = true;
    bool
    has(const std::wstring& kind) const;
    // the Dimensions of an interaction, 'xyz' when it has none
    std::wstring
    dimensionsOf(const std::wstring& kind) const;
};
NLSGRAPHICS_IMPEXP AxesInteractionSet
axesInteractionSet(GraphicsObject* axis);
// The kinds of an array of interaction objects, empty when the value is none.
NLSGRAPHICS_IMPEXP std::vector<std::wstring>
interactionKinds(const ArrayOf& value);
//=============================================================================
// True when an axes has its built-in interactions turned off: either by
// disableDefaultInteractivity (the hidden flag) or by the user emptying the
// Interactions property (ax.Interactions = []).
NLSGRAPHICS_IMPEXP bool
axisDefaultInteractivityOff(GraphicsObject* axis);
// False when the axes InteractionOptions turn this option ('PanSupported',
// 'ZoomSupported', 'RotateSupported', 'DatatipsSupported') off.
NLSGRAPHICS_IMPEXP bool
axisInteractionSupported(GraphicsObject* axis, const std::string& option);
//=============================================================================
NLSGRAPHICS_IMPEXP bool
isUnassignedGraphicsObject(int64 handle);
//=============================================================================
NLSGRAPHICS_IMPEXP int64
assignGraphicsObject(GraphicsObject* hp);
//=============================================================================
NLSGRAPHICS_IMPEXP int64
findGraphicsObjectHandle(GraphicsObject* hp);
//=============================================================================
NLSGRAPHICS_IMPEXP GraphicsObject*
graphicsObjectFromHandle(int64 handle, bool throwError = true);
//=============================================================================
NLSGRAPHICS_IMPEXP ArrayOf
graphicsObjectHandle(int64 handle, bool throwError = true);
//=============================================================================
NLSGRAPHICS_IMPEXP ArrayOf
graphicsObjectVector(const std::vector<int64>& handles);
//=============================================================================
// linkprop and linkaxes: a property changed outside set (an interactive rotation)
// still goes to the linked objects, through the notifier the links register.
using LinkedPropertiesNotifier = void (*)(int64 handle, const std::vector<std::wstring>& names);
//=============================================================================
NLSGRAPHICS_IMPEXP void
setLinkedPropertiesNotifier(LinkedPropertiesNotifier notifier);
//=============================================================================
NLSGRAPHICS_IMPEXP void
notifyLinkedPropertiesSet(int64 handle, const std::vector<std::wstring>& names);
//=============================================================================
// The other axes an enabled link ties to an axes, each with the limits they share
// ('x', 'y' and 'z' letters): the page moves them with the axes it pans or zooms.
using LinkedLimits = std::vector<std::pair<int64, std::wstring>>;
using LinkedLimitsQuery = LinkedLimits (*)(int64 handle);
//=============================================================================
NLSGRAPHICS_IMPEXP void
setLinkedLimitsQuery(LinkedLimitsQuery query);
//=============================================================================
NLSGRAPHICS_IMPEXP LinkedLimits
linkedLimitsOf(int64 handle);
//=============================================================================
// A container that stacks its children draws them one over another, so the last
// one added ends up on top. Nelson reports the children of
// such a container newest first, which puts the object drawn on top at the head
// of the list. Containers that lay their children out side by side -- a tab
// group, a tree, a grid -- report them in the order they were added instead,
// because that is the order they appear in.
NLSGRAPHICS_IMPEXP bool
stacksChildren(GraphicsObject* object);
//=============================================================================
// Children as the user sees them. The handles are stored back to front, which is
// the order the renderer paints in; a stacking container reverses that on the way
// out so that the head of the list is the object on top.
NLSGRAPHICS_IMPEXP std::vector<int64>
reportedChildren(GraphicsObject* object);
//=============================================================================
// True for a chart drawn in a host axes that it hides: heatmap, parallelplot.
NLSGRAPHICS_IMPEXP bool
isHostedChart(GraphicsObject* object);
//=============================================================================
// The hosted chart drawn by this axes, -1 when the axes hosts none.
NLSGRAPHICS_IMPEXP int64
chartOfHostAxes(int64 axesHandle);
//=============================================================================
// What a hosted chart owns besides its own content: its colorbar or legend, then its
// host axes.
NLSGRAPHICS_IMPEXP std::vector<int64>
chartOwnedHandles(GraphicsObject* chart);
//=============================================================================
// Children as the user sees them: a chart stands for its host axes and its colorbar.
NLSGRAPHICS_IMPEXP std::vector<int64>
presentCharts(const std::vector<int64>& handles);
//=============================================================================
// Chart a convenience call acts on: its first argument when that is a hosted chart, the chart
// the current axes draws when no graphics object is given, nullptr otherwise.
NLSGRAPHICS_IMPEXP GraphicsObject*
targetedChart(const ArrayOfVector& argIn);
//=============================================================================
NLSGRAPHICS_IMPEXP bool
isVisibleGraphicsHandle(int64 handle);
//=============================================================================
// Drop the object from every figure that still names it as its current object or
// its current axes. Whoever destroys an object outside deleteGraphicsObject has
// to call this, or those properties keep handing out a handle to freed memory.
NLSGRAPHICS_IMPEXP void
clearFigureCurrentReferences(int64 handle);
//=============================================================================
NLSGRAPHICS_IMPEXP void
setCurrentObject(int64 handle);
//=============================================================================
// Flags a figure as made by uifigure (or by a ui component without parent).
NLSGRAPHICS_IMPEXP void
markUiFigure(GOFigure* fig);
//=============================================================================
// Drops the uifigure flag of a figure being deleted.
NLSGRAPHICS_IMPEXP void
forgetUiFigure(GOFigure* fig);
//=============================================================================
// True for a figure made by uifigure, whatever its property values.
NLSGRAPHICS_IMPEXP bool
isUiFigure(GOFigure* fig);
//=============================================================================
// Holder of the colorbars and legends of an axes: its uipanel or uitab, else its figure.
// An axes of a tiled layout has the holder of that layout.
NLSGRAPHICS_IMPEXP GraphicsObject*
axesDecorationHolder(GraphicsObject* peer, int64& holderHandle);
//=============================================================================
NLSGRAPHICS_IMPEXP void
appendChildHandle(GraphicsObject* parent, int64 childHandle);
//=============================================================================
// Puts an axes on top of the other axes of its parent, under its UI components.
NLSGRAPHICS_IMPEXP void
raiseAxesAmongChildren(GraphicsObject* parent, int64 axesHandle);
//=============================================================================
// Legend/colorbar FontSize in auto mode: 0.9 x the peer axes FontSize. True if it changed.
NLSGRAPHICS_IMPEXP bool
followPeerAxesFontSize(GraphicsObject* decoration, int64 peerHandle);
//=============================================================================
// Pushes the axes FontSize to its legends and colorbars in auto FontSize mode.
NLSGRAPHICS_IMPEXP void
followAxesFontSizeInDecorations(GraphicsObject* axes);
//=============================================================================
// Marks a text font value as written by its owner: its mode (if any) stays auto.
NLSGRAPHICS_IMPEXP void
markTextFontWrittenAuto(
    GraphicsObject* text, const std::wstring& name, const std::wstring& modeName);
//=============================================================================
} // namespace Nelson
//=============================================================================
