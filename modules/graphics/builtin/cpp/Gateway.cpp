//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NelsonGateway.hpp"
#include "OverloadName.hpp"
#include "GraphicsObjectClassNameResolver.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyValues.hpp"
#include "animatedlineBuiltin.hpp"
#include "annotationBuiltin.hpp"
#include "axis_categoricalBuiltin.hpp"
#include "errorbarBuiltin.hpp"
#include "functionlineBuiltin.hpp"
#include "lineBuiltin.hpp"
#include "emptyGraphicsArrayBuiltin.hpp"
#include "stairBuiltin.hpp"
#include "parameterizedfunctionlineBuiltin.hpp"
#include "parameterizedfunctionsurfaceBuiltin.hpp"
#include "scatterBuiltin.hpp"
#include "subplottextBuiltin.hpp"
#include "textBuiltin.hpp"
#include "surfBuiltin.hpp"
#include "fcontourBuiltin.hpp"
#include "fimplicitBuiltin.hpp"
#include "fimplicit3Builtin.hpp"
#include "fimplicit3_meshBuiltin.hpp"
#include "fsurfBuiltin.hpp"
#include "isosurfaceBuiltin.hpp"
#include "lightBuiltin.hpp"
#include "imageBuiltin.hpp"
#include "patchBuiltin.hpp"
#include "rectangleBuiltin.hpp"
#include "constantlineBuiltin.hpp"
#include "constantRegionBuiltin.hpp"
#include "polarRegionBuiltin.hpp"
#include "datatipBuiltin.hpp"
#include "data_to_figure_pixelsBuiltin.hpp"
#include "graphics_linkBuiltin.hpp"
#include "areaBuiltin.hpp"
#include "barBuiltin.hpp"
#include "binscatterBuiltin.hpp"
#include "boxchartBuiltin.hpp"
#include "bubblechartBuiltin.hpp"
#include "bubblecloudBuiltin.hpp"
#include "histogramBuiltin.hpp"
#include "histogram2Builtin.hpp"
#include "piechartBuiltin.hpp"
#include "donutchartBuiltin.hpp"
#include "quiverBuiltin.hpp"
#include "contourBuiltin.hpp"
#include "contourcBuiltin.hpp"
#include "compassplotBuiltin.hpp"
#include "viewBuiltin.hpp"
#include "heatmapchartBuiltin.hpp"
#include "graphplotBuiltin.hpp"
#include "parallelplotBuiltin.hpp"
#include "scatterhistogramBuiltin.hpp"
#include "hggroupBuiltin.hpp"
#include "hgtransformBuiltin.hpp"
#include "stackedplotBuiltin.hpp"
#include "stackedplot_renderBuiltin.hpp"
#include "stemBuiltin.hpp"
#include "streamslice2dBuiltin.hpp"
#include "raincloudplotBuiltin.hpp"
#include "violinplotBuiltin.hpp"
#include "wordcloudchartBuiltin.hpp"
#include "interaction_modeBuiltin.hpp"
#include "figure_pointer_stateBuiltin.hpp"
#include "default_interactivityBuiltin.hpp"
#include "series_cycleBuiltin.hpp"
#include "scrollable_extentBuiltin.hpp"
#include "getframeBuiltin.hpp"
#include "web_display_listBuiltin.hpp"
#include "web_figure_sceneBuiltin.hpp"
#include "web_figure_frameBuiltin.hpp"
#include "web_graphics_handleBuiltin.hpp"
#include "inspector_modelBuiltin.hpp"
#include "web_figure_snapshotBuiltin.hpp"
#include "web_figure_pickBuiltin.hpp"
#include "web_context_menuBuiltin.hpp"
#include "text_arrow_boxBuiltin.hpp"
#include "axtoolbarbtnBuiltin.hpp"
#include "newAxesToolbarBuiltin.hpp"
#include "web_figure_closeBuiltin.hpp"
#include "web_figure_key_eventBuiltin.hpp"
#include "web_figure_panBuiltin.hpp"
#include "web_figure_sizeBuiltin.hpp"
#include "size_changed_deferredBuiltin.hpp"
#include "chart_relayoutBuiltin.hpp"
#include "web_flush_callbacksBuiltin.hpp"
#include "web_figure_referenceBuiltin.hpp"
#include "web_raster_pngBuiltin.hpp"
#include "web_uicontrol_actionBuiltin.hpp"
#include "figure_mouse_eventBuiltin.hpp"
#include "uicomponent_eventBuiltin.hpp"
#include "uitable_style_configurationsBuiltin.hpp"
#include "figure_native_geometryBuiltin.hpp"
#include "web_renderer_infoBuiltin.hpp"
#include "rendererinfoBuiltin.hpp"
#include "native_screen_infoBuiltin.hpp"
#include "uicontrol_key_eventBuiltin.hpp"
#include "collapseBuiltin.hpp"
#include "expandBuiltin.hpp"
#include "uibuttonBuiltin.hpp"
#include "uibuttongroupBuiltin.hpp"
#include "uicheckboxBuiltin.hpp"
#include "uihtmlBuiltin.hpp"
#include "uitableBuiltin.hpp"
#include "uitreeBuiltin.hpp"
#include "uitreenodeBuiltin.hpp"
#include "uicontextmenuBuiltin.hpp"
#include "uicontrolBuiltin.hpp"
#include "uiprogressdlgBuiltin.hpp"
#include "uidatepickerBuiltin.hpp"
#include "uidropdownBuiltin.hpp"
#include "uieditfieldBuiltin.hpp"
#include "uifigureBuiltin.hpp"
#include "uigaugeBuiltin.hpp"
#include "uiknobBuiltin.hpp"
#include "uilampBuiltin.hpp"
#include "uiimageBuiltin.hpp"
#include "uihyperlinkBuiltin.hpp"
#include "uicolorpickerBuiltin.hpp"
#include "uitoolbarBuiltin.hpp"
#include "uipushtoolBuiltin.hpp"
#include "uitoggletoolBuiltin.hpp"
#include "uisliderBuiltin.hpp"
#include "uiswitchBuiltin.hpp"
#include "uigridlayoutBuiltin.hpp"
#include "uilabelBuiltin.hpp"
#include "uilistboxBuiltin.hpp"
#include "uimenuBuiltin.hpp"
#include "uipanelBuiltin.hpp"
#include "uiradiobuttonBuiltin.hpp"
#include "uispinnerBuiltin.hpp"
#include "uitabBuiltin.hpp"
#include "uitabgroupBuiltin.hpp"
#include "uitextareaBuiltin.hpp"
#include "uitogglebuttonBuiltin.hpp"
#include "dialogBuiltin.hpp"
#include "msgboxBuiltin.hpp"
#include "errordlgBuiltin.hpp"
#include "helpdlgBuiltin.hpp"
#include "warndlgBuiltin.hpp"
#include "waitbarBuiltin.hpp"
#include "figureBuiltin.hpp"
#include "graphics_object_displayBuiltin.hpp"
#include "graphics_object_setBuiltin.hpp"
#include "graphics_object_getBuiltin.hpp"
#include "double_get_setBuiltin.hpp"
#include "graphics_object_fieldnamesBuiltin.hpp"
#include "graphics_object_isequalBuiltin.hpp"
#include "graphics_object_propertiesBuiltin.hpp"
#include "graphics_object_eqBuiltin.hpp"
#include "graphics_object_deleteBuiltin.hpp"
#include "isgraphicsBuiltin.hpp"
#include "listFontsBuiltin.hpp"
#include "getpixelpositionBuiltin.hpp"
#include "grootBuiltin.hpp"
#include "isValidGraphicsPropertyBuiltin.hpp"
#include "canonicalGraphicsPropertyBuiltin.hpp"
#include "graphics_object_ispropBuiltin.hpp"
#include "graphics_object_ishandleBuiltin.hpp"
#include "CloseFigure.hpp"
#include "GOFiguresManager.hpp"
#include "axesBuiltin.hpp"
#include "gcfBuiltin.hpp"
#include "gcaBuiltin.hpp"
#include "gcoBuiltin.hpp"
#include "hittestBuiltin.hpp"
#include "gcboBuiltin.hpp"
#include "gcbfBuiltin.hpp"
#include "gobjectsBuiltin.hpp"
#include "appdataBuiltins.hpp"
#include "closeBuiltin.hpp"
#include "colorbarBuiltin.hpp"
#include "legendBuiltin.hpp"
#include "bubblelegendBuiltin.hpp"
#include "is2DBuiltin.hpp"
#include "refreshBuiltin.hpp"
#include "drawnowBuiltin.hpp"
#include "validatecolorBuiltin.hpp"
#include "waitforbuttonpressBuiltin.hpp"
#include "rbboxBuiltin.hpp"
#include "dragrectBuiltin.hpp"
#include "waitforBuiltin.hpp"
#include "findobjBuiltin.hpp"
#include "findallBuiltin.hpp"
#include "findfigsBuiltin.hpp"
#include "allchildBuiltin.hpp"
#include "copyobjBuiltin.hpp"
#include "resetBuiltin.hpp"
#include "tiledlayoutBuiltin.hpp"
#include "nexttileBuiltin.hpp"
#include "tilenumBuiltin.hpp"
#include "tilerowcolBuiltin.hpp"
#include "addpointsBuiltin.hpp"
#include "clearpointsBuiltin.hpp"
#include "getpointsBuiltin.hpp"
#include "savefigBuiltin.hpp"
#include "openfigBuiltin.hpp"
#include "graphics_payloadBuiltin.hpp"
#include "graphics_from_payloadBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"graphics";
//=============================================================================
static const nlsGateway gateway[] = {
    { "nelson.graphics.internal.animatedline",
        (ptrBuiltin)Nelson::GraphicsGateway::animatedlineBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.annotation", (ptrBuiltin)Nelson::GraphicsGateway::annotationBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.axisCategorical",
        (ptrBuiltin)Nelson::GraphicsGateway::axis_categoricalBuiltin, 0, 3, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.scatter", (ptrBuiltin)Nelson::GraphicsGateway::scatterBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.line", (ptrBuiltin)Nelson::GraphicsGateway::lineBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.stair", (ptrBuiltin)Nelson::GraphicsGateway::stairBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.emptyGraphicsArray",
        (ptrBuiltin)Nelson::GraphicsGateway::emptyGraphicsArrayBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.functionline",
        (ptrBuiltin)Nelson::GraphicsGateway::functionlineBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.parameterizedfunctionline",
        (ptrBuiltin)Nelson::GraphicsGateway::parameterizedfunctionlineBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.parameterizedfunctionsurface",
        (ptrBuiltin)Nelson::GraphicsGateway::parameterizedfunctionsurfaceBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.errorbar", (ptrBuiltin)Nelson::GraphicsGateway::errorbarBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.text", (ptrBuiltin)Nelson::GraphicsGateway::textBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.subplottext",
        (ptrBuiltin)Nelson::GraphicsGateway::subplottextBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.surf", (ptrBuiltin)Nelson::GraphicsGateway::surfBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.fsurf", (ptrBuiltin)Nelson::GraphicsGateway::fsurfBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.fcontour", (ptrBuiltin)Nelson::GraphicsGateway::fcontourBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.fimplicit", (ptrBuiltin)Nelson::GraphicsGateway::fimplicitBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.fimplicit3", (ptrBuiltin)Nelson::GraphicsGateway::fimplicit3Builtin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.fimplicit3Mesh",
        (ptrBuiltin)Nelson::GraphicsGateway::fimplicit3_meshBuiltin, 2, 3,
        CPP_BUILTIN_WITH_EVALUATOR, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.isosurface", (ptrBuiltin)Nelson::GraphicsGateway::isosurfaceBuiltin,
        2, 7, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.light", (ptrBuiltin)Nelson::GraphicsGateway::lightBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.image", (ptrBuiltin)Nelson::GraphicsGateway::imageBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.heatmapchart",
        (ptrBuiltin)Nelson::GraphicsGateway::heatmapchartBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.graphplot", (ptrBuiltin)Nelson::GraphicsGateway::graphplotBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.parallelplot",
        (ptrBuiltin)Nelson::GraphicsGateway::parallelplotBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.scatterhistogram",
        (ptrBuiltin)Nelson::GraphicsGateway::scatterhistogramBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.stem", (ptrBuiltin)Nelson::GraphicsGateway::stemBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.streamslice2d",
        (ptrBuiltin)Nelson::GraphicsGateway::streamslice2dBuiltin, 2, 6, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.raincloudplot",
        (ptrBuiltin)Nelson::GraphicsGateway::raincloudplotBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.violinplot", (ptrBuiltin)Nelson::GraphicsGateway::violinplotBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.wordcloudchart",
        (ptrBuiltin)Nelson::GraphicsGateway::wordcloudchartBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.patch", (ptrBuiltin)Nelson::GraphicsGateway::patchBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.rectangle", (ptrBuiltin)Nelson::GraphicsGateway::rectangleBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.constantline",
        (ptrBuiltin)Nelson::GraphicsGateway::constantlineBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.constantRegion",
        (ptrBuiltin)Nelson::GraphicsGateway::constantRegionBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.polarRegion",
        (ptrBuiltin)Nelson::GraphicsGateway::polarRegionBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.datatip", (ptrBuiltin)Nelson::GraphicsGateway::datatipBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.dataToFigurePixels",
        (ptrBuiltin)Nelson::GraphicsGateway::data_to_figure_pixelsBuiltin, 2, 4, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.graphicsLink",
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_linkBuiltin, -1, 4, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.area", (ptrBuiltin)Nelson::GraphicsGateway::areaBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.bar", (ptrBuiltin)Nelson::GraphicsGateway::barBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.binscatter", (ptrBuiltin)Nelson::GraphicsGateway::binscatterBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.boxchart", (ptrBuiltin)Nelson::GraphicsGateway::boxchartBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.bubblechart",
        (ptrBuiltin)Nelson::GraphicsGateway::bubblechartBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.bubblecloud",
        (ptrBuiltin)Nelson::GraphicsGateway::bubblecloudBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.histogram", (ptrBuiltin)Nelson::GraphicsGateway::histogramBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.histogram2", (ptrBuiltin)Nelson::GraphicsGateway::histogram2Builtin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.piechart", (ptrBuiltin)Nelson::GraphicsGateway::piechartBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.donutchart", (ptrBuiltin)Nelson::GraphicsGateway::donutchartBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.quiver", (ptrBuiltin)Nelson::GraphicsGateway::quiverBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.contour", (ptrBuiltin)Nelson::GraphicsGateway::contourBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.contourc", (ptrBuiltin)Nelson::GraphicsGateway::contourcBuiltin, 1,
        4, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.compassplot",
        (ptrBuiltin)Nelson::GraphicsGateway::compassplotBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.hggroup", (ptrBuiltin)Nelson::GraphicsGateway::hggroupBuiltin, -1,
        1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.hgtransform",
        (ptrBuiltin)Nelson::GraphicsGateway::hgtransformBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.stackedplot",
        (ptrBuiltin)Nelson::GraphicsGateway::stackedplotBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.stackedplotRender",
        (ptrBuiltin)Nelson::GraphicsGateway::stackedplot_renderBuiltin, -1, 3, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.view", (ptrBuiltin)Nelson::GraphicsGateway::viewBuiltin, -1, 4,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.interactionMode",
        (ptrBuiltin)Nelson::GraphicsGateway::interaction_modeBuiltin, -1, -1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.figurePointerState",
        (ptrBuiltin)Nelson::GraphicsGateway::figure_pointer_stateBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.defaultInteractivity",
        (ptrBuiltin)Nelson::GraphicsGateway::default_interactivityBuiltin, 0, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.seriesCycle",
        (ptrBuiltin)Nelson::GraphicsGateway::series_cycleBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.scrollableExtent",
        (ptrBuiltin)Nelson::GraphicsGateway::scrollable_extentBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.getframe", (ptrBuiltin)Nelson::GraphicsGateway::getframeBuiltin, -1,
        2, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webDisplayList",
        (ptrBuiltin)Nelson::GraphicsGateway::web_display_listBuiltin, -1, 6, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigureScene",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_sceneBuiltin, 0, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigureFrame",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_frameBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigureState",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_stateBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigureSnapshot",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_snapshotBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigureHistoryData",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_history_dataBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webGraphicsHandle",
        (ptrBuiltin)Nelson::GraphicsGateway::web_graphics_handleBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.inspectorModel",
        (ptrBuiltin)Nelson::GraphicsGateway::inspector_modelBuiltin, 1, 1,
        CPP_BUILTIN_WITH_EVALUATOR, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigurePick",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_pickBuiltin, 1, 5, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webContextMenu",
        (ptrBuiltin)Nelson::GraphicsGateway::web_context_menuBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.textArrowBox",
        (ptrBuiltin)Nelson::GraphicsGateway::text_arrow_boxBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.axtoolbarbtn",
        (ptrBuiltin)Nelson::GraphicsGateway::axtoolbarbtnBuiltin, 1, 2, CPP_BUILTIN },
    { "nelson.graphics.internal.newAxesToolbar",
        (ptrBuiltin)Nelson::GraphicsGateway::newAxesToolbarBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.webFigureClose",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_closeBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigureKeyEvent",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_key_eventBuiltin, 1, 8, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigurePan",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_panBuiltin, 1, 3, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFigureReference",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_referenceBuiltin, 2, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.sizeChangedDeferred",
        (ptrBuiltin)Nelson::GraphicsGateway::size_changed_deferredBuiltin, 0, 0, CPP_BUILTIN },
    { "nelson.graphics.internal.chartRelayout",
        (ptrBuiltin)Nelson::GraphicsGateway::chart_relayoutBuiltin, 0, 0, CPP_BUILTIN },
    { "nelson.graphics.internal.webFigureSize",
        (ptrBuiltin)Nelson::GraphicsGateway::web_figure_sizeBuiltin, 1, 3, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webFlushCallbacks",
        (ptrBuiltin)Nelson::GraphicsGateway::web_flush_callbacksBuiltin, 1, 0, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webRasterPng",
        (ptrBuiltin)Nelson::GraphicsGateway::web_raster_pngBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webUicontrolAction",
        (ptrBuiltin)Nelson::GraphicsGateway::web_uicontrol_actionBuiltin, 1, 3, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.figureMouseEvent",
        (ptrBuiltin)Nelson::GraphicsGateway::figure_mouse_eventBuiltin, 1, 4, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.uicomponentEvent",
        (ptrBuiltin)Nelson::GraphicsGateway::uicomponent_eventBuiltin, 1, 4, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.uitableStyleConfigurations",
        (ptrBuiltin)Nelson::GraphicsGateway::uitable_style_configurationsBuiltin, 0, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.figureNativeGeometry",
        (ptrBuiltin)Nelson::GraphicsGateway::figure_native_geometryBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "rendererinfo", (ptrBuiltin)Nelson::GraphicsGateway::rendererinfoBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.webRendererInfo",
        (ptrBuiltin)Nelson::GraphicsGateway::web_renderer_infoBuiltin, 0, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.nativeScreenInfo",
        (ptrBuiltin)Nelson::GraphicsGateway::native_screen_infoBuiltin, 1, 0, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.uicontrolKeyEvent",
        (ptrBuiltin)Nelson::GraphicsGateway::uicontrol_key_eventBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    //=============================================================================
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "display"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_displayBuiltin, 0, 2,
        CPP_BUILTIN_WITH_EVALUATOR, NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "disp"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_displayBuiltin, 0, 1,
        CPP_BUILTIN_WITH_EVALUATOR, NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "properties"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_propertiesBuiltin, 0, 1,
        CPP_BUILTIN_WITH_EVALUATOR, NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "fieldnames"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_fieldnamesBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "delete"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_deleteBuiltin, 0, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "set"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_setBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "get"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_getBuiltin, -1, 1,
        CPP_BUILTIN_WITH_EVALUATOR, NLS_OVERLOAD_AUTO_OFF },
    // Graphics handles can be passed as plain numbers (0 is the root), so
    // get/set must accept doubles as well as graphics_object values.
    { OVERLOAD_FUNCTION_NAME(NLS_DOUBLE_STR, "get"),
        (ptrBuiltin)Nelson::GraphicsGateway::double_getBuiltin, -1, 1, CPP_BUILTIN_WITH_EVALUATOR,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_DOUBLE_STR, "set"),
        (ptrBuiltin)Nelson::GraphicsGateway::double_setBuiltin, -1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "isequal"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_isequalBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "isequaln"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_isequalBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "isequalto"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_isequalBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "isprop"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_ispropBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "ishandle"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_ishandleBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "isvalid"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_ishandleBuiltin, 1, 1, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    { OVERLOAD_FUNCTION_NAME(NLS_GO_HANDLE_STR, "eq"),
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_object_eqBuiltin, 1, 2, CPP_BUILTIN,
        NLS_OVERLOAD_AUTO_OFF },
    //=============================================================================
    { "isgraphics", (ptrBuiltin)Nelson::GraphicsGateway::isgraphicsBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.listFonts", (ptrBuiltin)Nelson::GraphicsGateway::listFontsBuiltin,
        1, 0, CPP_BUILTIN },
    { "getpixelposition", (ptrBuiltin)Nelson::GraphicsGateway::getpixelpositionBuiltin, 1, 2,
        CPP_BUILTIN },
    { "groot", (ptrBuiltin)Nelson::GraphicsGateway::grootBuiltin, 1, 0, CPP_BUILTIN },
    { "gobjects", (ptrBuiltin)Nelson::GraphicsGateway::gobjectsBuiltin, 1, -1, CPP_BUILTIN },
    { "setappdata", (ptrBuiltin)Nelson::GraphicsGateway::setappdataBuiltin, 0, 3, CPP_BUILTIN },
    { "getappdata", (ptrBuiltin)Nelson::GraphicsGateway::getappdataBuiltin, 1, -1, CPP_BUILTIN },
    { "isappdata", (ptrBuiltin)Nelson::GraphicsGateway::isappdataBuiltin, 1, 2, CPP_BUILTIN },
    { "rmappdata", (ptrBuiltin)Nelson::GraphicsGateway::rmappdataBuiltin, 0, 2, CPP_BUILTIN },
    { "isValidGraphicsProperty",
        (ptrBuiltin)Nelson::GraphicsGateway::isValidGraphicsPropertyBuiltin, 1, 2, CPP_BUILTIN },
    { "canonicalGraphicsProperty",
        (ptrBuiltin)Nelson::GraphicsGateway::canonicalGraphicsPropertyBuiltin, 1, 2, CPP_BUILTIN },
    { "axes", (ptrBuiltin)Nelson::GraphicsGateway::axesBuiltin, -1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.polaraxes", (ptrBuiltin)Nelson::GraphicsGateway::polaraxesBuiltin,
        -1, 1, CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.uiaxes", (ptrBuiltin)Nelson::GraphicsGateway::uiaxesBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "nelson.graphics.internal.yyaxis", (ptrBuiltin)Nelson::GraphicsGateway::yyaxisBuiltin, -1, 1,
        CPP_BUILTIN, NLS_OVERLOAD_AUTO_OFF },
    { "colorbar", (ptrBuiltin)Nelson::GraphicsGateway::colorbarBuiltin, -1, 1, CPP_BUILTIN },
    { "legend", (ptrBuiltin)Nelson::GraphicsGateway::legendBuiltin, -1, 4, CPP_BUILTIN },
    { "bubblelegend", (ptrBuiltin)Nelson::GraphicsGateway::bubblelegendBuiltin, -1, 1,
        CPP_BUILTIN },
    { "gcf", (ptrBuiltin)Nelson::GraphicsGateway::gcfBuiltin, -1, 0, CPP_BUILTIN },
    { "gca", (ptrBuiltin)Nelson::GraphicsGateway::gcaBuiltin, -1, 0, CPP_BUILTIN },
    { "gco", (ptrBuiltin)Nelson::GraphicsGateway::gcoBuiltin, 1, 1, CPP_BUILTIN },
    { "hittest", (ptrBuiltin)Nelson::GraphicsGateway::hittestBuiltin, 1, 1, CPP_BUILTIN },
    { "gcbo", (ptrBuiltin)Nelson::GraphicsGateway::gcboBuiltin, 2, 0, CPP_BUILTIN },
    { "gcbf", (ptrBuiltin)Nelson::GraphicsGateway::gcbfBuiltin, 1, 0, CPP_BUILTIN },
    { "close", (ptrBuiltin)Nelson::GraphicsGateway::closeBuiltin, -1, 0, CPP_BUILTIN },
    { "is2D", (ptrBuiltin)Nelson::GraphicsGateway::is2DBuiltin, 1, 1, CPP_BUILTIN },
    { "refresh", (ptrBuiltin)Nelson::GraphicsGateway::refreshBuiltin, 0, 1, CPP_BUILTIN },
    { "drawnow", (ptrBuiltin)Nelson::GraphicsGateway::drawnowBuiltin, 0, 1, CPP_BUILTIN },
    { "validatecolor", (ptrBuiltin)Nelson::GraphicsGateway::validatecolorBuiltin, 1, 2,
        CPP_BUILTIN },
    { "figure", (ptrBuiltin)Nelson::GraphicsGateway::figureBuiltin, 1, 1, CPP_BUILTIN },
    { "dialog", (ptrBuiltin)Nelson::GraphicsGateway::dialogBuiltin, 1, -1, CPP_BUILTIN },
    { "msgbox", (ptrBuiltin)Nelson::GraphicsGateway::msgboxBuiltin, -1, -1, CPP_BUILTIN },
    { "helpdlg", (ptrBuiltin)Nelson::GraphicsGateway::helpdlgBuiltin, -1, 2, CPP_BUILTIN },
    { "warndlg", (ptrBuiltin)Nelson::GraphicsGateway::warndlgBuiltin, -1, 3, CPP_BUILTIN },
    { "errordlg", (ptrBuiltin)Nelson::GraphicsGateway::errordlgBuiltin, -1, 3, CPP_BUILTIN },
    { "waitbar", (ptrBuiltin)Nelson::GraphicsGateway::waitbarBuiltin, 1, -3, CPP_BUILTIN },
    { "uicontextmenu", (ptrBuiltin)Nelson::GraphicsGateway::uicontextmenuBuiltin, -1, 1,
        CPP_BUILTIN },
    { "uibutton", (ptrBuiltin)Nelson::GraphicsGateway::uibuttonBuiltin, -1, -1, CPP_BUILTIN },
    { "uibuttongroup", (ptrBuiltin)Nelson::GraphicsGateway::uibuttongroupBuiltin, -1, -1,
        CPP_BUILTIN },
    { "uicheckbox", (ptrBuiltin)Nelson::GraphicsGateway::uicheckboxBuiltin, -1, -1, CPP_BUILTIN },
    { "uicontrol", (ptrBuiltin)Nelson::GraphicsGateway::uicontrolBuiltin, -1, -1, CPP_BUILTIN },
    { "uiprogressdlg", (ptrBuiltin)Nelson::GraphicsGateway::uiprogressdlgBuiltin, 1, -2,
        CPP_BUILTIN },
    { "uidatepicker", (ptrBuiltin)Nelson::GraphicsGateway::uidatepickerBuiltin, -1, -1,
        CPP_BUILTIN },
    { "uidropdown", (ptrBuiltin)Nelson::GraphicsGateway::uidropdownBuiltin, -1, -1, CPP_BUILTIN },
    { "uigauge", (ptrBuiltin)Nelson::GraphicsGateway::uigaugeBuiltin, -1, -1, CPP_BUILTIN },
    { "uiknob", (ptrBuiltin)Nelson::GraphicsGateway::uiknobBuiltin, -1, -1, CPP_BUILTIN },
    { "uilamp", (ptrBuiltin)Nelson::GraphicsGateway::uilampBuiltin, -1, -1, CPP_BUILTIN },
    { "uiimage", (ptrBuiltin)Nelson::GraphicsGateway::uiimageBuiltin, -1, -1, CPP_BUILTIN },
    { "uihyperlink", (ptrBuiltin)Nelson::GraphicsGateway::uihyperlinkBuiltin, -1, -1, CPP_BUILTIN },
    { "uicolorpicker", (ptrBuiltin)Nelson::GraphicsGateway::uicolorpickerBuiltin, -1, -1,
        CPP_BUILTIN },
    { "uitoolbar", (ptrBuiltin)Nelson::GraphicsGateway::uitoolbarBuiltin, -1, -1, CPP_BUILTIN },
    { "uipushtool", (ptrBuiltin)Nelson::GraphicsGateway::uipushtoolBuiltin, -1, -1, CPP_BUILTIN },
    { "uitoggletool", (ptrBuiltin)Nelson::GraphicsGateway::uitoggletoolBuiltin, -1, -1,
        CPP_BUILTIN },
    { "uislider", (ptrBuiltin)Nelson::GraphicsGateway::uisliderBuiltin, -1, -1, CPP_BUILTIN },
    { "uiswitch", (ptrBuiltin)Nelson::GraphicsGateway::uiswitchBuiltin, -1, -1, CPP_BUILTIN },
    { "uieditfield", (ptrBuiltin)Nelson::GraphicsGateway::uieditfieldBuiltin, -1, -1, CPP_BUILTIN },
    { "uilistbox", (ptrBuiltin)Nelson::GraphicsGateway::uilistboxBuiltin, -1, -1, CPP_BUILTIN },
    { "uiradiobutton", (ptrBuiltin)Nelson::GraphicsGateway::uiradiobuttonBuiltin, -1, -1,
        CPP_BUILTIN },
    { "uispinner", (ptrBuiltin)Nelson::GraphicsGateway::uispinnerBuiltin, -1, -1, CPP_BUILTIN },
    { "uihtml", (ptrBuiltin)Nelson::GraphicsGateway::uihtmlBuiltin, -1, -1, CPP_BUILTIN },
    { "nelson.graphics.internal.webUihtmlPull",
        (ptrBuiltin)Nelson::GraphicsGateway::web_uihtml_pullBuiltin, 1, 1, CPP_BUILTIN },
    { "sendEventToHTMLSource", (ptrBuiltin)Nelson::GraphicsGateway::sendeventtohtmlsourceBuiltin,
        -1, -1, CPP_BUILTIN },
    { "uitable", (ptrBuiltin)Nelson::GraphicsGateway::uitableBuiltin, -1, -1, CPP_BUILTIN },
    { "uitextarea", (ptrBuiltin)Nelson::GraphicsGateway::uitextareaBuiltin, -1, -1, CPP_BUILTIN },
    { "uitogglebutton", (ptrBuiltin)Nelson::GraphicsGateway::uitogglebuttonBuiltin, -1, -1,
        CPP_BUILTIN },
    { "uitree", (ptrBuiltin)Nelson::GraphicsGateway::uitreeBuiltin, -1, -1, CPP_BUILTIN },
    { "uitreenode", (ptrBuiltin)Nelson::GraphicsGateway::uitreenodeBuiltin, -1, -1, CPP_BUILTIN },
    { "expand", (ptrBuiltin)Nelson::GraphicsGateway::expandBuiltin, 0, 2, CPP_BUILTIN },
    { "collapse", (ptrBuiltin)Nelson::GraphicsGateway::collapseBuiltin, 0, 2, CPP_BUILTIN },
    { "uifigure", (ptrBuiltin)Nelson::GraphicsGateway::uifigureBuiltin, 1, -1, CPP_BUILTIN },
    { "uigridlayout", (ptrBuiltin)Nelson::GraphicsGateway::uigridlayoutBuiltin, -1, -1,
        CPP_BUILTIN },
    { "uilabel", (ptrBuiltin)Nelson::GraphicsGateway::uilabelBuiltin, -1, -1, CPP_BUILTIN },
    { "uipanel", (ptrBuiltin)Nelson::GraphicsGateway::uipanelBuiltin, -1, -1, CPP_BUILTIN },
    { "uitab", (ptrBuiltin)Nelson::GraphicsGateway::uitabBuiltin, -1, -1, CPP_BUILTIN },
    { "uitabgroup", (ptrBuiltin)Nelson::GraphicsGateway::uitabgroupBuiltin, -1, -1, CPP_BUILTIN },
    { "uimenu", (ptrBuiltin)Nelson::GraphicsGateway::uimenuBuiltin, -1, 1, CPP_BUILTIN },
    { "waitforbuttonpress", (ptrBuiltin)Nelson::GraphicsGateway::waitforbuttonpressBuiltin, -1, 0,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "waitfor", (ptrBuiltin)Nelson::GraphicsGateway::waitforBuiltin, 0, 3,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "rbbox", (ptrBuiltin)Nelson::GraphicsGateway::rbboxBuiltin, 1, 3,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "dragrect", (ptrBuiltin)Nelson::GraphicsGateway::dragrectBuiltin, 1, 2,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "findobj", (ptrBuiltin)Nelson::GraphicsGateway::findobjBuiltin, 1, -1, CPP_BUILTIN },
    { "findall", (ptrBuiltin)Nelson::GraphicsGateway::findallBuiltin, 1, -1, CPP_BUILTIN },
    { "findfigs", (ptrBuiltin)Nelson::GraphicsGateway::findfigsBuiltin, 1, 0, CPP_BUILTIN },
    { "allchild", (ptrBuiltin)Nelson::GraphicsGateway::allchildBuiltin, 1, 1, CPP_BUILTIN },
    { "copyobj", (ptrBuiltin)Nelson::GraphicsGateway::copyobjBuiltin, 1, 2, CPP_BUILTIN },
    { "reset", (ptrBuiltin)Nelson::GraphicsGateway::resetBuiltin, 0, 1, CPP_BUILTIN },
    { "tiledlayout", (ptrBuiltin)Nelson::GraphicsGateway::tiledlayoutBuiltin, 1, 0, CPP_BUILTIN },
    { "nexttile", (ptrBuiltin)Nelson::GraphicsGateway::nexttileBuiltin, 1, 0, CPP_BUILTIN },
    { "tilenum", (ptrBuiltin)Nelson::GraphicsGateway::tilenumBuiltin, 1, 1, CPP_BUILTIN },
    { "tilerowcol", (ptrBuiltin)Nelson::GraphicsGateway::tilerowcolBuiltin, 2, 1, CPP_BUILTIN },
    { "addpoints", (ptrBuiltin)Nelson::GraphicsGateway::addpointsBuiltin, 0, -1, CPP_BUILTIN },
    { "clearpoints", (ptrBuiltin)Nelson::GraphicsGateway::clearpointsBuiltin, 0, 1, CPP_BUILTIN },
    { "getpoints", (ptrBuiltin)Nelson::GraphicsGateway::getpointsBuiltin, 3, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.saveFigure", (ptrBuiltin)Nelson::GraphicsGateway::savefigBuiltin, 1,
        1, CPP_BUILTIN },
    { "nelson.graphics.internal.openFigure", (ptrBuiltin)Nelson::GraphicsGateway::openfigBuiltin, 1,
        4, CPP_BUILTIN },
    { "nelson.graphics.internal.graphicsPayload",
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_payloadBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.graphicsFromPayload",
        (ptrBuiltin)Nelson::GraphicsGateway::graphics_from_payloadBuiltin, 1, 2, CPP_BUILTIN },
};
//=============================================================================
static std::string
graphicsObjectClassNameFromHandle(go_handle handle)
{
    if (isUnassignedGraphicsObject(handle)) {
        return GO_CLASS_NAME_GRAPHICS_PLACEHOLDER_STR;
    }
    GraphicsObject* object = graphicsObjectFromHandle(handle, false);
    return object == nullptr ? std::string() : object->getClassName();
}
//=============================================================================
static bool
initializeGraphicsModule(Nelson::Evaluator* eval)
{
    setGraphicsObjectClassNameResolver(graphicsObjectClassNameFromHandle);
    initializeGraphic();
    return true;
}
//=============================================================================
static bool
finishGraphicsModule(Nelson::Evaluator* eval)
{
    closeAllFigures();
    shutdownGraphic();
    setGraphicsObjectClassNameResolver(nullptr);
    return true;
}
//=============================================================================
NLS_GATEWAY_FUNC_EXTENDED_LAZY(gateway, (void*)initializeGraphicsModule)
//=============================================================================
NLS_GATEWAY_REMOVE_EXTENDED(gateway, (void*)finishGraphicsModule)
//=============================================================================
