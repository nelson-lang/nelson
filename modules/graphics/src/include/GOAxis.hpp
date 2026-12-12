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
#include <vector>
#include <map>
#include <deque>
#include <algorithm>
#include "nlsGraphics_exports.h"
#include "ArrayOf.hpp"
#include "GenericTable.hpp"
#include "GraphicsObject.hpp"
#include "GOFigure.hpp"
#include "RenderInterface.hpp"
#include "GOTextInterpreterProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class GOText;
//=============================================================================
class NLSGRAPHICS_IMPEXP GOAxis : public GraphicsObject
{
public:
    //=============================================================================
    GOAxis();
    // Paints the selection marks the axes of a figure left during this paint.
    static void
    paintSelectionMarks(GOFigure* figure, RenderInterface& gc);
    // Saved per object, so recycled graphics handles cannot inherit an old view.
    ArrayOf
    navigationReferenceView(bool replace = false);
    // The limits of that view without a fixed data aspect ratio: the zoom out stops there.
    std::vector<double>
    navigationZoomOutLimits();
    //=============================================================================
    ~GOAxis() override;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override;
    //=============================================================================
    wstringVector
    getVisibleFieldnames() override;
    //=============================================================================
    bool
    isPolarAxes();
    //=============================================================================
    static bool
    isPolarAxesOnlyProperty(const std::wstring& name);
    //=============================================================================
    static bool
    isCartesianAxesOnlyProperty(const std::wstring& name);
    //=============================================================================
    void
    updateState() override;
    //=============================================================================
    // Attaching a child only flags the axes dirty. A full updateState() rescans every
    // sibling, which made creating N objects O(N^2). The recompute runs at the next
    // draw or computed-property read.
    void
    markStateDirty();
    // A Position given by the user replaces an outer box given before.
    void
    releaseUserOuterPosition();
    //=============================================================================
    // No-op unless the axes is dirty. Called from the draw path and from computed-property
    // reads.
    void
    updateStateIfDirty();
    //=============================================================================
    bool
    isStateDirty() const
    {
        return m_stateDirty;
    }
    //=============================================================================
    // Materialises Title/Subtitle/X-Y-ZLabel as real text objects if absent, so
    // ax.Title.String = 'x' works without title() having run first.
    void
    ensureTextSubObjects();
    //=============================================================================
    void
    paintMe(RenderInterface& gc) override;
    //=============================================================================
    void
    setupProjectionOnly(RenderInterface& gc, bool updateLimits = true);
    // The projection and the camera of the axes, for painting one child to pick it.
    void
    setupPickProjection(RenderInterface& gc);
    //=============================================================================
    void
    rePackTitleArea();
    // A polar box placed by the axes leaves on each side the larger of its margin and the room
    // its theta labels take past it.
    void
    fitPolarBoxToThetaLabels();
    // Leaves on each side of an auto-placed plot box the larger of the default margin and its
    // decorations; true when Position changed.
    bool
    fitPlotBoxToDecorations();
    // Shrinks the plot box of a subplot cell whose decorations pass its margins: -1 for no
    // such cell, 1 when Position changed, 0 when it stays.
    int
    fitSubplotCell();
    // True for an axes whose plot box that rule places.
    bool
    plotBoxFollowsDecorations();
    // Plot box of such an axes with the default margins only, as it is before its
    // decorations shrink it.
    bool
    defaultPlotBoxInPixels(std::vector<double>& box);
    // Plot box, in pixels, inside the outer box 'outer': inset on each side by the larger of
    // the default margin and of the room of the tick labels, labels and title.
    std::vector<double>
    plotBoxInsideOuterPixels(const std::vector<double>& outer);
    // Default margins [left bottom right top], in pixels, of the plot box inside this outer
    // box.
    bool
    defaultPlotBoxMargins(const std::vector<double>& outer, std::vector<double>& margins);
    // Same from a label of the axes: the axes is marked for its next update when its plot
    // box moved.
    void
    refitPlotBox();
    //=============================================================================
    std::vector<double>
    tightInsetPixels();
    // Room in pixels [bottom top] the decorations of a chart drawn in this axes take: its
    // coordinate tick labels at fontPoints (<= 0: the axes font), labelLines lines of label
    // under them and titleLines lines of bold title above, at 1.1 times that size.
    std::vector<double>
    chartDecorationInsetPixels(double fontPoints, int labelLines, int titleLines);
    // Automatic font size, from baseFontSize, of an axes laid in an outer box of that size.
    static double
    autoFontSizeForOuterBox(double baseFontSize, double outerWidth, double outerHeight);
    // Automatic font size, from baseFontSize, of a plot box of that size, in pixels.
    static double
    autoFontSizeForPlotBox(double baseFontSize, double boxWidth, double boxHeight);
    // TightInset of a 3D view, from the boxes of its tick labels, labels and title. With
    // atLayoutBox, a plot box that follows its decorations is measured where it starts, at
    // the default margins: the room is taken in one pass.
    std::vector<double>
    tightInsetPixels3D(bool atLayoutBox = false);
    // Data position of an automatic ruler label of a 3D view: the point under its anchor at
    // the depth of the middle of its ruler. False when the label has none.
    bool
    autoLabelPosition3D(GraphicsObject* label, std::vector<double>& position);
    // Automatic tick labels of a ruler (0 x, 1 y, 2 z), with the power of ten its
    // Exponent gives or, in auto mode, the one the ticks call for, which is recorded.
    void
    formatRulerTickLabels(int axisKind, const std::vector<double>& ticks, bool logScale,
        std::vector<std::wstring>& labels);
    void
    blankChartPanelEdgeLabels(const std::vector<double>& ticks, double low, double high,
        double pixelsPerUnit, std::vector<std::wstring>& labels);
    // Numeric labels wider than the room between their evenly spaced ticks along a
    // horizontal ruler: one label in k is kept, on the multiples of k steps.
    void
    blankCrowdedTickLabels(const std::vector<double>& ticks, double low, double high,
        double pixelLength, std::vector<std::wstring>& labels);
    // Power of ten written beside the tick labels of a ruler; 0 for none.
    int
    rulerTickExponent(int axisKind);
    // Color, interpreter and tick direction a ruler (0 x, 1 y, 2 z) draws with: its own once
    // set on the ruler, else the axes one.
    std::vector<double>
    rulerTickLabelColor(int axisKind);
    // False once the ruler object of that axis is set to Visible 'off'.
    bool
    rulerVisible(int axisKind);
    TEXT_INTERPRETER_FORMAT
    rulerTickLabelInterpreter(int axisKind);
    std::wstring
    rulerTickDirection(int axisKind);
    bool
    rulerTickDirectionManual(int axisKind);
    // Minor tick values of a ruler, given its visible major ticks and limits.
    std::vector<double>
    rulerMinorTicks(
        int axisKind, const std::vector<double>& ticks, double low, double high, bool logScale);
    // Tick labels of a 2D ruler, in pixels: their depth across the ruler, gap included, and
    // how far they pass each end of the plot box along it. swapped: the x ruler drawn upright
    // or the y ruler drawn level, as a view from straight above turned a quarter turn does.
    void
    rulerTickExtent2D(bool xRuler, double& depth, double& lowOverhang, double& highOverhang,
        bool swapped = false);
    // A 3D view from straight above or below whose rulers lie along the sides of the screen.
    bool
    alignedTopView();
    // The rulers of a view from straight above or below with an up vector along x or y go on
    // the left and at the bottom; past a quarter turn of azimuth (90.5) the level one, the
    // upright one or both go to the other side.
    void
    quarterTurnRulerSides(bool& levelSwapped, bool& uprightSwapped);
    // Whether the x or the y ruler of a 3D view is drawn right of the middle of the box.
    bool
    rulerRightOfBox(bool xRuler);
    // Anchor of the label of a 2D ruler, or of a ruler of an aligned top view, lying on a box
    // edge: past the tick labels, on the outward side (outX, outY) of the ruler middle. False
    // for another ruler.
    bool
    rulerLabelAnchor2D(const std::wstring& labelName, GOText* label, double midX, double midY,
        double outX, double outY, double& x, double& y);
    // Same anchor from the plot box in pixels (left, bottom, width, height), for the label
    // of the x or of the y ruler.
    bool
    rulerLabelBoxAnchor(GOText* label, const std::vector<double>& box, double& x, double& y);
    // The user turned or aligned a label: its automatic alignment and the plot box follow.
    void
    labelOrientationChanged();
    //=============================================================================
    void
    updateOuterPositionFromPosition();
    // The same, whatever the last settled Position, for an axes whose Position drives the
    // layout (not a subplot cell, a uiaxes or a polar axes).
    void
    refreshOuterPositionFromPosition();
    // Loose margins of a subplot cell, as shares of its outer box; false for no such cell.
    bool
    subplotCellLooseShares(double shares[4]);
    //=============================================================================
    // Updates now, or only marks the axes dirty when called from inside its own
    // update (a decoration laying out during the repaint), so it never re-enters.
    void
    requestLayoutUpdate();
    //=============================================================================
    // Pixels between the top of the plot box and the bottom of its title (isTitle) or
    // subtitle: a quarter of the font size in points, a title resting on its subtitle.
    double
    titleGapAbovePlotBox(bool isTitle);
    // Share of the plot box width where TitleHorizontalAlignment puts the titles.
    double
    titleWidthShare();
    //=============================================================================
    // Brings the InnerPosition of an outer-driven uiaxes to its plot box, which follows
    // the tick labels, the labels and the title. Does nothing for another axes.
    void
    syncUiAxesInnerPosition();
    // The user gets the title, the subtitle or a label (name of the axes property): from
    // then on this text follows the font units of the axes.
    void
    markTextReachedByUser(const std::wstring& propertyName);
    // A drawn uiaxes: the labels the user reached take their sizes in their own font units.
    void
    settleShownLabelFonts();
    //=============================================================================
    // OuterPosition written by a layout manager: unlike a user value it keeps
    // later Position edits moving the outer box.
    void
    setLayoutOuterPosition(const std::vector<double>& outerPosition);
    //=============================================================================
    // Position and InnerPosition values set by a layout manager, not flagged as edits.
    void
    setLayoutPosition(const std::vector<double>& position);
    //=============================================================================
    // Position box, in pixels, an outer box leaves after the loose inset or the
    // room its tick labels, axis labels and title need, whichever is larger.
    std::vector<double>
    positionFromOuterPixels(const std::vector<double>& outerPixels);
    //=============================================================================
    std::vector<double>
    layoutUnitsToPixels(const std::vector<double>& values);
    //=============================================================================
    // Inside a uifigure the outer box maps to Position with fixed insets instead.
    bool
    usesUiAxesLayout();
    //=============================================================================
    void
    syncTitleTextLayout();
    //=============================================================================
    // Places the labels of the RAxis and ThetaAxis of a polar axes (its XLabel and YLabel).
    void
    syncPolarRulerLabelLayout();
    //=============================================================================
    // Hides the polar title/subtitle with the axes and shows them back with it.
    void
    syncPolarTitleVisibility();
    //=============================================================================
    std::vector<double>
    mapCamera(const std::vector<double>& point);
    //=============================================================================
    std::vector<double>
    reMap(const std::vector<double>&, bool forceLinearScale);
    //=============================================================================
    void
    reMap(const std::vector<double>&, const std::vector<double>&, const std::vector<double>&,
        std::vector<double>&, std::vector<double>&, std::vector<double>&);
    // count points from xs, ys and zs (zs may be nullptr: z = 0)
    void
    reMap(const double* xs, const double* ys, const double* zs, size_t count,
        std::vector<double>& ax, std::vector<double>& ay, std::vector<double>& az);
    //=============================================================================
    bool
    is2D();
    //=============================================================================
    bool
    renderedAs2D();
    //=============================================================================
    // The Position box, between whole pixels in a 3D view, as its viewport is, or always
    // (wholePixels).
    std::vector<double>
    positionFramePixels(RenderInterface& gc, bool wholePixels = false);
    // Box the pixel and normalized units of its texts count from: the Position box, or the box
    // drawn in a 3D view or with a fixed aspect.
    std::vector<double>
    textFramePixels(RenderInterface& gc, bool wholePixels = false);
    // Screen rectangle of the box as drawn, as a Position.
    std::vector<double>
    drawnBoxPixels(RenderInterface& gc);
    // The same for a 3D view; empty in a 2D view.
    std::vector<double>
    projectedBoxPixels(RenderInterface& gc);
    //=============================================================================
    std::vector<double>
    getClientAreaAsPixels()
    {
        return m_box;
    }
    //=============================================================================
    std::vector<double>
    getPropertyVectorAsPixels(RenderInterface& gc, const std::wstring& name);
    //=============================================================================
    std::vector<double>
    getPropertyVectorAsPixels(const std::wstring& name);
    //=============================================================================
    std::vector<double>
    reInterpUnits(RenderInterface& gc, std::vector<double> a);
    //=============================================================================
    void
    getView(double& azimuth, double& elevation);
    //=============================================================================
    void
    getNormalizedView(double& azimuth, double& elevation);
    //=============================================================================
    void
    setView(double azimuth, double elevation);
    //=============================================================================
    // CameraPosition, CameraTarget and CameraUpVector back to automatic, as a view set
    // through view(az, el), view(2) or set(ax, 'View', v) leaves them.
    void
    resetCameraModes();
    //=============================================================================
    void
    rotateCamera(
        double previousMouseX, double currentMouseX, double previousMouseY, double currentMouseY);
    //=============================================================================
    void
    updateInteractionState();
    //=============================================================================
    bool
    updateViewState();
    //=============================================================================
    void
    invalidateViewState();
    //=============================================================================
    void
    markViewStateReady();
    //=============================================================================
    void
    resetView();
    //=============================================================================
    GOFigure*
    getParentFigure();
    //=============================================================================
    void
    ensureToolbar(int64 axisHandle);
    //=============================================================================
    void
    restoreToolbar(int64 axisHandle);
    //=============================================================================
    // a new toolbar in place of the current one, which is deleted (axtoolbar)
    int64
    replaceToolbar(int64 axisHandle);
    //=============================================================================
    bool
    isDualYAxis();
    //=============================================================================
    // Seeds the inactive side's stashed state and colours both rulers from the first two
    // ColorOrder entries.
    void
    enableDualYAxis();
    //=============================================================================
    // Swaps the canonical Y state with the stashed side when 'side' is not already active.
    void
    setActiveYSide(const std::wstring& side);
    //=============================================================================
    void
    disableDualYAxis();
    //=============================================================================
    void
    applyRulerSideProperty(
        int axisKind, int side, const std::wstring& rulerProperty, const ArrayOf& value);
    //=============================================================================
    // Camera view angle rule shared by the automatic angle, the orthographic zoom and the
    // perspective frustum: the projected data box fills the viewport along its relatively
    // larger extent, and the angle is the one that extent subtends at the camera.
    static bool
    viewAngleSpansWidth(double xSpan, double ySpan, double width, double height);
    //=============================================================================
    static double
    cameraViewAngleForSpan(double span, double distance, double fallback);
    //=============================================================================
    // Series cycle. A new series takes NextSeriesIndex and moves ColorOrderIndex and
    // LineStyleOrderIndex on as LineStyleCyclingMethod says. NextSeriesIndex is 0 once
    // the user sets either index: the series then take SeriesIndex 0 and the colors
    // follow ColorOrderIndex, until cla.
    //=============================================================================
    // Index the next series takes: 0 when the cycle indices were set by the user.
    double
    nextSeriesIndex();
    //=============================================================================
    // Reserves the next series index for an object about to be built, then moves the
    // cycle indices on. Returns the index reserved.
    double
    claimSeriesIndex();
    //=============================================================================
    // Gives a series just built (not yet updated) its SeriesIndex: the one reserved
    // for it, else the next one. A SeriesIndex given by the caller takes nothing and
    // gives a pending reservation back.
    void
    assignSeriesIndex(GraphicsObject* series);
    // Row of ColorOrder a SeriesIndex takes, cycling; empty for no ColorOrder or no index.
    std::vector<double>
    colorOrderColor(double seriesIndex);
    //=============================================================================
    // Restarts the cycle (cla): ColorOrderIndex colorIndex, LineStyleOrderIndex 1.
    void
    resetSeriesCycle(double colorIndex);
    //=============================================================================
    // True for the object types that take a SeriesIndex from the axes.
    static bool
    takesSeriesIndex(GraphicsObject* object);
    //=============================================================================
private:
    struct SeriesClaim
    {
        double seriesIndex;
        double colorIndex;
        double styleIndex;
    };
    std::deque<SeriesClaim> m_pendingSeriesClaims;
    bool m_seriesCycleManual = false;
    // automatic datetime x ticks too close for their labels: every other label is left out
    bool m_datetimeCrowdedXLabels = false;
    //=============================================================================
    void
    refreshNextSeriesIndex();
    //=============================================================================
    void
    setSeriesCycleIndices(double colorIndex, double styleIndex);
    //=============================================================================
    ArrayOf m_navigationReferenceView;
    std::vector<double> m_navigationZoomOutLimits;
    bool m_quietLimitsChanged = false;
    //=============================================================================
    std::vector<double>
    limitsWithoutFixedAspect();
    //=============================================================================
    void
    ensureYAxisRulers();
    //=============================================================================
    void
    syncYAxisRulers();
    //=============================================================================
    void
    ensureSingleAxisRuler(const wchar_t* propName, int axisKind);
    //=============================================================================
    void
    syncSingleAxisRuler(const wchar_t* propName, int axisKind);
    //=============================================================================
    // The value kind ('numeric' | 'datetime') is stored per axis and pushed to the ruler
    // so its Type survives updateState re-runs.
    void
    propagateRulerValueKind(class GORuler* ruler, int axisKind);
    //=============================================================================
    // Copies the axes state of one ruler (0 x, 1 y, 2 z) to it, refreshing first the
    // values that follow the axes while their mode is automatic.
    void
    copyAxesStateToRuler(class GORuler* ruler, int axisKind, int side);
    //=============================================================================
    void
    refreshRulerAutoState(int axisKind);
    //=============================================================================
    void
    syncRulerOverrides();
    //=============================================================================
    std::wstring
    axesPropertyForRulerProperty(int axisKind, int side, const std::wstring& rulerProperty);
    //=============================================================================
    std::vector<double> m_box;
    int64 m_toolbarHandle = 0;
    // Position at the end of the last state update: a Position flagged changed with the same value
    // (figure resize) is not a user edit and must not move OuterPosition.
    std::vector<double> m_settledPosition;
    // OuterPosition was given by the user: later Position edits do not recompute it.
    bool m_outerPositionFromUser = false;
    //=============================================================================
    void
    loadParulaColorMap();
    //=============================================================================
    double x1pos[3], x2pos[3];
    double y1pos[3], y2pos[3];
    double z1pos[3], z2pos[3];
    bool xvisible = true, yvisible = true, zvisible = true;
    unsigned m_viewStateWarmupCount = 0;
    bool m_stateDirty = false;
    // Height taken from the axes by rePackTitleArea, as a fraction of the parent
    // height, so the next call can give it back before measuring the title again.
    double m_titleRepackShrink = 0.0;
    // Pixels [left bottom right top] taken from a polar box by fitPolarBoxToThetaLabels, given
    // back before the labels are measured again.
    double m_polarLabelShrink[4] = { 0.0, 0.0, 0.0, 0.0 };
    // Default margins [left bottom right top] of the plot box, in pixels, of an axes whose
    // units are not normalized; empty when they are shares of the outer box.
    std::vector<double> m_plotBoxMarginPixels;
    // Position the last fit of its grid cell gave an axes placed by subplot, and what its
    // own decorations take past the margins [left bottom right top] of that cell, in pixels.
    std::vector<double> m_subplotFittedPosition;
    double m_subplotCellNeed[4] = { 0., 0., 0., 0. };
    // Data position of the automatic ruler labels of a 3D view, from their last placement.
    std::map<const GraphicsObject*, std::vector<double>> m_autoLabelPositions3D;
    void
    flatLabelAnchor3D(RenderInterface& gc, GOText* label, double px1, double py1, double pz1,
        double limmin, double limmax, double unitx, double unity, double unitz, double ticlen,
        double tickLabelWidth, double& anchorX, double& anchorY);
    void
    recordAutoLabelPosition3D(RenderInterface& gc, GraphicsObject* label, double px1, double py1,
        double pz1, double unitx, double unity, double unitz, double anchorX, double anchorY);
    void
    perspectiveZLabelEdge(RenderInterface& gc, double px1, double py1, double pz1, double limmin,
        double limmax, double unitx, double unity, double unitz, double side, double& edgeX,
        double& edgeY);
    // Nesting depth of updateState: a layout request made while it runs is deferred.
    int m_updateDepth = 0;
    // Orders the series were last colored and styled with: only a new value restyles them.
    std::vector<double> m_appliedColorOrder;
    wstringVector m_appliedLineStyleOrder;
    bool m_seriesOrdersApplied = false;
    // The pending OuterPosition change came from a layout manager, not the user.
    bool m_layoutOuterPosition = false;
    FontSpec m_font;
    GenericTable<std::wstring, GOGenericProperty*> properties;
    //=============================================================================
    void
    updateAxisFont();
    // FontSizeMode auto: shrinks FontSize on a small plot box; true when it changed.
    bool
    applyAutoFontSize();
    // Font size the plot box gives, in automatic mode, an axes of this base size; 0 when
    // the box is not known.
    double
    plotBoxAutoFontSize(double baseFontSize);
    //=============================================================================
    void
    handlePlotBoxFlags();
    //=============================================================================
    void
    maxTickMetric(RenderInterface& gc, const std::vector<std::wstring>& labs, double& maxx,
        double& maxy, bool latex = false);
    //=============================================================================
    // latex: txt is 'latex' markup, set as math when it reads
    void
    drawLabel(RenderInterface& gc, double dx, double dy, double x2, double y2,
        const std::vector<double>& color, const std::wstring& txt, bool manageDirectDraw = true,
        double rotation = 0.0, bool latex = false);
    //=============================================================================
    void
    applyCustomTickLabelFormat(const std::wstring& formatPropertyName,
        const std::vector<double>& tickValues, std::vector<std::wstring>& labels);
    //=============================================================================
    bool
    applyDurationTickLabelFormat(
        int axisKind, const std::vector<double>& tickValues, std::vector<std::wstring>& labels);
    //=============================================================================
    bool
    durationTicks(int axisKind, const std::vector<double>& limits, double pixelLength,
        std::vector<double>& ticks);
    //=============================================================================
    // Datetime rulers: calendar ticks (when automatic), the label formats they call for
    // (when automatic), and the labels.
    // Day steps count from the day dayOrigin (the day the data start in).
    bool
    datetimeTicks(int axisKind, const std::vector<double>& limits, double pixelLength,
        bool autoTicks, double dayOrigin, std::vector<double>& ticks);
    bool
    applyDatetimeTickLabelFormat(
        int axisKind, const std::vector<double>& tickValues, std::vector<std::wstring>& labels);
    bool
    chooseDatetimeStep(int axisKind, double low, double high, double pixelLength, double dayOrigin,
        struct DatetimeTickStep& step, bool& crowded);
    // Automatic tick label format of the ruler of index k (0 x, 1 y, 2 z) for a step,
    // or the display format of its data when that one suits the step.
    std::wstring
    datetimeAutoLabelFormat(
        int k, const struct DatetimeTickStep& step, double spanDays, bool crossesYear);
    // Date written once beside the tick labels of a datetime ruler; empty for none.
    std::wstring
    datetimeSecondaryLabel(int axisKind);
    // True when a power of ten, a duration unit or a date is written past the end of the
    // 2D ruler.
    bool
    rulerHasEndText(int axisKind);
    //=============================================================================
    void
    setupAxis(RenderInterface& gc);
    // picks the box edges the x/y/z rulers lie on for the projection set up in gc
    void
    computeAxisEdges(RenderInterface& gc, const std::vector<double>& limits);
    //=============================================================================
    void
    recalculateTicks();
    void
    retickFixedAspectLimits();
    void
    backWallsOfTopPerspective(std::vector<double>& model);
    bool
    rolledCameraRulers(double widthPx, double heightPx, double lengthPx[3], double angleDeg[3],
        const double* plotBoxAspect);
    //=============================================================================
    int
    getTickCount(
        RenderInterface& gc, double x1, double y1, double z1, double x2, double y2, double z2);
    //=============================================================================
    double
    getAxisPixelLength(
        RenderInterface& gc, double x1, double y1, double z1, double x2, double y2, double z2);
    //=============================================================================
    void
    getAxisPixelDelta(RenderInterface& gc, double x1, double y1, double z1, double x2, double y2,
        double z2, double& length, double& angleDeg);
    //=============================================================================
    double
    flipX(double t);
    //=============================================================================
    double
    flipY(double t);
    //=============================================================================
    double
    flipZ(double t);
    //=============================================================================
    void
    rePackFigure(bool force = false);
    //=============================================================================
    void
    updateLimits(bool x, bool y, bool z, bool a, bool c);
    //=============================================================================
    void
    computeAxisLimits(const std::wstring& axisLimitPropertyName, indexType indexMin,
        indexType indexMax, double& limMin, double& limMax);
    //=============================================================================
    std::vector<double>
    unitsReinterpret(std::vector<double> a);
    //=============================================================================
    std::vector<double>
    getAxisLimits();
    //=============================================================================
    void setAxisLimits(std::vector<double>);
    //=============================================================================
    double
    mapX(double x, bool forceLinearScale = false);
    //=============================================================================
    double
    mapY(double y, bool forceLinearScale = false);
    //=============================================================================
    double
    mapZ(double z, bool forceLinearScale = false);
    //=============================================================================
    void
    setupProjection(RenderInterface& gc, bool updateLimits = true);
    void
    reportCamera(RenderInterface& gc);
    void
    reportDecorations(RenderInterface& gc);
    void
    setupOrthographicProjection(RenderInterface& gc, const std::vector<double>& scale,
        const std::vector<double>& position, std::vector<double> bounds, double defaultViewAngle,
        bool angleSpansWidth);
    // Installs the projection and viewport; a data box overflowing the axes rectangle
    // (manual camera angle) widens the viewport so the overflow is drawn, as the reference does.
    void
    finishProjectionViewport(RenderInterface& gc, const std::vector<double>& position, double left,
        double right, double bottom, double top, double nearDist, double farDist, bool perspective);
    //=============================================================================
    // Returns false when the scene is degenerate for perspective, so the caller falls
    // back to the orthographic projection. zMappedMin/zMappedMax are the data-limit
    // depth bounds in view space; angleSpansWidth says which viewport dimension the
    // camera view angle spans. stretch, when positive, is the width over the height of the
    // box seen orthographically: the view fills the axes box as an orthographic one does.
    bool
    setupPerspectiveProjection(RenderInterface& gc, double zMappedMin, double zMappedMax,
        bool angleSpansWidth, const std::vector<double>& position, double stretch);
    //=============================================================================
    void
    drawBox(RenderInterface& gc);
    //=============================================================================
    void
    drawPolarBackground(RenderInterface& gc);
    //=============================================================================
    void
    drawMinorGridLines(RenderInterface& gc);
    //=============================================================================
    void
    drawGridLines(RenderInterface& gc);
    //=============================================================================
    void
    drawAxisLines(RenderInterface& gc);
    //=============================================================================
    void
    drawTickMarks(RenderInterface& gc);
    //=============================================================================
    void
    drawTickLabels(RenderInterface& gc, const std::vector<double>& color,
        const std::vector<double>& labelColor, double px1, double py1, double pz1, double px2,
        double py2, double pz2, double limmin, double limmax, double unitx, double unity,
        double unitz, const std::vector<double>& maptics, const std::vector<double>& minortics,
        const std::vector<std::wstring>& labels, const std::wstring& labelname, double ticlen,
        double ticdir, bool ticBoth = false);
    //=============================================================================
    void
    drawAxisLabels(RenderInterface& gc);
    // Paints the data tips of the series of the axes over its data and decorations.
    void
    drawDataTips(RenderInterface& gc);
    //=============================================================================
    void
    drawChildren(RenderInterface& gc);
    //=============================================================================
    // Clip cuboid in mapped coordinates, disabled when Clipping is 'off'.
    RenderClipBox
    computeChildrenClipBox();
    //=============================================================================
    // Used to switch the active side, and transiently to draw the inactive ruler through
    // the single-sided path.
    void
    swapSecondaryYState();
    //=============================================================================
    void
    updateSecondaryYLimits();
    //=============================================================================
    void
    drawSecondaryYRuler(RenderInterface& gc);
    //=============================================================================
    virtual void
    constructProperties();
    //=============================================================================
    void
    setupDefaults();
    //=============================================================================
    void
    updateCamera();
    //=============================================================================
    // Size of the box on screen against a camera centred on it that just fits it: 1 for an
    // automatic view angle, smaller for a wider manual one.
    double
    rulerZoomForCamera(const std::vector<double>& limits);
    //=============================================================================
    // The view angle an automatic CameraViewAngle would take for the camera as it stands
    double
    fittingCameraViewAngle();
    // A perspective with automatic aspect ratios, stretched to the axes box: an automatic view
    // angle frames the height of the box.
    bool
    perspectiveStretchedToBox();
    //=============================================================================
    // View from a CameraPosition posed by hand, toward cameraTarget
    void
    deriveViewFromCamera(
        const std::vector<double>& cameraTarget, double& azimuth, double& elevation);
    //=============================================================================
    void
    updateUnits();
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
