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
#include <vector>
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
#include "RenderInterface.hpp"
#include "DataTipModel.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// A data tip pinned to a point of a series (its Parent): a marker on the point and a
// box listing the rows of the DataTipTemplate of the series at that point.
class NLSGRAPHICS_IMPEXP GODataTip : public GraphicsObject
{
public:
    GODataTip();
    ~GODataTip() override;
    std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_DATATIP_STR;
    }
    void
    constructProperties();
    void
    setupDefaults();
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;
    wstringVector
    getVisibleFieldnames() override;
    // Reads the position, the content and the automatic fonts from the series again.
    void
    refresh();
    // Moves the tip to the point of the series nearest to (x, y, z) in data units; useZ
    // false ignores z. Off the vertices (SnapToDataVertex 'off') the tip stays on the
    // nearest point of the segments of a line.
    void
    moveTo(double x, double y, double z, bool useZ);
    // Moves the tip of a polar series to its point nearest to (theta, r), theta in degrees.
    void
    moveToPolar(double thetaDegrees, double radius);
    // The series the tip belongs to.
    GraphicsObject*
    series();
    // The tip drawn with a highlighted edge: the one created or moved last.
    static void
    setCurrent(int64 handle);
    static int64
    current();
    // Paints the data tips of the children of an axes, over its data.
    static void
    paintDataTipsOf(const std::vector<int64>& children, RenderInterface& gc);
    // DisplayStyle 'window': paints the panel of the figure, over everything else.
    static void
    paintWindowPanelOf(GOFigure* figure, RenderInterface& gc);
    // The visible data tips among the children of an axes, also in its groups.
    static void
    visibleDataTipsOf(const std::vector<int64>& children, std::vector<GODataTip*>& tips);
    // The pixel the tip points at, for a renderer set up with the projection of its axes.
    bool
    pointPixel(RenderInterface& gc, double& px, double& py);
    // The box of the rows, [left bottom width height] in pixels, for the same renderer.
    bool
    labelBox(RenderInterface& gc, std::vector<double>& box);

private:
    // the point a tip is on and the rows it reads
    struct Location
    {
        double x = 0.;
        double y = 0.;
        double z = 0.;
        bool threeD = false;
        bool polar = false;
        double thetaDegrees = 0.;
        double radius = 0.;
        std::vector<DataTipRowText> rows;
    };
    // where the rows are drawn, and the box around them
    struct BoxLayout
    {
        double px = 0.;
        double py = 0.;
        double left = 0.;
        double bottom = 0.;
        double width = 0.;
        double height = 0.;
        bool east = true;
        double gap = 0.;
        double padX = 0.;
        double rowHeight = 0.;
        // DisplayStyle 'window': one tip of the figure reads in a panel in its lower right
        // corner, with the type of its chart as title, and only a tip of the mode shows
        // its point
        bool panel = false;
        bool markerHidden = false;
        std::wstring title;
        FontSpec labelFont;
        FontSpec valueFont;
        std::vector<std::vector<std::wstring>> labelWords;
        std::vector<std::vector<std::wstring>> valueWords;
        std::vector<double> labelWidths;
        std::vector<double> rowWidths;
    };
    bool
    layoutBox(RenderInterface& gc, BoxLayout& layout);
    // the rows an UpdateFcn of the data cursor mode gave, in place of the computed ones
    void
    applyUpdateFcnText(std::vector<DataTipRowText>& rows);
    bool
    layoutWindowPanel(RenderInterface& gc, GOFigure* figure, BoxLayout& layout);
    void
    paintWindowPanel(RenderInterface& gc, const BoxLayout& layout);
    // a tip placed by the data cursor mode, rather than by a script
    bool
    isModeTip();
    // DisplayStyle 'window': the newest tip of the mode, else the newest tip
    static GODataTip*
    windowTipOf(GOFigure* figure);
    void
    layoutRows(std::vector<DataTipRowText>& rows, BoxLayout& layout, double& rowsWidth);
    // creation order: the tips made first keep their place
    std::uint64_t m_order = 0;
    bool
    locate(GraphicsObject* owner, Location& where);
    static bool
    pixelOf(GOAxis* axis, RenderInterface& gc, const Location& where, double& px, double& py);
    bool
    pointAt(const DataTipPoints& points, size_t index, double fraction, double& x, double& y,
        double& z);
    void
    copyTemplateFonts();
};
//=============================================================================
} // namespace Nelson
//=============================================================================
