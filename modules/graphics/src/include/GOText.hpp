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
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
struct TexBlockLayout;
//=============================================================================
class NLSGRAPHICS_IMPEXP GOText : public GraphicsObject
{
private:
    FontSpec fnt;
    std::wstring text;
    // When the interpreter is TeX and the string carries a super/subscript
    // marker (and is single-line), 'text' holds the raw string (Greek/symbols
    // still resolved at layout time) and the paint path lays out true raised /
    // lowered runs. Otherwise 'text' holds the ready-to-draw string.
    bool texScript = false;
    bool latexScript = false;
    bool stateInitialized = false;
    // The user got this title or label from its axes.
    bool reachedByUser = false;
    // The label of a uiaxes was shown, or its font read: its sizes are in its own units.
    bool fontSizeSettled = false;
    std::wstring
    replaceSpecialCharacters(const std::wstring& text);
    // Anchor of the text (its Position) in window pixels for the projection set on gc.
    // 'plain' reads the Position of a title or of a label as the one of any text, not as
    // the place its axes gives it while it paints.
    bool
    anchorPixels(RenderInterface& gc, int& x, int& y, double* exactX = nullptr,
        double* exactY = nullptr, bool plain = false);
    // A Units change converts Position so the text stays in place.
    void
    convertPositionOnUnitsChange();
    // Text box (no margin) relative to the anchor: width, height and offsets in pixels.
    void
    measureBox(RenderInterface& gc, const FontSpec& paintFont,
        RenderInterface::AlignmentFlag xalign, RenderInterface::AlignmentFlag yalign, int& width,
        int& height, int& xoffset, int& yoffset, TexBlockLayout* layout);

public:
    GOText();
    ~GOText() override;
    virtual std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_TEXT_STR;
    }
    wstringVector
    getVisibleFieldnames() override;
    virtual void
    constructProperties();
    virtual void
    setupDefaults();
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;
    // Position of a text in data units while AffectAutoLimits is on.
    std::vector<double>
    getLimits() override;
    int
    getTextHeightInPixels();
    // Height a line of the text takes in the axes layout: the box of a math layout, or the
    // line height.
    double
    getLineBlockHeightInPixels();
    // Font and string of a text painted as one plain line; false for any richer layout.
    bool
    plainPaint(FontSpec& font, std::wstring& string);
    // Extent [left bottom width height] of the text box in the text Units.
    std::vector<double>
    computeExtent();
    // Brings the Position of a ruler label placed by its axes to where it is drawn, in its
    // Units. True when the Position of this text reads as a plain text position.
    bool
    refreshAutoLabelPosition();
    // Position given by the axes in data coordinates (title, subtitle), kept in the Units
    // of the text.
    void
    setLayoutDataPosition(double x, double y, double z);
    // Position given by the axes at a share of the width of its Position box, a gap in pixels
    // above its top. In data units of a 3D view it lies in the plane of the camera target.
    void
    setLayoutBoxPosition(double widthShare, double gapAbove);
    // Anchor, in window pixels, of a label placed by the user.
    bool
    userAnchorPixels(RenderInterface& gc, double& x, double& y);
    // A title or a label the user never reached keeps its font units when those of the
    // axes change.
    void
    markReachedByUser()
    {
        reachedByUser = true;
    }
    bool
    isReachedByUser() const
    {
        return reachedByUser;
    }
    // Until it is shown or its font is read, a label of a uiaxes takes a FontSize in the
    // font units of the axes.
    void
    settleFontSize()
    {
        fontSizeSettled = true;
    }
    bool
    isFontSizeSettled() const
    {
        return fontSizeSettled;
    }
};
//=============================================================================
} // namespace Nelson
//=============================================================================
