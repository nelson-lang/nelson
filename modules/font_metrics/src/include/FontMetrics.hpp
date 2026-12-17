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
#include "nlsFontMetrics_exports.h"
//=============================================================================
// Self-contained font engine (stb_truetype over bundled Liberation faces and
// installed TTF files, AFM core-font advance tables as fallback).
// The graphics model measures text with it (text Extent, tick label widths) and
// RenderWeb rasterizes glyphs from it. It sits below graphics and render_web.
//
// `family` accepts a real family name ("Times New Roman", "Consolas") or a CSS
// generic ("serif", "sans-serif", "monospace"); it resolves to one of three
// generic families.
//=============================================================================
namespace Nelson {
//=============================================================================
namespace FontMetrics {
    //=============================================================================
    // The code point at position i of a string, i moved past it: a UTF-16 surrogate pair
    // (where wchar_t has 16 bits) gives one code point beyond the basic plane.
    inline char32_t
    nextCodepoint(const std::wstring& text, size_t& i)
    {
        const char32_t first = static_cast<char32_t>(text[i++]);
        if (sizeof(wchar_t) == 2 && first >= 0xD800 && first <= 0xDBFF && i < text.size()) {
            const char32_t second = static_cast<char32_t>(text[i]);
            if (second >= 0xDC00 && second <= 0xDFFF) {
                i++;
                return 0x10000 + ((first - 0xD800) << 10) + (second - 0xDC00);
            }
        }
        return first;
    }
    //=============================================================================
    // CSS family list using the bundled face for a standard family.
    NLSFONTMETRICS_IMPEXP std::string
    genericFamily(const std::wstring& family);
    //=============================================================================
    // True for a family installed on the system or one a generic face stands for
    // (Helvetica, Times, Courier, serif, ...); false for a name nothing draws.
    NLSFONTMETRICS_IMPEXP bool
    isKnownFamily(const std::wstring& family);
    //=============================================================================
    NLSFONTMETRICS_IMPEXP double
    textWidthPixels(const std::wstring& text, const std::wstring& family, double pixelSize,
        bool bold, bool italic);
    //=============================================================================
    // Tight ink height: the descender band counts only when the text has one.
    NLSFONTMETRICS_IMPEXP double
    textHeightPixels(const std::wstring& text, const std::wstring& family, double pixelSize,
        bool bold, bool italic);
    //=============================================================================
    NLSFONTMETRICS_IMPEXP double
    ascentPixels(const std::wstring& family, double pixelSize, bool bold, bool italic);
    //=============================================================================
    // Full hhea line height (raw ascent + descent, no ink clamping) in pixels.
    // Round it to get the reference integers for the '|' bounding box.
    NLSFONTMETRICS_IMPEXP double
    lineHeightPixels(const std::wstring& family, double pixelSize, bool bold, bool italic);
    //=============================================================================
    NLSFONTMETRICS_IMPEXP double
    descentPixels(const std::wstring& family, double pixelSize, bool bold, bool italic);
    //=============================================================================
    NLSFONTMETRICS_IMPEXP double
    glyphAdvancePixels(
        char32_t ch, const std::wstring& family, double pixelSize, bool bold, bool italic);
    //=============================================================================
    // Ink box of one glyph in em fractions, from its pen position: x to the right, y up
    // from the baseline. False when no font file gives it (the box is then empty).
    NLSFONTMETRICS_IMPEXP bool
    glyphInkBox(char32_t ch, const std::wstring& family, bool bold, bool italic, double& x0,
        double& y0, double& x1, double& y1);
    //=============================================================================
    // True when a real TTF was found for the family/style (glyph bitmaps possible).
    NLSFONTMETRICS_IMPEXP bool
    hasRealFont(const std::wstring& family, bool bold, bool italic);
    //=============================================================================
    // True when the font of the family/style itself has a glyph for ch (no fallback face).
    NLSFONTMETRICS_IMPEXP bool
    fontHasGlyph(char32_t ch, const std::wstring& family, bool bold, bool italic);
    //=============================================================================
    // The bytes of the font file that draws the family/style and where its face starts in
    // them (a collection holds several faces): what a document embeds. The bytes stay valid
    // for the whole session. False when no font file gives the face.
    NLSFONTMETRICS_IMPEXP bool
    fontFaceFile(const std::wstring& family, bool bold, bool italic,
        const std::vector<unsigned char>*& bytes, int& faceOffset);
    //=============================================================================
    // Glyph of ch in that face, 0 when the face lacks it.
    NLSFONTMETRICS_IMPEXP int
    fontGlyphIndex(char32_t ch, const std::wstring& family, bool bold, bool italic);
    //=============================================================================
    // 8-bit alpha bitmap of one glyph at the given pixel size, with its offsets
    // relative to the baseline pen position (stb_truetype conventions).
    struct GlyphBitmap
    {
        std::vector<unsigned char> alpha; // width * height, row-major
        int width = 0;
        int height = 0;
        int xoffset = 0;
        int yoffset = 0;
    };
    //=============================================================================
    NLSFONTMETRICS_IMPEXP bool
    glyphBitmap(wchar_t ch, const std::wstring& family, double pixelSize, bool bold, bool italic,
        GlyphBitmap& out);
    //=============================================================================
    // One step of the outline of a glyph, in em fractions from its pen position, x to the
    // right and y up: 'M' moves, 'L' draws a line, 'Q' a curve through (cx, cy), 'C' a
    // curve through (cx, cy) and (cx1, cy1).
    struct GlyphOutlineStep
    {
        char op = 'M';
        double x = 0.0;
        double y = 0.0;
        double cx = 0.0;
        double cy = 0.0;
        double cx1 = 0.0;
        double cy1 = 0.0;
    };
    //=============================================================================
    // Outline and advance (em fractions) of one glyph, from the fallback faces when the
    // family lacks it. False when no font file has it.
    NLSFONTMETRICS_IMPEXP bool
    glyphOutline(char32_t ch, const std::wstring& family, bool bold, bool italic,
        std::vector<GlyphOutlineStep>& outline, double& advance);
    //=============================================================================
    // Family names of the TrueType and OpenType files in the font folders of the
    // system and of the user, sorted and unique; read once.
    NLSFONTMETRICS_IMPEXP const std::vector<std::wstring>&
    installedFontFamilies();
    //=============================================================================
} // namespace FontMetrics
//=============================================================================
} // namespace Nelson
//=============================================================================
