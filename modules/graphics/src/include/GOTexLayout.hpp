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
// Shared layout and rendering of TeX super/subscript runs for titles, axis labels, legends
// and other text.
//=============================================================================
#include <algorithm>
#include <cmath>
#include <cwctype>
#include <string>
#include <vector>
#include "RenderInterface.hpp"
#include "GOFontSpecHelpers.hpp"
#include "FontMetrics.hpp"
#include "TexToUnicode.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Size ratio per super/subscript level, and the deepest level that still shrinks the font.
constexpr double TEX_SCRIPT_SCALE = 0.7;
constexpr int TEX_MAX_SCALE_DEPTH = 3;
// Raise of a superscript and drop of a subscript, in ascents of the text font; extra drop of
// a subscript under a superscript; extra raise and drop of the scripts of an operator, whose
// subscript starts a little before the end of its advance (in em); extra height of a line
// holding an operator, in em.
constexpr double TEX_SUPERSCRIPT_RAISE = 0.40;
constexpr double TEX_SUBSCRIPT_DROP = 0.215;
constexpr double TEX_STACKED_SUBSCRIPT_DROP = 0.13;
constexpr double TEX_LIMIT_RAISE = 0.2075;
constexpr double TEX_LIMIT_DROP = 0.3365;
constexpr double TEX_LIMIT_SUBSCRIPT_KERN = 0.19;
constexpr double TEX_OPERATOR_EXTRA_HEIGHT = 0.1;
// an operator glyph is drawn that much (in ascents) under the baseline, and the extent of
// its subscript stops that much (in em of the text) over the font of the subscript
constexpr double TEX_OPERATOR_DROP = 0.0625;
constexpr double TEX_LIMIT_SUBSCRIPT_EXTENT_TRIM = 0.14;
// the extent of a script reaches that much (in em of the text) above its font, for each level
// of superscript, and under its font for a subscript
constexpr double TEX_SUPERSCRIPT_EXTENT_PAD = 0.035;
constexpr double TEX_SUBSCRIPT_EXTENT_TRIM = 0.035;
// a \fontsize size is that many points of the String, a tenth larger
constexpr double TEX_FONTSIZE_SCALE = 1.1;
//=============================================================================
// Layout of one TeX run: its font, horizontal position (left edge, from the block origin)
// and width in pixels, the baseline shift of its level (super = up, sub = down) and its color
// when a \color modifier gives one.
struct TexRunLayout
{
    std::wstring text;
    FontSpec font;
    double x = 0.0;
    double width = 0.0;
    double baselineShift = 0.0;
    bool centered = false;
    bool hasColor = false;
    std::vector<double> color;
};
//=============================================================================
// A filled quadrilateral of the block (a fraction bar, a stroke of a drawn sign): its corners
// in order, x from the block origin and y up from the baseline, in pixels.
struct TexRuleLayout
{
    double x[4] = { 0.0, 0.0, 0.0, 0.0 };
    double y[4] = { 0.0, 0.0, 0.0, 0.0 };
};
//=============================================================================
// The whole laid-out block: the runs left-to-right, the total advance width with its side
// margins, and the block extent above / below the baseline of the base-level text.
struct TexBlockLayout
{
    std::vector<TexRunLayout> runs;
    std::vector<TexRuleLayout> rules;
    double totalWidth = 0.0;
    double topAbove = 0.0;
    double botBelow = 0.0;
    bool measuredByRenderer = false;
    // the runs are drawn on one baseline: each by its exact descent, all moved by what
    // rounding the descent of the base font moves it (so the base text stays in place)
    bool exactDescents = false;
    double baselineResidual = 0.0;
};
//=============================================================================
// The exact descent of a font, less the rounded one an anchor of that font uses.
inline double
descentRoundingResidual(const FontSpec& font)
{
    return FontMetrics::descentPixels(font.family, fontSpecPixelSize(font), font.bold, font.italic)
        - goFontDescent(font);
}
//=============================================================================
inline FontSpec
levelFontSpec(const FontSpec& base, int level)
{
    const int depth = std::min(std::abs(level), TEX_MAX_SCALE_DEPTH);
    double scale = 1.0;
    for (int k = 0; k < depth; ++k) {
        scale *= TEX_SCRIPT_SCALE;
    }
    FontSpec f(base);
    if (f.pixelSize > 0) {
        f.pixelSize *= scale;
    } else {
        f.pointSizeF *= scale;
    }
    return f;
}
//=============================================================================
// Cumulative baseline shift (up positive) for a run at the given level. Each step up raises
// by a part of the base ascent, each step down lowers by another, both diminishing with the
// shrinking font so nested scripts stay compact.
inline double
levelBaselineShift(int level, double ascentBase)
{
    const double stepFraction = (level > 0) ? TEX_SUPERSCRIPT_RAISE : TEX_SUBSCRIPT_DROP;
    const int steps = std::abs(level);
    double shift = 0.0;
    double stepSize = stepFraction * ascentBase;
    for (int k = 0; k < steps; ++k) {
        shift += stepSize;
        stepSize *= TEX_SCRIPT_SCALE;
    }
    return (level < 0) ? -shift : shift;
}
//=============================================================================
// True when a TeX string is laid out run by run: a single line holding markup that the
// interpreter can read.
inline bool
texUsesRunLayout(const std::wstring& str)
{
    std::vector<TexRun> runs;
    return str.find(L'\n') == std::wstring::npos && texIsMarkup(str) && texParseRuns(str, runs);
}
//=============================================================================
// The font of a run: the text font at a whole pixel size, with the modifiers of the run.
inline FontSpec
texRunFontSpec(const FontSpec& base, const TexRun& run)
{
    FontSpec f(base);
    if (!run.fontName.empty()) {
        f.family = run.fontName;
    }
    if (run.fontSize > 0.) {
        // the size a modifier gives is not rounded to a whole pixel, and is a tenth larger
        // than the point size of the String
        f.pointSizeF = run.fontSize * TEX_FONTSIZE_SCALE;
        f.pixelSize = f.pointSizeF * (96.0 / 72.0);
    }
    if (run.bold >= 0) {
        f.setWeight(run.bold ? FontSpec::WeightBold : FontSpec::WeightNormal);
    }
    if (run.italic >= 0) {
        f.italic = run.italic != 0;
    }
    return run.level == 0 ? f : levelFontSpec(f, run.level);
}
//=============================================================================
// Height of the line of a marked-up text, without its margins. The reference takes it from the
// hinted metrics of the font: the values of its default sans-serif family are measured for
// each whole pixel size, other families and sizes take about 1.05 em.
inline double
texLineContentPixels(const FontSpec& font, double pixelSize)
{
    static const unsigned char sansContent[] = {
        7,
        8,
        8,
        9,
        10,
        11,
        12,
        14,
        15,
        16,
        16,
        18,
        19,
        20,
        21,
        23,
        23,
        24,
        25,
        26,
        28,
        28,
        29,
        30,
        31,
        32,
        34,
        35,
        36,
        37,
        37,
        39,
        40,
        41,
        42,
        43,
        44,
        45,
        46,
        47,
        48,
        49,
        50,
        51,
        52,
        53,
        55,
        56,
        57,
        57,
        58,
        60,
        61,
        61,
        62,
        64,
        65,
        66,
        67,
        68,
        69,
        70,
        72,
        72,
        73,
        74,
        76,
        77,
        77,
        78,
        80,
        81,
        82,
        83,
        83,
    };
    constexpr int firstSize = 6;
    constexpr int sizeCount = static_cast<int>(sizeof(sansContent));
    static const wchar_t* sansFamilies[] = { L"Arial", L"Helvetica", L"Liberation Sans", L"Arimo" };
    const int size = static_cast<int>(pixelSize);
    if (size == pixelSize && size >= firstSize && size < firstSize + sizeCount) {
        for (const wchar_t* family : sansFamilies) {
            const std::wstring name(family);
            if (font.family.size() == name.size()
                && std::equal(name.begin(), name.end(), font.family.begin(),
                    [](wchar_t a, wchar_t b) { return std::towlower(a) == std::towlower(b); })) {
                return sansContent[size - firstSize];
            }
        }
    }
    return std::round(1.05 * pixelSize);
}
//=============================================================================
// Lays a TeX string out as the reference does once it holds markup: the font goes to a whole
// pixel size, a space is half an em rounded up, binary operators and relations get the math
// spacing of TeX, and the block has a margin of a tenth of an em on each side. The block is
// also a little taller than a line of plain text, below the baseline.
inline TexBlockLayout
buildTexBlockLayout(const std::vector<TexRun>& parsed, const FontSpec& baseFont)
{
    TexBlockLayout layout;
    FontSpec base(baseFont);
    const double pixelSize = std::max(1.0, std::round(fontSpecPixelSize(baseFont)));
    base.pixelSize = pixelSize;
    layout.exactDescents = true;
    layout.baselineResidual = descentRoundingResidual(base);
    const double margin = 0.1 * pixelSize;
    const double ascentBase = goFontAscent(base);
    const double descentBase = goFontDescent(base);
    double x = margin;
    double topAbove = ascentBase;
    double botBelow = descentBase;
    // the line is as high as its tallest \fontsize or the height the font gives, its ascent the
    // largest
    double lineContent = texLineContentPixels(base, pixelSize);
    double lineAscent = ascentBase;
    double lineDescent = descentBase;
    bool hasOperator = false;
    // start and farthest end of each math list: a script that stacks with the first script
    // of its atom starts where that one starts, and the list goes on after the farthest
    int listCount = 1;
    for (const TexRun& r : parsed) {
        listCount = std::max(listCount, r.list + 1);
    }
    std::vector<double> listStarts(listCount, -1.0);
    std::vector<double> listEnds(listCount, -1.0);
    std::vector<int> listParents(listCount, -1);
    // end and em of the operator that ends a list, where its scripts start
    std::vector<double> operatorEnds(listCount, -1.0);
    std::vector<double> operatorEms(listCount, 0.0);
    int previousList = 0;
    for (const TexRun& r : parsed) {
        const int list = std::max(0, r.list);
        listParents[list] = r.parentList < list ? r.parentList : -1;
        if (listStarts[list] < 0.0) {
            const int parent = listParents[list];
            if (parent >= 0 && operatorEnds[parent] >= 0.0) {
                x = operatorEnds[parent]
                    - (r.limits < 0 ? TEX_LIMIT_SUBSCRIPT_KERN * operatorEms[parent] : 0.0);
            } else if (r.stackList >= 0 && r.stackList < listCount
                && listStarts[r.stackList] >= 0.0) {
                x = listStarts[r.stackList];
            }
            listStarts[list] = x;
            listEnds[list] = x;
        } else if (list != previousList) {
            x = std::max(x, listEnds[list]);
        }
        previousList = list;
        TexRunLayout rl;
        rl.text = r.text;
        rl.font = texRunFontSpec(base, r);
        const double em = fontSpecPixelSize(rl.font);
        x += r.spaceBefore * em / 18.0;
        if (r.atomClass == TexAtomClass::Space) {
            x += std::ceil(0.5 * em - 1e-9);
        } else if (!r.text.empty()) {
            // scripts move by the ascent of their atom, at the size a \fontsize gives it
            double ascent = ascentBase;
            if (r.fontSize > 0.0 && r.level != 0) {
                TexRun atom(r);
                atom.level = 0;
                ascent = goFontAscent(texRunFontSpec(base, atom));
            }
            rl.baselineShift = levelBaselineShift(r.level, ascent)
                + (r.limits > 0        ? TEX_LIMIT_RAISE * ascent
                        : r.limits < 0 ? -TEX_LIMIT_DROP * ascent
                                       : 0.0)
                - (r.stackedSubscript && r.limits == 0 ? TEX_STACKED_SUBSCRIPT_DROP * ascent : 0.0)
                - (r.atomClass == TexAtomClass::Op && r.level == 0 ? TEX_OPERATOR_DROP * ascent
                                                                   : 0.0);
            rl.width = FontMetrics::textWidthPixels(
                           rl.text, rl.font.family, em, rl.font.bold, rl.font.italic)
                * (rl.font.stretch > 0 ? rl.font.stretch : 1.0);
            if (r.advanceEm > 0.0) {
                // a symbol takes the advance of the reference: the renderer centers its glyph
                // in it, an operator glyph stays on the left of the room kept for its limits
                rl.width = r.advanceEm * em;
                rl.centered = r.atomClass != TexAtomClass::Op;
            }
            rl.x = x;
            x += rl.width;
            hasOperator = hasOperator || (r.atomClass == TexAtomClass::Op && r.level == 0);
        }
        if (r.atomClass == TexAtomClass::Op) {
            operatorEnds[list] = x;
            operatorEms[list] = em;
        } else if (r.atomClass != TexAtomClass::Space) {
            operatorEnds[list] = -1.0;
        }
        for (int l = list; l >= 0; l = listParents[l]) {
            listEnds[l] = std::max(listEnds[l], x);
        }
        if (r.atomClass == TexAtomClass::Space || r.text.empty()) {
            continue;
        }
        if (r.hasColor) {
            rl.hasColor = true;
            rl.color = { r.color[0], r.color[1], r.color[2] };
        }
        const double asc = goFontAscent(rl.font);
        const double desc = goFontDescent(rl.font);
        if (r.level == 0 && r.limits == 0) {
            lineAscent = std::max(lineAscent, asc);
            lineDescent = std::max(lineDescent, desc);
            if (r.fontSize > 0.0 && !rl.text.empty()) {
                lineContent = std::max(lineContent, fontSpecPixelSize(rl.font));
            }
        } else {
            const double pad = r.level > 0 ? TEX_SUPERSCRIPT_EXTENT_PAD * r.level * pixelSize : 0.0;
            const double trim = r.level >= 0
                ? 0.0
                : (r.limits < 0 ? TEX_LIMIT_SUBSCRIPT_EXTENT_TRIM : TEX_SUBSCRIPT_EXTENT_TRIM)
                    * pixelSize;
            topAbove = std::max(topAbove, rl.baselineShift + asc + pad);
            botBelow = std::max(botBelow, desc - rl.baselineShift - trim);
        }
        layout.runs.push_back(rl);
    }
    if (layout.runs.empty()) {
        // markup that draws nothing is one em high
        botBelow = std::max(0.0, pixelSize - ascentBase);
    } else {
        // the line, with its margins, grows downwards; scripts go out of it, above or below
        const double lineHeight = lineContent + 2.0 * margin
            + (hasOperator ? std::round(TEX_OPERATOR_EXTRA_HEIGHT * pixelSize) : 0.0);
        const double lineBelow = lineHeight - lineAscent;
        topAbove = std::max(topAbove, lineAscent);
        botBelow = std::max(botBelow - lineDescent, 0.0) + lineBelow;
    }
    layout.totalWidth = std::max(x, listEnds[0]) + margin;
    layout.topAbove = topAbove;
    layout.botBelow = botBelow;
    layout.measuredByRenderer = true;
    return layout;
}
//=============================================================================
// The runs are measured with the same font engine as the renderer: nothing to redo.
inline void
remeasureTexBlockLayout(RenderInterface& /*gc*/, TexBlockLayout& layout)
{
    layout.measuredByRenderer = true;
}
//=============================================================================
// Every run is emitted with (Min, Min) so putText places its baseline-left origin. The
// per-run offset (Xloc, Yloc) is relative to the anchor and rotated like putText does, so
// rotated labels still lay out correctly. putText adds the run's own descent for
// (Min, Min), so it is pre-subtracted here.
inline void
drawTexBlockLayout(RenderInterface& gc, double x, double y, const TexBlockLayout& layout,
    const std::vector<double>& color, RenderInterface::AlignmentFlag xalign,
    RenderInterface::AlignmentFlag yalign, double rotation)
{
    double B; // baseline of the base-level text, as a local offset (up +).
    if (yalign == RenderInterface::Max) {
        B = -layout.topAbove;
    } else if (yalign == RenderInterface::Mean) {
        B = (layout.botBelow - layout.topAbove) / 2.0;
    } else {
        B = layout.botBelow;
    }
    const double totalWidth = layout.totalWidth;
    double startX;
    if (xalign == RenderInterface::Mean) {
        startX = -totalWidth / 2.0;
    } else if (xalign == RenderInterface::Max) {
        startX = -totalWidth;
    } else {
        startX = 0.0;
    }
    constexpr double piValue = 3.14159265358979323846;
    const double cosR = std::cos(rotation * piValue / 180.0);
    const double sinR = std::sin(rotation * piValue / 180.0);
    for (const TexRunLayout& run : layout.runs) {
        const double Xloc = startX + run.x + (run.centered ? run.width / 2.0 : 0.0);
        const double Yloc = B + run.baselineShift;
        const double localY = Yloc
            - (layout.exactDescents
                    ? FontMetrics::descentPixels(run.font.family, fontSpecPixelSize(run.font),
                          run.font.bold, run.font.italic)
                        - layout.baselineResidual
                    : goFontDescent(run.font));
        const double a = x + Xloc * cosR - localY * sinR;
        const double b = y + Xloc * sinR + localY * cosR;
        gc.putText(a, b, run.text, run.hasColor ? run.color : color,
            run.centered ? RenderInterface::Mean : RenderInterface::Min, RenderInterface::Min,
            run.font, rotation);
    }
    if (!layout.rules.empty()) {
        gc.color(color);
    }
    for (const TexRuleLayout& rule : layout.rules) {
        double qx[4];
        double qy[4];
        for (int k = 0; k < 4; ++k) {
            const double lx = startX + rule.x[k];
            // the rules follow the baseline the runs are drawn on
            const double ly
                = B + rule.y[k] + (layout.exactDescents ? layout.baselineResidual : 0.0);
            qx[k] = x + lx * cosR - ly * sinR;
            qy[k] = y + lx * sinR + ly * cosR;
        }
        gc.quad(qx[0], qy[0], 0.0, qx[1], qy[1], 0.0, qx[2], qy[2], 0.0, qx[3], qy[3], 0.0);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
