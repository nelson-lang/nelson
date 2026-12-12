//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include <cwctype>
#include <memory>
#include <unordered_map>
#include <vector>
#include "LatexMathLayout.hpp"
#include "FontMetrics.hpp"
#include "TexToUnicode.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static bool
italicCorrectionEm(char32_t ch, double& correction);
//=============================================================================
namespace {
    //=============================================================================
    const wchar_t* const SERIF_FAMILY = L"Times New Roman";
    const wchar_t* const SANS_FAMILY = L"Arial";
    const wchar_t* const MONO_FAMILY = L"Courier New";
    // the face of the calligraphic letters: one script face for all of them
    const wchar_t* const SCRIPT_FAMILY = L"Segoe UI Symbol, Cambria Math, serif";
    //=============================================================================
    // TeX font parameters, in em of the style they apply to.
    constexpr double PI = 3.14159265358979323846;
    constexpr double SIGMA_NUM1 = 0.575;
    constexpr double SIGMA_DENOM1 = 0.64;
    constexpr double SIGMA_NUM2 = 0.394;
    constexpr double SIGMA_DENOM2 = 0.345;
    constexpr double SIGMA_SUP1 = 0.43;
    constexpr double SIGMA_SUP2 = 0.377;
    constexpr double SIGMA_SUP3 = 0.3;
    constexpr double SIGMA_SUB1 = 0.15;
    constexpr double SIGMA_SUB2 = 0.247;
    constexpr double SIGMA_SUP_DROP = 0.386;
    constexpr double SIGMA_SUB_DROP = 0.05;
    // a sum or a product in a line takes its scripts at its side, the superscript that far
    // under its top and the subscript that far under its bottom, in em
    constexpr double SIDE_LIMIT_SUP_DROP = 0.21;
    constexpr double SIDE_LIMIT_SUB_DROP = 0.15;
    // the axis of the math: signs, fraction bars and delimiters are centered on it, in em
    constexpr double SIGMA_AXIS_HEIGHT = 0.27;
    constexpr double XI_RULE_THICKNESS = 0.05;
    constexpr double XI_BIG_OP_SPACING1 = 0.111;
    constexpr double XI_BIG_OP_SPACING2 = 0.166;
    constexpr double XI_BIG_OP_SPACING3 = 0.2;
    constexpr double XI_BIG_OP_SPACING4 = 0.6;
    constexpr double XI_BIG_OP_SPACING5 = 0.1;
    // gap between an operator name and the extent of the limit under it
    constexpr double NAMED_OPERATOR_LIMIT_GAP = 0.21;
    // size of a large operator, in em of its style, in text and in display style
    constexpr double LARGE_OP_TEXT_SCALE = 1.08;
    constexpr double LARGE_OP_DISPLAY_SCALE = 1.52;
    // room a sum or a product of a line keeps before and after it, in em: its scripts
    // follow that room
    constexpr double TEXT_LARGE_OP_LEFT_ROOM = 0.056;
    constexpr double TEXT_LARGE_OP_RIGHT_ROOM = 0.089;
    // a displayed sum or product: drawn that size, its ink that far under the baseline
    // (less by the raise when limits are set above and below it), and the room it keeps
    // before and after it, in em
    constexpr double DISPLAY_LARGE_OP_SCALE = 1.58;
    constexpr double DISPLAY_LARGE_OP_DEPTH = 0.32;
    constexpr double DISPLAY_LARGE_OP_LIMITS_RAISE = 0.11;
    constexpr double DISPLAY_LARGE_OP_LEFT_ROOM = 0.056;
    constexpr double DISPLAY_LARGE_OP_RIGHT_ROOM = 0.13;
    // an array: room between its columns, between the extents of its rows, and the height of
    // the middle of its rows over the baseline, in em
    constexpr double ARRAY_COLUMN_GAP = 0.83;
    constexpr double ARRAY_ROW_GAP = 0.525;
    constexpr double ARRAY_MIDDLE_HEIGHT = 0.528;
    // its extent reaches that far over its first row and under its last one, in em, and
    // that much further under it with delimiters around it
    constexpr double ARRAY_DELIMITER_DEPTH = 0.075;
    // \left and \right: share of the height of the body their size covers, and how far an
    // extensible one runs past the ink of the body, in em
    constexpr double DELIMITER_FACTOR = 0.901;
    // the sizes of the reference, in em, and how much each stands over the axis
    const std::pair<double, double> DELIMITER_SIZES[3]
        = { { 1.2, 0.0 }, { 1.8, 0.075 }, { 2.4, 0.075 } };
    constexpr double EXTENSIBLE_ABOVE = 0.12;
    constexpr double EXTENSIBLE_BELOW = 0.16;
    // the stroke of a parenthesis at its tips, and the height of the hooks of an extensible
    // one, in em
    constexpr double DELIMITER_TIP_WIDTH = 0.02;
    constexpr double EXTENSIBLE_HOOK_HEIGHT = 0.75;
    //=============================================================================
    // A parenthesis or a bracket of the reference at one size, in em: its advance, the room
    // before its ink, the width of its ink, its stroke (the stem of a bracket) and the
    // thickness of the arms of a bracket.
    struct DelimiterShape
    {
        double advance;
        double inkLeft;
        double inkWidth;
        double stroke;
        double arm;
    };
    //=============================================================================
    // The shape of a delimiter of a size (step, in em), between the measured ones; step 0
    // is the extensible one.
    inline DelimiterShape
    delimiterShape(bool paren, double step)
    {
        static const double steps[3] = { 1.2, 1.8, 2.4 };
        static const DelimiterShape parens[3] = { { 0.48, 0.126, 0.225, 0.075, 0.0 },
            { 0.595, 0.126, 0.356, 0.094, 0.0 }, { 0.745, 0.163, 0.49, 0.11, 0.0 } };
        static const DelimiterShape brackets[3] = { { 0.39, 0.163, 0.17, 0.056, 0.0375 },
            { 0.456, 0.182, 0.225, 0.056, 0.0375 }, { 0.505, 0.2, 0.263, 0.094, 0.0375 } };
        if (step <= 0.0) {
            return paren ? DelimiterShape { 0.45, 0.032, 0.34, 0.12, 0.0 }
                         : DelimiterShape { 0.45, 0.032, 0.356, 0.094, 0.056 };
        }
        const DelimiterShape* table = paren ? parens : brackets;
        for (int k = 0; k < 3; ++k) {
            if (step <= steps[k] + 1e-9) {
                return table[k];
            }
        }
        return table[2];
    }
    constexpr double ARRAY_EXTENT_MARGIN = 0.03;
    // the big union and intersection of a line count as a glyph that size, in em
    constexpr double BIG_SET_TEXT_SCALE = 1.02;
    constexpr double INFINITY_SCALE = 1.17;
    // advance of the partial sign of the reference, in em
    constexpr double PARTIAL_ADVANCE = 0.47;
    // room before a radical sign, in em
    constexpr double RADICAL_LEFT_ROOM = 0.0275;
    // a hat and a tilde: the least width of their ink, and the least width the extent of
    // the accent takes, in em
    constexpr double HAT_INK_WIDTH = 0.52;
    constexpr double HAT_EXTENT_WIDTH = 0.559;
    constexpr double TILDE_INK_WIDTH = 0.5;
    // the longest bar, in em
    constexpr double BAR_INK_WIDTH = 0.6;
    constexpr double TILDE_EXTENT_WIDTH = 0.684;
    constexpr double SIGN_SCALE = 1.1;
    // the ink of an operator or a relation of the reference is centered on the axis, the
    // plus-minus sign's that much under it, in em
    constexpr double PLUS_MINUS_DROP = 0.047;
    // the bar of a fraction of the reference is drawn that thick, in em (the room it keeps
    // from the numerator and the denominator follows the rule thickness)
    constexpr double FRACTION_RULE_THICKNESS = 0.07;
    // room an operator or a relation of the reference keeps on each side of its ink, in em
    constexpr double SIGN_SIDE_BEARING = 0.033;
    // a superscript clears the baseline by that much over its depth, in em
    constexpr double SUPERSCRIPT_CLEARANCE = 0.334;
    // margin of the block on each side of its material (its ink where it goes further than
    // its advances), in em
    constexpr double BLOCK_SIDE_MARGIN = 0.1;
    // the block extent: each glyph reaches that far above and below its baseline, in em of
    // its size, and the block has that much more above and below, in em of the string
    constexpr double GLYPH_EXTENT_ABOVE = 0.843;
    constexpr double GLYPH_EXTENT_BELOW = 0.063;
    constexpr double BLOCK_PAD_ABOVE = 0.102;
    constexpr double BLOCK_PAD_BELOW = 0.192;
    //=============================================================================
    enum class Style
    {
        Display = 0,
        Text = 1,
        Script = 2,
        ScriptScript = 3
    };
    //=============================================================================
    double
    styleScale(Style style)
    {
        switch (style) {
        case Style::Script:
            return 0.7;
        case Style::ScriptScript:
            return 0.5;
        default:
            return 1.0;
        }
    }
    //=============================================================================
    Style
    superscriptStyle(Style style)
    {
        return (style == Style::Display || style == Style::Text) ? Style::Script
                                                                 : Style::ScriptScript;
    }
    //=============================================================================
    // A fraction is set like a displayed one at the size of its line, as the reference does.
    Style
    fractionStyle(Style style)
    {
        return style == Style::Display ? Style::Text : style;
    }
    //=============================================================================
    enum class Atom
    {
        Ord = 0,
        Op = 1,
        Bin = 2,
        Rel = 3,
        Open = 4,
        Close = 5,
        Punct = 6,
        Inner = 7,
        None = 8
    };
    //=============================================================================
    // Spacing between atoms, in mu (1/18 em): negative values only outside scripts.
    int
    atomSpacing(Atom left, Atom right, bool script)
    {
        static const int table[8][8] = {
            // Ord Op Bin Rel Open Close Punct Inner
            { 0, 3, -4, -5, 0, 0, 0, -3 }, // Ord
            { 3, 3, 0, -5, 0, 0, 0, -3 }, // Op
            { -4, -4, 0, 0, -4, 0, 0, -4 }, // Bin
            { -5, -5, 0, 0, -5, 0, 0, -5 }, // Rel
            { 0, 0, 0, 0, 0, 0, 0, 0 }, // Open
            { 0, 3, -4, -5, 0, 0, 0, -3 }, // Close
            { -3, -3, 0, -3, -3, -3, -3, -3 }, // Punct
            { -3, 3, -4, -5, -3, 0, -3, -3 }, // Inner
        };
        if (left == Atom::None || right == Atom::None) {
            return 0;
        }
        const int value = table[static_cast<int>(left)][static_cast<int>(right)];
        if (value < 0) {
            return script ? 0 : -value;
        }
        return value;
    }
    //=============================================================================
    enum class MathFont
    {
        Default,
        Roman,
        Italic,
        Bold,
        BoldItalic,
        Calligraphic,
        Sans,
        Mono
    };
    //=============================================================================
    struct Glyph
    {
        std::wstring text;
        std::wstring family;
        double x = 0.0;
        double y = 0.0; // baseline, up from the block baseline
        double size = 0.0; // pixels
        double extentSize = 0.0; // the size its extent is measured at, pixels
        double extentOffset = 0.0; // its extent is measured from y + extentOffset
        bool bold = false;
        bool italic = false;
    };
    //=============================================================================
    // A filled quadrilateral: its corners in order, y up from the block baseline.
    struct Rule
    {
        double x[4] = { 0.0, 0.0, 0.0, 0.0 };
        double y[4] = { 0.0, 0.0, 0.0, 0.0 };
        // false for a sign the reference sizes as a glyph: a strut gives its extent
        bool extent = true;
        //=============================================================================
        static Rule
        rectangle(double left, double bottom, double width, double height)
        {
            Rule r;
            r.x[0] = left;
            r.y[0] = bottom;
            r.x[1] = left + width;
            r.y[1] = bottom;
            r.x[2] = left + width;
            r.y[2] = bottom + height;
            r.x[3] = left;
            r.y[3] = bottom + height;
            return r;
        }
    };
    //=============================================================================
    struct Box
    {
        double width = 0.0;
        double height = 0.0;
        double depth = 0.0;
        double italicCorrection = 0.0;
        // how much higher the material stands when limits are set above and below it
        double limitsRaise = 0.0;
        // the baselines of the lowest and of the top row of the fractions stacked in the
        // material, under and over its own baseline
        double rowDepth = 0.0;
        double rowHeight = 0.0;
        bool isCharacter = false;
        std::vector<Glyph> glyphs;
        std::vector<Rule> rules;
        //=============================================================================
        void
        add(const Box& other, double dx, double dy)
        {
            if (other.rowDepth > 0.0) {
                rowDepth = std::max(rowDepth, other.rowDepth - dy);
            }
            if (other.rowHeight > 0.0) {
                rowHeight = std::max(rowHeight, other.rowHeight + dy);
            }
            for (Glyph g : other.glyphs) {
                g.x += dx;
                g.y += dy;
                glyphs.push_back(g);
            }
            for (Rule r : other.rules) {
                for (int k = 0; k < 4; ++k) {
                    r.x[k] += dx;
                    r.y[k] += dy;
                }
                rules.push_back(r);
            }
        }
    };
    //=============================================================================
    enum class NodeKind
    {
        Symbol,
        List,
        Fraction,
        Radical,
        Scripts,
        Accent,
        Space,
        StyleSwitch,
        Delimited,
        Overline,
        Underline,
        Text,
        Array
    };
    //=============================================================================
    enum class Limits
    {
        Never,
        Display,
        Always
    };
    //=============================================================================
    struct Node
    {
        NodeKind kind = NodeKind::List;
        Atom atom = Atom::Ord;
        std::wstring text;
        MathFont font = MathFont::Default;
        bool largeOperator = false;
        Limits limits = Limits::Never;
        bool hasBar = true;
        double space = 0.0; // em, or mu when muSpace
        bool muSpace = false;
        Style style = Style::Text;
        std::wstring left;
        std::wstring right;
        bool wideAccent = false;
        std::vector<std::shared_ptr<Node>> children;
        std::shared_ptr<Node> base;
        std::shared_ptr<Node> sup;
        std::shared_ptr<Node> sub;
        std::shared_ptr<Node> index;
    };
    using NodePtr = std::shared_ptr<Node>;
    //=============================================================================
    NodePtr
    makeNode(NodeKind kind)
    {
        auto node = std::make_shared<Node>();
        node->kind = kind;
        return node;
    }
    //=============================================================================
    struct SymbolInfo
    {
        const wchar_t* glyph;
        Atom atom;
        bool italic;
    };
    //=============================================================================
    const std::unordered_map<std::wstring, SymbolInfo>&
    symbolTable()
    {
        static const std::unordered_map<std::wstring, SymbolInfo> table = {
            // lowercase Greek: italic letters
            { L"alpha", { L"\u03B1", Atom::Ord, true } },
            { L"beta", { L"\u03B2", Atom::Ord, true } },
            { L"gamma", { L"\u03B3", Atom::Ord, true } },
            { L"delta", { L"\u03B4", Atom::Ord, true } },
            { L"epsilon", { L"\u03F5", Atom::Ord, true } },
            { L"varepsilon", { L"\u03B5", Atom::Ord, true } },
            { L"zeta", { L"\u03B6", Atom::Ord, true } },
            { L"eta", { L"\u03B7", Atom::Ord, true } },
            { L"theta", { L"\u03B8", Atom::Ord, true } },
            { L"vartheta", { L"\u03D1", Atom::Ord, true } },
            { L"iota", { L"\u03B9", Atom::Ord, true } },
            { L"kappa", { L"\u03BA", Atom::Ord, true } },
            { L"lambda", { L"\u03BB", Atom::Ord, true } },
            { L"mu", { L"\u03BC", Atom::Ord, true } },
            { L"nu", { L"\u03BD", Atom::Ord, true } },
            { L"xi", { L"\u03BE", Atom::Ord, true } },
            { L"pi", { L"\u03C0", Atom::Ord, true } },
            { L"varpi", { L"\u03D6", Atom::Ord, true } },
            { L"rho", { L"\u03C1", Atom::Ord, true } },
            { L"varrho", { L"\u03F1", Atom::Ord, true } },
            { L"sigma", { L"\u03C3", Atom::Ord, true } },
            { L"varsigma", { L"\u03C2", Atom::Ord, true } },
            { L"tau", { L"\u03C4", Atom::Ord, true } },
            { L"upsilon", { L"\u03C5", Atom::Ord, true } },
            { L"phi", { L"\u03D5", Atom::Ord, true } },
            { L"varphi", { L"\u03C6", Atom::Ord, true } },
            { L"chi", { L"\u03C7", Atom::Ord, true } },
            { L"psi", { L"\u03C8", Atom::Ord, true } },
            { L"omega", { L"\u03C9", Atom::Ord, true } },
            // uppercase Greek: upright
            { L"Gamma", { L"\u0393", Atom::Ord, false } },
            { L"Delta", { L"\u0394", Atom::Ord, false } },
            { L"Theta", { L"\u0398", Atom::Ord, false } },
            { L"Lambda", { L"\u039B", Atom::Ord, false } },
            { L"Xi", { L"\u039E", Atom::Ord, false } },
            { L"Pi", { L"\u03A0", Atom::Ord, false } },
            { L"Sigma", { L"\u03A3", Atom::Ord, false } },
            { L"Upsilon", { L"\u03A5", Atom::Ord, false } },
            { L"Phi", { L"\u03A6", Atom::Ord, false } },
            { L"Psi", { L"\u03A8", Atom::Ord, false } },
            { L"Omega", { L"\u03A9", Atom::Ord, false } },
            // ordinary symbols
            { L"infty", { L"\u221E", Atom::Ord, false } },
            { L"partial", { L"\u2202", Atom::Ord, false } },
            { L"nabla", { L"\u2207", Atom::Ord, false } },
            { L"forall", { L"\u2200", Atom::Ord, false } },
            { L"exists", { L"\u2203", Atom::Ord, false } },
            { L"emptyset", { L"\u2205", Atom::Ord, false } },
            { L"hbar", { L"\u210F", Atom::Ord, false } },
            { L"ell", { L"\u2113", Atom::Ord, false } },
            { L"Re", { L"\u211C", Atom::Ord, false } },
            { L"Im", { L"\u2111", Atom::Ord, false } },
            { L"aleph", { L"\u2135", Atom::Ord, false } },
            { L"wp", { L"\u2118", Atom::Ord, false } },
            { L"prime", { L"\u2032", Atom::Ord, false } },
            { L"angle", { L"\u2220", Atom::Ord, false } },
            { L"neg", { L"\u00AC", Atom::Ord, false } },
            { L"lnot", { L"\u00AC", Atom::Ord, false } },
            { L"surd", { L"\u221A", Atom::Ord, false } },
            { L"top", { L"\u22A4", Atom::Ord, false } },
            { L"bot", { L"\u22A5", Atom::Ord, false } },
            { L"clubsuit", { L"\u2663", Atom::Ord, false } },
            { L"diamondsuit", { L"\u2662", Atom::Ord, false } },
            { L"heartsuit", { L"\u2661", Atom::Ord, false } },
            { L"spadesuit", { L"\u2660", Atom::Ord, false } },
            { L"vert", { L"|", Atom::Ord, false } },
            { L"Vert", { L"\u2016", Atom::Ord, false } },
            { L"backslash", { L"\\", Atom::Ord, false } },
            { L"dagger", { L"\u2020", Atom::Bin, false } },
            { L"ddagger", { L"\u2021", Atom::Bin, false } },
            // binary operators
            { L"pm", { L"\u00B1", Atom::Bin, false } },
            { L"mp", { L"\u2213", Atom::Bin, false } },
            { L"times", { L"\u00D7", Atom::Bin, false } },
            { L"div", { L"\u00F7", Atom::Bin, false } },
            { L"cdot", { L"\u22C5", Atom::Bin, false } },
            { L"ast", { L"\u2217", Atom::Bin, false } },
            { L"star", { L"\u22C6", Atom::Bin, false } },
            { L"circ", { L"\u2218", Atom::Bin, false } },
            { L"bullet", { L"\u2219", Atom::Bin, false } },
            { L"cap", { L"\u2229", Atom::Bin, false } },
            { L"cup", { L"\u222A", Atom::Bin, false } },
            { L"wedge", { L"\u2227", Atom::Bin, false } },
            { L"land", { L"\u2227", Atom::Bin, false } },
            { L"vee", { L"\u2228", Atom::Bin, false } },
            { L"lor", { L"\u2228", Atom::Bin, false } },
            { L"oplus", { L"\u2295", Atom::Bin, false } },
            { L"ominus", { L"\u2296", Atom::Bin, false } },
            { L"otimes", { L"\u2297", Atom::Bin, false } },
            { L"oslash", { L"\u2298", Atom::Bin, false } },
            { L"odot", { L"\u2299", Atom::Bin, false } },
            { L"setminus", { L"\u2216", Atom::Bin, false } },
            { L"wr", { L"\u2240", Atom::Bin, false } },
            { L"amalg", { L"\u2A3F", Atom::Bin, false } },
            // relations
            { L"leq", { L"\u2264", Atom::Rel, false } },
            { L"le", { L"\u2264", Atom::Rel, false } },
            { L"geq", { L"\u2265", Atom::Rel, false } },
            { L"ge", { L"\u2265", Atom::Rel, false } },
            { L"neq", { L"\u2260", Atom::Rel, false } },
            { L"ne", { L"\u2260", Atom::Rel, false } },
            { L"equiv", { L"\u2261", Atom::Rel, false } },
            { L"approx", { L"\u2248", Atom::Rel, false } },
            { L"sim", { L"\u223C", Atom::Rel, false } },
            { L"simeq", { L"\u2243", Atom::Rel, false } },
            { L"cong", { L"\u2245", Atom::Rel, false } },
            { L"propto", { L"\u221D", Atom::Rel, false } },
            { L"ll", { L"\u226A", Atom::Rel, false } },
            { L"gg", { L"\u226B", Atom::Rel, false } },
            { L"in", { L"\u2208", Atom::Rel, false } },
            { L"notin", { L"\u2209", Atom::Rel, false } },
            { L"ni", { L"\u220B", Atom::Rel, false } },
            { L"subset", { L"\u2282", Atom::Rel, false } },
            { L"supset", { L"\u2283", Atom::Rel, false } },
            { L"subseteq", { L"\u2286", Atom::Rel, false } },
            { L"supseteq", { L"\u2287", Atom::Rel, false } },
            { L"perp", { L"\u22A5", Atom::Rel, false } },
            { L"parallel", { L"\u2225", Atom::Rel, false } },
            { L"mid", { L"\u2223", Atom::Rel, false } },
            { L"to", { L"\u2192", Atom::Rel, false } },
            { L"rightarrow", { L"\u2192", Atom::Rel, false } },
            { L"leftarrow", { L"\u2190", Atom::Rel, false } },
            { L"gets", { L"\u2190", Atom::Rel, false } },
            { L"leftrightarrow", { L"\u2194", Atom::Rel, false } },
            { L"uparrow", { L"\u2191", Atom::Rel, false } },
            { L"downarrow", { L"\u2193", Atom::Rel, false } },
            { L"Rightarrow", { L"\u21D2", Atom::Rel, false } },
            { L"Leftarrow", { L"\u21D0", Atom::Rel, false } },
            { L"Leftrightarrow", { L"\u21D4", Atom::Rel, false } },
            { L"mapsto", { L"\u21A6", Atom::Rel, false } },
            { L"longrightarrow", { L"\u27F6", Atom::Rel, false } },
            { L"longleftarrow", { L"\u27F5", Atom::Rel, false } },
            { L"implies", { L"\u27F9", Atom::Rel, false } },
            { L"iff", { L"\u27FA", Atom::Rel, false } },
            { L"vdash", { L"\u22A2", Atom::Rel, false } },
            { L"models", { L"\u22A8", Atom::Rel, false } },
            { L"prec", { L"\u227A", Atom::Rel, false } },
            { L"succ", { L"\u227B", Atom::Rel, false } },
            // delimiters
            { L"langle", { L"\u27E8", Atom::Open, false } },
            { L"rangle", { L"\u27E9", Atom::Close, false } },
            { L"lfloor", { L"\u230A", Atom::Open, false } },
            { L"rfloor", { L"\u230B", Atom::Close, false } },
            { L"lceil", { L"\u2308", Atom::Open, false } },
            { L"rceil", { L"\u2309", Atom::Close, false } },
            { L"lbrace", { L"{", Atom::Open, false } },
            { L"rbrace", { L"}", Atom::Close, false } },
            { L"{", { L"{", Atom::Open, false } },
            { L"}", { L"}", Atom::Close, false } },
            // punctuation and dots
            { L"ldots", { L"\u2026", Atom::Inner, false } },
            { L"dots", { L"\u2026", Atom::Inner, false } },
            { L"cdots", { L"\u22EF", Atom::Inner, false } },
            { L"vdots", { L"\u22EE", Atom::Ord, false } },
            { L"ddots", { L"\u22F1", Atom::Inner, false } },
            // characters escaped by a backslash
            { L"$", { L"$", Atom::Ord, false } },
            { L"%", { L"%", Atom::Ord, false } },
            { L"&", { L"&", Atom::Ord, false } },
            { L"#", { L"#", Atom::Ord, false } },
            { L"_", { L"_", Atom::Ord, false } },
        };
        return table;
    }
    //=============================================================================
    struct OperatorInfo
    {
        const wchar_t* glyph;
        bool large;
        Limits limits;
    };
    //=============================================================================
    const std::unordered_map<std::wstring, OperatorInfo>&
    operatorTable()
    {
        static const std::unordered_map<std::wstring, OperatorInfo> table = {
            { L"sum", { L"\u2211", true, Limits::Display } },
            { L"prod", { L"\u220F", true, Limits::Display } },
            { L"coprod", { L"\u2210", true, Limits::Display } },
            { L"int", { L"\u222B", true, Limits::Never } },
            { L"oint", { L"\u222E", true, Limits::Never } },
            { L"bigcup", { L"\u22C3", true, Limits::Display } },
            { L"bigcap", { L"\u22C2", true, Limits::Display } },
            { L"bigoplus", { L"\u2A01", true, Limits::Display } },
            { L"bigotimes", { L"\u2A02", true, Limits::Display } },
            { L"bigvee", { L"\u22C1", true, Limits::Display } },
            { L"bigwedge", { L"\u22C0", true, Limits::Display } },
            { L"lim", { L"lim", false, Limits::Always } },
            { L"liminf", { L"lim inf", false, Limits::Always } },
            { L"limsup", { L"lim sup", false, Limits::Always } },
            { L"max", { L"max", false, Limits::Always } },
            { L"min", { L"min", false, Limits::Always } },
            { L"sup", { L"sup", false, Limits::Always } },
            { L"inf", { L"inf", false, Limits::Always } },
            { L"det", { L"det", false, Limits::Always } },
            { L"gcd", { L"gcd", false, Limits::Always } },
            { L"Pr", { L"Pr", false, Limits::Always } },
            { L"arg", { L"arg", false, Limits::Never } },
            { L"sin", { L"sin", false, Limits::Never } },
            { L"cos", { L"cos", false, Limits::Never } },
            { L"tan", { L"tan", false, Limits::Never } },
            { L"cot", { L"cot", false, Limits::Never } },
            { L"sec", { L"sec", false, Limits::Never } },
            { L"csc", { L"csc", false, Limits::Never } },
            { L"sinh", { L"sinh", false, Limits::Never } },
            { L"cosh", { L"cosh", false, Limits::Never } },
            { L"tanh", { L"tanh", false, Limits::Never } },
            { L"coth", { L"coth", false, Limits::Never } },
            { L"arcsin", { L"arcsin", false, Limits::Never } },
            { L"arccos", { L"arccos", false, Limits::Never } },
            { L"arctan", { L"arctan", false, Limits::Never } },
            { L"exp", { L"exp", false, Limits::Never } },
            { L"log", { L"log", false, Limits::Never } },
            { L"ln", { L"ln", false, Limits::Never } },
            { L"lg", { L"lg", false, Limits::Never } },
            { L"ker", { L"ker", false, Limits::Never } },
            { L"dim", { L"dim", false, Limits::Never } },
            { L"hom", { L"hom", false, Limits::Never } },
            { L"deg", { L"deg", false, Limits::Never } },
        };
        return table;
    }
    //=============================================================================
    const std::unordered_map<std::wstring, const wchar_t*>&
    accentTable()
    {
        static const std::unordered_map<std::wstring, const wchar_t*> table = {
            { L"hat", L"\u02C6" },
            { L"widehat", L"\u02C6" },
            { L"check", L"\u02C7" },
            { L"tilde", L"\u02DC" },
            { L"widetilde", L"\u02DC" },
            { L"acute", L"\u00B4" },
            { L"grave", L"`" },
            { L"dot", L"\u02D9" },
            { L"ddot", L"\u00A8" },
            { L"breve", L"\u02D8" },
            { L"bar", L"\u00AF" },
            { L"vec", L"\u2192" },
        };
        return table;
    }
    //=============================================================================
    // Space commands, in mu (1/18 em) when the flag is set, otherwise in em.
    bool
    spaceCommand(const std::wstring& name, double& amount, bool& mu)
    {
        mu = true;
        if (name == L",") {
            amount = 3;
        } else if (name == L":" || name == L">") {
            amount = 4;
        } else if (name == L";") {
            amount = 5;
        } else if (name == L"!") {
            amount = -3;
        } else if (name == L"quad") {
            mu = false;
            amount = 1.0;
        } else if (name == L"qquad") {
            mu = false;
            amount = 2.0;
        } else if (name == L" ") {
            // a control space is about half an em wide, twice a space of the font
            mu = false;
            amount = 0.51;
        } else {
            return false;
        }
        return true;
    }
    //=============================================================================
    // Characters a delimiter command or character stands for.
    bool
    delimiterGlyph(const std::wstring& token, std::wstring& glyph)
    {
        static const std::unordered_map<std::wstring, const wchar_t*> table = {
            { L"(", L"(" },
            { L")", L")" },
            { L"[", L"[" },
            { L"]", L"]" },
            { L"|", L"|" },
            { L"/", L"/" },
            { L".", L"" },
            { L"\\{", L"{" },
            { L"\\}", L"}" },
            { L"\\lbrace", L"{" },
            { L"\\rbrace", L"}" },
            { L"\\|", L"\u2016" },
            { L"\\Vert", L"\u2016" },
            { L"\\vert", L"|" },
            { L"\\langle", L"\u27E8" },
            { L"\\rangle", L"\u27E9" },
            { L"\\lfloor", L"\u230A" },
            { L"\\rfloor", L"\u230B" },
            { L"\\lceil", L"\u2308" },
            { L"\\rceil", L"\u2309" },
        };
        auto found = table.find(token);
        if (found == table.end()) {
            return false;
        }
        glyph = found->second;
        return true;
    }
    //=============================================================================
    // closing mark of the body of \left, which ends at \right
    constexpr wchar_t RIGHT_DELIMITER = 1;
    // closing mark of a cell of an array, which ends at &, \\, \cr or \end
    constexpr wchar_t CELL_END = 2;
    //=============================================================================
    class LatexParser
    {
    public:
        explicit LatexParser(const std::wstring& source) : s(source) { }
        //=============================================================================
        // The whole string: text, with inline and display math.
        bool
        parseDocument(NodePtr& root)
        {
            root = makeNode(NodeKind::List);
            size_t i = 0;
            std::wstring text;
            MathFont textFont = MathFont::Roman;
            auto flushText = [&]() {
                if (!text.empty()) {
                    NodePtr t = makeNode(NodeKind::Text);
                    t->text = text;
                    t->font = textFont;
                    root->children.push_back(t);
                    text.clear();
                }
            };
            while (i < s.size()) {
                const wchar_t c = s[i];
                if (c == L'$') {
                    flushText();
                    const bool display = i + 1 < s.size() && s[i + 1] == L'$';
                    pos = i + (display ? 2 : 1);
                    NodePtr math = makeNode(NodeKind::List);
                    NodePtr styleNode = makeNode(NodeKind::StyleSwitch);
                    styleNode->style = display ? Style::Display : Style::Text;
                    math->children.push_back(styleNode);
                    if (!parseMathList(math, MathFont::Default, L'$')) {
                        return false;
                    }
                    if (pos >= s.size() || s[pos] != L'$') {
                        return false;
                    }
                    pos++;
                    if (display) {
                        if (pos >= s.size() || s[pos] != L'$') {
                            return false;
                        }
                        pos++;
                    }
                    root->children.push_back(math);
                    i = pos;
                    continue;
                }
                if (c == L'\\') {
                    std::wstring name;
                    size_t next = readCommand(i, name);
                    if (name == L"textbf" || name == L"textit" || name == L"textrm"
                        || name == L"textsf" || name == L"texttt" || name == L"mbox"
                        || name == L"text") {
                        flushText();
                        std::wstring body;
                        pos = next;
                        if (!readBracedText(body)) {
                            return false;
                        }
                        NodePtr t = makeNode(NodeKind::Text);
                        t->text = body;
                        t->font = textCommandFont(name);
                        root->children.push_back(t);
                        i = pos;
                        continue;
                    }
                    if (name == L"$" || name == L"%" || name == L"&" || name == L"#" || name == L"_"
                        || name == L"{" || name == L"}") {
                        text += name;
                        i = next;
                        continue;
                    }
                    if (name == L"\\") {
                        return false;
                    }
                    return false;
                }
                if (c == L'{' || c == L'}') {
                    // braces of the text group nothing that is drawn
                    i++;
                    continue;
                }
                if (c == L'^' || c == L'_') {
                    return false;
                }
                text += c;
                i++;
            }
            flushText();
            return true;
        }
        //=============================================================================
    private:
        const std::wstring& s;
        size_t pos = 0;
        // inside a \matrix, whose cells end at its closing brace
        bool cellBraces = false;
        //=============================================================================
        static MathFont
        textCommandFont(const std::wstring& name)
        {
            if (name == L"textbf") {
                return MathFont::Bold;
            }
            if (name == L"textit") {
                return MathFont::Italic;
            }
            if (name == L"textsf") {
                return MathFont::Sans;
            }
            if (name == L"texttt") {
                return MathFont::Mono;
            }
            return MathFont::Roman;
        }
        //=============================================================================
        // Reads the command at i (a backslash), returns the index after its name.
        size_t
        readCommand(size_t i, std::wstring& name) const
        {
            size_t j = i + 1;
            if (j >= s.size()) {
                name.clear();
                return j;
            }
            if (std::iswalpha(s[j])) {
                while (j < s.size() && std::iswalpha(s[j])) {
                    j++;
                }
                name = s.substr(i + 1, j - i - 1);
                return j;
            }
            name = s.substr(j, 1);
            return j + 1;
        }
        //=============================================================================
        void
        skipSpaces()
        {
            while (pos < s.size() && std::iswspace(s[pos])) {
                pos++;
            }
        }
        //=============================================================================
        bool
        readBracedText(std::wstring& body)
        {
            skipSpaces();
            if (pos >= s.size() || s[pos] != L'{') {
                return false;
            }
            int depth = 0;
            size_t start = pos + 1;
            for (size_t j = pos; j < s.size(); ++j) {
                if (s[j] == L'\\' && j + 1 < s.size()) {
                    j++;
                    continue;
                }
                if (s[j] == L'{') {
                    depth++;
                } else if (s[j] == L'}') {
                    depth--;
                    if (depth == 0) {
                        body = s.substr(start, j - start);
                        pos = j + 1;
                        return true;
                    }
                }
            }
            return false;
        }
        //=============================================================================
        // The cells of an array, row by row: each row a list of cells, each cell a list. An
        // array ends at \end{array}, a \matrix at its closing brace.
        bool
        parseGrid(NodePtr& grid, MathFont font, bool braced)
        {
            const bool outerBraces = cellBraces;
            cellBraces = braced;
            NodePtr row = makeNode(NodeKind::List);
            bool closed = false;
            while (true) {
                NodePtr cell = makeNode(NodeKind::List);
                if (!parseMathList(cell, font, CELL_END)) {
                    break;
                }
                row->children.push_back(cell);
                skipSpaces();
                if (pos >= s.size()) {
                    break;
                }
                if (s[pos] == L'&') {
                    pos++;
                    continue;
                }
                if (braced && s[pos] == L'}') {
                    pos++;
                    grid->children.push_back(row);
                    closed = true;
                    break;
                }
                std::wstring name;
                const size_t next = readCommand(pos, name);
                if (name == L"\\" || name == L"cr") {
                    pos = next;
                    grid->children.push_back(row);
                    row = makeNode(NodeKind::List);
                    continue;
                }
                if (name == L"end" && !braced) {
                    pos = next;
                    std::wstring environment;
                    if (readBracedText(environment) && environment == L"array") {
                        grid->children.push_back(row);
                        closed = true;
                    }
                }
                break;
            }
            cellBraces = outerBraces;
            // a row separator before the end leaves no row
            if (closed && grid->children.size() > 1) {
                const NodePtr& last = grid->children.back();
                if (last->children.size() == 1 && last->children[0]->children.empty()) {
                    grid->children.pop_back();
                }
            }
            return closed;
        }
        //=============================================================================
        // Math until the closing character (a brace, a dollar, \right) or the end.
        bool
        parseMathList(NodePtr& list, MathFont font, wchar_t closing)
        {
            size_t overAt = std::string::npos;
            NodePtr numerator;
            while (true) {
                skipSpaces();
                if (pos >= s.size()) {
                    return closing == 0;
                }
                const wchar_t c = s[pos];
                if (c == closing && closing != 0) {
                    break;
                }
                if (closing == CELL_END && (c == L'&' || (c == L'}' && cellBraces))) {
                    break;
                }
                if (closing == CELL_END && c == L'\\') {
                    std::wstring name;
                    readCommand(pos, name);
                    if (name == L"\\" || name == L"cr" || name == L"end") {
                        break;
                    }
                }
                if (c == L'}' || c == L'$') {
                    return closing == c;
                }
                if (c == L'\\') {
                    std::wstring name;
                    size_t next = readCommand(pos, name);
                    if (name == L"right") {
                        if (closing != RIGHT_DELIMITER) {
                            return false;
                        }
                        break;
                    }
                    if (name == L"over") {
                        pos = next;
                        overAt = list->children.size();
                        continue;
                    }
                    if (name == L"bf" || name == L"rm" || name == L"it" || name == L"cal"
                        || name == L"sf" || name == L"tt") {
                        pos = next;
                        font = switchFont(name);
                        continue;
                    }
                    if (name == L"displaystyle" || name == L"textstyle" || name == L"scriptstyle"
                        || name == L"scriptscriptstyle") {
                        pos = next;
                        NodePtr styleNode = makeNode(NodeKind::StyleSwitch);
                        styleNode->style = name == L"displaystyle" ? Style::Display
                            : name == L"textstyle"                 ? Style::Text
                            : name == L"scriptstyle"               ? Style::Script
                                                                   : Style::ScriptScript;
                        list->children.push_back(styleNode);
                        continue;
                    }
                }
                NodePtr atom;
                if (!parseAtom(atom, font)) {
                    return false;
                }
                if (!parseScripts(atom, font)) {
                    return false;
                }
                list->children.push_back(atom);
            }
            if (overAt != std::string::npos) {
                NodePtr fraction = makeNode(NodeKind::Fraction);
                NodePtr num = makeNode(NodeKind::List);
                NodePtr den = makeNode(NodeKind::List);
                num->children.assign(list->children.begin(), list->children.begin() + overAt);
                den->children.assign(list->children.begin() + overAt, list->children.end());
                fraction->children = { num, den };
                list->children = { fraction };
            }
            return true;
        }
        //=============================================================================
        static MathFont
        switchFont(const std::wstring& name)
        {
            if (name == L"bf") {
                return MathFont::Bold;
            }
            if (name == L"rm") {
                return MathFont::Roman;
            }
            if (name == L"it") {
                return MathFont::Italic;
            }
            if (name == L"cal") {
                return MathFont::Calligraphic;
            }
            if (name == L"sf") {
                return MathFont::Sans;
            }
            return MathFont::Mono;
        }
        //=============================================================================
        bool
        parseScripts(NodePtr& atom, MathFont font)
        {
            while (true) {
                skipSpaces();
                if (pos >= s.size() || (s[pos] != L'^' && s[pos] != L'_')) {
                    return true;
                }
                const bool superscript = s[pos] == L'^';
                pos++;
                NodePtr argument;
                if (!parseArgument(argument, font)) {
                    return false;
                }
                if (atom->kind != NodeKind::Scripts) {
                    NodePtr scripts = makeNode(NodeKind::Scripts);
                    scripts->base = atom;
                    atom = scripts;
                }
                NodePtr& slot = superscript ? atom->sup : atom->sub;
                if (slot) {
                    return false; // double superscript or subscript
                }
                slot = argument;
            }
        }
        //=============================================================================
        // A braced group or a single token.
        bool
        parseArgument(NodePtr& argument, MathFont font)
        {
            skipSpaces();
            if (pos >= s.size()) {
                return false;
            }
            if (s[pos] == L'{') {
                pos++;
                argument = makeNode(NodeKind::List);
                if (!parseMathList(argument, font, L'}')) {
                    return false;
                }
                pos++;
                return true;
            }
            if (s[pos] == L'}' || s[pos] == L'$' || s[pos] == L'^' || s[pos] == L'_') {
                return false;
            }
            return parseAtom(argument, font);
        }
        //=============================================================================
        bool
        parseOptional(NodePtr& argument, MathFont font)
        {
            skipSpaces();
            if (pos >= s.size() || s[pos] != L'[') {
                return true;
            }
            size_t close = s.find(L']', pos);
            if (close == std::wstring::npos) {
                return false;
            }
            const std::wstring inner = L"{" + s.substr(pos + 1, close - pos - 1) + L"}";
            LatexParser sub(inner);
            sub.pos = 0;
            if (!sub.parseArgument(argument, font)) {
                return false;
            }
            pos = close + 1;
            return true;
        }
        //=============================================================================
        bool
        parseDelimiter(std::wstring& glyph)
        {
            skipSpaces();
            if (pos >= s.size()) {
                return false;
            }
            std::wstring token;
            if (s[pos] == L'\\') {
                std::wstring name;
                size_t next = readCommand(pos, name);
                token = L"\\" + name;
                pos = next;
            } else {
                token = s.substr(pos, 1);
                pos++;
            }
            return delimiterGlyph(token, glyph);
        }
        //=============================================================================
        static void
        setLetterFont(NodePtr& node, MathFont font)
        {
            node->font = font;
        }
        //=============================================================================
        bool
        parseAtom(NodePtr& atom, MathFont font)
        {
            skipSpaces();
            if (pos >= s.size()) {
                return false;
            }
            const wchar_t c = s[pos];
            if (c == L'{') {
                pos++;
                atom = makeNode(NodeKind::List);
                if (!parseMathList(atom, font, L'}')) {
                    return false;
                }
                pos++;
                return true;
            }
            if (c == L'\\') {
                std::wstring name;
                size_t next = readCommand(pos, name);
                pos = next;
                return parseCommand(name, atom, font);
            }
            pos++;
            atom = makeNode(NodeKind::Symbol);
            atom->font = font;
            if (std::iswalpha(c)) {
                atom->text = std::wstring(1, c);
                atom->atom = Atom::Ord;
                return true;
            }
            if (std::iswdigit(c) || c == L'.') {
                atom->text = std::wstring(1, c);
                atom->atom = Atom::Ord;
                if (font == MathFont::Default) {
                    atom->font = MathFont::Roman;
                }
                return true;
            }
            atom->font = font == MathFont::Default ? MathFont::Roman : font;
            switch (c) {
            case L'+':
                atom->text = L"+";
                atom->atom = Atom::Bin;
                return true;
            case L'-':
                atom->text = L"\u2212";
                atom->atom = Atom::Bin;
                return true;
            case L'*':
                atom->text = L"\u2217";
                atom->atom = Atom::Bin;
                return true;
            case L'=':
            case L'<':
            case L'>':
            case L':':
                atom->text = std::wstring(1, c);
                atom->atom = Atom::Rel;
                return true;
            case L',':
            case L';':
                atom->text = std::wstring(1, c);
                atom->atom = Atom::Punct;
                return true;
            case L'(':
            case L'[':
                atom->text = std::wstring(1, c);
                atom->atom = Atom::Open;
                return true;
            case L')':
            case L']':
            case L'!':
            case L'?':
                atom->text = std::wstring(1, c);
                atom->atom = Atom::Close;
                return true;
            case L'|':
            case L'/':
            case L'@':
            case L'"':
                atom->text = std::wstring(1, c);
                atom->atom = Atom::Ord;
                return true;
            case L'\'':
                atom->text = L"\u2032";
                atom->atom = Atom::Ord;
                return true;
            case L'~':
                atom = makeNode(NodeKind::Space);
                atom->space = -1.0;
                return true;
            default:
                break;
            }
            if (c == L'&' || c == L'#' || c == L'%') {
                return false;
            }
            atom->text = std::wstring(1, c);
            atom->atom = Atom::Ord;
            return true;
        }
        //=============================================================================
        bool
        parseCommand(const std::wstring& name, NodePtr& atom, MathFont font)
        {
            if (name.empty()) {
                return false;
            }
            double amount = 0.0;
            bool mu = false;
            if (spaceCommand(name, amount, mu)) {
                atom = makeNode(NodeKind::Space);
                atom->space = amount;
                atom->muSpace = mu;
                return true;
            }
            if (name == L"begin") {
                // only the array environment reads, its columns aligned left, centered or right
                std::wstring environment;
                std::wstring spec;
                if (!readBracedText(environment) || environment != L"array"
                    || !readBracedText(spec)) {
                    return false;
                }
                atom = makeNode(NodeKind::Array);
                for (wchar_t c : spec) {
                    if (c == L'l' || c == L'c' || c == L'r') {
                        atom->text.push_back(c);
                    } else if (!std::iswspace(c)) {
                        return false;
                    }
                }
                return !atom->text.empty() && parseGrid(atom, font, false);
            }
            if (name == L"matrix") {
                // plain TeX: centered columns, rows ended by \cr
                skipSpaces();
                if (pos >= s.size() || s[pos] != L'{') {
                    return false;
                }
                pos++;
                atom = makeNode(NodeKind::Array);
                return parseGrid(atom, font, true);
            }
            const auto& symbols = symbolTable();
            auto symbol = symbols.find(name);
            if (symbol != symbols.end()) {
                atom = makeNode(NodeKind::Symbol);
                atom->text = symbol->second.glyph;
                atom->atom = symbol->second.atom;
                if (font == MathFont::Default) {
                    atom->font = symbol->second.italic ? MathFont::Italic : MathFont::Roman;
                } else {
                    atom->font = font;
                }
                return true;
            }
            const auto& operators = operatorTable();
            auto op = operators.find(name);
            if (op != operators.end()) {
                atom = makeNode(NodeKind::Symbol);
                atom->text = op->second.glyph;
                atom->atom = Atom::Op;
                atom->font = MathFont::Roman;
                atom->largeOperator = op->second.large;
                atom->limits = op->second.limits;
                skipSpaces();
                if (s.compare(pos, 7, L"\\limits") == 0) {
                    atom->limits = Limits::Always;
                    pos += 7;
                } else if (s.compare(pos, 9, L"\\nolimits") == 0) {
                    atom->limits = Limits::Never;
                    pos += 9;
                }
                return true;
            }
            const auto& accents = accentTable();
            auto accent = accents.find(name);
            if (accent != accents.end()) {
                atom = makeNode(NodeKind::Accent);
                atom->text = accent->second;
                atom->wideAccent = name == L"vec" || name == L"bar";
                return parseArgument(atom->base, font);
            }
            if (name == L"frac" || name == L"dfrac" || name == L"tfrac" || name == L"binom") {
                atom = makeNode(NodeKind::Fraction);
                NodePtr num;
                NodePtr den;
                if (!parseArgument(num, font) || !parseArgument(den, font)) {
                    return false;
                }
                atom->children = { num, den };
                if (name == L"binom") {
                    atom->hasBar = false;
                    NodePtr delimited = makeNode(NodeKind::Delimited);
                    delimited->left = L"(";
                    delimited->right = L")";
                    delimited->base = atom;
                    atom = delimited;
                }
                return true;
            }
            if (name == L"sqrt") {
                atom = makeNode(NodeKind::Radical);
                if (!parseOptional(atom->index, font)) {
                    return false;
                }
                return parseArgument(atom->base, font);
            }
            if (name == L"overline" || name == L"underline") {
                atom = makeNode(name == L"overline" ? NodeKind::Overline : NodeKind::Underline);
                return parseArgument(atom->base, font);
            }
            if (name == L"left") {
                atom = makeNode(NodeKind::Delimited);
                if (!parseDelimiter(atom->left)) {
                    return false;
                }
                atom->base = makeNode(NodeKind::List);
                if (!parseMathList(atom->base, font, RIGHT_DELIMITER)) {
                    return false;
                }
                std::wstring right;
                size_t next = readCommand(pos, right);
                if (right != L"right") {
                    return false;
                }
                pos = next;
                return parseDelimiter(atom->right);
            }
            if (name == L"mathbf" || name == L"mathrm" || name == L"mathit" || name == L"mathcal"
                || name == L"mathsf" || name == L"mathtt" || name == L"boldsymbol"
                || name == L"mathnormal") {
                MathFont inner = name == L"mathbf" ? MathFont::Bold
                    : name == L"mathrm"            ? MathFont::Roman
                    : name == L"mathit"            ? MathFont::Italic
                    : name == L"mathcal"           ? MathFont::Calligraphic
                    : name == L"mathsf"            ? MathFont::Sans
                    : name == L"mathtt"            ? MathFont::Mono
                    : name == L"boldsymbol"        ? MathFont::BoldItalic
                                                   : MathFont::Default;
                return parseArgument(atom, inner);
            }
            if (name == L"text" || name == L"textrm" || name == L"textbf" || name == L"textit"
                || name == L"mbox" || name == L"textsf" || name == L"texttt"
                || name == L"operatorname") {
                std::wstring body;
                if (!readBracedText(body)) {
                    return false;
                }
                atom = makeNode(NodeKind::Text);
                atom->text = body;
                atom->font = textCommandFont(name);
                if (name == L"operatorname") {
                    atom->atom = Atom::Op;
                }
                return true;
            }
            return false;
        }
    };
    //=============================================================================
    struct GlyphFont
    {
        std::wstring family;
        bool bold = false;
        bool italic = false;
    };
    //=============================================================================
    GlyphFont
    glyphFont(MathFont font, wchar_t ch)
    {
        GlyphFont g;
        g.family = SERIF_FAMILY;
        switch (font) {
        case MathFont::Default:
            g.italic = std::iswalpha(ch) != 0;
            break;
        case MathFont::Italic:
            g.italic = true;
            break;
        case MathFont::Bold:
            g.bold = true;
            break;
        case MathFont::BoldItalic:
            g.bold = true;
            g.italic = true;
            break;
        case MathFont::Sans:
            g.family = SANS_FAMILY;
            break;
        case MathFont::Mono:
            g.family = MONO_FAMILY;
            break;
        default:
            break;
        }
        return g;
    }
    //=============================================================================
    // Calligraphic letters: the script letters of Unicode, as the reference draws them (a
    // round hand), capitals and small letters. Eleven are in the basic plane; the others,
    // past it, take a surrogate pair where wchar_t has 16 bits. Anything else stays as it is.
    std::wstring
    calligraphicLetter(wchar_t ch)
    {
        static const std::unordered_map<wchar_t, wchar_t> letterlike
            = { { L'B', 0x212C }, { L'E', 0x2130 }, { L'F', 0x2131 }, { L'H', 0x210B },
                  { L'I', 0x2110 }, { L'L', 0x2112 }, { L'M', 0x2133 }, { L'R', 0x211B },
                  { L'e', 0x212F }, { L'g', 0x210A }, { L'o', 0x2134 } };
        auto found = letterlike.find(ch);
        if (found != letterlike.end()) {
            return std::wstring(1, found->second);
        }
        char32_t script = 0;
        if (ch >= L'A' && ch <= L'Z') {
            script = 0x1D49C + static_cast<char32_t>(ch - L'A');
        } else if (ch >= L'a' && ch <= L'z') {
            script = 0x1D4B6 + static_cast<char32_t>(ch - L'a');
        } else {
            return std::wstring(1, ch);
        }
        if (sizeof(wchar_t) == 2) {
            const char32_t offset = script - 0x10000;
            return { static_cast<wchar_t>(0xD800 + (offset >> 10)),
                static_cast<wchar_t>(0xDC00 + (offset & 0x3FF)) };
        }
        return std::wstring(1, static_cast<wchar_t>(script));
    }
    //=============================================================================
    class LatexTypesetter
    {
    public:
        explicit LatexTypesetter(double basePixels) : em0(basePixels) { }
        //=============================================================================
        Box
        typesetDocument(const NodePtr& root)
        {
            Box line;
            for (const NodePtr& child : root->children) {
                Box part;
                if (child->kind == NodeKind::Text) {
                    part = textBox(child->text, child->font, Style::Text);
                } else {
                    part = typesetList(child, Style::Text, false);
                }
                appendBox(line, part, 0.0);
            }
            return line;
        }
        //=============================================================================
    private:
        double em0;
        //=============================================================================
        double
        em(Style style) const
        {
            return em0 * styleScale(style);
        }
        //=============================================================================
        static void
        appendBox(Box& line, const Box& part, double gap)
        {
            line.width += gap;
            line.add(part, line.width, 0.0);
            line.width += part.width;
            line.height = std::max(line.height, part.height);
            line.depth = std::max(line.depth, part.depth);
            line.isCharacter = false;
        }
        //=============================================================================
        // How far the ink of a glyph reaches left of its origin, in pixels.
        static double
        leftOverhang(const Glyph& glyph)
        {
            size_t next = 0;
            if (glyph.text.empty()) {
                return 0.0;
            }
            const char32_t ch = FontMetrics::nextCodepoint(glyph.text, next);
            double x0 = 0.0;
            double y0 = 0.0;
            double x1 = 0.0;
            double y1 = 0.0;
            if (!FontMetrics::glyphInkBox(
                    ch, glyph.family, glyph.bold, glyph.italic, x0, y0, x1, y1)) {
                return 0.0;
            }
            return std::max(0.0, -x0 * glyph.size);
        }
        //=============================================================================
        Box
        glyphBox(const std::wstring& text, const GlyphFont& font, double size) const
        {
            Box box;
            double x = 0.0;
            double inkRight = 0.0;
            for (size_t i = 0; i < text.size();) {
                const char32_t ch = FontMetrics::nextCodepoint(text, i);
                double x0 = 0.0;
                double y0 = 0.0;
                double x1 = 0.0;
                double y1 = 0.0;
                if (FontMetrics::glyphInkBox(
                        ch, font.family, font.bold, font.italic, x0, y0, x1, y1)) {
                    box.height = std::max(box.height, y1 * size);
                    box.depth = std::max(box.depth, -y0 * size);
                    inkRight = x + x1 * size;
                } else if (ch != L' ') {
                    box.height = std::max(box.height,
                        FontMetrics::ascentPixels(font.family, size, font.bold, font.italic) * 0.8);
                }
                x += FontMetrics::glyphAdvancePixels(ch, font.family, size, font.bold, font.italic);
            }
            box.width = x;
            if (font.italic) {
                size_t next = 0;
                const char32_t first = text.empty() ? 0 : FontMetrics::nextCodepoint(text, next);
                double correction = 0.0;
                if (next == text.size() && italicCorrectionEm(first, correction)) {
                    box.italicCorrection = correction * size;
                } else {
                    box.italicCorrection = std::max(0.0, inkRight - x);
                }
            }
            Glyph g;
            g.text = text;
            g.family = font.family;
            g.size = size;
            g.extentSize = size;
            g.bold = font.bold;
            g.italic = font.italic;
            box.glyphs.push_back(g);
            size_t first = 0;
            if (!text.empty()) {
                FontMetrics::nextCodepoint(text, first);
            }
            box.isCharacter = !text.empty() && first == text.size();
            return box;
        }
        //=============================================================================
        Box
        textBox(const std::wstring& text, MathFont font, Style style) const
        {
            GlyphFont g = glyphFont(font == MathFont::Default ? MathFont::Roman : font, L'a');
            Box box = glyphBox(text, g, em(style));
            box.isCharacter = false;
            return box;
        }
        //=============================================================================
        Box
        symbolBox(const NodePtr& node, Style style) const
        {
            std::wstring text = node->text;
            MathFont font = node->font;
            if (font == MathFont::Calligraphic) {
                std::wstring script;
                for (wchar_t ch : text) {
                    script += calligraphicLetter(ch);
                }
                text = script;
                font = MathFont::Roman;
            }
            GlyphFont g = glyphFont(font, text.empty() ? L' ' : text[0]);
            if (node->font == MathFont::Calligraphic) {
                g.family = SCRIPT_FAMILY;
                g.italic = false;
            }
            if (node->largeOperator && (text == L"\u222B" || text == L"\u222E")) {
                return integralBox(style, text == L"\u222E");
            }
            if (node->largeOperator && (text == L"\u22C3" || text == L"\u22C2")) {
                return bigSetBox(style, text == L"\u22C2");
            }
            if (node->largeOperator) {
                const bool display = style == Style::Display;
                const double scale = display ? DISPLAY_LARGE_OP_SCALE : LARGE_OP_TEXT_SCALE;
                Box box = glyphBox(text, g, em(style) * scale);
                // centered on the axis in a line, its ink a little under the baseline in a
                // display
                const double shift = display
                    ? DISPLAY_LARGE_OP_DEPTH * em(style) - box.depth
                    : (box.height - box.depth) / 2.0 - SIGMA_AXIS_HEIGHT * em(style);
                for (Glyph& glyph : box.glyphs) {
                    glyph.y -= shift;
                }
                box.height -= shift;
                box.depth += shift;
                box.isCharacter = false;
                const double left
                    = (display ? DISPLAY_LARGE_OP_LEFT_ROOM : TEXT_LARGE_OP_LEFT_ROOM) * em(style);
                for (Glyph& glyph : box.glyphs) {
                    glyph.x += left;
                }
                if (display) {
                    box.width += left + DISPLAY_LARGE_OP_RIGHT_ROOM * em(style);
                    box.limitsRaise = DISPLAY_LARGE_OP_LIMITS_RAISE * em(style);
                } else {
                    box.width += left + TEXT_LARGE_OP_RIGHT_ROOM * em(style);
                }
                return box;
            }
            // the infinity of the reference is wider than the one of the font
            const double scale = text == L"\u221E" ? INFINITY_SCALE : 1.0;
            Box box = glyphBox(text, g, em(style) * scale);
            for (Glyph& glyph : box.glyphs) {
                glyph.extentSize = em(style);
            }
            if (text == L"\u2202") {
                box.width = PARTIAL_ADVANCE * em(style);
            } else if (text.size() == 1 && (node->atom == Atom::Bin || node->atom == Atom::Rel)
                && !(text[0] >= 0x2190 && text[0] <= 0x21FF)
                && !(text[0] >= 0x27F0 && text[0] <= 0x27FF)) {
                // so are its operators and relations, arrows aside, wider, and in a line wider
                // apart
                box = glyphBox(text, g, em(style) * SIGN_SCALE);
                const double bearing = SIGN_SIDE_BEARING * em(style);
                for (Glyph& glyph : box.glyphs) {
                    glyph.extentSize = em(style);
                    glyph.x += bearing;
                }
                box.width += 2.0 * bearing;
                centerOnAxis(box, text[0], g, style);
            }
            return box;
        }
        //=============================================================================
        // Moves the glyph of an operator or a relation so that its ink is centered on the
        // axis, the plus-minus sign's a little under it. A glyph the font lacks stays where
        // the face that draws it puts it.
        void
        centerOnAxis(Box& box, wchar_t ch, const GlyphFont& font, Style style) const
        {
            if (!FontMetrics::fontHasGlyph(ch, font.family, font.bold, font.italic)) {
                return;
            }
            double x0 = 0.0;
            double y0 = 0.0;
            double x1 = 0.0;
            double y1 = 0.0;
            if (!FontMetrics::glyphInkBox(
                    ch, font.family, font.bold, font.italic, x0, y0, x1, y1)) {
                return;
            }
            const double e = em(style);
            const double size = e * SIGN_SCALE;
            const double target
                = SIGMA_AXIS_HEIGHT * e - (ch == 0x00B1 ? PLUS_MINUS_DROP * e : 0.0);
            const double shift = target - (y0 + y1) / 2.0 * size;
            // the extent stays where the glyph was
            for (Glyph& glyph : box.glyphs) {
                glyph.y += shift;
                glyph.extentOffset -= shift;
            }
            box.height = std::max(0.0, y1 * size + shift);
            box.depth = std::max(0.0, -(y0 * size + shift));
        }
        //=============================================================================
        Box
        scriptsBox(const NodePtr& node, Style style, bool cramped)
        {
            const NodePtr& baseNode = node->base;
            Box base = typesetAtom(baseNode, style, cramped);
            const bool isOperator
                = baseNode->kind == NodeKind::Symbol && baseNode->atom == Atom::Op;
            const bool limits = isOperator
                && (baseNode->limits == Limits::Always
                    || (baseNode->limits == Limits::Display && style == Style::Display));
            const Style supStyle = superscriptStyle(style);
            Box sup;
            Box sub;
            if (node->sup) {
                sup = typesetAtom(node->sup, supStyle, cramped);
            }
            if (node->sub) {
                sub = typesetAtom(node->sub, supStyle, true);
            }
            const double e = em(style);
            if (limits) {
                return limitsBox(base, node->sup ? &sup : nullptr, node->sub ? &sub : nullptr, e,
                    baseNode->largeOperator);
            }
            const double xHeight = this->xHeight(style);
            const double theta = XI_RULE_THICKNESS * e;
            double u = 0.0;
            double v = 0.0;
            if (isOperator && baseNode->largeOperator && baseNode->limits == Limits::Display) {
                u = base.height - SIDE_LIMIT_SUP_DROP * e;
                v = base.depth + SIDE_LIMIT_SUB_DROP * e;
            } else if (!base.isCharacter) {
                u = base.height - SIGMA_SUP_DROP * em(supStyle);
                v = base.depth + SIGMA_SUB_DROP * em(supStyle);
            }
            Box result = base;
            result.isCharacter = false;
            if (node->sup) {
                const double p = style == Style::Display ? SIGMA_SUP1 * e
                    : cramped                            ? SIGMA_SUP3 * e
                                                         : SIGMA_SUP2 * e;
                double supAbove = 0.0;
                double supBelow = 0.0;
                materialExtent(sup, supAbove, supBelow);
                u = std::max({ u, p, supBelow + SUPERSCRIPT_CLEARANCE * e });
            }
            if (node->sub && !node->sup) {
                v = std::max({ v, SIGMA_SUB1 * e, sub.height - 0.8 * xHeight });
            } else if (node->sub) {
                v = std::max(v, SIGMA_SUB2 * e);
                if ((u - sup.depth) - (sub.height - v) < 4.0 * theta) {
                    v = 4.0 * theta - u + sup.depth + sub.height;
                    const double psi = 0.8 * xHeight - (u - sup.depth);
                    if (psi > 0.0) {
                        u += psi;
                        v -= psi;
                    }
                }
            }
            const double baseWidth = base.width;
            double width = baseWidth;
            if (node->sup) {
                const double x = baseWidth + (isOperator ? 0.0 : base.italicCorrection);
                result.add(sup, x, u);
                result.height = std::max(result.height, u + sup.height);
                result.depth = std::max(result.depth, sup.depth - u);
                width = std::max(width, x + sup.width);
            }
            if (node->sub) {
                const double x = baseWidth
                    - (isOperator && baseNode->largeOperator ? base.italicCorrection : 0.0);
                result.add(sub, x, -v);
                result.height = std::max(result.height, sub.height - v);
                result.depth = std::max(result.depth, v + sub.depth);
                // a subscript is a row under the base
                result.rowDepth = std::max(result.rowDepth, v + sub.rowDepth);
                width = std::max(width, x + sub.width);
            }
            result.width = width;
            result.italicCorrection = 0.0;
            return result;
        }
        //=============================================================================
        static Box
        limitsBox(const Box& base, const Box* sup, const Box* sub, double e, bool large)
        {
            double width = base.width;
            if (sup) {
                width = std::max(width, sup->width);
            }
            if (sub) {
                width = std::max(width, sub->width);
            }
            Box result;
            result.width = width;
            // a displayed sum or product with limits stands higher
            const double raise = base.limitsRaise;
            result.add(base, (width - base.width) / 2.0, raise);
            result.height = base.height + raise;
            result.depth = base.depth - raise;
            if (sup) {
                const double shift = result.height
                    + std::max(XI_BIG_OP_SPACING1 * e, XI_BIG_OP_SPACING3 * e - sup->depth)
                    + sup->depth;
                result.add(*sup, (width - sup->width) / 2.0 + base.italicCorrection / 2.0, shift);
                result.height = shift + sup->height + XI_BIG_OP_SPACING5 * e;
            }
            if (sub) {
                // the limit under an operator name stands further down
                double subAbove = 0.0;
                double subBelow = 0.0;
                materialExtent(*sub, subAbove, subBelow);
                const double shift = large ? result.depth
                        + std::max(XI_BIG_OP_SPACING2 * e, XI_BIG_OP_SPACING4 * e - sub->height)
                        + sub->height
                                           : result.depth + NAMED_OPERATOR_LIMIT_GAP * e + subAbove;
                result.add(*sub, (width - sub->width) / 2.0 - base.italicCorrection / 2.0, -shift);
                result.depth = shift + sub->depth + XI_BIG_OP_SPACING5 * e;
            }
            return result;
        }
        //=============================================================================
        double
        xHeight(Style style) const
        {
            double x0 = 0.0;
            double y0 = 0.0;
            double x1 = 0.0;
            double y1 = 0.45;
            FontMetrics::glyphInkBox(L'x', SERIF_FAMILY, false, true, x0, y0, x1, y1);
            return y1 * em(style);
        }
        //=============================================================================
        Box
        fractionBox(const NodePtr& node, Style style, bool cramped)
        {
            const Style inner = fractionStyle(style);
            Box num = typesetAtom(node->children[0], inner, cramped);
            Box den = typesetAtom(node->children[1], inner, true);
            const bool displayLike = true;
            const double e = em(style);
            const double theta = node->hasBar ? XI_RULE_THICKNESS * e : 0.0;
            const double bar = FRACTION_RULE_THICKNESS * e;
            const double axis = SIGMA_AXIS_HEIGHT * e;
            double u = displayLike ? SIGMA_NUM1 * e : SIGMA_NUM2 * e;
            double v = displayLike ? SIGMA_DENOM1 * e : SIGMA_DENOM2 * e;
            const double phi = displayLike ? 3.0 * XI_RULE_THICKNESS * e : XI_RULE_THICKNESS * e;
            if (node->hasBar) {
                // a stacked numerator or denominator keeps its rows where a single one is
                u += num.rowDepth;
                v += den.rowHeight;
                // the descenders of a numerator only keep a rule thickness from the bar
                const double above = (u - num.depth) - (axis + theta / 2.0);
                if (above < theta) {
                    u += theta - above;
                }
                const double below = (axis - theta / 2.0) - (den.height - v);
                if (below < phi) {
                    v += phi - below;
                }
            } else {
                const double clearance = (u - num.depth) - (den.height - v);
                const double minimum
                    = displayLike ? 7.0 * XI_RULE_THICKNESS * e : 3.0 * XI_RULE_THICKNESS * e;
                if (clearance < minimum) {
                    u += (minimum - clearance) / 2.0;
                    v += (minimum - clearance) / 2.0;
                }
            }
            const double width = std::max(num.width, den.width);
            Box result;
            result.width = width;
            result.add(num, (width - num.width) / 2.0, u);
            result.add(den, (width - den.width) / 2.0, -v);
            if (node->hasBar) {
                result.rules.push_back(Rule::rectangle(0.0, axis - bar / 2.0, width, bar));
            }
            result.height = u + num.height;
            result.depth = v + den.depth;
            result.rowDepth = v + den.rowDepth;
            result.rowHeight = u + num.rowHeight;
            return result;
        }
        //=============================================================================
        // A stroke through points, of a width that goes from one value to the other at
        // its ends through a third one at its middle, as quadrilaterals.
        static void
        addStroke(Box& box, const std::vector<std::pair<double, double>>& points, double endWidth,
            double middleWidth)
        {
            const size_t n = points.size();
            std::vector<double> widths(n);
            for (size_t k = 0; k < n; ++k) {
                const double t = n > 1 ? static_cast<double>(k) / static_cast<double>(n - 1) : 0.0;
                const double bulge = 1.0 - std::fabs(2.0 * t - 1.0);
                widths[k] = endWidth + (middleWidth - endWidth) * bulge;
            }
            addStroke(box, points, widths);
        }
        //=============================================================================
        // A stroke through points, of the given width at each of them.
        static void
        addStroke(Box& box, const std::vector<std::pair<double, double>>& points,
            const std::vector<double>& widths)
        {
            const size_t n = points.size();
            if (n < 2 || widths.size() != n) {
                return;
            }
            std::vector<double> nx(n);
            std::vector<double> ny(n);
            std::vector<double> half(n);
            for (size_t k = 0; k < n; ++k) {
                const auto& a = points[k == 0 ? 0 : k - 1];
                const auto& b = points[k + 1 < n ? k + 1 : n - 1];
                double dx = b.first - a.first;
                double dy = b.second - a.second;
                const double length = std::max(1e-9, std::hypot(dx, dy));
                nx[k] = -dy / length;
                ny[k] = dx / length;
                half[k] = widths[k] / 2.0;
            }
            // inner joints overlap by half a pixel, so that no seam shows between pieces
            const double overlap = 0.5;
            for (size_t k = 0; k + 1 < n; ++k) {
                double tx = points[k + 1].first - points[k].first;
                double ty = points[k + 1].second - points[k].second;
                const double length = std::max(1e-9, std::hypot(tx, ty));
                tx /= length;
                ty /= length;
                const double back = k > 0 ? overlap : 0.0;
                const double ahead = k + 2 < n ? overlap : 0.0;
                const double ax = points[k].first - tx * back;
                const double ay = points[k].second - ty * back;
                const double bx = points[k + 1].first + tx * ahead;
                const double by = points[k + 1].second + ty * ahead;
                Rule r;
                r.x[0] = ax + nx[k] * half[k];
                r.y[0] = ay + ny[k] * half[k];
                r.x[1] = bx + nx[k + 1] * half[k + 1];
                r.y[1] = by + ny[k + 1] * half[k + 1];
                r.x[2] = bx - nx[k + 1] * half[k + 1];
                r.y[2] = by - ny[k + 1] * half[k + 1];
                r.x[3] = ax - nx[k] * half[k];
                r.y[3] = ay - ny[k] * half[k];
                box.rules.push_back(r);
            }
        }
        //=============================================================================
        // A filled disc, as a fan of quadrilaterals.
        static void
        addDisc(Box& box, double cx, double cy, double radius)
        {
            const int sides = 12;
            for (int k = 0; k < sides; k += 2) {
                Rule r;
                r.x[0] = cx;
                r.y[0] = cy;
                for (int j = 0; j < 3; ++j) {
                    const double angle = 2.0 * PI * static_cast<double>(k + j) / sides;
                    r.x[j + 1] = cx + radius * std::cos(angle);
                    r.y[j + 1] = cy + radius * std::sin(angle);
                }
                box.rules.push_back(r);
            }
        }
        //=============================================================================
        // Points of a quadratic curve from a to c drawn toward b.
        static void
        appendCurve(std::vector<std::pair<double, double>>& points, std::pair<double, double> a,
            std::pair<double, double> b, std::pair<double, double> c, int steps)
        {
            for (int k = points.empty() ? 0 : 1; k <= steps; ++k) {
                const double t = static_cast<double>(k) / steps;
                const double u = 1.0 - t;
                points.emplace_back(u * u * a.first + 2.0 * u * t * b.first + t * t * c.first,
                    u * u * a.second + 2.0 * u * t * b.second + t * t * c.second);
            }
        }
        //=============================================================================
        // The integral sign is drawn: a slanted stroke curled at both ends, centered on the
        // axis, taller in a display.
        Box
        integralBox(Style style, bool contour) const
        {
            const double e = em(style);
            const double height = (style == Style::Display ? 2.25 : 1.13) * e;
            const double curl = 0.12 * e + 0.03 * height;
            const double slope = 0.26;
            const double thick = 0.045 * e + 0.017 * height;
            // centered on the axis in a display, a little lower in a line
            const double center = style == Style::Display ? SIGMA_AXIS_HEIGHT * e : 0.2 * e;
            const double bottom = center - height / 2.0;
            const double topX = curl + slope * (height - 2.0 * curl);
            std::vector<std::pair<double, double>> points;
            appendCurve(points, { 0.1 * curl, 0.3 * curl }, { 0.4 * curl, -0.15 * curl },
                { curl, curl }, 6);
            appendCurve(points, { curl, curl }, { (curl + topX) / 2.0, height / 2.0 },
                { topX, height - curl }, 4);
            appendCurve(points, { topX, height - curl },
                { topX + 0.6 * curl, height + 0.15 * curl },
                { topX + 0.9 * curl, height - 0.3 * curl }, 6);
            for (auto& point : points) {
                point.second += bottom;
            }
            Box box;
            addStroke(box, points, 0.35 * thick, thick);
            const double radius = 0.6 * thick;
            addDisc(box, points.front().first + 0.1 * radius, points.front().second, radius);
            addDisc(box, points.back().first - 0.1 * radius, points.back().second, radius);
            const double inkRight = topX + 0.9 * curl + radius;
            if (contour) {
                const double cx = (curl + topX) / 2.0;
                const double cy = bottom + height / 2.0;
                const double r = 0.22 * e;
                std::vector<std::pair<double, double>> ring;
                for (int k = 0; k <= 24; ++k) {
                    const double angle = 2.0 * PI * k / 24.0;
                    ring.emplace_back(cx + r * std::cos(angle), cy + r * std::sin(angle));
                }
                addStroke(box, ring, 0.035 * e, 0.035 * e);
            }
            // its width takes its italic correction, that its subscript gives back
            box.width = inkRight + 0.122 * e + 0.1 * (height - 1.13 * e);
            box.italicCorrection = 0.2075 * e + 0.32 * (height - 1.13 * e);
            // its scripts stand a little further than its ink
            box.height = bottom + height + 0.083 * e;
            box.depth = -bottom + 0.035 * e;
            box.isCharacter = false;
            return box;
        }
        //=============================================================================
        // An array: its cells set in the style of a line, each column as wide as its widest
        // cell and aligned as its spec says (centered when it says nothing), each row under
        // the previous one by their extents and a gap, the whole centered a little over the
        // axis.
        Box
        arrayBox(const NodePtr& node, Style style)
        {
            const double e = em(style);
            const Style cellStyle = style == Style::Display ? Style::Text : style;
            const size_t rows = node->children.size();
            size_t columns = 0;
            for (const NodePtr& row : node->children) {
                columns = std::max(columns, row->children.size());
            }
            std::vector<std::vector<Box>> cells(rows);
            std::vector<double> widths(columns, 0.0);
            std::vector<double> above(rows, 0.0);
            std::vector<double> below(rows, 0.0);
            for (size_t i = 0; i < rows; ++i) {
                for (const NodePtr& cell : node->children[i]->children) {
                    cells[i].push_back(typesetList(cell, cellStyle, false));
                }
                for (size_t j = 0; j < cells[i].size(); ++j) {
                    widths[j] = std::max(widths[j], cells[i][j].width);
                    double cellAbove = 0.0;
                    double cellBelow = 0.0;
                    materialExtent(cells[i][j], cellAbove, cellBelow);
                    above[i] = std::max(above[i], cellAbove);
                    below[i] = std::max(below[i], cellBelow);
                }
            }
            std::vector<double> baselines(rows, 0.0);
            for (size_t i = 1; i < rows; ++i) {
                baselines[i] = baselines[i - 1] - below[i - 1] - above[i] - ARRAY_ROW_GAP * e;
            }
            const double top = baselines.front() + above.front();
            const double bottom = baselines.back() - below.back();
            const double shift = ARRAY_MIDDLE_HEIGHT * e - (top + bottom) / 2.0;
            Box box;
            double x = 0.0;
            for (size_t j = 0; j < columns; ++j) {
                const wchar_t align = j < node->text.size() ? node->text[j] : L'c';
                for (size_t i = 0; i < rows; ++i) {
                    if (j >= cells[i].size()) {
                        continue;
                    }
                    const double room = widths[j] - cells[i][j].width;
                    const double dx = align == L'l' ? 0.0 : align == L'r' ? room : room / 2.0;
                    box.add(cells[i][j], x + dx, baselines[i] + shift);
                }
                x += widths[j] + (j + 1 < columns ? ARRAY_COLUMN_GAP * e : 0.0);
            }
            // empty glyphs give the extent of the array
            const double margin = ARRAY_EXTENT_MARGIN * e;
            addStrut(box, top + shift + margin, e);
            Glyph under;
            under.size = e;
            under.extentSize = e;
            under.y = bottom + shift - margin + GLYPH_EXTENT_BELOW * e;
            box.glyphs.push_back(under);
            box.width = x;
            // its box, which sizes the delimiters around it, is centered on the axis
            const double half = (top - bottom) / 2.0;
            box.height = SIGMA_AXIS_HEIGHT * e + half;
            box.depth = half - SIGMA_AXIS_HEIGHT * e;
            box.isCharacter = false;
            return box;
        }
        //=============================================================================
        // The big union and intersection are drawn, as the reference shows them: two straight
        // arms joined by a half circle, under them for a union, over them for an intersection.
        Box
        bigSetBox(Style style, bool intersection) const
        {
            const double e = em(style);
            const bool display = style == Style::Display;
            const double width = (display ? 1.01 : 0.71) * e;
            const double height = (display ? 1.44 : 1.0) * e;
            const double thick = (display ? 0.08 : 0.059) * e;
            const double bottom = -(display ? 0.26 : 0.244) * e;
            const double left = (display ? 0.08 : 0.06) * e;
            const double right = (display ? 0.17 : 0.13) * e;
            const double radius = (width - thick) / 2.0;
            const double cx = left + width / 2.0;
            // the arms run from the open end to the start of the half circle
            const double open = intersection ? bottom : bottom + height;
            const double bend = intersection ? bottom + height - thick / 2.0 - radius
                                             : bottom + thick / 2.0 + radius;
            const double side = intersection ? 1.0 : -1.0;
            std::vector<std::pair<double, double>> points;
            points.emplace_back(cx - radius, open);
            for (int k = 0; k <= 24; ++k) {
                const double angle = PI * (1.0 - k / 24.0);
                points.emplace_back(
                    cx + radius * std::cos(angle), bend + side * radius * std::sin(angle));
            }
            points.emplace_back(cx + radius, open);
            Box box;
            addStroke(box, points, thick, thick);
            // its extent is the one of a glyph on the baseline
            for (Rule& rule : box.rules) {
                rule.extent = false;
            }
            const double glyphSize = (display ? LARGE_OP_DISPLAY_SCALE : BIG_SET_TEXT_SCALE) * e;
            addStrut(box, GLYPH_EXTENT_ABOVE * glyphSize, glyphSize);
            box.width = left + width + right;
            box.height = bottom + height;
            box.depth = -bottom;
            box.isCharacter = false;
            return box;
        }
        //=============================================================================
        // An empty glyph: the extent the reference gives an accent drawn by rules.
        static void
        addStrut(Box& box, double top, double size)
        {
            Glyph strut;
            strut.size = size;
            strut.extentSize = size;
            strut.y = top - GLYPH_EXTENT_ABOVE * size;
            box.glyphs.push_back(strut);
        }
        //=============================================================================
    public:
        // Extent of the boxes the reference gives a material: each glyph reaches a fixed part
        // of its size above and below its baseline.
        static void
        materialExtent(const Box& box, double& above, double& below)
        {
            above = 0.0;
            below = 0.0;
            for (const Glyph& glyph : box.glyphs) {
                const double y = glyph.y + glyph.extentOffset;
                above = std::max(above, y + GLYPH_EXTENT_ABOVE * glyph.extentSize);
                below = std::max(below, -y + GLYPH_EXTENT_BELOW * glyph.extentSize);
            }
            for (const Rule& rule : box.rules) {
                if (!rule.extent) {
                    continue;
                }
                for (int k = 0; k < 4; ++k) {
                    above = std::max(above, rule.y[k]);
                    below = std::max(below, -rule.y[k]);
                }
            }
        }
        //=============================================================================
    private:
        // The radical sign is drawn: a short rising tick, a thick stroke down and a thin one
        // up to the rule over the body. Its height is the first of the sizes that covers the
        // body, its spare height shared above and below.
        Box
        radicalBox(const NodePtr& node, Style style)
        {
            Box body = typesetAtom(node->base, style, true);
            const double e = em(style);
            const double theta = XI_RULE_THICKNESS * e;
            const double clearance = theta + theta / 4.0;
            double above = 0.0;
            double below = 0.0;
            materialExtent(body, above, below);
            const double needed = above + below + clearance;
            double size = needed;
            for (double step : { 1.2, 1.8, 2.4, 3.0 }) {
                if (step * e >= needed) {
                    size = step * e;
                    break;
                }
            }
            const double spare = clearance + (size - needed) / 2.0;
            const double top = above + spare + theta;
            const double signHeight = size + 0.03 * e;
            const double signBottom = top - signHeight;
            const double grow = std::max(0.0, signHeight / e - 1.245);
            const double vertexX = (0.866 + 0.156 * grow) * e;
            const double bottomX = (0.43 + 0.06 * grow) * e;
            Box result;
            double x = RADICAL_LEFT_ROOM * e;
            if (node->index) {
                // the index stands high over the tick of the sign
                Box index = typesetAtom(node->index, Style::ScriptScript, false);
                const double raise = signBottom + 1.21 * signHeight;
                const double indexLeft = 0.08 * e;
                x = std::max(x, indexLeft + index.width - 0.5 * e);
                result.add(index, indexLeft, raise);
                result.height = std::max(result.height, raise + index.height);
            }
            Box sign;
            const double tickY = signBottom + 0.46 * signHeight;
            addStroke(sign, { { 0.083 * e, tickY }, { 0.2 * e, tickY + 0.06 * e } }, 0.035 * e,
                0.045 * e);
            addStroke(sign,
                { { 0.2 * e, tickY + 0.06 * e }, { bottomX + 0.02 * e, signBottom + 0.02 * e } },
                0.085 * e, 0.085 * e);
            addStroke(sign,
                { { bottomX + 0.02 * e, signBottom + 0.02 * e }, { vertexX, top - theta / 2.0 } },
                0.035 * e, 0.035 * e);
            result.add(sign, x, 0.0);
            const double bodyX = x + vertexX + 0.11 * e;
            result.add(body, bodyX, 0.0);
            result.rules.push_back(Rule::rectangle(x + vertexX - 0.01 * e, top - theta,
                bodyX + body.width - x - vertexX + 0.01 * e, theta));
            result.width = bodyX + body.width;
            result.height = std::max(result.height, top);
            result.depth = std::max(body.depth, -signBottom);
            return result;
        }
        //=============================================================================
        Box
        accentBox(const NodePtr& node, Style style, bool cramped)
        {
            Box base = typesetAtom(node->base, style, cramped);
            const double e = em(style);
            Box result = base;
            result.isCharacter = false;
            const double xh = xHeight(style);
            // the accents stand that far above a base as tall as the letter x
            const double top = std::max(base.height, xh);
            const double skew = base.isCharacter ? base.italicCorrection / 2.0 + 0.02 * e : 0.0;
            // the base of an accent keeps its italic correction (a list already took it), its
            // accent stays out of the extent
            const double baseWidth = base.width
                + (node->base && node->base->kind == NodeKind::Symbol ? base.italicCorrection
                                                                      : 0.0);
            result.width = baseWidth;
            result.italicCorrection = 0.0;
            // over a base taller than the letter x, the extent of an accent stands a fixed
            // height over the one of the base
            double baseAbove = 0.0;
            double baseBelow = 0.0;
            materialExtent(base, baseAbove, baseBelow);
            const bool tall = base.height > xh + 0.05 * e;
            auto accentTop = [&](double overX, double overBase) {
                return tall ? baseAbove + overBase * e : overX;
            };
            // its ink rises with its extent: less than the base
            auto inkRaise = [&](double overX, double overBase) {
                return tall ? baseAbove + overBase * e - (xh + overX * e) : 0.0;
            };
            const double inkBottom = tall ? xh : top;
            if (node->text == L"\u00AF") {
                // a bar is a rule over the base
                const double theta = XI_RULE_THICKNESS * e;
                const double y = inkBottom + 0.245 * e + inkRaise(0.43, 0.13);
                const double length = std::min(base.width, BAR_INK_WIDTH * e);
                Rule bar = Rule::rectangle(
                    base.width / 2.0 + skew - 0.02 * e - length / 2.0, y, length, theta);
                bar.extent = false;
                result.rules.push_back(bar);
                result.height = y + theta;
                addStrut(result, accentTop(y + 0.185 * e, 0.13), e);
                return result;
            }
            if (node->text == L"\u02C6") {
                // a hat is drawn: two strokes meeting above the middle of the base
                const double width = std::max(HAT_INK_WIDTH * e, base.width);
                const double middle = base.width / 2.0 + skew;
                const double low = inkBottom + 0.19 * e + inkRaise(0.45, 0.245);
                const double high = low + 0.145 * e;
                Box hat;
                addStroke(
                    hat, { { middle - width / 2.0, low }, { middle, high } }, 0.03 * e, 0.075 * e);
                addStroke(
                    hat, { { middle, high }, { middle + width / 2.0, low } }, 0.075 * e, 0.03 * e);
                for (Rule& rule : hat.rules) {
                    rule.extent = false;
                }
                result.add(hat, 0.0, 0.0);
                result.height = high + 0.03 * e;
                addStrut(result, accentTop(top + 0.45 * e, 0.245), e);
                const double left = std::min(0.0, middle - width / 2.0);
                const double right = std::max(baseWidth, HAT_EXTENT_WIDTH * e + left);
                if (left < 0.0) {
                    Box shifted;
                    shifted.add(result, -left, 0.0);
                    shifted.height = result.height;
                    shifted.depth = result.depth;
                    result = shifted;
                }
                result.width = right - left;
                return result;
            }
            GlyphFont g;
            g.family = SERIF_FAMILY;
            Box accent = glyphBox(node->text, g, e);
            double ax0 = 0.0;
            double ay0 = 0.0;
            double ax1 = 0.0;
            double ay1 = 0.0;
            FontMetrics::glyphInkBox(node->text[0], g.family, false, false, ax0, ay0, ax1, ay1);
            // the ink of the accent sits over the base; the arrow of a vector further up
            if (node->text == L"\u02DC") {
                // a tilde is drawn: a wave over the base
                // the extent of a tilde is wider than its ink, the ink centered over it
                const double extent = std::max(baseWidth, TILDE_EXTENT_WIDTH * e);
                const double width = std::max(TILDE_INK_WIDTH * e, base.width);
                const double middle = std::max(base.width / 2.0 + skew, extent / 2.0);
                const double centerY = inkBottom + 0.28 * e + inkRaise(0.84, 0.6);
                const double amplitude = 0.05 * e;
                std::vector<std::pair<double, double>> wave;
                for (int k = 0; k <= 16; ++k) {
                    const double t = static_cast<double>(k) / 16.0;
                    wave.emplace_back(middle - width / 2.0 + t * width,
                        centerY + amplitude * std::sin(2.0 * PI * t));
                }
                Box tilde;
                addStroke(tilde, wave, 0.03 * e, 0.06 * e);
                for (Rule& rule : tilde.rules) {
                    rule.extent = false;
                }
                result.add(tilde, 0.0, 0.0);
                result.height = centerY + amplitude + 0.03 * e;
                addStrut(result, accentTop(top + 0.84 * e, 0.6), e);
                const double left = std::min(0.0, middle - width / 2.0);
                const double right = extent + left;
                if (left < 0.0) {
                    Box shifted;
                    shifted.add(result, -left, 0.0);
                    shifted.height = result.height;
                    shifted.depth = result.depth;
                    result = shifted;
                }
                result.width = right - left;
                return result;
            }
            const bool arrow = node->text == L"\u2192";
            const double raise
                = arrow ? top + 0.5 * e - (ay0 + ay1) / 2.0 * e : top + 0.18 * e - ay0 * e;
            const double accentX = (base.width - (ax0 + ax1) * e) / 2.0 + skew;
            result.add(accent, accentX, raise);
            result.height = std::max(base.height, raise + ay1 * e);
            if (!arrow) {
                addStrut(result, top + 0.54 * e, e);
            }
            if (node->wideAccent) {
                const double left = std::min(0.0, accentX + ax0 * e);
                const double right = std::max(base.width, accentX + ax1 * e);
                if (left < 0.0) {
                    Box shifted;
                    shifted.add(result, -left, 0.0);
                    shifted.height = result.height;
                    shifted.depth = result.depth;
                    result = shifted;
                }
                result.width = right - left;
            }
            return result;
        }
        //=============================================================================
        // Widens bottom and top to the ink of the glyphs and to the rules of a box.
        static void
        inkHeight(const Box& box, double& bottom, double& top)
        {
            double low = 0.0;
            double high = 0.0;
            bool found = false;
            for (const Glyph& glyph : box.glyphs) {
                for (size_t i = 0; i < glyph.text.size();) {
                    const char32_t ch = FontMetrics::nextCodepoint(glyph.text, i);
                    double x0 = 0.0;
                    double y0 = 0.0;
                    double x1 = 0.0;
                    double y1 = 0.0;
                    if (FontMetrics::glyphInkBox(
                            ch, glyph.family, glyph.bold, glyph.italic, x0, y0, x1, y1)
                        && y1 > y0) {
                        low = found ? std::min(low, glyph.y + y0 * glyph.size)
                                    : glyph.y + y0 * glyph.size;
                        high = found ? std::max(high, glyph.y + y1 * glyph.size)
                                     : glyph.y + y1 * glyph.size;
                        found = true;
                    }
                }
            }
            for (const Rule& rule : box.rules) {
                for (double y : rule.y) {
                    low = found ? std::min(low, y) : y;
                    high = found ? std::max(high, y) : y;
                    found = true;
                }
            }
            if (found) {
                bottom = low;
                top = high;
            }
        }
        //=============================================================================
        // A delimiter from bottom to top, of one of the sizes of the reference (step, in em)
        // or extensible (step 0): a parenthesis is drawn, a bracket and a bar are rules,
        // another one is its glyph scaled.
        Box
        delimiterGlyphBox(
            const std::wstring& glyph, double bottom, double top, double step, double e) const
        {
            Box box;
            if (glyph.empty()) {
                box.width = 0.12 * e;
                return box;
            }
            const double height = top - bottom;
            const double axis = (top + bottom) / 2.0;
            const bool opening = glyph == L"(" || glyph == L"[";
            if (glyph == L"(" || glyph == L")" || glyph == L"[" || glyph == L"]") {
                const bool paren = glyph == L"(" || glyph == L")";
                const DelimiterShape shape = delimiterShape(paren, step);
                const double advance = shape.advance * e;
                const double inkLeft = shape.inkLeft * e;
                const double inkWidth = shape.inkWidth * e;
                const double stroke = shape.stroke * e;
                // x from the side of the body outward is mirrored for a closing delimiter
                auto place = [&](double x) { return opening ? x : advance - x; };
                if (paren) {
                    const double tip = DELIMITER_TIP_WIDTH * e;
                    std::vector<std::pair<double, double>> points;
                    std::vector<double> widths;
                    if (step > 0.0) {
                        // an arc of an ellipse, bulging outward
                        const double bulge = inkWidth - (stroke + tip) / 2.0;
                        const double sweep = 1.1;
                        const double radiusX = bulge / (1.0 - std::cos(sweep));
                        const double radiusY = height / 2.0 / std::sin(sweep);
                        const int count = 16;
                        for (int k = 0; k <= count; ++k) {
                            const double angle = sweep - 2.0 * sweep * k / count;
                            points.emplace_back(
                                place(inkLeft + stroke / 2.0 + radiusX * (1.0 - std::cos(angle))),
                                axis + radiusY * std::sin(angle));
                            const double t = static_cast<double>(k) / count;
                            widths.push_back(
                                tip + (stroke - tip) * (1.0 - std::fabs(2.0 * t - 1.0)));
                        }
                    } else {
                        // a straight stem between two hooks
                        const double hook = std::min(EXTENSIBLE_HOOK_HEIGHT * e, height / 2.0);
                        const double reach = inkWidth - (stroke + tip) / 2.0;
                        const double stemX = inkLeft + stroke / 2.0;
                        const int count = 8;
                        for (int k = 0; k <= count; ++k) {
                            const double angle = PI / 2.0 * k / count;
                            points.emplace_back(place(stemX + reach * (1.0 - std::sin(angle))),
                                top - hook * (1.0 - std::cos(angle)));
                            widths.push_back(tip + (stroke - tip) * std::sin(angle));
                        }
                        for (int k = count; k >= 0; --k) {
                            const double angle = PI / 2.0 * k / count;
                            points.emplace_back(place(stemX + reach * (1.0 - std::sin(angle))),
                                bottom + hook * (1.0 - std::cos(angle)));
                            widths.push_back(tip + (stroke - tip) * std::sin(angle));
                        }
                    }
                    addStroke(box, points, widths);
                } else {
                    const double arm = shape.arm * e;
                    const double stemLeft = opening ? inkLeft : advance - inkLeft - stroke;
                    const double armLeft = opening ? inkLeft : advance - inkLeft - inkWidth;
                    box.rules.push_back(Rule::rectangle(stemLeft, bottom, stroke, height));
                    box.rules.push_back(Rule::rectangle(armLeft, top - arm, inkWidth, arm));
                    box.rules.push_back(Rule::rectangle(armLeft, bottom, inkWidth, arm));
                }
                box.width = advance;
            } else if (glyph == L"|" || glyph == L"\u2016") {
                const double stem = 0.04 * e;
                const double width = glyph == L"|" ? 0.278 * e : 0.5 * e;
                if (glyph == L"|") {
                    box.rules.push_back(
                        Rule::rectangle((width - stem) / 2.0, bottom, stem, height));
                } else {
                    box.rules.push_back(Rule::rectangle(0.15 * e, bottom, stem, height));
                    box.rules.push_back(
                        Rule::rectangle(width - 0.15 * e - stem, bottom, stem, height));
                }
                box.width = width;
            } else {
                GlyphFont g;
                g.family = SERIF_FAMILY;
                double x0 = 0.0;
                double y0 = -0.2;
                double x1 = 0.3;
                double y1 = 0.7;
                FontMetrics::glyphInkBox(glyph[0], SERIF_FAMILY, false, false, x0, y0, x1, y1);
                const double size = height / std::max(0.1, y1 - y0);
                box = glyphBox(glyph, g, size);
                const double shift = (box.height - box.depth) / 2.0 - axis;
                for (Glyph& gl : box.glyphs) {
                    gl.y -= shift;
                }
            }
            box.height = top;
            box.depth = -bottom;
            box.isCharacter = false;
            return box;
        }
        //=============================================================================
        // \left and \right: the delimiters cover the body, the first of the sizes that does;
        // a body as small as a letter keeps the delimiters of the font.
        Box
        delimitedBox(const NodePtr& node, Style style, bool cramped)
        {
            Box body = typesetAtom(node->base, style, cramped);
            const double e = em(style);
            const double axis = SIGMA_AXIS_HEIGHT * e;
            // the size follows the height of the body, not its reach from the axis
            const double needed = DELIMITER_FACTOR * (body.height + body.depth);
            Box result;
            if (needed <= 1.0 * e) {
                for (const std::wstring* side : { &node->left, &node->right }) {
                    Box part;
                    if (side->empty()) {
                        part.width = 0.12 * e;
                    } else {
                        GlyphFont g;
                        g.family = SERIF_FAMILY;
                        part = glyphBox(*side, g, e);
                    }
                    appendBox(result, part, 0.0);
                    if (side == &node->left) {
                        appendBox(result, body, 0.0);
                    }
                }
                return result;
            }
            // a size of the reference, centered a little over the axis, or a delimiter that
            // runs along the body past the largest one
            double step = 0.0;
            double raise = 0.0;
            for (const auto& size : DELIMITER_SIZES) {
                if (size.first * e >= needed) {
                    step = size.first;
                    raise = size.second;
                    break;
                }
            }
            double bottom = 0.0;
            double top = 0.0;
            if (step > 0.0) {
                const double center = axis + raise * e;
                bottom = center - step * e / 2.0;
                top = center + step * e / 2.0;
            } else {
                // an extensible delimiter runs along the ink of the body
                bottom = -body.depth;
                top = body.height;
                inkHeight(body, bottom, top);
                bottom -= EXTENSIBLE_BELOW * e;
                top += EXTENSIBLE_ABOVE * e;
            }
            Box left = delimiterGlyphBox(node->left, bottom, top, step, e);
            Box right = delimiterGlyphBox(node->right, bottom, top, step, e);
            const bool aroundArray
                = std::any_of(node->base->children.begin(), node->base->children.end(),
                    [](const NodePtr& child) { return child->kind == NodeKind::Array; });
            if (aroundArray) {
                // around an array the delimiters reach past its extent, which grows only a
                // little under it
                for (Box* side : { &left, &right }) {
                    for (Rule& rule : side->rules) {
                        rule.extent = false;
                    }
                }
            }
            appendBox(result, left, 0.0);
            appendBox(result, body, 0.0);
            appendBox(result, right, 0.0);
            if (aroundArray && step > 0.0) {
                // under a delimiter of a fixed size; an extensible one stays in the extent
                double above = 0.0;
                double below = 0.0;
                materialExtent(body, above, below);
                Glyph under;
                under.size = e;
                under.extentSize = e;
                under.y = -(below + ARRAY_DELIMITER_DEPTH * e) + GLYPH_EXTENT_BELOW * e;
                result.glyphs.push_back(under);
            }
            return result;
        }
        //=============================================================================
        Box
        overlineBox(const NodePtr& node, Style style, bool cramped, bool over)
        {
            Box base = typesetAtom(node->base, style, over ? true : cramped);
            const double theta = XI_RULE_THICKNESS * em(style);
            Box result = base;
            result.isCharacter = false;
            const double y = over ? base.height + 3.0 * theta : -base.depth - 4.0 * theta;
            if (over) {
                result.height = y + 2.0 * theta;
            } else {
                result.depth = -y + theta;
            }
            result.rules.push_back(Rule::rectangle(0.0, y, base.width, theta));
            return result;
        }
        //=============================================================================
        Box
        typesetAtom(const NodePtr& node, Style style, bool cramped)
        {
            switch (node->kind) {
            case NodeKind::Symbol:
                return symbolBox(node, style);
            case NodeKind::Text:
                return textBox(node->text, node->font, style);
            case NodeKind::Scripts:
                return scriptsBox(node, style, cramped);
            case NodeKind::Fraction:
                return fractionBox(node, style, cramped);
            case NodeKind::Radical:
                return radicalBox(node, style);
            case NodeKind::Accent:
                return accentBox(node, style, cramped);
            case NodeKind::Delimited:
                return delimitedBox(node, style, cramped);
            case NodeKind::Overline:
                return overlineBox(node, style, cramped, true);
            case NodeKind::Underline:
                return overlineBox(node, style, cramped, false);
            case NodeKind::Array:
                return arrayBox(node, style);
            case NodeKind::List: {
                Box box = typesetList(node, style, cramped);
                // a group of one character keeps its italic correction for scripts
                if (node->children.size() == 1 && node->children[0]->kind == NodeKind::Symbol) {
                    box.isCharacter = true;
                }
                return box;
            }
            default:
                return Box();
            }
        }
        //=============================================================================
        static Atom
        atomOf(const NodePtr& node)
        {
            switch (node->kind) {
            case NodeKind::Symbol:
                return node->atom;
            case NodeKind::Text:
                return node->atom;
            case NodeKind::Scripts:
                return atomOf(node->base);
            case NodeKind::Fraction:
            case NodeKind::Radical:
                // spaced like an inner formula; a delimited one like an ordinary symbol
                return Atom::Inner;
            default:
                return Atom::Ord;
            }
        }
        //=============================================================================
        Box
        typesetList(const NodePtr& list, Style style, bool cramped)
        {
            // classes first: a binary operator without an operand on its left, or before a
            // relation, a closing or a punctuation, is an ordinary symbol
            std::vector<Atom> atoms(list->children.size(), Atom::None);
            Atom previous = Atom::None;
            int previousIndex = -1;
            for (size_t k = 0; k < list->children.size(); ++k) {
                const NodePtr& child = list->children[k];
                if (child->kind == NodeKind::StyleSwitch || child->kind == NodeKind::Space) {
                    continue;
                }
                Atom atom = atomOf(child);
                if (atom == Atom::Bin
                    && (previous == Atom::None || previous == Atom::Bin || previous == Atom::Op
                        || previous == Atom::Rel || previous == Atom::Open
                        || previous == Atom::Punct)) {
                    atom = Atom::Ord;
                }
                if ((atom == Atom::Rel || atom == Atom::Close || atom == Atom::Punct)
                    && previous == Atom::Bin && previousIndex >= 0) {
                    atoms[previousIndex] = Atom::Ord;
                }
                atoms[k] = atom;
                previous = atom;
                previousIndex = static_cast<int>(k);
            }
            if (previous == Atom::Bin && previousIndex >= 0) {
                atoms[previousIndex] = Atom::Ord;
            }
            // the parts first: a run of italic letters is set as a word
            const size_t count = list->children.size();
            std::vector<Box> parts(count);
            std::vector<bool> italicLetter(count, false);
            std::vector<bool> latinLetter(count, false);
            Style partStyle = style;
            for (size_t k = 0; k < count; ++k) {
                const NodePtr& child = list->children[k];
                if (child->kind == NodeKind::StyleSwitch) {
                    partStyle = child->style;
                    continue;
                }
                if (child->kind == NodeKind::Space) {
                    continue;
                }
                parts[k] = typesetAtom(child, partStyle, cramped);
                italicLetter[k] = child->kind == NodeKind::Symbol && !child->largeOperator
                    && parts[k].isCharacter && parts[k].glyphs.size() == 1
                    && parts[k].glyphs[0].italic;
                const std::wstring& text
                    = italicLetter[k] ? parts[k].glyphs[0].text : std::wstring();
                latinLetter[k] = text.size() == 1
                    && ((text[0] >= L'a' && text[0] <= L'z')
                        || (text[0] >= L'A' && text[0] <= L'Z'));
            }
            Box line;
            Atom last = Atom::None;
            for (size_t k = 0; k < count; ++k) {
                const NodePtr& child = list->children[k];
                if (child->kind == NodeKind::StyleSwitch) {
                    style = child->style;
                    continue;
                }
                const double e = em(style);
                if (child->kind == NodeKind::Space) {
                    double amount = child->space;
                    if (amount < 0.0 && !child->muSpace) {
                        amount
                            = FontMetrics::glyphAdvancePixels(L' ', SERIF_FAMILY, e, false, false);
                    } else {
                        amount = child->muSpace ? amount * e / 18.0 : amount * e;
                    }
                    line.width += amount;
                    // it takes the place of the spacing after anything but an ordinary symbol
                    if (last != Atom::Ord) {
                        last = Atom::None;
                    }
                    continue;
                }
                const bool script = style == Style::Script || style == Style::ScriptScript;
                double gap = atomSpacing(last, atoms[k], script) * e / 18.0;
                Box part = parts[k];
                const bool runBefore = k > 0 && latinLetter[k] && italicLetter[k - 1];
                const bool runAfter = k + 1 < count && latinLetter[k] && italicLetter[k + 1];
                // an italic letter keeps its italic correction when nothing is attached to it,
                // but a Latin letter next to another italic letter is set as a word, without it
                if (child->kind == NodeKind::Symbol && !child->largeOperator
                    && part.italicCorrection > 0.0 && !runBefore && !runAfter) {
                    part.width += part.italicCorrection;
                }
                // the word keeps room for the ink of its first letter left of its origin
                if (runAfter && !(k > 0 && italicLetter[k - 1])) {
                    gap += leftOverhang(part.glyphs[0]);
                }
                appendBox(line, part, gap);
                if (count == 1) {
                    line.italicCorrection = part.italicCorrection;
                    line.isCharacter = part.isCharacter;
                }
                last = atoms[k];
            }
            return line;
        }
    };
    //=============================================================================
} // namespace
//=============================================================================
bool
latexIsReadable(const std::wstring& text)
{
    NodePtr root;
    LatexParser parser(text);
    return parser.parseDocument(root);
}
//=============================================================================
static void
inkSpan(const Box& box, double& left, double& right);
//=============================================================================
bool
buildLatexBlockLayout(const std::wstring& text, const FontSpec& baseFont, TexBlockLayout& layout)
{
    layout = TexBlockLayout();
    NodePtr root;
    LatexParser parser(text);
    if (!parser.parseDocument(root)) {
        return false;
    }
    const double em = std::max(1.0, std::round(fontSpecPixelSize(baseFont)));
    LatexTypesetter typesetter(em);
    const Box box = typesetter.typesetDocument(root);
    // the block spans the advances of its material and the ink that goes past them
    double left = 0.0;
    double right = box.width;
    inkSpan(box, left, right);
    const double margin = BLOCK_SIDE_MARGIN * em - left;
    double above = 0.0;
    double below = 0.0;
    LatexTypesetter::materialExtent(box, above, below);
    for (const Glyph& glyph : box.glyphs) {
        if (glyph.text.empty()) {
            continue;
        }
        TexRunLayout run;
        run.text = glyph.text;
        run.font = baseFont;
        run.font.family = glyph.family;
        run.font.pixelSize = glyph.size;
        run.font.pointSizeF = glyph.size * 72.0 / 96.0;
        run.font.setWeight(glyph.bold ? FontSpec::WeightBold : FontSpec::WeightNormal);
        run.font.italic = glyph.italic;
        run.font.stretch = 1.0;
        run.x = margin + glyph.x;
        run.baselineShift = glyph.y;
        run.width = FontMetrics::textWidthPixels(
            glyph.text, glyph.family, glyph.size, glyph.bold, glyph.italic);
        layout.runs.push_back(run);
    }
    for (const Rule& rule : box.rules) {
        TexRuleLayout r;
        for (int k = 0; k < 4; ++k) {
            r.x[k] = margin + rule.x[k];
            r.y[k] = rule.y[k];
        }
        layout.rules.push_back(r);
    }
    FontSpec serif(baseFont);
    serif.family = SERIF_FAMILY;
    serif.pixelSize = em;
    serif.setWeight(FontSpec::WeightNormal);
    serif.italic = false;
    layout.exactDescents = true;
    layout.baselineResidual = descentRoundingResidual(serif);
    layout.totalWidth = right - left + 2.0 * BLOCK_SIDE_MARGIN * em;
    layout.topAbove = above + BLOCK_PAD_ABOVE * em;
    layout.botBelow = below + BLOCK_PAD_BELOW * em;
    layout.measuredByRenderer = true;
    return true;
}
//=============================================================================
static void
flattenNode(const NodePtr& node, std::wstring& out)
{
    if (!node) {
        return;
    }
    switch (node->kind) {
    case NodeKind::Symbol:
    case NodeKind::Text:
        out += node->text;
        break;
    case NodeKind::Space:
        out += L" ";
        break;
    case NodeKind::Scripts:
        flattenNode(node->base, out);
        if (node->sub) {
            out += L"_{";
            flattenNode(node->sub, out);
            out += L"}";
        }
        if (node->sup) {
            out += L"^{";
            flattenNode(node->sup, out);
            out += L"}";
        }
        break;
    case NodeKind::Fraction:
        flattenNode(node->children[0], out);
        out += L"/";
        flattenNode(node->children[1], out);
        break;
    case NodeKind::Radical:
        out += L"\u221A";
        flattenNode(node->base, out);
        break;
    case NodeKind::Accent:
    case NodeKind::Overline:
    case NodeKind::Underline:
        flattenNode(node->base, out);
        break;
    case NodeKind::Delimited:
        out += node->left;
        flattenNode(node->base, out);
        out += node->right;
        break;
    case NodeKind::List:
        for (const NodePtr& child : node->children) {
            flattenNode(child, out);
        }
        break;
    default:
        break;
    }
}
//=============================================================================
std::wstring
latexToUnicode(const std::wstring& text)
{
    NodePtr root;
    LatexParser parser(text);
    if (!parser.parseDocument(root)) {
        return text;
    }
    std::wstring flat;
    flattenNode(root, flat);
    // the scripts go through the 'tex' conversion, the rest is already Unicode
    if (flat.find(L'^') == std::wstring::npos && flat.find(L'_') == std::wstring::npos) {
        return flat;
    }
    return texToUnicode(flat);
}
//=============================================================================
std::vector<std::wstring>
latexToUnicode(const std::vector<std::wstring>& texts)
{
    std::vector<std::wstring> result;
    result.reserve(texts.size());
    for (const std::wstring& text : texts) {
        result.push_back(latexToUnicode(text));
    }
    return result;
}
//=============================================================================
// Widens left and right to the ink of the glyphs and to the rules of a box.
static void
inkSpan(const Box& box, double& left, double& right)
{
    for (const Rule& rule : box.rules) {
        if (!rule.extent) {
            continue;
        }
        for (double x : rule.x) {
            left = std::min(left, x);
            right = std::max(right, x);
        }
    }
}
//=============================================================================
// The italic correction of an italic letter of the reference, in em: where a superscript
// starts and where the letter ends after its advance.
static bool
italicCorrectionEm(char32_t ch, double& correction)
{
    // in hundredths of em
    static const int lower[26]
        = { 0, 0, 0, 5, 0, 40, 0, 0, 0, 22, 2, 0, 0, 0, 0, 10, 0, 5, 0, 3, 0, 0, 0, 5, 7, 0 };
    static const int upper[26] = { 10, 5, 10, 5, 10, 10, 0, 15, 15, 15, 10, 10, 15, 15, 0, 0, 0, 5,
        5, 10, 0, 10, 10, 10, 10, 15 };
    static const std::pair<char32_t, int> greek[] = { { 0x03B1, 0 }, { 0x03B2, 5 }, { 0x03B3, 5 },
        { 0x03B4, 5 }, { 0x03F5, 0 }, { 0x03B5, 0 }, { 0x03B6, 10 }, { 0x03B7, 0 }, { 0x03B8, 5 },
        { 0x03D1, 3 }, { 0x03B9, 0 }, { 0x03BA, 5 }, { 0x03BB, 5 }, { 0x03BC, 5 }, { 0x03BD, 0 },
        { 0x03BE, 5 }, { 0x03C0, 10 }, { 0x03D6, 10 }, { 0x03C1, 5 }, { 0x03F1, 0 }, { 0x03C3, 5 },
        { 0x03C2, 5 }, { 0x03C4, 0 }, { 0x03C5, 0 }, { 0x03D5, 5 }, { 0x03C6, 0 }, { 0x03C7, 15 },
        { 0x03C8, 9 }, { 0x03C9, 0 } };
    int hundredths = -1;
    if (ch >= U'a' && ch <= U'z') {
        hundredths = lower[ch - U'a'];
    } else if (ch >= U'A' && ch <= U'Z') {
        hundredths = upper[ch - U'A'];
    } else {
        for (const auto& entry : greek) {
            if (entry.first == ch) {
                hundredths = entry.second;
                break;
            }
        }
    }
    if (hundredths < 0) {
        return false;
    }
    correction = hundredths / 100.0;
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
