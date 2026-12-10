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
#include "Types.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
wstringVector
texToUnicode(const wstringVector& strs);
//=============================================================================
std::wstring
texToUnicode(const std::wstring& str);
//=============================================================================
// Class of a run in the math spacing of TeX: binary operators, relations, \int and \ldots
// get space around them, and a space character is its own atom.
enum class TexAtomClass
{
    Ord,
    Op,
    Bin,
    Rel,
    Inner,
    Space
};
//=============================================================================
// A run of TeX text: one atom at one vertical level, with the style its modifiers give it.
// level is cumulative: 0 = baseline, +N = N superscripts deep, -N = N subscripts deep.
// bold and italic are -1 to keep the font of the text, 0 to turn them off, 1 to turn them
// on; fontSize is in points, 0 to keep the size of the text. spaceBefore is the math space
// before the run, in eighteenths of an em.
// list is the math list of the run (0 for the main one, one per super or subscript), with its
// parent list and, for the second script of an atom, the list of the first one it stacks
// with. limits is +1 or -1 in the super or subscript of an operator, which go further up or
// down; stackedSubscript marks a subscript under the superscript of its atom, which goes
// further down. advanceEm, when not 0, is the advance of a symbol in em, its glyph centered
// in it (\int keeps room for its limits).
struct TexRun
{
    std::wstring text;
    int level = 0;
    TexAtomClass atomClass = TexAtomClass::Ord;
    int bold = -1;
    int italic = -1;
    std::wstring fontName;
    double fontSize = 0.;
    bool hasColor = false;
    double color[3] = { 0., 0., 0. };
    int spaceBefore = 0;
    int list = 0;
    int parentList = -1;
    int stackList = -1;
    int limits = 0;
    double advanceEm = 0.;
    bool stackedSubscript = false;
};

//=============================================================================
// True when the string holds TeX markup: a backslash, a brace, ^ or _.
bool
texIsMarkup(const std::wstring& str);
//=============================================================================
// Parses a TeX string into left-to-right runs: symbols, \bf \it \sl \rm, \fontname{},
// \fontsize{}, \color{} and \color[rgb]{}, groups, ^ and _. False when the interpreter
// cannot read it (an unknown command, an unbalanced brace, a lone backslash): the reference
// then draws the string as it is.
bool
texParseRuns(const std::wstring& str, std::vector<TexRun>& runs);
//=============================================================================
// The runs of a TeX string, or one run with the string as it is when it cannot be read.
std::vector<TexRun>
texToRuns(const std::wstring& str);
//=============================================================================
} // namespace Nelson
//=============================================================================
