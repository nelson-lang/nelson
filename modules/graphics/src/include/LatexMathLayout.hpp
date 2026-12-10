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
#include "GOTexLayout.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
// Layout of the 'latex' interpreter: text with inline ($...$) and display ($$...$$) math,
// set with the rules of TeX (styles, atom spacing, scripts, fractions, large operators,
// radicals, delimiters, accents and math fonts) in the serif font of the system, measured
// the way the reference measures it. The result is a TexBlockLayout: glyph runs placed from
// the left of the block and from its baseline, plus the filled quadrilaterals of fraction
// bars, radicals, integrals, parentheses and drawn accents.
//=============================================================================
namespace Nelson {
//=============================================================================
// True when the string is LaTeX the interpreter can set. A string it cannot read (an
// unknown command, an unbalanced brace or dollar) is drawn as it is.
NLSGRAPHICS_IMPEXP bool
latexIsReadable(const std::wstring& text);
//=============================================================================
// Lays the string out at the font size of baseFont (its family is not used: math and text
// are set in the serif font). Returns false, with an empty layout, when it is not readable.
NLSGRAPHICS_IMPEXP bool
buildLatexBlockLayout(const std::wstring& text, const FontSpec& baseFont, TexBlockLayout& layout);
//=============================================================================
// The string on one line of Unicode text, for the places that draw plain strings (tick
// labels): symbols as their characters, scripts raised where Unicode has the characters, a
// fraction as a/b. A string that is not readable is returned as it is.
NLSGRAPHICS_IMPEXP std::wstring
latexToUnicode(const std::wstring& text);
NLSGRAPHICS_IMPEXP std::vector<std::wstring>
latexToUnicode(const std::vector<std::wstring>& texts);
//=============================================================================
} // namespace Nelson
//=============================================================================
