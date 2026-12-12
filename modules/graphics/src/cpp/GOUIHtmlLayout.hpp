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
#include "GOTexLayout.hpp"
#include "RenderInterface.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// The 'html' text of a label or a button laid out on one line for the picture of the figure,
// as the reference draws it: runs in bold, italic and color as its b, strong, i, em and font
// tags give them, spaces kept, the text of only spaces between two tags left out, style
// attributes ignored. False when the text has more than one line (a break or a block) or no
// character: the picture then draws the text as it is shown.
bool
buildUiHtmlLayout(const std::wstring& html, const FontSpec& font, TexBlockLayout& layout);
//=============================================================================
} // namespace Nelson
//=============================================================================
