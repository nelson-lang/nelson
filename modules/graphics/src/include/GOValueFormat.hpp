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
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Prints a value with a format given by the user, with the rules of sprintf.
// Returns false when the format cannot be applied.
NLSGRAPHICS_IMPEXP bool
formatValueWithUserFormat(const std::wstring& format, double value, std::wstring& text);
//=============================================================================
// ValueDisplayFormat of the numeric ui components ('%11.4g' when empty), without leading spaces.
NLSGRAPHICS_IMPEXP std::wstring
formatValueDisplay(const std::wstring& valueDisplayFormat, double value);
//=============================================================================
} // namespace Nelson
//=============================================================================
