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
#include "nlsOs_functions_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Text of the system clipboard. On failure, false and the error identifier in errorId.
NLSOS_FUNCTIONS_IMPEXP bool
setClipboardText(const std::wstring& text, std::wstring& errorId);
//=============================================================================
NLSOS_FUNCTIONS_IMPEXP bool
getClipboardText(std::wstring& text, std::wstring& errorId);
//=============================================================================
} // namespace Nelson
//=============================================================================
