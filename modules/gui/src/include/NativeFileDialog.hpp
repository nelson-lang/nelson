//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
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
#include "nlsGui_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
enum class NativeFileDialogOutcome
{
    Unavailable,
    Canceled,
    Selected
};
//=============================================================================
// The file chooser of the system, modal to `owner` (a native window, or null):
// mode is "open", "save" or "dir"; filters are extensions (".png") or patterns
// ("*.png", "Images (*.png;*.jpg)"), the first one the default of a save. Unavailable where the
// system has none Nelson can show.
NLSGUI_IMPEXP NativeFileDialogOutcome
nativeFileDialog(void* owner, const std::string& mode, const std::wstring& title,
    const std::wstring& directory, const std::wstring& suggestedName,
    const std::vector<std::wstring>& filters, std::wstring& selected);
//=============================================================================
} // namespace Nelson
//=============================================================================
