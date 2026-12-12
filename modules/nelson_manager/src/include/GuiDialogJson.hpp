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
#include "GuiDialogProvider.hpp"
#include "nlsNelson_manager_exports.h"
//=============================================================================
// JSON form of a blocking dialog, shared by every web front end (desktop and browser).
//=============================================================================
namespace Nelson {
//=============================================================================
// The `dialog.show` payload of `request`, tagged with `id`.
NLSNELSON_MANAGER_IMPEXP std::string
guiDialogRequestToJson(const GuiDialogRequest& request, long long id);
//=============================================================================
// Fills `response` from a `dialog.reply` payload; false when `text` is not a JSON object.
NLSNELSON_MANAGER_IMPEXP bool
guiDialogResponseFromJson(const std::string& text, GuiDialogResponse& response);
//=============================================================================
} // namespace Nelson
//=============================================================================
