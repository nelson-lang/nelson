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
#include "ArrayOf.hpp"
#include "nlsFiles_folders_functions_exports.h"
//=============================================================================
// File and folder choosers served by the front end registered in GuiDialogProvider.hpp
// (desktop or web browser); without one they raise a "no graphical desktop" error.
//=============================================================================
namespace Nelson {
//=============================================================================
// uigetfile / uiputfile: { file, path, index }, or three 0 when canceled.
NLSFILES_FOLDERS_FUNCTIONS_IMPEXP ArrayOfVector
UiGetFile(const ArrayOfVector& argIn, bool saveMode);
//=============================================================================
// uigetdir: the chosen folder, or 0 when canceled.
NLSFILES_FOLDERS_FUNCTIONS_IMPEXP ArrayOf
UiGetDirectory(const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson
//=============================================================================
