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
#include "Types.hpp"
#include "nlsNotebook_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// True when the filename has the Notebook native extension (.nlx).
NLSNOTEBOOK_IMPEXP bool
isNotebookFile(const std::wstring& filename);
//=============================================================================
// Code cells in document order (.nlx or .m): control values first, variable selectors just
// before the next code cell. Throws on a read/parse failure.
NLSNOTEBOOK_IMPEXP wstringVector
ReadNotebookCode(const std::wstring& filename);
//=============================================================================
} // namespace Nelson
//=============================================================================
