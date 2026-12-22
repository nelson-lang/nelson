//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <atomic>
#include "OutputPaging.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::atomic<bool> pagingEnabled { false };
static std::atomic<size_t> pagingLines { 0 };
//=============================================================================
void
setOutputPaging(bool enabled, size_t linesPerPage)
{
    pagingLines = linesPerPage;
    pagingEnabled = enabled;
}
//=============================================================================
bool
isOutputPagingEnabled()
{
    return pagingEnabled;
}
//=============================================================================
size_t
getOutputPagingLines()
{
    return pagingLines;
}
//=============================================================================
}
//=============================================================================
