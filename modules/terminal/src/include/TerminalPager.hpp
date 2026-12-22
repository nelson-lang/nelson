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
#include <functional>
#include <string>
//=============================================================================
namespace Nelson {
//=============================================================================
// Lives while a line is read: no paging meanwhile, and a new page starts afterwards.
class TerminalPagerPause
{
public:
    TerminalPagerPause();
    ~TerminalPagerPause();
    TerminalPagerPause(const TerminalPagerPause&) = delete;
    TerminalPagerPause&
    operator=(const TerminalPagerPause&)
        = delete;
};
//=============================================================================
// Writes the text, and waits for a key each time a page is full if paging is enabled.
void
writePagedText(const std::string& text, const std::function<void(const std::string&)>& writer);
//=============================================================================
}
//=============================================================================
