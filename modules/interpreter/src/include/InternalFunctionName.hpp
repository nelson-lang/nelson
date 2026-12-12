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
#include <algorithm>
#include <string>
//=============================================================================
namespace Nelson {
//=============================================================================
// True for "__name__" and for a dotted name with an "internal" package segment.
template <typename CharT>
inline bool
isInternalFunctionName(const std::basic_string<CharT>& name)
{
    const size_t n = name.size();
    if (n > 4 && name[0] == '_' && name[1] == '_' && name[n - 2] == '_' && name[n - 1] == '_') {
        return true;
    }
    static const char segment[] = "internal";
    constexpr size_t segmentLength = sizeof(segment) - 1;
    size_t start = 0;
    while (true) {
        size_t dot = name.find(CharT('.'), start);
        if (dot == std::basic_string<CharT>::npos) {
            return false;
        }
        if (dot - start == segmentLength
            && std::equal(name.begin() + start, name.begin() + dot, segment)) {
            return true;
        }
        start = dot + 1;
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
