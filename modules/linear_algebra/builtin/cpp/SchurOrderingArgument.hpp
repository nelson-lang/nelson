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
#include <cwctype>
#include <string>
#include "ArrayOf.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "SchurReordering.hpp"
//=============================================================================
namespace Nelson::LinearAlgebraGateway {
//=============================================================================
// Reads the last argument of ordschur and ordqz: a keyword, a logical
// selection or a vector of cluster indices.
inline SchurOrdering
schurOrderingFromArgument(const ArrayOf& argument)
{
    if (argument.isRowVectorCharacterArray() || argument.isScalarStringArray()) {
        std::wstring keyword = argument.asWideString();
        std::transform(keyword.begin(), keyword.end(), keyword.begin(),
            [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
        if (keyword == L"lhp") {
            return SchurOrdering::LEFT_HALF_PLANE;
        }
        if (keyword == L"rhp") {
            return SchurOrdering::RIGHT_HALF_PLANE;
        }
        if (keyword == L"udi") {
            return SchurOrdering::INSIDE_UNIT_DISK;
        }
        if (keyword == L"udo") {
            return SchurOrdering::OUTSIDE_UNIT_DISK;
        }
        Error(L"Nelson:linear_algebra:invalidKeyword",
            L"Keyword must be 'lhp', 'rhp', 'udi' or 'udo'.");
    }
    if (argument.isLogical()) {
        return SchurOrdering::SELECT;
    }
    return SchurOrdering::CLUSTERS;
}
//=============================================================================
inline bool
schurFactorNeedsOverload(const ArrayOf& value)
{
    return value.isReferenceType() || value.isSparse() || value.isLogical()
        || value.isCharacterArray() || value.isIntegerType();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
