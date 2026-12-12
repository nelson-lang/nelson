//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOLineStyleOrderProperty.hpp"
#include "GOHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
void
GOLineStyleOrderProperty::set(ArrayOf arg)
{
    wstringVector entries;
    ArrayOf value = uniformizeStringVector(arg, entries);
    for (const std::wstring& entry : entries) {
        std::wstring style;
        std::wstring marker;
        if (!splitLineStyleOrderEntry(entry, style, marker)) {
            Error(L"Nelson:graphics:invalidLineStyleOrder",
                L"LineStyleOrder entries must be a line style, a marker, or both.");
        }
    }
    GOStringVectorProperty::set(value);
}
//=============================================================================
bool
splitLineStyleOrderEntry(const std::wstring& entry, std::wstring& style, std::wstring& marker)
{
    static const wchar_t* styles[] = { L"--", L"-.", L"-", L":" };
    static const wchar_t* markers[] = { L"o", L"+", L"*", L".", L"x", L"s", L"d", L"^", L"v", L">",
        L"<", L"p", L"h", L"square", L"diamond", L"pentagram", L"hexagram" };
    style.clear();
    marker.clear();
    std::wstring rest = entry;
    for (const wchar_t* candidate : styles) {
        if (rest.rfind(candidate, 0) == 0) {
            style = candidate;
            rest = rest.substr(style.size());
            break;
        }
    }
    if (!rest.empty()) {
        for (const wchar_t* candidate : markers) {
            if (rest == candidate) {
                marker = rest;
                break;
            }
        }
        if (marker.empty()) {
            return false;
        }
    }
    return !style.empty() || !marker.empty();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
