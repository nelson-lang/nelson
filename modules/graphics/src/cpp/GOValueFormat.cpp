//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOValueFormat.hpp"
#include "ArrayOf.hpp"
#include "PrintfFunction.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
bool
formatValueWithUserFormat(const std::wstring& format, double value, std::wstring& text)
{
    // The format comes from a property: the sprintf engine checks each conversion against
    // the value instead of trusting it.
    ArrayOfVector args;
    args << ArrayOf::characterArray(format);
    args << ArrayOf::doubleScalar(value);
    std::wstring errorMessage;
    std::wstring result;
    try {
        if (!printfFunction(args, errorMessage, result) || !errorMessage.empty()) {
            return false;
        }
    } catch (...) {
        return false;
    }
    text = result;
    return true;
}
//=============================================================================
std::wstring
formatValueDisplay(const std::wstring& valueDisplayFormat, double value)
{
    const std::wstring defaultFormat = L"%11.4g";
    std::wstring text;
    if (valueDisplayFormat.empty() || !formatValueWithUserFormat(valueDisplayFormat, value, text)) {
        formatValueWithUserFormat(defaultFormat, value, text);
    }
    // width specifiers pad on the left
    const size_t start = text.find_first_not_of(L' ');
    return start == std::wstring::npos ? text : text.substr(start);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
