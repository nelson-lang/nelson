//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cwctype>
#include <string>
#include "h5infoBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "h5Info.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static std::wstring
toLower(std::wstring value)
{
    std::transform(value.begin(), value.end(), value.begin(),
        [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
    return value;
}
//=============================================================================
// Names are always decoded as UTF-8: the option is checked and has no other effect.
static void
checkTextEncoding(const ArrayOf& name, const ArrayOf& value)
{
    if (!name.isRowVectorCharacterArray() && !name.isScalarStringArray()) {
        Error(L"Nelson:hdf5:invalidOptionName", L"'TextEncoding' option expected.");
    }
    if (toLower(name.asWideString()) != L"textencoding") {
        Error(L"Nelson:hdf5:invalidOptionName", L"'TextEncoding' option expected.");
    }
    if (!value.isRowVectorCharacterArray() && !value.isScalarStringArray()) {
        Error(L"Nelson:hdf5:invalidTextEncoding", L"'TextEncoding' must be 'system' or 'UTF-8'.");
    }
    std::wstring encoding = toLower(value.asWideString());
    if (encoding != L"system" && encoding != L"utf-8") {
        Error(L"Nelson:hdf5:invalidTextEncoding", L"'TextEncoding' must be 'system' or 'UTF-8'.");
    }
}
//=============================================================================
// info = h5info(filename)
// info = h5info(filename, location)
// info = h5info(..., 'TextEncoding', encoding)
//=============================================================================
ArrayOfVector
Nelson::Hdf5Gateway::h5infoBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargoutcheck(nLhs, 0, 1);
    nargincheck(argIn, 1, 4);
    std::wstring filename = argIn[0].asWideString();
    std::wstring location = L"/";
    switch (argIn.size()) {
    case 2:
        location = argIn[1].asWideString();
        break;
    case 3:
        checkTextEncoding(argIn[1], argIn[2]);
        break;
    case 4:
        location = argIn[1].asWideString();
        checkTextEncoding(argIn[2], argIn[3]);
        break;
    default:
        break;
    }
    retval << h5Info(filename, location);
    return retval;
}
//=============================================================================
