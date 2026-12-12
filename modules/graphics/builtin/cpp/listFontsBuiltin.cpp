//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "listFontsBuiltin.hpp"
#include "FontMetrics.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// families = nelson.graphics.internal.listFonts(): column of the installed font families
ArrayOfVector
GraphicsGateway::listFontsBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 1);
    const std::vector<std::wstring>& families = FontMetrics::installedFontFamilies();
    return { ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(
        wstringVector(families.begin(), families.end())) };
}
//=============================================================================
