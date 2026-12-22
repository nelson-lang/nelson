//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "pathdefBuiltin.hpp"
#include "SavedSearchPath.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "Warning.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static wstringVector
foldersArgument(const ArrayOfVector& argIn, int position);
//=============================================================================
ArrayOfVector
Nelson::FunctionsGateway::pathdefBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargoutcheck(nLhs, 0, 1);
    nargincheck(argIn, 0, 2);
    UserSearchPath userSearchPath;
    if (argIn.empty()) {
        if (readSavedSearchPath(userSearchPath) == SavedPathStatus::Invalid) {
            RaiseWarning(L"Nelson:pathdef:invalidFile",
                formatI18nMessage(resolveMessageTemplate(L"Nelson:pathdef:invalidFile",
                                      L"The saved search path is ignored, invalid file: %s"),
                    getSavedSearchPathFilename()));
        }
    } else {
        // Files written by savepath(filename) pass their two lists of folders.
        nargincheck(argIn, 2, 2);
        userSearchPath.first = foldersArgument(argIn, 1);
        userSearchPath.last = foldersArgument(argIn, 2);
    }
    ArrayOfVector retval;
    retval << ArrayOf::characterArray(composeSearchPath(userSearchPath));
    return retval;
}
//=============================================================================
static wstringVector
foldersArgument(const ArrayOfVector& argIn, int position)
{
    const ArrayOf param = argIn[position - 1];
    if (param.isEmpty()) {
        return {};
    }
    if (!param.isCellArrayOfCharacterVectors()) {
        Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", position,
            L"cell array of character vectors");
    }
    return param.asWideStringVector(false);
}
//=============================================================================
