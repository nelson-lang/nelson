//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "savepathBuiltin.hpp"
#include "SavedSearchPath.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "Warning.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
ArrayOfVector
Nelson::FunctionsGateway::savepathBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 1);
    nargoutcheck(nLhs, 0, 1);
    std::wstring filename;
    if (argIn.size() == 1) {
        const ArrayOf param = argIn[0];
        if (!param.isRowVectorCharacterArray() && !(param.isStringArray() && param.isScalar())) {
            Error(L"Nelson:invalidType", L"Wrong type for argument #%d: %s expected.", (1),
                L"string");
        }
        filename = param.asWideString();
        if (filename.empty()) {
            Error(L"Nelson:savepath:emptyFilename", L"The file name must not be empty.");
        }
    }
    const UserSearchPath userSearchPath = getUserSearchPath();
    const bool saved = filename.empty() ? writeSavedSearchPath(userSearchPath)
                                        : writeSearchPathFunction(filename, userSearchPath);
    ArrayOfVector retval;
    if (nLhs == 1) {
        retval << ArrayOf::doubleScalar(saved ? 0 : 1);
    } else if (!saved) {
        RaiseWarning(L"Nelson:savepath:cannotWriteFile",
            formatI18nMessage(resolveMessageTemplate(L"Nelson:savepath:cannotWriteFile",
                                  L"Search path not saved, cannot write the file: %s"),
                filename.empty() ? getSavedSearchPathFilename() : filename));
    }
    return retval;
}
//=============================================================================
