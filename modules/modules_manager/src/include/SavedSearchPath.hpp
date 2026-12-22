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
#include <string>
#include "Types.hpp"
#include "nlsModules_manager_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Folders of the search path that belong to the user, before and after the modules.
struct UserSearchPath
{
    wstringVector first;
    wstringVector last;
};
//=============================================================================
enum class SavedPathStatus
{
    Loaded,
    NotSaved,
    Invalid
};
//=============================================================================
NLSMODULES_MANAGER_IMPEXP std::wstring
getSavedSearchPathFilename();
//=============================================================================
// Current search path without userpath and without the folders of the modules.
NLSMODULES_MANAGER_IMPEXP UserSearchPath
getUserSearchPath();
//=============================================================================
NLSMODULES_MANAGER_IMPEXP SavedPathStatus
readSavedSearchPath(UserSearchPath& userSearchPath);
//=============================================================================
NLSMODULES_MANAGER_IMPEXP bool
writeSavedSearchPath(const UserSearchPath& userSearchPath);
//=============================================================================
// Writes a function file that returns the search path as a string.
NLSMODULES_MANAGER_IMPEXP bool
writeSearchPathFunction(const std::wstring& filename, const UserSearchPath& userSearchPath);
//=============================================================================
// Adds the folders to the search path; returns the ones that do not exist.
NLSMODULES_MANAGER_IMPEXP wstringVector
applyUserSearchPath(const UserSearchPath& userSearchPath);
//=============================================================================
// Path string: userpath, first folders, current module folders, last folders.
NLSMODULES_MANAGER_IMPEXP std::wstring
composeSearchPath(const UserSearchPath& userSearchPath);
//=============================================================================
} // namespace Nelson
//=============================================================================
