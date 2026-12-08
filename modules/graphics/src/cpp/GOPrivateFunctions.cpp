//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <filesystem>
#include "GOPrivateFunctions.hpp"
#include "FunctionsInMemory.hpp"
#include "PathFunctionIndexerManager.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// A private function is indexed under "<folder>/private/<name>"; the folder is the one
// of a public function beside it.
bool
lookupGraphicsPrivateFunction(
    Evaluator* eval, const std::string& functionName, FunctionDefPtr& funcDef)
{
    FunctionDefPtr anchor = nullptr;
    if (!eval || !eval->lookupFunction("heatmap", anchor) || !anchor) {
        return false;
    }
    const std::wstring folder
        = std::filesystem::path(anchor->getFilename()).parent_path().generic_wstring();
    if (folder.empty()) {
        return false;
    }
    const std::string privateName = wstring_to_utf8(folder) + "/private/" + functionName;
    // kept in memory as the interpreter keeps the private functions it calls: indexing the
    // file again would parse it again
    FunctionsInMemory* inMemory = FunctionsInMemory::getInstance();
    if (inMemory->find(privateName, funcDef) && funcDef) {
        if (!PathFunctionIndexerManager::getInstance()->hashOnFileWatcher()
            || (inMemory->find(privateName, funcDef) && funcDef)) {
            return true;
        }
    }
    if (PathFunctionIndexerManager::getInstance()->findIndexed(privateName, funcDef) && funcDef) {
        inMemory->add(privateName, funcDef);
        return true;
    }
    return false;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
