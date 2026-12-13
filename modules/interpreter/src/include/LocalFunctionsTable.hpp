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
#include <utility>
#include <string>
#include <unordered_map>
#include <vector>
#include "FunctionDef.hpp"
#include "GenericTable.hpp"
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSINTERPRETER_IMPEXP LocalFunctionsTable
{
private:
    GenericTable<std::string, FunctionDefPtr> cachedLocalFunctionsTable;

public:
    LocalFunctionsTable();
    ~LocalFunctionsTable();
    bool
    find(const std::string& key, FunctionDefPtr& dest);
    bool
    add(const std::string& key, FunctionDefPtr val);
    void
    remove(const std::string& key);
    void
    clear();
    std::vector<std::pair<std::string, FunctionDefPtr>>
    getAll();
};
//=============================================================================
// The local functions of one file by name, in file order. Built once per file
// and shared by the scopes of every call of its functions, which then no longer
// register each local function on entry.
class NLSINTERPRETER_IMPEXP FileLocalFunctions
{
private:
    std::vector<std::pair<std::string, FunctionDefPtr>> ordered;
    std::unordered_map<std::string, size_t> positions;

public:
    // A later function of the same name replaces the earlier one.
    void
    add(const std::string& key, FunctionDefPtr val);
    bool
    find(const std::string& key, FunctionDefPtr& dest) const;
    const std::vector<std::pair<std::string, FunctionDefPtr>>&
    getAll() const;
    bool
    empty() const;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
