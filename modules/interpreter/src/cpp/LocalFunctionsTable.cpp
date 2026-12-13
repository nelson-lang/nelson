//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "LocalFunctionsTable.hpp"
#include "BuiltInFunctionDef.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
LocalFunctionsTable::LocalFunctionsTable() { }
//=============================================================================
LocalFunctionsTable::~LocalFunctionsTable() { }
//=============================================================================
bool
LocalFunctionsTable::find(const std::string& key, FunctionDefPtr& dest)
{
    FunctionDefPtr* v = cachedLocalFunctionsTable.findSymbol(key);
    if (v != nullptr) {
        dest = v[0];
        return true;
    }
    return false;
}
//=============================================================================
bool
LocalFunctionsTable::add(const std::string& key, const FunctionDefPtr val)
{
    cachedLocalFunctionsTable.insertSymbol(key, val);
    return true;
}
//=============================================================================
void
LocalFunctionsTable::remove(const std::string& key)
{
    cachedLocalFunctionsTable.deleteSymbol(key);
}
//=============================================================================
void
LocalFunctionsTable::clear()
{
    cachedLocalFunctionsTable.clear();
}
//=============================================================================
std::vector<std::pair<std::string, FunctionDefPtr>>
LocalFunctionsTable::getAll()
{
    std::vector<std::pair<std::string, FunctionDefPtr>> functions;
    std::vector<std::string> names = cachedLocalFunctionsTable.getAllSymbols();
    functions.reserve(names.size());
    for (const std::string& name : names) {
        FunctionDefPtr value = nullptr;
        if (find(name, value)) {
            functions.emplace_back(name, value);
        }
    }
    return functions;
}
//=============================================================================
void
FileLocalFunctions::add(const std::string& key, FunctionDefPtr val)
{
    auto it = positions.find(key);
    if (it != positions.end()) {
        ordered[it->second].second = val;
        return;
    }
    positions.emplace(key, ordered.size());
    ordered.emplace_back(key, val);
}
//=============================================================================
bool
FileLocalFunctions::find(const std::string& key, FunctionDefPtr& dest) const
{
    auto it = positions.find(key);
    if (it == positions.end()) {
        return false;
    }
    dest = ordered[it->second].second;
    return true;
}
//=============================================================================
const std::vector<std::pair<std::string, FunctionDefPtr>>&
FileLocalFunctions::getAll() const
{
    return ordered;
}
//=============================================================================
bool
FileLocalFunctions::empty() const
{
    return ordered.empty();
}
//=============================================================================
} // namespace Nelson
//=============================================================================
