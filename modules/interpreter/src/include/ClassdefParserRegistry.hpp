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
#include <atomic>
#include <cstdint>
#include <shared_mutex>
#include <string>
#include <unordered_map>
#include "ClassdefParser.hpp"
#include "ClassdefLayout.hpp"
#include "ArrayOf.hpp"
#include "VendorPackageAliasName.hpp"
//=============================================================================
namespace Nelson::classdef_detail {
//=============================================================================
// Resolve a classdef name through the shared vendor-package alias (see
// VendorPackageAliasName.hpp): a vendor-prefixed base resolves to its nelson.*
// class.
inline std::string
canonicalizeClassdefName(const std::string& className)
{
    return canonicalizeVendorPackageName(className);
}
//=============================================================================
// The registry maps below are shared by every thread: read them under a shared
// lock of classdefRegistryMutex() and change them under an exclusive one.
std::shared_mutex&
classdefRegistryMutex();
std::unordered_map<std::string, ClassdefDefinition>&
classdefDefinitions();
std::atomic<size_t>&
classdefGenerationCounter();
bool
isClassdefRegistered(const std::string& className);
// Memo table of one thread, emptied when the generations it depends on move.
// Declared as one thread_local object so that a lookup costs one TLS access.
template <typename Table> struct ClassdefThreadMemo
{
    Table table;
    size_t classdefGeneration = 0;
    uint64_t functionsGeneration = 0;
    Table&
    current(size_t classdefNow, uint64_t functionsNow = 0)
    {
        if (classdefGeneration != classdefNow || functionsGeneration != functionsNow) {
            table.clear();
            classdefGeneration = classdefNow;
            functionsGeneration = functionsNow;
        }
        return table;
    }
};
std::unordered_map<std::string, ClassdefDefinition>&
builtinClassdefDefinitions();
const ClassdefDefinition*
findClassdefDefinition(const std::string& className);
bool
isBuiltinClassdef(const std::string& className);
// merged (inherited) property definition with the attributes the access paths
// query, resolved once instead of re-parsing the attribute list per query
struct ClassdefResolvedProperty
{
    ClassdefPropertyDefinition definition;
    bool isConstant = false;
    bool isDependent = false;
    bool isGetObservable = false;
    bool isSetObservable = false;
    std::string getAccess;
    std::string setAccess;
};
//=============================================================================
// memoized per class; the pointer is valid until the classdef registry
// changes (do not keep it across code that may load or clear classes)
const ClassdefResolvedProperty*
findClassdefResolvedProperty(const std::string& className, const std::string& propertyName);
std::unordered_map<std::string, std::wstring>&
classdefFilenames();
std::unordered_map<std::string, ClassdefLayoutPtr>&
classdefLayouts();
std::unordered_map<std::string, std::unordered_map<std::string, ArrayOf>>&
classdefPropertyDefaultValues();
//=============================================================================
} // namespace Nelson::classdef_detail
//=============================================================================
