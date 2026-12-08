//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ClassdefParserRegistry.hpp"
#include <mutex>
//=============================================================================
namespace Nelson::classdef_detail {
//=============================================================================
namespace {
    // what the registry holds for a name, as seen by one thread
    struct KnownClassdef
    {
        const ClassdefDefinition* definition = nullptr;
        bool builtin = false;
    };
}
static KnownClassdef
knownClassdef(const std::string& className);
//=============================================================================
std::shared_mutex&
classdefRegistryMutex()
{
    static std::shared_mutex mutex;
    return mutex;
}
//=============================================================================
std::unordered_map<std::string, ClassdefDefinition>&
classdefDefinitions()
{
    static std::unordered_map<std::string, ClassdefDefinition> definitions;
    return definitions;
}
//=============================================================================
std::atomic<size_t>&
classdefGenerationCounter()
{
    static std::atomic<size_t> generation { 1 };
    return generation;
}
//=============================================================================
bool
isClassdefRegistered(const std::string& className)
{
    std::shared_lock<std::shared_mutex> lock(classdefRegistryMutex());
    return classdefDefinitions().find(className) != classdefDefinitions().end();
}
//=============================================================================
std::unordered_map<std::string, ClassdefDefinition>&
builtinClassdefDefinitions()
{
    static std::unordered_map<std::string, ClassdefDefinition> definitions;
    return definitions;
}
//=============================================================================
const ClassdefDefinition*
findClassdefDefinition(const std::string& rawClassName)
{
    return knownClassdef(canonicalizeClassdefName(rawClassName)).definition;
}
//=============================================================================
bool
isBuiltinClassdef(const std::string& rawClassName)
{
    return knownClassdef(canonicalizeClassdefName(rawClassName)).builtin;
}
//=============================================================================
std::unordered_map<std::string, std::wstring>&
classdefFilenames()
{
    static std::unordered_map<std::string, std::wstring> filenames;
    return filenames;
}
//=============================================================================
std::unordered_map<std::string, ClassdefLayoutPtr>&
classdefLayouts()
{
    static std::unordered_map<std::string, ClassdefLayoutPtr> layouts;
    return layouts;
}
//=============================================================================
// Values of property default expressions, evaluated once per defining class
// and shared by every instance. Entries are dropped when their class is
// reloaded or the registry is cleared, not on unrelated registrations, so
// loading another class never re-triggers a default expression.
std::unordered_map<std::string, std::unordered_map<std::string, ArrayOf>>&
classdefPropertyDefaultValues()
{
    static std::unordered_map<std::string, std::unordered_map<std::string, ArrayOf>> values;
    return values;
}
//=============================================================================
// Memoized per thread until the generation moves, so lookups take no lock: every
// change of the registry moves it, and a replaced definition is kept alive.
KnownClassdef
knownClassdef(const std::string& className)
{
    static thread_local ClassdefThreadMemo<std::unordered_map<std::string, KnownClassdef>> memo;
    auto& known = memo.current(classdefGenerationCounter().load(std::memory_order_acquire));
    const auto it = known.find(className);
    if (it != known.end()) {
        return it->second;
    }
    KnownClassdef entry;
    {
        std::shared_lock<std::shared_mutex> lock(classdefRegistryMutex());
        const auto builtinIt = builtinClassdefDefinitions().find(className);
        entry.builtin = builtinIt != builtinClassdefDefinitions().end();
        const auto classdefIt = classdefDefinitions().find(className);
        if (classdefIt != classdefDefinitions().end()) {
            entry.definition = &classdefIt->second;
        } else if (entry.builtin) {
            entry.definition = &builtinIt->second;
        }
    }
    known.emplace(className, entry);
    return entry;
}
//=============================================================================
} // namespace Nelson::classdef_detail
//=============================================================================
