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
#include <array>
#include <climits>
#include <filesystem>
#include <optional>
#include <set>
#include <stdexcept>
#include <string>
#include <vector>
//=============================================================================
namespace Nelson {
class MacroFunctionDef;
//=============================================================================
} // namespace Nelson
//=============================================================================
namespace Nelson::Application {
inline void
require(bool valid, const char* message)
{
    if (!valid) {
        throw std::runtime_error(message);
    }
}
//=============================================================================
// What a caller's first argument is known to be. A relay function takes other
// branches on it, so its property names come from other argument positions.
enum FirstArgument : size_t
{
    ANY_FIRST_ARGUMENT = 0,
    TEXT_FIRST_ARGUMENT = 1,
    GRAPHICS_FIRST_ARGUMENT = 2,
};
// An argument position no property name comes from, or no limit is known.
constexpr int NO_POSITION = INT_MAX;
// By FirstArgument: the lowest argument position property names come from.
using RelayPositions = std::array<int, 3>;
//=============================================================================
// The arguments a call passes: the highest position of one that may carry a
// callback property name (0: none, NO_POSITION: positions are unknown), and
// what its first argument is.
struct CallSite
{
    int unsafe = 0;
    FirstArgument first = ANY_FIRST_ARGUMENT;
    // the function a graphics first argument comes from: the caller resolves it
    std::string firstSource;
};
//=============================================================================
struct Reference
{
    std::string name;
    std::string kind;
    int line = 0;
    std::vector<std::string> imports;
    bool loadFilename = false;
    // A call seen in the source. The bytecode repeats it without arguments.
    std::optional<CallSite> site;
};
//=============================================================================
struct SourceDependencies
{
    bool script = false;
    bool sourceRequired = false;
    std::set<std::string> methods;
    std::set<std::string> definitions;
    std::vector<Reference> references;
    // A function file whose set calls take property names from its own
    // arguments: each of its call sites must pass safe values from there.
    RelayPositions relay { NO_POSITION, NO_POSITION, NO_POSITION };
    // Names called alone as a statement in a file whose set calls were judged
    // from its variables: none of them may be a script (see analyzeRelays).
    std::set<std::string> statementCalls;
    // Functions those set calls were judged with: they must be the runtime's.
    std::set<std::string> runtimeCalls;
};
//=============================================================================
SourceDependencies
analyzeSource(const std::filesystem::path& source);
std::vector<Reference>
readSourceDirectives(const std::filesystem::path& source);
// wholeFile: entry starts the functions of a whole source file, so every call
// of its local functions is among them (a class method source is not).
void
analyzeFunctions(SourceDependencies& result, MacroFunctionDef& entry, bool wholeFile = false);
SourceDependencies
analyzeClassSource(const std::filesystem::path& source);
// A property name ending like a callback property (...Fcn, ...Callback).
bool
isCallbackPropertyName(std::string name);
void
retainConstructorMethods(SourceDependencies& result, const std::filesystem::path& source);
std::string
digestFile(const std::filesystem::path& path);
//=============================================================================
} // namespace Nelson::Application
//=============================================================================
