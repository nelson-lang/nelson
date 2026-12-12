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
#include "ApplicationDependencies.hpp"
#include <map>
#include <set>
#include <string>
//=============================================================================
namespace Nelson {
class AbstractSyntaxTree;
//=============================================================================
} // namespace Nelson
//=============================================================================
namespace Nelson::Application {
//=============================================================================
// A set call: its property names cannot be decided, or they come from literals
// and from these argument positions of the file's main function at the lowest.
struct RelayVerdict
{
    bool unknown = false;
    RelayPositions from { NO_POSITION, NO_POSITION, NO_POSITION };
};
//=============================================================================
struct RelayAnalysis
{
    std::map<const AbstractSyntaxTree*, RelayVerdict> verdicts;
    // Names called alone as a statement: a script among them would run in the
    // workspace of the function, unseen. The verdicts hold if none is one.
    std::set<std::string> statements;
    // Functions whose behavior the verdicts rely on (type tests, numeric
    // results, error): they must be those of the runtime.
    std::set<std::string> assumed;
};
//=============================================================================
// Follows the main function of a whole function file, and the local functions
// it calls, with its arguments as symbolic values. Gives a verdict for each
// set call reached; none when the file uses a construct it does not follow.
RelayAnalysis
analyzeRelays(MacroFunctionDef& entry);
//=============================================================================
} // namespace Nelson::Application
//=============================================================================
