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
#include <cstddef>
#include <string>
#include <vector>
#include "ArrayOf.hpp"
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
class Context;
class Evaluator;
struct FunctionResolutionTraceEntry
{
    std::string candidate;
    std::string outcome;
    std::string reason;
    std::string kind;
    std::string fullPath;
    std::string className;
    int32 argumentIndex = 0;
};
struct FunctionResolutionRecord
{
    std::string status;
    std::string dispatchStatus;
    std::string name;
    std::string qualifiedName;
    std::string kind;
    std::string fullPath;
    std::string reason;
    stringVector candidates;
    std::vector<FunctionResolutionTraceEntry> trace;
    int inputArity = -1;
    int outputArity = -1;
};
//=============================================================================
NLSINTERPRETER_IMPEXP FunctionResolutionRecord
resolveFunctionName(Context* context, const std::string& name,
    const stringVector& argumentTypes = {}, bool includeTrace = false,
    const std::string& callerClassName = {}, bool includeStructuredTrace = false);
NLSINTERPRETER_IMPEXP FunctionResolutionRecord
resolveFunctionName(Context* context, const std::string& name, const stringVector& argumentTypes,
    const ArrayOfVector& arguments, bool includeTrace, const std::string& callerClassName = {},
    bool includeStructuredTrace = false);
NLSINTERPRETER_IMPEXP bool
resolveOverloadMethod(const stringVector& argumentTypes, const std::string& name,
    std::string& resolvedName, std::string& resolvedClass, const std::string& callerClassName = {});
NLSINTERPRETER_IMPEXP bool
resolveOverloadMethod(const ArrayOfVector& arguments, const std::string& name,
    std::string& resolvedName, std::string& resolvedClass, const std::string& callerClassName = {});
//=============================================================================
NLSINTERPRETER_IMPEXP ArrayOfVector
resolveFunction(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson
//=============================================================================
