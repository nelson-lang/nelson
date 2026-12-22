//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "mex.h"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "MxCall.h"
#include "Evaluator.hpp"
#include "MxArrayOf.hpp"
#include "NelsonConfiguration.hpp"
//=============================================================================
static int trapFlag = 0;
//=============================================================================
static void
callNelson(int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[], const char* functionName,
    bool interleavedComplex);
static mxArray*
createMexception(Nelson::NelsonException& e, bool interleavedComplex);
//=============================================================================
void
mexSetTrapFlag(int trap_flag)
{
    trapFlag = trap_flag;
}
//=============================================================================
static int
mexCallNELSON(int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[], const char* functionName,
    bool interleavedComplex)
{
    try {
        callNelson(nlhs, plhs, nrhs, prhs, functionName, interleavedComplex);
    } catch (Nelson::NelsonException&) {
        if (trapFlag == 0) {
            throw;
        }
        return 1;
    }
    return 0;
}
//=============================================================================
int
mexCallMATLABSeparatedComplex(
    int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[], const char* functionName)
{
    return mexCallNELSON(nlhs, plhs, nrhs, prhs, functionName, false);
}
//=============================================================================
int
mexCallMATLABInterleavedComplex(
    int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[], const char* functionName)
{
    return mexCallNELSON(nlhs, plhs, nrhs, prhs, functionName, true);
}
//=============================================================================
static mxArray*
mexCallNELSONWithTrap(int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[],
    const char* functionName, bool interleavedComplex)
{
    try {
        callNelson(nlhs, plhs, nrhs, prhs, functionName, interleavedComplex);
    } catch (Nelson::NelsonException& e) {
        return createMexception(e, interleavedComplex);
    }
    return nullptr;
}
//=============================================================================
NLSMEX_IMPEXP
mxArray*
mexCallMATLABWithTrapSeparatedComplex(
    int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[], const char* functionName)
{
    return mexCallNELSONWithTrap(nlhs, plhs, nrhs, prhs, functionName, false);
}
//=============================================================================
NLSMEX_IMPEXP
mxArray*
mexCallMATLABWithTrapInterleavedComplex(
    int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[], const char* functionName)
{
    return mexCallNELSONWithTrap(nlhs, plhs, nrhs, prhs, functionName, true);
}
//=============================================================================
int
mexEvalString(const char* command)
{
    Nelson::Evaluator* mainEvaluator
        = (Nelson::Evaluator*)Nelson::NelsonConfiguration::getInstance()->getMainEvaluator();
    if (mainEvaluator != nullptr) {
        if (mainEvaluator->evaluateString(command, false)) {
            return 0;
        }
    }
    return 1;
}
//=============================================================================
static mxArray*
mexEvalStringWithTrapInternal(const char* command, bool interleavedComplex)
{
    Nelson::Evaluator* mainEvaluator
        = (Nelson::Evaluator*)Nelson::NelsonConfiguration::getInstance()->getMainEvaluator();
    if (mainEvaluator != nullptr) {
        try {
            bool res = mainEvaluator->evaluateString(command, true);
        } catch (Nelson::NelsonException& e) {
            return createMexception(e, interleavedComplex);
        }
    }
    return nullptr;
}
//=============================================================================
mxArray*
mexEvalStringWithTrapInterleavedComplex(const char* command)
{
    return mexEvalStringWithTrapInternal(command, true);
}
//=============================================================================
mxArray*
mexEvalStringWithTrapSeparatedComplex(const char* command)
{
    return mexEvalStringWithTrapInternal(command, false);
}
//=============================================================================
const mxArray*
mexGet(double handle, const char* property)
{
    mxArray* result = nullptr;
    mxArray* args[2] = { mxCreateDoubleScalar(handle), mxCreateString(property) };
    mxArray* error = mexCallNELSONWithTrap(1, &result, 2, args, "get", false);
    mxDestroyArray(error);
    mxDestroyArray(args[0]);
    mxDestroyArray(args[1]);
    return result;
}
//=============================================================================
int
mexSet(double handle, const char* property, mxArray* value)
{
    mxArray* args[3] = { mxCreateDoubleScalar(handle), mxCreateString(property), value };
    mxArray* error = mexCallNELSONWithTrap(0, nullptr, 3, args, "set", false);
    int res = error != nullptr ? 1 : 0;
    mxDestroyArray(error);
    mxDestroyArray(args[0]);
    mxDestroyArray(args[1]);
    return res;
}
//=============================================================================
void
callNelson(int nlhs, mxArray* plhs[], int nrhs, mxArray* prhs[], const char* functionName,
    bool interleavedComplex)
{
    for (int i = 0; i < nlhs; ++i) {
        plhs[i] = nullptr;
    }
    Nelson::ArrayOfVector argIn;
    for (int r = 0; r < nrhs; ++r) {
        argIn.push_back(Nelson::MxArrayToArrayOf(prhs[r]));
    }
    auto* evaluator
        = (Nelson::Evaluator*)Nelson::NelsonConfiguration::getInstance()->getMainEvaluator();
    Nelson::Context* context = evaluator != nullptr ? evaluator->getContext() : nullptr;
    Nelson::FunctionDef* funcDef = nullptr;
    if (context == nullptr || !context->lookupFunction(functionName, funcDef)
        || funcDef == nullptr) {
        const std::string id = "Nelson:interpreter:undefinedVariableFunction";
        Nelson::RaiseError(Nelson::formatI18nMessage(Nelson::resolveMessageTemplate(id.c_str(),
                                                         "Undefined variable or function: %s"),
                               std::string(functionName)),
            id);
    }
    Nelson::ArrayOfVector argOut = funcDef->evaluateFunction(evaluator, argIn, nlhs);
    for (int i = 0; i < nlhs && i < (int)argOut.size(); i++) {
        plhs[i] = Nelson::ArrayOfToMxArray(argOut[i], interleavedComplex);
    }
}
//=============================================================================
mxArray*
createMexception(Nelson::NelsonException& e, bool interleavedComplex)
{
    Nelson::wstringVector fieldnames { L"identifier", L"message", L"cause", L"stack" };
    Nelson::ArrayOfVector fieldvalues;
    fieldvalues.push_back(Nelson::ArrayOf::characterArray(e.identifier()));
    fieldvalues.push_back(Nelson::ArrayOf::characterArray(e.message()));
    fieldvalues.push_back(Nelson::ArrayOf::empty());
    Nelson::Dimensions emptyDims(1, 0);
    fieldvalues.push_back(Nelson::ArrayOf::emptyStruct(Nelson::wstringVector(), emptyDims));
    return Nelson::ArrayOfToMxArray(
        Nelson::ArrayOf::classArray(L"MException", fieldnames, fieldvalues), interleavedComplex);
}
//=============================================================================
