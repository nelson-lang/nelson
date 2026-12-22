//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#ifdef _MSC_VER
#define _CRT_SECURE_NO_WARNINGS
#endif
//=============================================================================
#include <cstring>
#include "mex.h"
#include "MxObject.h"
#include "MxCall.h"
#include "MxTypes.h"
#include "ArrayOf.hpp"
#include "Evaluator.hpp"
#include "ClassName.hpp"
#include "MxArrayOf.hpp"
#include "NelsonConfiguration.hpp"
#include "i18n.hpp"
#include "ErrorID.hpp"
//=============================================================================
static std::string
classNameOf(const mxArray* pm);
static bool
isSupportedObject(const mxArray* pa);
static Nelson::ArrayOf
elementOf(const mxArray* pa, mwIndex index);
static Nelson::ArrayOf
propertyReference(const char* propname);
static Nelson::ArrayOfVector
callFunction(const std::string& name, const Nelson::ArrayOfVector& args, int nargout);
//=============================================================================
bool
mxIsClass(const mxArray* pm, const char* classname)
{
    return pm != nullptr && classname != nullptr && classNameOf(pm) == classname;
}
//=============================================================================
mxClassID
mxGetClassID(const mxArray* pm)
{
    if (pm != nullptr) {
        return (mxClassID)pm->classID;
    }
    return mxUNKNOWN_CLASS;
}
//=============================================================================
static char* mxClassName = nullptr;
//=============================================================================
const char*
mxGetClassName(const mxArray* pm)
{
    if (mxClassName != nullptr) {
        free(mxClassName);
        mxClassName = nullptr;
    }
    if (pm != nullptr) {
        std::string name = classNameOf(pm);
        mxClassName = (char*)calloc(sizeof(char), name.size() + 1);
        if (mxClassName) {
            strcpy(mxClassName, name.c_str());
        }
        return mxClassName;
    }
    return nullptr;
}
//=============================================================================
int
mxSetClassName(mxArray* array_ptr, const char* classname)
{
    if (array_ptr == nullptr) {
        return -1;
    }
    if (array_ptr->ptr == nullptr) {
        return -2;
    }
    if (array_ptr->classID != mxSTRUCT_CLASS) {
        return -3;
    }
    auto* ptr = (Nelson::ArrayOf*)array_ptr->ptr;
    ptr->promoteType(Nelson::NLS_CLASS_ARRAY);
    ptr->setClassType(classname);
    array_ptr->classID = mxOBJECT_CLASS;
    return 0;
}
//=============================================================================
mxArray*
mxGetProperty(const mxArray* pa, mwIndex index, const char* propname)
{
    if (pa == nullptr || pa->ptr == nullptr || propname == nullptr) {
        return nullptr;
    }
    if (!isSupportedObject(pa)) {
        mexErrMsgTxt(Nelson::resolveMessageTemplate(
            "Nelson:mex:mxgetpropertyObject", "mxGetProperty object expected.")
                .c_str());
    }
    if (index >= mxGetNumberOfElements(pa)) {
        return nullptr;
    }
    // The fields of an object are its properties.
    if (mxGetFieldNumber(pa, propname) != -1) {
        return mxDuplicateArray(mxGetField(pa, index, propname));
    }
    Nelson::ArrayOfVector args;
    args.push_back(elementOf(pa, index));
    args.push_back(Nelson::ArrayOf::characterArray(propname));
    Nelson::ArrayOfVector res = callFunction("get", args, 1);
    if (res.empty()) {
        args[1] = propertyReference(propname);
        res = callFunction("subsref", args, 1);
    }
    return res.empty() ? nullptr : Nelson::ArrayOfToMxArray(res[0], pa->interleavedcomplex);
}
//=============================================================================
void
mxSetProperty(mxArray* pa, mwIndex index, const char* propname, const mxArray* value)
{
    if (pa == nullptr || pa->ptr == nullptr || propname == nullptr) {
        return;
    }
    if (!isSupportedObject(pa)) {
        mexErrMsgTxt(Nelson::resolveMessageTemplate(
            "Nelson:mex:mxsetpropertyObject", "mxSetProperty object expected.")
                .c_str());
    }
    if (index >= mxGetNumberOfElements(pa)) {
        return;
    }
    if (mxGetFieldNumber(pa, propname) != -1) {
        mxSetField(pa, index, propname, mxDuplicateArray(value));
        return;
    }
    Nelson::ArrayOfVector args;
    args.push_back(elementOf(pa, index));
    args.push_back(Nelson::ArrayOf::characterArray(propname));
    args.push_back(Nelson::MxArrayToArrayOf(value));
    callFunction("set", args, 0);
}
//=============================================================================
bool
mxIsFunctionHandle(const mxArray* pa)
{
    return mxIsClass(pa, "function_handle");
}
//=============================================================================
bool
mxIsOpaque(const mxArray* pa)
{
    if (pa != nullptr) {
        return (pa->classID == mxOPAQUE_CLASS);
    }
    return false;
}
//=============================================================================
bool
mxIsObject(const mxArray* pa)
{
    if (pa != nullptr) {
        return (pa->classID == mxOBJECT_CLASS);
    }
    return false;
}
//=============================================================================
std::string
classNameOf(const mxArray* pm)
{
    switch (pm->classID) {
    case mxUNKNOWN_CLASS:
        return "unknown";
    case mxCELL_CLASS:
        return "cell";
    case mxSTRUCT_CLASS:
        return "struct";
    case mxLOGICAL_CLASS:
        return "logical";
    case mxCHAR_CLASS:
        return "char";
    case mxVOID_CLASS:
        return "void";
    case mxDOUBLE_CLASS:
        return "double";
    case mxSINGLE_CLASS:
        return "single";
    case mxINT8_CLASS:
        return "int8";
    case mxUINT8_CLASS:
        return "uint8";
    case mxINT16_CLASS:
        return "int16";
    case mxUINT16_CLASS:
        return "uint16";
    case mxINT32_CLASS:
        return "int32";
    case mxUINT32_CLASS:
        return "uint32";
    case mxINT64_CLASS:
        return "int64";
    case mxUINT64_CLASS:
        return "uint64";
    default:
        return Nelson::ClassName(*(Nelson::ArrayOf*)pm->ptr);
    }
}
//=============================================================================
bool
isSupportedObject(const mxArray* pa)
{
    auto* ptr = (Nelson::ArrayOf*)pa->ptr;
    return ptr->isClassType() || ptr->isClassdefType() || ptr->isHandle()
        || ptr->isGraphicsObject();
}
//=============================================================================
Nelson::ArrayOf
elementOf(const mxArray* pa, mwIndex index)
{
    auto* ptr = (Nelson::ArrayOf*)pa->ptr;
    if (mxGetNumberOfElements(pa) == 1) {
        return *ptr;
    }
    Nelson::ArrayOf position = Nelson::ArrayOf::doubleScalar((double)index + 1);
    return ptr->vectorSubset(position);
}
//=============================================================================
Nelson::ArrayOf
propertyReference(const char* propname)
{
    Nelson::ArrayOfVector values;
    values.push_back(Nelson::ArrayOf::characterArray("."));
    values.push_back(Nelson::ArrayOf::characterArray(propname));
    return Nelson::ArrayOf::structScalar(Nelson::stringVector { "type", "subs" }, values);
}
//=============================================================================
Nelson::ArrayOfVector
callFunction(const std::string& name, const Nelson::ArrayOfVector& args, int nargout)
{
    auto* evaluator
        = (Nelson::Evaluator*)Nelson::NelsonConfiguration::getInstance()->getMainEvaluator();
    Nelson::Context* context = evaluator != nullptr ? evaluator->getContext() : nullptr;
    Nelson::FunctionDef* funcDef = nullptr;
    if (context != nullptr && context->lookupFunction(name, funcDef) && funcDef != nullptr) {
        try {
            return funcDef->evaluateFunction(evaluator, args, nargout);
        } catch (Nelson::NelsonException&) {
        }
    }
    return {};
}
//=============================================================================
