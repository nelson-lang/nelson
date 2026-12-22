//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cstring>
#include "matrix.h"
#include "mex.h"
#include "ArrayOf.hpp"
#include "ClassName.hpp"
#include "MxArrayOf.hpp"
#include "MxHelpers.hpp"
#include "MxStructStorage.hpp"
//=============================================================================
// A structure keeps its Nelson value in ptr. realdata is null until a field is accessed, then holds
// one mxArray pointer per field and element: null when not converted yet, or unsetField.
static mxArray unsetField;
static std::string privateFieldname;
//=============================================================================
static Nelson::ArrayOf*
nelsonValue(const mxArray* pm);
static bool
hasFields(const mxArray* pm);
static mxArray**
fieldSlots(mxArray* pm);
static void
replaceSlots(mxArray* pm, mxArray** slots, size_t count);
//=============================================================================
mxArray*
mxCreateStructArray(mwSize ndim, const mwSize* dims, int nfields, const char** fieldnames)
{
    Nelson::stringVector names;
    for (int k = 0; k < nfields; ++k) {
        names.push_back(fieldnames[k]);
    }
    Nelson::Dimensions _dims;
    for (mwSize k = 0; k < ndim; ++k) {
        _dims[k] = dims[k];
    }
    auto* st = (Nelson::ArrayOf*)Nelson::ArrayOf::allocateArrayOf(
        Nelson::NLS_STRUCT_ARRAY, _dims.elementCount(), names, true);
    Nelson::ArrayOf s = Nelson::ArrayOf(Nelson::NLS_STRUCT_ARRAY, _dims, st, false, names);
    mxArray* ret = mxWrapArrayOf(s, mxSTRUCT_CLASS, false);
    if (ret != nullptr) {
        mxArray** slots = fieldSlots(ret);
        if (slots != nullptr) {
            std::fill(slots, slots + ret->nIr, &unsetField);
        }
    }
    return ret;
}
//=============================================================================
mxArray*
mxCreateStructMatrix(mwSize m, mwSize n, int nfields, const char** fieldnames)
{
    mwSize dims[2];
    dims[0] = m;
    dims[1] = n;
    return mxCreateStructArray(2, dims, nfields, fieldnames);
}
//=============================================================================
bool
mxIsStruct(const mxArray* pm)
{
    // An object of an old-style class is also a structure.
    return pm != nullptr && (pm->classID == mxSTRUCT_CLASS || hasFields(pm));
}
//=============================================================================
int
mxGetNumberOfFields(const mxArray* pm)
{
    return hasFields(pm) ? (int)nelsonValue(pm)->fieldNames().size() : 0;
}
//=============================================================================
const char*
mxGetFieldNameByNumber(const mxArray* pm, int fieldnumber)
{
    if (fieldnumber < 0 || fieldnumber >= mxGetNumberOfFields(pm)) {
        return nullptr;
    }
    privateFieldname = nelsonValue(pm)->fieldNames()[fieldnumber];
    return privateFieldname.c_str();
}
//=============================================================================
mxArray*
mxGetFieldByNumber(const mxArray* pm, mwIndex index, int fieldnumber)
{
    int fieldCount = mxGetNumberOfFields(pm);
    if (fieldnumber < 0 || fieldnumber >= fieldCount || index >= mxGetNumberOfElements(pm)) {
        return nullptr;
    }
    mxArray** slots = fieldSlots(const_cast<mxArray*>(pm));
    if (slots == nullptr) {
        return nullptr;
    }
    mxArray*& slot = slots[index * fieldCount + fieldnumber];
    if (slot == nullptr) {
        const auto* elements = (const Nelson::ArrayOf*)nelsonValue(pm)->dataPointer();
        slot = Nelson::ArrayOfToMxArray(
            elements[index * fieldCount + fieldnumber], pm->interleavedcomplex);
        if (mxIsProtectedFromFreeAll(pm)) {
            mxProtectArrayFromFreeAll(slot);
        }
    }
    return slot == &unsetField ? nullptr : slot;
}
//=============================================================================
mxArray*
mxGetField(const mxArray* pm, mwIndex index, const char* fieldname)
{
    return mxGetFieldByNumber(pm, index, mxGetFieldNumber(pm, fieldname));
}
//=============================================================================
void
mxSetField(mxArray* pm, mwIndex index, const char* fieldname, mxArray* pvalue)
{
    mxSetFieldByNumber(pm, index, mxGetFieldNumber(pm, fieldname), pvalue);
}
//=============================================================================
void
mxSetFieldByNumber(mxArray* pm, mwIndex index, int fieldnumber, mxArray* pvalue)
{
    int fieldCount = mxGetNumberOfFields(pm);
    if (fieldnumber < 0 || fieldnumber >= fieldCount || index >= mxGetNumberOfElements(pm)) {
        return;
    }
    mxArray** slots = fieldSlots(pm);
    if (slots == nullptr) {
        return;
    }
    slots[index * fieldCount + fieldnumber] = pvalue != nullptr ? pvalue : &unsetField;
    if (mxIsProtectedFromFreeAll(pm)) {
        mxProtectArrayFromFreeAll(pvalue);
    }
}
//=============================================================================
int
mxGetFieldNumber(const mxArray* pm, const char* fieldname)
{
    if (hasFields(pm) && fieldname != nullptr) {
        Nelson::stringVector names = nelsonValue(pm)->fieldNames();
        auto it = std::find(names.begin(), names.end(), fieldname);
        if (it != names.end()) {
            return (int)(it - names.begin());
        }
    }
    return -1;
}
//=============================================================================
int
mxAddField(mxArray* pm, const char* fieldname)
{
    if (!hasFields(pm) || fieldname == nullptr || pm->classID != mxSTRUCT_CLASS) {
        return -1;
    }
    int existing = mxGetFieldNumber(pm, fieldname);
    if (existing != -1) {
        return existing;
    }
    size_t oldCount = mxGetNumberOfFields(pm);
    size_t elementCount = mxGetNumberOfElements(pm);
    mxArray** slots = fieldSlots(pm);
    int fieldnumber = (int)nelsonValue(pm)->insertFieldName(fieldname);
    size_t count = elementCount * (oldCount + 1);
    auto** newSlots = (mxArray**)mxCalloc(count > 0 ? count : 1, sizeof(mxArray*));
    if (newSlots == nullptr) {
        return -1;
    }
    for (size_t i = 0; i < elementCount; ++i) {
        for (size_t k = 0; k < oldCount; ++k) {
            newSlots[i * (oldCount + 1) + k] = slots[i * oldCount + k];
        }
        newSlots[i * (oldCount + 1) + oldCount] = &unsetField;
    }
    replaceSlots(pm, newSlots, count);
    return fieldnumber;
}
//=============================================================================
void
mxRemoveField(mxArray* pm, int fieldnumber)
{
    int fieldCount = mxGetNumberOfFields(pm);
    if (!hasFields(pm) || pm->classID != mxSTRUCT_CLASS || fieldnumber < 0
        || fieldnumber >= fieldCount) {
        return;
    }
    mxArray** slots = fieldSlots(pm);
    size_t elementCount = mxGetNumberOfElements(pm);
    size_t count = elementCount * (fieldCount - 1);
    auto** newSlots = (mxArray**)mxCalloc(count > 0 ? count : 1, sizeof(mxArray*));
    if (slots == nullptr || newSlots == nullptr) {
        return;
    }
    size_t n = 0;
    for (size_t i = 0; i < elementCount; ++i) {
        for (int k = 0; k < fieldCount; ++k) {
            if (k != fieldnumber) {
                newSlots[n++] = slots[i * fieldCount + k];
            }
        }
    }
    auto* ptr = nelsonValue(pm);
    Nelson::stringVector names = ptr->fieldNames();
    names.erase(names.begin() + fieldnumber);
    Nelson::Dimensions dims = ptr->dimensions();
    auto* qp = static_cast<Nelson::ArrayOf*>(Nelson::ArrayOf::allocateArrayOf(
        Nelson::NLS_STRUCT_ARRAY, dims.elementCount(), names, false));
    Nelson::ArrayOf st = Nelson::ArrayOf(Nelson::NLS_STRUCT_ARRAY, dims, qp, false, names);
    for (const std::string& c : names) {
        Nelson::ArrayOfVector data = ptr->fieldAsList(c);
        st.setFieldAsList(c, data);
    }
    delete ptr;
    pm->ptr = (uint64_t*)new Nelson::ArrayOf(st);
    replaceSlots(pm, newSlots, count);
}
//=============================================================================
Nelson::ArrayOf
mxStructToArrayOf(const mxArray* pm)
{
    auto* ptr = nelsonValue(pm);
    auto** slots = (mxArray**)pm->realdata;
    Nelson::Dimensions dims;
    for (mwSize i = 0; i < pm->number_of_dims; i++) {
        dims[i] = pm->dims[i];
    }
    if (slots == nullptr && dims.equals(ptr->dimensions())) {
        Nelson::ArrayOf res(*ptr);
        res.ensureSingleOwner();
        return res;
    }
    Nelson::stringVector names = ptr->fieldNames();
    size_t count = dims.elementCount() * names.size();
    size_t knownCount = ptr->elementCount() * names.size();
    const auto* source = (const Nelson::ArrayOf*)ptr->dataPointer();
    auto* elements = static_cast<Nelson::ArrayOf*>(Nelson::ArrayOf::allocateArrayOf(
        Nelson::NLS_STRUCT_ARRAY, dims.elementCount(), names, false));
    Nelson::ArrayOf res = Nelson::ArrayOf(Nelson::NLS_STRUCT_ARRAY, dims, elements, false, names);
    for (size_t k = 0; k < count; ++k) {
        mxArray* slot = (slots != nullptr && k < pm->nIr) ? slots[k] : nullptr;
        if (slot == &unsetField || (slot == nullptr && k >= knownCount)) {
            elements[k] = Nelson::ArrayOf::unsetField();
        } else if (slot != nullptr) {
            elements[k] = Nelson::MxArrayToArrayOf(slot);
        } else {
            elements[k] = source[k];
        }
    }
    if (ptr->dataClass() == Nelson::NLS_CLASS_ARRAY) {
        std::string className = Nelson::ClassName(*ptr);
        res.promoteType(Nelson::NLS_CLASS_ARRAY);
        res.setClassType(className);
    }
    return res;
}
//=============================================================================
void
mxCopyStructFields(const mxArray* from, mxArray* to)
{
    auto** slots = (mxArray**)from->realdata;
    if (slots == nullptr) {
        return;
    }
    to->nIr = from->nIr;
    to->realdata = mxCalloc(from->nIr > 0 ? from->nIr : 1, sizeof(mxArray*));
    auto** copy = (mxArray**)to->realdata;
    if (copy == nullptr) {
        to->nIr = 0;
        return;
    }
    for (mwSize k = 0; k < from->nIr; ++k) {
        copy[k] = (slots[k] == nullptr || slots[k] == &unsetField) ? slots[k]
                                                                   : mxDuplicateArray(slots[k]);
    }
}
//=============================================================================
void
mxForEachStructField(mxArray* pm, void (*visitor)(mxArray*))
{
    auto** slots = hasFields(pm) ? (mxArray**)pm->realdata : nullptr;
    for (mwSize k = 0; slots != nullptr && k < pm->nIr; ++k) {
        // A field that the MEX function already destroyed is no longer registered.
        if (slots[k] != nullptr && slots[k] != &unsetField && mxIsRegisteredPointer(slots[k])) {
            visitor(slots[k]);
        }
    }
}
//=============================================================================
Nelson::ArrayOf*
nelsonValue(const mxArray* pm)
{
    return (Nelson::ArrayOf*)pm->ptr;
}
//=============================================================================
bool
hasFields(const mxArray* pm)
{
    if (pm == nullptr || pm->ptr == nullptr) {
        return false;
    }
    return pm->classID == mxSTRUCT_CLASS
        || (pm->classID == mxOBJECT_CLASS
            && nelsonValue(pm)->dataClass() == Nelson::NLS_CLASS_ARRAY);
}
//=============================================================================
mxArray**
fieldSlots(mxArray* pm)
{
    size_t fieldCount = nelsonValue(pm)->fieldNames().size();
    size_t count = mxGetNumberOfElements(pm) * fieldCount;
    if (pm->realdata != nullptr && pm->nIr >= count) {
        return (mxArray**)pm->realdata;
    }
    auto** slots = (mxArray**)mxCalloc(count > 0 ? count : 1, sizeof(mxArray*));
    if (slots == nullptr) {
        return nullptr;
    }
    size_t knownCount = pm->realdata != nullptr ? pm->nIr : 0;
    size_t sourceCount = nelsonValue(pm)->elementCount() * fieldCount;
    const auto* source = (const Nelson::ArrayOf*)nelsonValue(pm)->dataPointer();
    for (size_t k = 0; k < count; ++k) {
        if (k < knownCount) {
            slots[k] = ((mxArray**)pm->realdata)[k];
        } else if (k >= sourceCount || source[k].isUnsetField()) {
            slots[k] = &unsetField;
        }
    }
    replaceSlots(pm, slots, count);
    return slots;
}
//=============================================================================
void
replaceSlots(mxArray* pm, mxArray** slots, size_t count)
{
    if (mxIsProtectedFromFreeAll(pm)) {
        mxUnprotectPointerFromFreeAll(pm->realdata);
        mxProtectPointerFromFreeAll(slots);
    }
    mxFree(pm->realdata);
    pm->realdata = slots;
    pm->nIr = count;
}
//=============================================================================
