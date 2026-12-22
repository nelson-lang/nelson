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
#include "nlsMex_exports.h"
#include "MxTypes.h"
//=============================================================================
// Old functions, kept so that existing MEX sources compile. An mxArray is never shared here:
// the functions that would share data return a copy.
//=============================================================================
#ifdef __cplusplus
extern "C"
{
#endif
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    mxCreateSharedDataCopy(const mxArray* pm);
    //=============================================================================
    NLSMEX_IMPEXP
    int
    mxUnshareArray(mxArray* pm, int level);
    //=============================================================================
    NLSMEX_IMPEXP
    int
    mxUnreference(mxArray* pm);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    mxGetPropertyShared(const mxArray* pa, size_t index, const char* propname);
    //=============================================================================
    NLSMEX_IMPEXP
    void
    mxSetPropertyShared(mxArray* pa, size_t index, const char* propname, const mxArray* value);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    mxCreateUninitDoubleMatrix(int cmplx_flag, size_t m, size_t n);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    mxFastZeros(int cmplx_flag, int m, int n);
    //=============================================================================
    NLSMEX_IMPEXP
    int
    mxGetUserBits(const mxArray* pm);
    //=============================================================================
    NLSMEX_IMPEXP
    void
    mxSetUserBits(mxArray* pm, int value);
//=============================================================================
#ifdef __cplusplus
}
#endif
//=============================================================================
