//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "matrix.h"
//=============================================================================
mxArray*
mxCreateSharedDataCopy(const mxArray* pm)
{
    return mxDuplicateArray(pm);
}
//=============================================================================
int
mxUnshareArray(mxArray* /*pm*/, int /*level*/)
{
    return 1;
}
//=============================================================================
int
mxUnreference(mxArray* pm)
{
    mxDestroyArray(pm);
    return 0;
}
//=============================================================================
mxArray*
mxGetPropertyShared(const mxArray* pa, size_t index, const char* propname)
{
    return mxGetProperty(pa, (mwIndex)index, propname);
}
//=============================================================================
void
mxSetPropertyShared(mxArray* pa, size_t index, const char* propname, const mxArray* value)
{
    mxSetProperty(pa, (mwIndex)index, propname, value);
}
//=============================================================================
mxArray*
mxCreateUninitDoubleMatrix(int cmplx_flag, size_t m, size_t n)
{
    return mxCreateDoubleMatrix((mwSize)m, (mwSize)n, cmplx_flag != 0 ? mxCOMPLEX : mxREAL);
}
//=============================================================================
mxArray*
mxFastZeros(int cmplx_flag, int m, int n)
{
    return mxCreateDoubleMatrix((mwSize)m, (mwSize)n, cmplx_flag != 0 ? mxCOMPLEX : mxREAL);
}
//=============================================================================
int
mxGetUserBits(const mxArray* pm)
{
    return pm != nullptr ? pm->userbits : 0;
}
//=============================================================================
void
mxSetUserBits(mxArray* pm, int value)
{
    if (pm != nullptr) {
        pm->userbits = value;
    }
}
//=============================================================================
