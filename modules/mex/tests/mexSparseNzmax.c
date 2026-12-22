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
//=============================================================================
// Returns a 4x3 complex sparse matrix with two elements and room for five.
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    mwIndex* jc = NULL;
    plhs[0] = mxCreateSparse(4, 3, 5, mxCOMPLEX);
    jc = mxGetJc(plhs[0]);
    jc[1] = 1;
    jc[2] = 1;
    jc[3] = 2;
    mxGetIr(plhs[0])[0] = 2;
    mxGetIr(plhs[0])[1] = 3;
    mxGetPr(plhs[0])[0] = 5;
    mxGetPr(plhs[0])[1] = 6;
    mxGetPi(plhs[0])[0] = 1;
    mxGetPi(plhs[0])[1] = 2;
}
//=============================================================================
