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
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    double* out = NULL;
    plhs[0] = mxCreateDoubleMatrix(1, 5, mxREAL);
    out = mxGetPr(plhs[0]);
    out[0] = (double)mxGetM(prhs[0]);
    out[1] = (double)mxGetN(prhs[0]);
    out[2] = (double)mxGetElementSize(prhs[0]);
    out[3] = (double)mxIsClass(prhs[0], "function_handle");
    out[4] = (double)mexEvalString("error('expected error');");
    if (nlhs > 1) {
        plhs[1] = mxCreateString(mxGetClassName(prhs[0]));
    }
    if (nlhs > 2) {
        plhs[2] = mxDuplicateArray(prhs[0]);
    }
}
//=============================================================================
