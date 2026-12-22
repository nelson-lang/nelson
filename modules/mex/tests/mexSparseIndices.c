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
    mwIndex* jc = mxGetJc(prhs[0]);
    mwIndex* ir = mxGetIr(prhs[0]);
    mwSize n = mxGetN(prhs[0]);
    mwSize nnz = jc[n];
    mwSize k = 0;
    double* outJc = NULL;
    double* outIr = NULL;
    plhs[0] = mxCreateDoubleMatrix(1, n + 1, mxREAL);
    outJc = mxGetPr(plhs[0]);
    for (k = 0; k <= n; k++) {
        outJc[k] = (double)jc[k];
    }
    if (nlhs > 1) {
        plhs[1] = mxCreateDoubleMatrix(1, nnz, mxREAL);
        outIr = mxGetPr(plhs[1]);
        for (k = 0; k < nnz; k++) {
            outIr[k] = (double)ir[k];
        }
    }
    if (nlhs > 2) {
        plhs[2] = mxCreateDoubleScalar((double)mxGetNzmax(prhs[0]));
    }
    if (nlhs > 3) {
        plhs[3] = mxDuplicateArray(prhs[0]);
    }
}
//=============================================================================
