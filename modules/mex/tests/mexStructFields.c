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
    const char* names[2] = { "x", "y" };
    mxArray* st = mxCreateStructMatrix(1, 2, 2, names);
    mxArray* value = mxCreateDoubleScalar(3);
    mxArray* copy = NULL;
    double* checks = NULL;
    plhs[1] = mxCreateDoubleMatrix(1, 10, mxREAL);
    checks = mxGetPr(plhs[1]);
    checks[0] = mxGetField(st, 0, "x") == NULL;
    mxSetField(st, 0, "x", value);
    *mxGetPr(value) = 4;
    checks[1] = mxGetField(st, 0, "x") == value;
    checks[2] = mxAddField(st, "z");
    checks[3] = mxGetField(st, 0, "z") == NULL;
    checks[4] = mxGetScalar(mxGetField(st, 0, "x"));
    mxRemoveField(st, 1);
    mxSetFieldByNumber(st, 1, 1, mxCreateDoubleScalar(8));
    copy = mxDuplicateArray(st);
    *mxGetPr(mxGetField(st, 0, "x")) = 6;
    checks[5] = mxGetScalar(mxGetField(copy, 0, "x"));
    checks[6] = mxGetField(copy, 1, "x") == NULL;
    checks[7] = mxGetField(prhs[0], 0, "a") == mxGetField(prhs[0], 0, "a");
    *mxGetPr(mxGetField(copy, 0, "x")) = 5;
    mxSetN(copy, 3);
    checks[8] = mxGetField(copy, 2, "x") == NULL;
    mxSetField(copy, 2, "x", mxDuplicateArray(prhs[0]));
    checks[9] = (double)mxGetNumberOfElements(copy);
    plhs[0] = st;
    if (nlhs > 2) {
        plhs[2] = copy;
    }
    if (nlhs > 3) {
        plhs[3] = mxDuplicateArray(prhs[0]);
        *mxGetPr(mxGetField(mxGetField(plhs[3], 0, "b"), 0, "c")) = 9;
    }
}
//=============================================================================
