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
    int mode = (int)mxGetScalar(prhs[0]);
    const mxArray* pv = NULL;
    mxArray* args[1];
    if (mode == 1) {
        mexSetTrapFlag(1);
    }
    if (mode < 3) {
        args[0] = mxCreateString("expected");
        plhs[0] = mxCreateDoubleScalar(mexCallMATLAB(0, NULL, 1, args, "error"));
    } else if (mode == 3) {
        mexCallMATLAB(0, NULL, 0, NULL, "no_such_function_name");
    } else if (mode == 4) {
        plhs[0] = mxGetProperty(prhs[1], 0, "identifier");
    } else if (mode == 5) {
        pv = mexGetVariablePtr("caller", "mexCallErrorsVariable");
        plhs[0] = mxCreateDoubleScalar(pv == NULL ? -1 : mxGetScalar(pv) + 100 * mexIsGlobal(pv));
    } else {
        plhs[0] = mxCreateDoubleMatrix(1, 4, mxREAL);
        mxGetPr(plhs[0])[0] = mxIsStruct(prhs[1]);
        mxGetPr(plhs[0])[1] = mxIsFunctionHandle(prhs[1]);
        mxGetPr(plhs[0])[2] = mxGetClassID(prhs[1]) == mxFUNCTION_CLASS;
        mxGetPr(plhs[0])[3] = mxIsObject(prhs[1]) || mxIsOpaque(prhs[1]);
    }
}
//=============================================================================
