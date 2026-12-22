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
// res(k): 1 when the first field of element k is NULL, 0 when it has a value
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    mwSize k = 0;
    plhs[0] = mxCreateDoubleMatrix(1, mxGetNumberOfElements(prhs[0]), mxREAL);
    for (k = 0; k < mxGetNumberOfElements(prhs[0]); ++k) {
        mxGetPr(plhs[0])[k] = mxGetFieldByNumber(prhs[0], k, 0) == NULL;
    }
    if (nlhs > 1) {
        const char* names[1] = { "a" };
        plhs[1] = mxCreateStructMatrix(1, 1, 1, names);
    }
    if (nlhs > 2) {
        plhs[2] = mxCreateDoubleScalar(mxIsStruct(prhs[0]));
    }
}
//=============================================================================
