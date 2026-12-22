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
#include "blas.h"
//=============================================================================
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    ptrdiff_t n = (ptrdiff_t)mxGetNumberOfElements(prhs[0]);
    ptrdiff_t one = 1;
    ptrdiff_t minusOne = -1;
    double* x = mxGetPr(prhs[0]);
    plhs[0] = mxCreateDoubleScalar(ddot(&n, x, &one, x, &one));
    if (nlhs > 1) {
        plhs[1] = mxCreateDoubleScalar(ddot(&n, x, &one, x, &minusOne));
    }
    if (nlhs > 2) {
        plhs[2] = mxCreateDoubleScalar((double)idamax(&n, x, &one));
    }
}
//=============================================================================
