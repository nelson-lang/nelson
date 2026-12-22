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
// [copy, stored] = mexSparseStoredZeros(A, value): sets all stored elements of a copy of A.
// stored is the number of elements stored in A.
//=============================================================================
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    mwIndex k;
    mwIndex stored;
    double* values;
    if (nrhs != 2 || !mxIsSparse(prhs[0])) {
        mexErrMsgTxt("A sparse matrix and a value are expected.");
    }
    stored = mxGetJc(prhs[0])[mxGetN(prhs[0])];
    plhs[0] = mxDuplicateArray(prhs[0]);
    values = mxGetPr(plhs[0]);
    for (k = 0; k < stored; k++) {
        values[k] = mxGetScalar(prhs[1]);
    }
    if (nlhs > 1) {
        plhs[1] = mxCreateDoubleScalar((double)stored);
    }
}
//=============================================================================
