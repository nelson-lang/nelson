//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <string.h>
#include "mex.h"
#include "lapack.h"
//=============================================================================
// [x, ipiv, sigma, info, rc] = mexLapack(A, b)
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    ptrdiff_t n = (ptrdiff_t)mxGetN(prhs[0]);
    ptrdiff_t one = 1;
    ptrdiff_t query = -1;
    ptrdiff_t info = -1;
    ptrdiff_t lwork = 0;
    ptrdiff_t k = 0;
    double work_size = 0;
    double anorm = 0;
    double* work = NULL;
    mxArray* a = mxDuplicateArray(prhs[0]);
    mxArray* a2 = mxDuplicateArray(prhs[0]);
    ptrdiff_t* ipiv = (ptrdiff_t*)mxMalloc(n * sizeof(ptrdiff_t));
    ptrdiff_t* iwork = (ptrdiff_t*)mxMalloc(8 * n * sizeof(ptrdiff_t));
    plhs[0] = mxDuplicateArray(prhs[1]);
    plhs[1] = mxCreateDoubleMatrix(1, n, mxREAL);
    plhs[2] = mxCreateDoubleMatrix(n, 1, mxREAL);
    plhs[4] = mxCreateDoubleScalar(0);
    work = (double*)mxMalloc(4 * n * sizeof(double));
    anorm = dlange("1", &n, &n, mxGetPr(a), &n, work);
    dgetrf(&n, &n, mxGetPr(a), &n, ipiv, &info);
    dgetrs("N", &n, &one, mxGetPr(a), &n, ipiv, mxGetPr(plhs[0]), &n, &info);
    dgecon("1", &n, mxGetPr(a), &n, &anorm, mxGetPr(plhs[4]), work, iwork, &info);
    for (k = 0; k < n; k++) {
        mxGetPr(plhs[1])[k] = (double)ipiv[k];
    }
    dgesdd("N", &n, &n, mxGetPr(a2), &n, mxGetPr(plhs[2]), NULL, &one, NULL, &one, &work_size,
        &query, iwork, &info);
    lwork = (ptrdiff_t)work_size;
    work = (double*)mxRealloc(work, lwork * sizeof(double));
    dgesdd("N", &n, &n, mxGetPr(a2), &n, mxGetPr(plhs[2]), NULL, &one, NULL, &one, work, &lwork,
        iwork, &info);
    plhs[3] = mxCreateDoubleScalar((double)info);
}
//=============================================================================
