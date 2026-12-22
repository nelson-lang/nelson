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
#include "lapack.h"
//=============================================================================
static ptrdiff_t
isNegative(const double* wr, const double* wi)
{
    return *wr < 0;
}
//=============================================================================
// [T, Z, sdim, w, m, info, Z2, ifail] = mexLapackEigen(A, S): ordered Schur form of A, and the two
// smallest eigenvalues of the symmetric matrix S.
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    ptrdiff_t n = (ptrdiff_t)mxGetN(prhs[0]);
    ptrdiff_t lwork = 64 * n;
    ptrdiff_t liwork = 10 * n;
    ptrdiff_t sdim = -1;
    ptrdiff_t m = -1;
    ptrdiff_t info[3] = { -1, -1, -1 };
    ptrdiff_t first = 1;
    ptrdiff_t last = 2;
    ptrdiff_t support[4] = { 0, 0, 0, 0 };
    ptrdiff_t* ifail = (ptrdiff_t*)mxCalloc(n, sizeof(ptrdiff_t));
    ptrdiff_t* iwork = (ptrdiff_t*)mxCalloc(liwork, sizeof(ptrdiff_t));
    double* work = (double*)mxCalloc(lwork, sizeof(double));
    double* w = (double*)mxCalloc(2 * n, sizeof(double));
    double tolerance = 0;
    mxArray* s = mxDuplicateArray(prhs[1]);
    plhs[0] = mxDuplicateArray(prhs[0]);
    plhs[1] = mxCreateDoubleMatrix(n, n, mxREAL);
    dgees("V", "S", (ptrdiff_t (*)())isNegative, &n, mxGetPr(plhs[0]), &n, &sdim, w, w + n,
        mxGetPr(plhs[1]), &n, work, &lwork, iwork, &info[0]);
    plhs[2] = mxCreateDoubleScalar((double)sdim);
    plhs[3] = mxCreateDoubleMatrix(n, 2, mxREAL);
    plhs[6] = mxCreateDoubleMatrix(n, n, mxREAL);
    dsyevx("V", "I", "U", &n, mxGetPr(s), &n, NULL, NULL, &first, &last, &tolerance, &m,
        mxGetPr(plhs[3]), mxGetPr(plhs[6]), &n, work, &lwork, iwork, ifail, &info[1]);
    plhs[4] = mxCreateDoubleScalar((double)m);
    mxDestroyArray(s);
    s = mxDuplicateArray(prhs[1]);
    dsyevr("V", "I", "U", &n, mxGetPr(s), &n, NULL, NULL, &first, &last, &tolerance, &m,
        mxGetPr(plhs[3]) + n, mxGetPr(plhs[6]), &n, support, work, &lwork, iwork, &liwork,
        &info[2]);
    plhs[5] = mxCreateDoubleScalar((double)(info[0] || info[1] || info[2]));
}
//=============================================================================
