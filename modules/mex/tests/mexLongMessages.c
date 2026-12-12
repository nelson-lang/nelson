//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <mex.h>
#include <string.h>
//=============================================================================
#define LONG_TEXT_LENGTH 3000
//=============================================================================
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    char text[LONG_TEXT_LENGTH + 1];
    int mode = 0;
    memset(text, 'a', LONG_TEXT_LENGTH);
    text[LONG_TEXT_LENGTH] = '\0';
    if (nrhs > 0) {
        mode = (int)mxGetScalar(prhs[0]);
    }
    if (mode == 0) {
        mexPrintf("%s|%d\n", text, LONG_TEXT_LENGTH);
    } else if (mode == 1) {
        mexWarnMsgIdAndTxt("mexLongMessages:warning", "%s|%d", text, LONG_TEXT_LENGTH);
    } else {
        mexErrMsgIdAndTxt("mexLongMessages:error", "%s|%d", text, LONG_TEXT_LENGTH);
    }
}
//=============================================================================
