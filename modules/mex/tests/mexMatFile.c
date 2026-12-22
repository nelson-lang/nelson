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
#include "mat.h"
//=============================================================================
void
mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[])
{
    char filename[4096];
    char mode[8];
    const char* name = NULL;
    char** names = NULL;
    double* checks = NULL;
    mxArray* value = NULL;
    MATFile* file = NULL;
    int count = 0;
    mxGetString(prhs[0], filename, sizeof(filename));
    mxGetString(prhs[1], mode, sizeof(mode));
    plhs[0] = mxCreateDoubleMatrix(1, 13, mxREAL);
    checks = mxGetPr(plhs[0]);
    checks[0] = matOpen("no_such_file.mat", "r") == NULL;
    file = matOpen(filename, mode);
    if (file == NULL) {
        mexErrMsgTxt("Cannot create the file.");
    }
    checks[1] = matPutVariable(file, "a", prhs[2]);
    checks[2] = matPutVariable(file, "b", prhs[3]);
    checks[3] = matPutVariableAsGlobal(file, "g", prhs[2]);
    checks[4] = matClose(file);
    file = matOpen(filename, "u");
    if (file == NULL) {
        mexErrMsgTxt("Cannot update the file.");
    }
    checks[5] = matDeleteVariable(file, "a");
    checks[6] = matPutVariable(file, "b", prhs[2]);
    matClose(file);
    file = matOpen(filename, "r");
    names = matGetDir(file, &count);
    checks[7] = count;
    checks[8] = matGetVariable(file, "a") == NULL && matGetErrno(file) != matNO_ERROR;
    mxFree(names);
    while ((value = matGetNextVariable(file, &name)) != NULL) {
        checks[9] += 1;
        if (strcmp(name, "g") == 0) {
            checks[10] = mxIsFromGlobalWS(value);
        }
        mxDestroyArray(value);
    }
    plhs[1] = matGetVariable(file, "b");
    checks[12] = matGetFp(file) != NULL && fgetc(matGetFp(file)) != EOF;
    checks[11] = matClose(file);
}
//=============================================================================
