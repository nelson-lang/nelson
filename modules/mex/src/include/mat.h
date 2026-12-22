//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <stdio.h>
#include "matrix.h"
#include "nlsMex_exports.h"
//=============================================================================
#ifdef __cplusplus
extern "C"
{
#endif
    //=============================================================================
    typedef struct MatFile_tag MATFile;
    //=============================================================================
    typedef enum
    {
        matNO_ERROR = 0,
        matUNKNOWN_ERROR,
        matGENERIC_READ_ERROR,
        matGENERIC_WRITE_ERROR,
        matINDEX_ERROR,
        matFILE_FORMAT_ERROR,
        matBAD_ARGUMENT,
        matVARIABLE_NOT_FOUND
    } matError;
    //=============================================================================
    /** Open a .mat file: mode is r, u, w, w4, w6, wL, w7, wz or w7.3. */
    NLSMEX_IMPEXP
    MATFile*
    matOpen(const char* filename, const char* mode);
    //=============================================================================
    /** Close a .mat file. */
    NLSMEX_IMPEXP
    int
    matClose(MATFile* pMF);
    //=============================================================================
    /** List of the variables, to release with mxFree. */
    NLSMEX_IMPEXP
    char**
    matGetDir(MATFile* pMF, int* num);
    //=============================================================================
    /** File pointer, only to read, valid until matClose; NULL for a v7.3 file. */
    NLSMEX_IMPEXP
    FILE*
    matGetFp(MATFile* pMF);
    //=============================================================================
    /** Code of the last error. */
    NLSMEX_IMPEXP
    matError
    matGetErrno(MATFile* pMF);
    //=============================================================================
    /** Write a variable. */
    NLSMEX_IMPEXP
    int
    matPutVariable(MATFile* pMF, const char* name, const mxArray* pm);
    //=============================================================================
    /** Write a variable marked as global. */
    NLSMEX_IMPEXP
    int
    matPutVariableAsGlobal(MATFile* pMF, const char* name, const mxArray* pm);
    //=============================================================================
    /** Delete a variable. */
    NLSMEX_IMPEXP
    int
    matDeleteVariable(MATFile* pMF, const char* name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetVariableSeparatedComplex(MATFile* pMF, const char* name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetVariableInterleavedComplex(MATFile* pMF, const char* name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetVariableInfoSeparatedComplex(MATFile* pMF, const char* name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetVariableInfoInterleavedComplex(MATFile* pMF, const char* name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetNextVariableSeparatedComplex(MATFile* pMF, const char** name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetNextVariableInterleavedComplex(MATFile* pMF, const char** name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetNextVariableInfoSeparatedComplex(MATFile* pMF, const char** name);
    //=============================================================================
    NLSMEX_IMPEXP
    mxArray*
    matGetNextVariableInfoInterleavedComplex(MATFile* pMF, const char** name);
//=============================================================================
#ifdef MX_HAS_INTERLEAVED_COMPLEX
#define matGetVariable matGetVariableInterleavedComplex
#define matGetVariableInfo matGetVariableInfoInterleavedComplex
#define matGetNextVariable matGetNextVariableInterleavedComplex
#define matGetNextVariableInfo matGetNextVariableInfoInterleavedComplex
#else
#define matGetVariable matGetVariableSeparatedComplex
#define matGetVariableInfo matGetVariableInfoSeparatedComplex
#define matGetNextVariable matGetNextVariableSeparatedComplex
#define matGetNextVariableInfo matGetNextVariableInfoSeparatedComplex
#endif
//=============================================================================
#ifdef __cplusplus
}
#endif
//=============================================================================
