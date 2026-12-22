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
#include <string>
#include <vector>
#include "nlsMatio_exports.h"
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson {
class Evaluator;
}
//=============================================================================
// Access to an open .mat file, loaded at run time by the MEX library. No function throws.
//=============================================================================
extern "C"
{
    // mode: r, u, w, w4, w6, w7, wL, wz or w7.3. Returns nullptr when the file cannot be opened.
    NLSMATIO_IMPEXP void*
    NelsonMatFileOpen(const char* filename, const char* mode, Nelson::Evaluator* evaluator);
    //=============================================================================
    NLSMATIO_IMPEXP int
    NelsonMatFileClose(void* file);
    //=============================================================================
    NLSMATIO_IMPEXP void
    NelsonMatFileNames(void* file, std::vector<std::string>* names);
    //=============================================================================
    NLSMATIO_IMPEXP bool
    NelsonMatFileRead(void* file, const char* name, Nelson::ArrayOf* value, bool* isGlobal);
    //=============================================================================
    NLSMATIO_IMPEXP bool
    NelsonMatFileWrite(void* file, const char* name, const Nelson::ArrayOf* value, bool isGlobal);
    //=============================================================================
    NLSMATIO_IMPEXP bool
    NelsonMatFileDelete(void* file, const char* name);
}
//=============================================================================
