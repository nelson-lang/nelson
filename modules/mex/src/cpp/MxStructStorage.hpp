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
#include "ArrayOf.hpp"
#include "matrix.h"
//=============================================================================
Nelson::ArrayOf
mxStructToArrayOf(const mxArray* pm);
//=============================================================================
void
mxCopyStructFields(const mxArray* from, mxArray* to);
//=============================================================================
void
mxForEachStructField(mxArray* pm, void (*visitor)(mxArray*));
//=============================================================================
void
mxProtectPointerFromFreeAll(void* ptr);
void
mxUnprotectPointerFromFreeAll(void* ptr);
void
mxProtectArrayFromFreeAll(mxArray* pm);
void
mxUnprotectArrayFromFreeAll(mxArray* pm);
bool
mxIsProtectedFromFreeAll(const mxArray* pm);
//=============================================================================
