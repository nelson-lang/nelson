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
#include "Evaluator.hpp"
//=============================================================================
namespace Nelson::Hdf5Gateway {
// value = nelson.io.internal.h5fileRead(filename, name [, subscripts])
ArrayOfVector
nh5fileReadBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
// nelson.io.internal.h5fileWrite(filename, name, value [, subscripts])
ArrayOfVector
nh5fileWriteBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
// sz = nelson.io.internal.h5fileSize(filename, name)
ArrayOfVector
nh5fileSizeBuiltin(int nLhs, const ArrayOfVector& argIn);
} // namespace Nelson::Hdf5Gateway
//=============================================================================
