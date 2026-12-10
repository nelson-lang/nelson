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
namespace Nelson::GpuEngineGateway {
//=============================================================================
using GpuBuiltinFunction = ArrayOfVector (*)(Evaluator*, int, const ArrayOfVector&);
//=============================================================================
// true when an argument is a sparse matrix (on the device or on the host)
bool
gpuArgumentsHoldSparse(const ArrayOfVector& argIn);
//=============================================================================
// a gateway entry called with a sparse argument: the sparse form of the operation when there is
// one, the host for the other @gpuArray methods (signalled once per function), an error for the
// internal builtins
ArrayOfVector
gpuSparseCall(void* entry, GpuBuiltinFunction original, Evaluator* eval, int nLhs,
    const ArrayOfVector& argIn);
//=============================================================================
// name of the gateway entry whose function is `entry` (Gateway.cpp)
const char*
gpuGatewayEntryName(void* entry);
//=============================================================================
// every gateway entry goes through this: the dense code never sees a sparse argument
template <GpuBuiltinFunction F>
ArrayOfVector
sparseAware(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    if (!gpuArgumentsHoldSparse(argIn)) {
        return F(eval, nLhs, argIn);
    }
    return gpuSparseCall((void*)&sparseAware<F>, F, eval, nLhs, argIn);
}
//=============================================================================
ArrayOfVector
gpuArrayIssparseBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
ArrayOfVector
gpuArraySparseBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
ArrayOfVector
gpuArrayNonzerosBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
ArrayOfVector
gpuArrayNnzBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
ArrayOfVector
gpuArrayFullBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
ArrayOfVector
gpuArraySparseBlockBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson::GpuEngineGateway
//=============================================================================
#define GPU_SPARSE_AWARE(NAME)                                                                     \
    ((ptrBuiltin)(&Nelson::GpuEngineGateway::sparseAware<&Nelson::GpuEngineGateway::NAME>))
//=============================================================================
