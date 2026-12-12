//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <chrono>
#include <vector>
#include "gpuLinearAlgebraBuiltin.hpp"
#include "gpuFallbackBuiltin.hpp"
#include "GpuArrayObject.hpp"
#include "GpuContext.hpp"
#include "GpuDiskCache.hpp"
#include "GpuTransfer.hpp"
#include "Evaluator.hpp"
#include "Context.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "FunctionDef.hpp"
#include "GpuElementwiseKernels.hpp"
#include "GpuKernels.hpp"
#include "GpuLinearAlgebra.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace {
//=============================================================================
ArrayOfVector
host(Evaluator* eval, const wchar_t* name, int nLhs, const ArrayOfVector& argIn)
{
    return GpuEngineGateway::gpuArrayHostFallback(eval, name, nLhs, argIn);
}
//=============================================================================
ArrayOfVector
one(const ArrayOf& value)
{
    ArrayOfVector r;
    r << value;
    return r;
}
//=============================================================================
// real single matrix on the device, or null
GpuArrayObject*
matrix(const ArrayOf& value, ArrayOf& owner)
{
    GpuArrayObject* g = GpuEngineGateway::gpuArrayDeviceOperand(value, owner, false);
    return GpuIsRealSingle(g) && g->dimensions().length() <= 2 ? g : nullptr;
}
//=============================================================================
// Dense factorizations (A \ b, lu, inv) of a square matrix from this size up run where they are
// faster: on the device, or on the host when its factorization library beats the device. The
// choice is measured once per device (a 1024 x 1024 solve both ways) and kept on disk.
const uint32_t HOST_FACTOR_MIN_SIZE = 256;
int g_hostFactors = -1;
uint32_t g_hostFactorsGeneration = 0;
//=============================================================================
ArrayOfVector
callHost(Evaluator* eval, const wchar_t* name, int nLhs, const ArrayOfVector& args)
{
    FunctionDefPtr function = nullptr;
    if (!eval->getContext()->lookupFunction(name, function) || function == nullptr) {
        Error(std::wstring(L"Nelson:gpuArray:noHostFunction"),
            std::wstring(L"No function '%s' to run on the host."), name);
    }
    return function->evaluateFunction(eval, args, nLhs);
}
//=============================================================================
ArrayOf
hostCopy(GpuArrayObject* g, NelsonType type)
{
    ArrayOf h = GatherGpuArray(g);
    h.promoteType(type);
    return h;
}
//=============================================================================
ArrayOf
deviceSingle(ArrayOf h)
{
    if (h.dataClass() == NLS_DOUBLE) {
        h.promoteType(NLS_SINGLE);
    }
    return CreateGpuArray(h);
}
//=============================================================================
// a \ b on the host in double precision, the result back on the device in single precision
ArrayOf
hostSolve(Evaluator* eval, GpuArrayObject* a, GpuArrayObject* b)
{
    ArrayOfVector args;
    args << hostCopy(a, NLS_DOUBLE) << hostCopy(b, NLS_DOUBLE);
    return deviceSingle(callHost(eval, L"mldivide", 1, args)[0]);
}
//=============================================================================
ArrayOf
deviceMatrix(uint32_t n, uint32_t columns, uint32_t seed, bool dominant)
{
    single* values = (single*)ArrayOf::allocateArrayOf(NLS_SINGLE, (indexType)n * columns);
    uint32_t state = seed;
    for (uint64_t k = 0; k < (uint64_t)n * columns; ++k) {
        state = state * 1664525u + 1013904223u;
        values[k] = (single)(state >> 8) / (single)(1u << 24);
    }
    if (dominant) {
        for (uint32_t k = 0; k < n; ++k) {
            values[k + (uint64_t)k * n] += (single)n;
        }
    }
    return CreateGpuArray(ArrayOf(NLS_SINGLE, Dimensions(n, columns), values));
}
//=============================================================================
bool
preferHostFactors(Evaluator* eval)
{
    GpuContext* context = GpuContext::getInstance();
    if (g_hostFactors >= 0 && g_hostFactorsGeneration == context->deviceGeneration()) {
        return g_hostFactors == 1;
    }
    std::string saved;
    if (GpuDiskCacheReadText("dense-factor-site", saved)
        && (saved == "host" || saved == "device")) {
        g_hostFactors = saved == "host" ? 1 : 0;
        g_hostFactorsGeneration = context->deviceGeneration();
        return g_hostFactors == 1;
    }
    const uint32_t size = 1024;
    ArrayOf a = deviceMatrix(size, size, 1u, true);
    ArrayOf b = deviceMatrix(size, 1, 2u, false);
    GpuArrayObject* ga = AsGpuArrayObject(a);
    GpuArrayObject* gb = AsGpuArrayObject(b);
    double deviceTime = 0;
    double hostTime = 0;
    for (int run = 0; run < 2; ++run) {
        // the first run compiles the kernels and loads the host library
        auto begin = std::chrono::steady_clock::now();
        ArrayOf x;
        if (GpuSolveSquare(ga, gb, x)) {
            GatherGpuArray(AsGpuArrayObject(x));
        }
        deviceTime
            = std::chrono::duration<double>(std::chrono::steady_clock::now() - begin).count();
        begin = std::chrono::steady_clock::now();
        ArrayOf y = hostSolve(eval, ga, gb);
        GatherGpuArray(AsGpuArrayObject(y));
        hostTime = std::chrono::duration<double>(std::chrono::steady_clock::now() - begin).count();
    }
    g_hostFactors = hostTime < deviceTime ? 1 : 0;
    g_hostFactorsGeneration = context->deviceGeneration();
    GpuDiskCacheWriteText("dense-factor-site", g_hostFactors == 1 ? "host" : "device");
    return g_hostFactors == 1;
}
//=============================================================================
bool
factorOnHost(Evaluator* eval, GpuArrayObject* a)
{
    return a->dimensions().rows() == a->dimensions().columns()
        && a->dimensions().rows() >= HOST_FACTOR_MIN_SIZE && preferHostFactors(eval);
}
//=============================================================================
// square solve where it is faster
bool
solveSquare(Evaluator* eval, GpuArrayObject* a, GpuArrayObject* b, ArrayOf& result)
{
    if (factorOnHost(eval, a) && b->dimensions().rows() == a->dimensions().rows()) {
        result = hostSolve(eval, a, b);
        return true;
    }
    return GpuSolveSquare(a, b, result);
}
//=============================================================================
// a \ b: scalar a divides element-wise, square a is solved where it is faster
bool
leftDivide(Evaluator* eval, const ArrayOf& left, const ArrayOf& right, ArrayOf& result)
{
    ArrayOf ownerA, ownerB;
    GpuArrayObject* a = matrix(left, ownerA);
    GpuArrayObject* b = matrix(right, ownerB);
    if (a == nullptr || b == nullptr) {
        return false;
    }
    if (a->elementCount() == 1) {
        result = GpuLdivide(a, b);
        return true;
    }
    return solveSquare(eval, a, b, result);
}
//=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayDetBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOf owner, result;
    GpuArrayObject* a = argIn.size() == 1 ? matrix(argIn[0], owner) : nullptr;
    if (a && nLhs <= 1 && GpuDet(a, result)) {
        return one(result);
    }
    return host(eval, L"det", nLhs, argIn);
}
//=============================================================================
// lu(A), lu(A, 'vector'), lu(A, 'matrix')
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayLuBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    bool vectorForm = false;
    bool known = argIn.size() == 1;
    if (argIn.size() == 2
        && (argIn[1].isRowVectorCharacterArray() || argIn[1].isScalarStringArray())) {
        std::string option = argIn[1].asUtf8String();
        known = option == "vector" || option == "matrix";
        vectorForm = option == "vector";
    }
    ArrayOf owner;
    GpuArrayObject* a = known ? matrix(argIn[0], owner) : nullptr;
    ArrayOfVector outputs;
    if (a && nLhs <= 3 && factorOnHost(eval, a)) {
        ArrayOfVector args;
        args << hostCopy(a, NLS_SINGLE);
        if (argIn.size() == 2) {
            args << argIn[1];
        }
        for (const ArrayOf& output : callHost(eval, L"lu", nLhs, args)) {
            outputs << deviceSingle(output);
        }
        return outputs;
    }
    if (a && nLhs <= 3 && GpuLu(a, nLhs, vectorForm, outputs)) {
        return outputs;
    }
    return host(eval, L"lu", nLhs, argIn);
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayInvBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOf owner, result;
    GpuArrayObject* a = argIn.size() == 1 ? matrix(argIn[0], owner) : nullptr;
    if (a && nLhs <= 1) {
        if (a->elementCount() == 1) {
            ArrayOf oneValue = GpuFilled(Dimensions(1, 1), 1.0f, "single");
            return one(GpuRdivide(AsGpuArrayObject(oneValue), a));
        }
        if (factorOnHost(eval, a)) {
            ArrayOfVector args;
            args << hostCopy(a, NLS_DOUBLE);
            return one(deviceSingle(callHost(eval, L"inv", 1, args)[0]));
        }
        if (GpuInv(a, result)) {
            return one(result);
        }
    }
    return host(eval, L"inv", nLhs, argIn);
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayMldivideBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOf result;
    if (argIn.size() == 2 && nLhs <= 1 && leftDivide(eval, argIn[0], argIn[1], result)) {
        return one(result);
    }
    return host(eval, L"mldivide", nLhs, argIn);
}
//=============================================================================
// b / a = (a.' \ b.').'
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayMrdivideBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    if (argIn.size() == 2 && nLhs <= 1) {
        ArrayOf ownerB, ownerA, result;
        GpuArrayObject* b = matrix(argIn[0], ownerB);
        GpuArrayObject* a = matrix(argIn[1], ownerA);
        if (a && b) {
            if (a->elementCount() == 1) {
                return one(GpuRdivide(b, a));
            }
            ArrayOf at = GpuTranspose(a);
            ArrayOf bt = GpuTranspose(b);
            if (solveSquare(eval, AsGpuArrayObject(at), AsGpuArrayObject(bt), result)) {
                return one(GpuTranspose(AsGpuArrayObject(result)));
            }
        }
    }
    return host(eval, L"mrdivide", nLhs, argIn);
}
//=============================================================================
// linsolve(A, b) without options solves like A \ b for a square A
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayLinsolveBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOf ownerA, ownerB, result;
    if (argIn.size() == 2 && nLhs <= 1) {
        GpuArrayObject* a = matrix(argIn[0], ownerA);
        GpuArrayObject* b = matrix(argIn[1], ownerB);
        if (a && b && solveSquare(eval, a, b, result)) {
            return one(result);
        }
    }
    return host(eval, L"linsolve", nLhs, argIn);
}
//=============================================================================
// chol(A), chol(A, 'upper'), chol(A, 'lower')
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayCholBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    bool lower = false;
    bool known = argIn.size() == 1;
    if (argIn.size() == 2
        && (argIn[1].isRowVectorCharacterArray() || argIn[1].isScalarStringArray())) {
        std::string option = argIn[1].asUtf8String();
        known = option == "upper" || option == "lower";
        lower = option == "lower";
    }
    ArrayOf owner, result;
    GpuArrayObject* a = known && !argIn.empty() ? matrix(argIn[0], owner) : nullptr;
    if (a && nLhs <= 1 && GpuChol(a, lower, result)) {
        return one(result);
    }
    return host(eval, L"chol", nLhs, argIn);
}
//=============================================================================
// qr(A), qr(A, 0), qr(A, 'econ') with one or two outputs
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayQrBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    bool economy = false;
    bool known = argIn.size() == 1;
    if (argIn.size() == 2) {
        const ArrayOf& option = argIn[1];
        if (option.isRowVectorCharacterArray() || option.isScalarStringArray()) {
            known = option.asUtf8String() == "econ";
            economy = known;
        } else if (!AsGpuArrayObject(option) && option.isNumeric() && option.isScalar()
            && !option.isComplex() && option.asDoubleScalar() == 0.0) {
            known = true;
            economy = true;
        }
    }
    ArrayOf owner;
    GpuArrayObject* a = known && !argIn.empty() ? matrix(argIn[0], owner) : nullptr;
    ArrayOfVector outputs;
    if (a && GpuQr(a, nLhs, economy, outputs)) {
        return outputs;
    }
    return host(eval, L"qr", nLhs, argIn);
}
//=============================================================================
// [W, V, ok] = nelson.gpu.internal.jacobiSvd(A): the sweeps of the device svd
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayJacobiSvdBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOf owner, w, v;
    GpuArrayObject* a = argIn.size() == 1 ? matrix(argIn[0], owner) : nullptr;
    bool ok = a != nullptr && GpuJacobiSvd(a, w, v);
    ArrayOfVector retval;
    retval << w << v << ArrayOf::logicalScalar(ok);
    return retval;
}
//=============================================================================
