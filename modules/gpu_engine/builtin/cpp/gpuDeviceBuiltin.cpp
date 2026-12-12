//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include "gpuDeviceBuiltin.hpp"
#include "GpuContext.hpp"
#include "GpuFusion.hpp"
#include "GpuTransfer.hpp"
#include "GpuKernels.hpp"
#include "GpuDiskCache.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "BuiltInFunctionDefManager.hpp"
#include "PathFunctionIndexerManager.hpp"
#include "OverloadName.hpp"
#include "gpuGenericFunctionsList.hpp"
#include "gpuFallbackList.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static std::string
overloadNameToAscii(const std::wstring& name, const std::wstring& prefix);
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayFunctionsBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 2);
    // registered @gpuArray overloads (builtins and .m methods) plus generic functions known to run
    // on gpuArray
    const std::string prefix = getOverloadFunctionName("gpuArray", "");
    stringVector names;
    stringVector builtinNames = BuiltInFunctionDefManager::getInstance()->getNameList();
    for (const std::string& name : builtinNames) {
        if (name.size() > prefix.size() && name.compare(0, prefix.size(), prefix) == 0) {
            names.push_back(name.substr(prefix.size()));
        }
    }
    // .m method overloads live in functions/@gpuArray; their names are ASCII
    const std::wstring wprefix(prefix.begin(), prefix.end());
    wstringVector macroNames = PathFunctionIndexerManager::getInstance()->getMacrosList(false);
    for (const std::wstring& name : macroNames) {
        std::string plain = overloadNameToAscii(name, wprefix);
        if (!plain.empty()) {
            names.push_back(plain);
        }
    }
#define GPU_GENERIC_NAME(NAME) names.push_back(#NAME);
    GPU_GENERIC_FUNCTIONS(GPU_GENERIC_NAME)
#undef GPU_GENERIC_NAME
    std::sort(names.begin(), names.end());
    names.erase(std::unique(names.begin(), names.end()), names.end());
    ArrayOfVector retval;
    retval << ArrayOf::cellArrayFromArrayOfCharacterColumnVectors(names);
    if (nLhs > 1) {
        // the functions whose gpuArray method gathers the arguments and runs on the host
        stringVector hostNames;
#define GPU_HOST_NAME(NAME) hostNames.push_back(#NAME);
        GPU_FALLBACK_FUNCTIONS(GPU_HOST_NAME)
#undef GPU_HOST_NAME
        std::sort(hostNames.begin(), hostNames.end());
        logical* onHost = (logical*)ArrayOf::allocateArrayOf(NLS_LOGICAL, names.size());
        for (size_t k = 0; k < names.size(); ++k) {
            onHost[k] = std::binary_search(hostNames.begin(), hostNames.end(), names[k]) ? 1 : 0;
        }
        retval << ArrayOf(NLS_LOGICAL, Dimensions(names.size(), 1), onHost);
    }
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuDeviceBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 1);
    nargoutcheck(nLhs, 0, 1);
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    if (argIn.size() == 1) {
        indexType index = argIn[0].asScalarIndex(false);
        if (index != 1) {
            Error(L"Nelson:gpuDevice:invalidDeviceIndex", L"Invalid GPU device index.");
        }
    }
    stringVector fieldnames = { "Index", "Name", "Vendor", "Architecture", "Backend",
        "MaxBufferSize", "MaxThreadsPerBlock", "MaxThreadBlockSize", "MaxGridSize" };
    ArrayOfVector fieldvalues;
    fieldvalues << ArrayOf::doubleScalar(1);
    fieldvalues << ArrayOf::characterArray(context->deviceName());
    fieldvalues << ArrayOf::characterArray(context->vendorName());
    fieldvalues << ArrayOf::characterArray(context->architectureName());
    fieldvalues << ArrayOf::characterArray(context->backendName());
    fieldvalues << ArrayOf::doubleScalar((double)context->maxBufferSize());
    fieldvalues << ArrayOf::doubleScalar((double)context->maxInvocationsPerWorkgroup());
    double* blockSize = (double*)ArrayOf::allocateArrayOf(NLS_DOUBLE, 3);
    double* gridSize = (double*)ArrayOf::allocateArrayOf(NLS_DOUBLE, 3);
    for (int k = 0; k < 3; ++k) {
        blockSize[k] = (double)context->maxWorkgroupSize(k);
        gridSize[k] = (double)context->maxWorkgroupsPerDimension();
    }
    fieldvalues << ArrayOf(NLS_DOUBLE, Dimensions(1, 3), blockSize);
    fieldvalues << ArrayOf(NLS_DOUBLE, Dimensions(1, 3), gridSize);
    ArrayOfVector retval;
    retval << ArrayOf::structScalar(fieldnames, fieldvalues);
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuDebugBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    // previous = nelson.gpu.internal.debug(option, value): diagnostic switches used by the tests
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 1);
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    std::wstring option = argIn[0].asWideString();
    bool value = argIn[1].asLogicalScalar();
    bool previous = false;
    if (option == L"poison") {
        previous = context->poisonBuffers();
        context->setPoisonBuffers(value);
    } else if (option == L"pool") {
        previous = context->poolEnabled();
        context->setPoolEnabled(value);
    } else if (option == L"fusion2") {
        previous = context->fusionLevel2();
        GpuEvaluatePending();
        context->setFusionLevel2(value);
    } else if (option == L"fusion") {
        previous = context->fusionEnabled();
        // operations that wait must not outlive the setting that made them
        GpuEvaluatePending();
        context->setFusionEnabled(value);
    } else {
        Error(L"Nelson:gpuDebug:unknownOption", L"Unknown GPU diagnostic option.");
    }
    return ArrayOfVector { ArrayOf::logicalScalar(previous) };
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuDoublePolicyBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    // previous = nelson.gpu.internal.doublePolicy('warn' | 'silent' | 'error'): what gpuArray does
    // with a double array that single precision cannot hold exactly
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    std::wstring previous = GpuSetDoublePolicy(argIn[0].asWideString());
    return ArrayOfVector { ArrayOf::characterArray(previous) };
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuMemoryBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    // [bytes held by gpuArrays, bytes kept for reuse, bytes of the disk cache], disk cache folder
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 2);
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    GpuEvaluatePending();
    double* values = (double*)ArrayOf::allocateArrayOf(NLS_DOUBLE, 3);
    values[0] = (double)context->liveBytes();
    values[1] = (double)context->pooledBytes();
    values[2] = (double)GpuDiskCacheBytes();
    ArrayOfVector retval;
    retval << ArrayOf(NLS_DOUBLE, Dimensions(1, 3), values);
    if (nLhs > 1) {
        retval << ArrayOf::characterArray(GpuDiskCacheFolder());
    }
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuRngBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    // [seed, position] = nelson.gpu.internal.rng(): the random stream of the device
    // nelson.gpu.internal.rng(seed) starts the stream of a seed; nelson.gpu.internal.rng(seed,
    // position) restores one
    nargincheck(argIn, 0, 2);
    nargoutcheck(nLhs, 0, 2);
    uint32_t seed = 0;
    uint32_t stream = 0;
    GpuRandomGetState(seed, stream);
    if (argIn.size() == 1) {
        GpuRandomSeed((uint32_t)argIn[0].asDoubleScalar());
    } else if (argIn.size() == 2) {
        GpuRandomSetState((uint32_t)argIn[0].asDoubleScalar(), (uint32_t)argIn[1].asDoubleScalar());
    }
    ArrayOfVector retval;
    retval << ArrayOf::doubleScalar((double)seed);
    retval << ArrayOf::doubleScalar((double)stream);
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuResetBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 0);
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    // the work in flight finishes first, then the reusable buffers, the kernels and the kernels
    // kept on disk are released
    GpuEvaluatePending();
    context->waitIdle();
    context->resetCaches();
    GpuDiskCacheClear();
    return {};
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuWaitBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 0);
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    // returns once every command submitted so far has finished on the device
    GpuEvaluatePending();
    context->waitIdle();
    return {};
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuDeviceCountBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    retval << ArrayOf::doubleScalar((double)GpuContext::getInstance()->deviceCount());
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::canUseGPUBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(GpuContext::getInstance()->isAvailable());
    return retval;
}
//=============================================================================
// static helper functions
//=============================================================================
static std::string
overloadNameToAscii(const std::wstring& name, const std::wstring& prefix)
{
    // an @gpuArray method name: strip the prefix; overload names are ASCII
    if (name.size() <= prefix.size() || name.compare(0, prefix.size(), prefix) != 0) {
        return {};
    }
    std::string plain;
    plain.reserve(name.size() - prefix.size());
    for (size_t k = prefix.size(); k < name.size(); ++k) {
        plain.push_back(static_cast<char>(name[k]));
    }
    return plain;
}
//=============================================================================
