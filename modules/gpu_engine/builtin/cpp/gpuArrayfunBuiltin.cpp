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
#include <cmath>
#include <cstring>
#include <regex>
#include <string>
#include <vector>
#include "gpuOperatorsBuiltin.hpp"
#include "gpuFallbackBuiltin.hpp"
#include "GpuArrayObject.hpp"
#include "GpuKernels.hpp"
#include "GpuTransfer.hpp"
#include "GpuContext.hpp"
#include "GpuDispatch.hpp"
#include "GpuExprCompiler.hpp"
#include "AnonymousMacroFunctionDef.hpp"
#include "MacroFunctionDef.hpp"
#include "Evaluator.hpp"
#include "Context.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// what the device kernel cannot run goes to the host arrayfun on the gathered inputs, the numeric
// results coming back to the device
static ArrayOfVector
hostArrayfun(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    return Nelson::GpuEngineGateway::gpuArrayHostFallback(
        eval, L"arrayfun", std::max(nLhs, 1), argIn);
}
//=============================================================================
// The class an input contributes to the fused kernel: a gpuArray reports its
// underlyingType, a host array its data class.
static std::string
effectiveClass(const ArrayOf& value)
{
    GpuArrayObject* g = AsGpuArrayObject(value);
    if (g != nullptr) {
        return g->underlyingType();
    }
    switch (value.dataClass()) {
    case NLS_DOUBLE:
    case NLS_DCOMPLEX:
        return "double";
    case NLS_SINGLE:
    case NLS_SCOMPLEX:
        return "single";
    case NLS_LOGICAL:
        return "logical";
    case NLS_INT8:
        return "int8";
    case NLS_UINT8:
        return "uint8";
    case NLS_INT16:
        return "int16";
    case NLS_UINT16:
        return "uint16";
    case NLS_INT32:
        return "int32";
    case NLS_UINT32:
        return "uint32";
    default:
        return "";
    }
}
//=============================================================================
// Small integer classes that stay exact in i32 arithmetic for the safe subset
// (products fit: int16^2 ~ 1.07e9 < 2^31). uint16/int32/uint32 are excluded and
// take the host fallback. Returns false for a non-small-int class.
static bool
smallIntegerRange(const std::string& className, long& lo, long& hi)
{
    if (className == "int8") {
        lo = -128;
        hi = 127;
        return true;
    }
    if (className == "uint8") {
        lo = 0;
        hi = 255;
        return true;
    }
    if (className == "int16") {
        lo = -32768;
        hi = 32767;
        return true;
    }
    return false;
}
//=============================================================================
// arrayfun(@name, ...) or arrayfun('name', ...) with a function of the path: the whole body runs
// in one kernel, with several outputs when asked. A construct the kernel cannot run is an error
// that names it; the host is not used silently for a function written in the language.
static ArrayOfVector
namedFunction(Evaluator* eval, int nLhs, const ArrayOfVector& argIn, std::string name)
{
    if (!name.empty() && name[0] == '@') {
        name.erase(0, 1);
    }
    FunctionDefPtr found = nullptr;
    if (eval == nullptr || eval->getContext() == nullptr
        || !eval->getContext()->lookupFunction(name, found) || found == nullptr
        || found->type() != NLS_MACRO_FUNCTION) {
        return hostArrayfun(eval, nLhs, argIn); // a function that is not written in the language
    }
    auto* macro = static_cast<MacroFunctionDef*>(found);
    for (size_t k = 1; k < argIn.size(); ++k) {
        if (argIn[k].isRowVectorCharacterArray() || argIn[k].isScalarStringArray()) {
            return hostArrayfun(eval, nLhs, argIn); // option argument present
        }
        std::string cls = effectiveClass(argIn[k]);
        if (cls != "double" && cls != "single" && cls != "logical") {
            return hostArrayfun(
                eval, nLhs, argIn); // input classes not supported by the fused kernel
        }
    }
    GpuFunctionCompileResult compiled = GpuCompileFunction(macro);
    if (!compiled.ok) {
        RaiseError(L"arrayfun: this function cannot run on the GPU because of "
                + compiled.failureReason + L".",
            L"Nelson:gpuArray:arrayfunUnsupported");
    }
    size_t wanted = (size_t)std::max(nLhs, 1);
    if (argIn.size() - 1 != compiled.inputCount || wanted > compiled.outputCount) {
        return hostArrayfun(eval, nLhs, argIn); // input or output count does not match
    }
    std::vector<GpuArrayObject*> inputs;
    std::vector<GpuArrayObject*> temporaries;
    ArrayOfVector outputs;
    try {
        for (size_t k = 1; k < argIn.size(); ++k) {
            GpuArrayObject* g = AsGpuArrayObject(argIn[k]);
            if (g == nullptr) {
                g = UploadGpuArray(argIn[k]);
                temporaries.push_back(g);
            }
            inputs.push_back(g);
        }
        outputs = GpuArrayfunFunction(compiled, inputs);
    } catch (...) {
        for (auto* t : temporaries) {
            delete t;
        }
        throw;
    }
    for (auto* t : temporaries) {
        delete t;
    }
    ArrayOfVector retval;
    for (size_t k = 0; k < wanted; ++k) {
        retval << outputs[k];
    }
    return retval;
}
//=============================================================================
ArrayOfVector
Nelson::GpuEngineGateway::gpuArrayArrayfunBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 1024);
    nargoutcheck(nLhs, 0, 8);

    // a function of the path given by its name
    if (argIn[0].isRowVectorCharacterArray() || argIn[0].isScalarStringArray()) {
        return namedFunction(eval, nLhs, argIn, argIn[0].asUtf8String());
    }
    // otherwise a function handle: an anonymous function with a translatable body, or a name
    if (!argIn[0].isFunctionHandle()) {
        return hostArrayfun(eval, nLhs, argIn); // not a function handle
    }
    function_handle fh = argIn[0].asFunctionHandle();
    auto* funcDef = reinterpret_cast<FunctionDef*>(fh.anonymousHandle);
    if (funcDef == nullptr || funcDef->type() != NLS_ANONYMOUS_MACRO_FUNCTION) {
        return hostArrayfun(eval, nLhs, argIn); // not an anonymous function
    }
    auto* def = static_cast<AnonymousMacroFunctionDef*>(funcDef);
    if (def->isFunctionHandle()) {
        return namedFunction(eval, nLhs, argIn, def->toString());
    }

    // an anonymous function has one result
    if (nLhs > 1) {
        return hostArrayfun(eval, nLhs, argIn); // several outputs of an anonymous function
    }
    // any trailing option (UniformOutput / ErrorHandler / char args) -> fall back
    for (size_t k = 1; k < argIn.size(); ++k) {
        if (argIn[k].isRowVectorCharacterArray() || argIn[k].isScalarStringArray()) {
            return hostArrayfun(eval, nLhs, argIn); // option argument present
        }
    }

    // Choose the compilation mode from the input classes: all small-integer of
    // one class (int8/uint8/int16) -> saturating integer kernel; all float-like
    // (double/single/logical) -> the f32 kernel; anything else (uint16, int32,
    // uint32, or a mix) -> host fallback.
    bool integerMode = true;
    bool floatMode = true;
    std::string integerClass;
    for (size_t k = 1; k < argIn.size(); ++k) {
        std::string cls = effectiveClass(argIn[k]);
        long lo = 0;
        long hi = 0;
        if (smallIntegerRange(cls, lo, hi)) {
            if (integerClass.empty()) {
                integerClass = cls;
            } else if (integerClass != cls) {
                integerMode = false; // mixed integer classes are not accelerated
            }
            floatMode = false;
        } else if (cls == "double" || cls == "single" || cls == "logical") {
            integerMode = false;
        } else {
            integerMode = false;
            floatMode = false;
        }
    }
    if (!integerMode && !floatMode) {
        return hostArrayfun(eval, nLhs, argIn); // input classes not supported by the fused kernel
    }

    long lo = 0;
    long hi = 0;
    GpuExprCompileResult compiled;
    if (integerMode) {
        smallIntegerRange(integerClass, lo, hi);
        compiled = GpuCompileAnonymousBodyInteger(def, lo, hi);
    } else {
        compiled = GpuCompileAnonymousBody(def);
    }
    if (!compiled.ok) {
        return hostArrayfun(eval, nLhs, argIn); // the body is not translatable
    }
    // one array input per @(...) parameter
    if (argIn.size() - 1 != compiled.parameterCount) {
        return hostArrayfun(eval, nLhs, argIn); // input count does not match parameter count
    }

    std::vector<GpuArrayObject*> inputs;
    std::vector<GpuArrayObject*> temporaries;
    ArrayOf result;
    try {
        for (size_t k = 1; k < argIn.size(); ++k) {
            GpuArrayObject* g = AsGpuArrayObject(argIn[k]);
            if (g == nullptr) {
                g = UploadGpuArray(argIn[k]); // host input uploaded as a temporary
                temporaries.push_back(g);
            }
            inputs.push_back(g);
        }
        // arrayfun requires all inputs to have the same size (no broadcasting).
        // On a mismatch, fall back to the host arrayfun for a matching error.
        for (size_t k = 1; k < inputs.size(); ++k) {
            if (!inputs[k]->dimensions().equals(inputs[0]->dimensions())) {
                for (auto* t : temporaries) {
                    delete t;
                }
                return hostArrayfun(eval, nLhs, argIn); // inputs must have the same size
            }
        }
        if (integerMode) {
            result = GpuArrayfunInteger(
                compiled.wgslExpr, compiled.logicalResult, integerClass, inputs);
        } else {
            result = GpuArrayfun(
                compiled.wgslExpr, compiled.logicalResult, inputs, compiled.constants);
        }
    } catch (...) {
        for (auto* t : temporaries) {
            delete t;
        }
        throw;
    }
    for (auto* t : temporaries) {
        delete t;
    }
    ArrayOfVector retval;
    retval << result;
    return retval;
}
//=============================================================================
// Kernels written by the user (parallel.gpu.WGSLKernel). The arguments are the storage bindings 0,
// 1, 2... of the WGSL source, in order; a binding declared read_write is an output: it starts as a
// copy of its argument and is returned, so the arguments given are never modified.
struct UserBinding
{
    uint32_t index = 0;
    bool readWrite = false;
};
//=============================================================================
static std::vector<UserBinding>
userBindings(const std::string& source)
{
    std::vector<UserBinding> bindings;
    static const std::regex pattern(
        R"(@binding\(\s*(\d+)\s*\)\s*var\s*<\s*storage\s*(?:,\s*(read_write|read))?\s*>)");
    for (std::sregex_iterator it(source.begin(), source.end(), pattern), end; it != end; ++it) {
        UserBinding binding;
        binding.index = (uint32_t)std::stoul((*it)[1].str());
        binding.readWrite = ((*it)[2].str() == "read_write");
        bindings.push_back(binding);
    }
    std::sort(bindings.begin(), bindings.end(),
        [](const UserBinding& a, const UserBinding& b) { return a.index < b.index; });
    return bindings;
}
//=============================================================================
// the constants of a kernel: its uniform bindings of group 0, by name
struct UserConstant
{
    uint32_t index = 0;
    std::string name;
};
//=============================================================================
static std::vector<UserConstant>
userConstants(const std::string& source)
{
    std::vector<UserConstant> constants;
    static const std::regex pattern(
        R"(@binding\(\s*(\d+)\s*\)\s*var\s*<\s*uniform\s*>\s*([A-Za-z_][A-Za-z0-9_]*))");
    for (std::sregex_iterator it(source.begin(), source.end(), pattern), end; it != end; ++it) {
        UserConstant constant;
        constant.index = (uint32_t)std::stoul((*it)[1].str());
        constant.name = (*it)[2].str();
        constants.push_back(constant);
    }
    return constants;
}
//=============================================================================
// the bytes of a constant: single, int32 and uint32 values as they are, double values as
// single, logical values as u32
static std::vector<uint8_t>
constantBytes(const ArrayOf& value, const std::string& name)
{
    if (!value.isNumeric() && !value.isLogical()) {
        RaiseError("WGSLKernel: the value of the constant '" + name + "' must be numeric.",
            "Nelson:WGSLKernel:invalidConstant:numericValue");
    }
    if (value.isComplex() || value.isSparse()) {
        RaiseError("WGSLKernel: the value of the constant '" + name + "' must be real and full.",
            "Nelson:WGSLKernel:invalidConstant:realFullValue");
    }
    size_t count = (size_t)value.elementCount();
    std::vector<uint8_t> bytes(count * 4u);
    switch (value.dataClass()) {
    case NLS_SINGLE:
    case NLS_INT32:
    case NLS_UINT32:
        if (count > 0) {
            std::memcpy(bytes.data(), value.dataPointer(), bytes.size());
        }
        break;
    case NLS_DOUBLE: {
        const double* source = static_cast<const double*>(value.dataPointer());
        for (size_t k = 0; k < count; ++k) {
            float f = (float)source[k];
            std::memcpy(bytes.data() + 4u * k, &f, 4);
        }
    } break;
    case NLS_LOGICAL: {
        const logical* source = static_cast<const logical*>(value.dataPointer());
        for (size_t k = 0; k < count; ++k) {
            uint32_t u = source[k] ? 1u : 0u;
            std::memcpy(bytes.data() + 4u * k, &u, 4);
        }
    } break;
    default:
        RaiseError("WGSLKernel: the value of the constant '" + name
                + "' must be single, double, int32, uint32 or logical.",
            "Nelson:WGSLKernel:invalidConstant:valueClass");
    }
    return bytes;
}
//=============================================================================
static WGPUComputePipeline
userPipeline(GpuContext* context, const std::string& source, const std::string& entry)
{
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    std::string key = "WGSLKernel:" + entry + ":" + source;
    WGPUComputePipeline pipeline = context->pipelineFor(key, source.c_str(), entry.c_str(), false);
    if (pipeline == nullptr) {
        RaiseError("WGSLKernel: the kernel does not compile. " + context->lastPipelineError(),
            "Nelson:WGSLKernel:compilationFailed");
    }
    return pipeline;
}
//=============================================================================
// [readWrite, constants] = nelson.gpu.internal.kernelCompile(source, entryPoint): one value per
// storage binding, in order: 1 when it is declared read_write (an output), 0 when it is read only;
// the names of the uniform bindings (the constants)
ArrayOfVector
Nelson::GpuEngineGateway::gpuKernelCompileBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 2);
    std::string source = argIn[0].asUtf8String();
    std::string entry = argIn[1].asUtf8String();
    userPipeline(GpuContext::getInstance(), source, entry);
    std::vector<UserConstant> constants = userConstants(source);
    std::vector<UserBinding> bindings = userBindings(source);
    double outputs = 0;
    double* flags = (double*)ArrayOf::allocateArrayOf(NLS_DOUBLE, bindings.size());
    for (size_t k = 0; k < bindings.size(); ++k) {
        flags[k] = bindings[k].readWrite ? 1 : 0;
        outputs += flags[k];
    }
    ArrayOf flagArray(NLS_DOUBLE, Dimensions(1, bindings.size()), flags);
    if (outputs == 0) {
        RaiseError("WGSLKernel: the kernel has no storage binding declared read_write to return.",
            "Nelson:WGSLKernel:noOutput");
    }
    ArrayOfVector retval;
    retval << flagArray;
    if (nLhs > 1) {
        stringVector names;
        for (const auto& constant : constants) {
            names.push_back(constant.name);
        }
        retval << ArrayOf::cellArrayFromArrayOfCharacterRowVectors(names);
    }
    return retval;
}
//=============================================================================
// outputs = nelson.gpu.internal.kernelRun(source, entryPoint, gridX, gridY, gridZ, constants,
// arguments...) constants: a cell {name, value, name, value...} that gives every uniform binding
// its value
ArrayOfVector
Nelson::GpuEngineGateway::gpuKernelRunBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 6, 65);
    std::string source = argIn[0].asUtf8String();
    std::string entry = argIn[1].asUtf8String();
    uint32_t grid[3];
    for (size_t k = 0; k < 3; ++k) {
        double value = argIn[2 + k].asDoubleScalar();
        if (!(value >= 1.0) || value != std::floor(value) || value > 4294967295.0) {
            RaiseError("WGSLKernel: GridSize must hold three positive integers.",
                "Nelson:WGSLKernel:invalidGridSize");
        }
        grid[k] = (uint32_t)value;
    }
    GpuContext* context = GpuContext::getInstance();
    WGPUComputePipeline pipeline = userPipeline(context, source, entry);
    std::vector<UserBinding> bindings = userBindings(source);
    std::vector<std::pair<uint32_t, std::vector<uint8_t>>> uniforms;
    {
        const ArrayOf& given = argIn[5];
        if (!given.isCell()) {
            RaiseError("WGSLKernel: the constants must be given as a cell.",
                "Nelson:WGSLKernel:invalidConstant:cellArray");
        }
        const ArrayOf* pairs = static_cast<const ArrayOf*>(given.dataPointer());
        size_t pairCount = (size_t)given.elementCount() / 2;
        for (const UserConstant& constant : userConstants(source)) {
            bool found = false;
            for (size_t p = 0; p < pairCount && !found; ++p) {
                if (pairs[2 * p].isRowVectorCharacterArray()
                    && pairs[2 * p].asUtf8String() == constant.name) {
                    uniforms.emplace_back(
                        constant.index, constantBytes(pairs[2 * p + 1], constant.name));
                    found = true;
                }
            }
            if (!found) {
                RaiseError("WGSLKernel: the constant '" + constant.name
                        + "' has no value: set it with setConstantMemory.",
                    "Nelson:WGSLKernel:constantNotSet");
            }
        }
    }
    size_t argumentCount = argIn.size() - 6;
    bool contiguous = bindings.size() == argumentCount;
    for (size_t k = 0; contiguous && k < bindings.size(); ++k) {
        contiguous = bindings[k].index == k;
    }
    if (!contiguous) {
        RaiseError("WGSLKernel: the kernel declares " + std::to_string(bindings.size())
                + " storage bindings numbered from 0 and " + std::to_string(argumentCount)
                + " arguments were given.",
            "Nelson:WGSLKernel:argumentCount");
    }
    std::vector<GpuArrayObject*> temporaries;
    std::vector<WGPUBuffer> buffers;
    ArrayOfVector outputs;
    try {
        for (size_t k = 0; k < argumentCount; ++k) {
            const ArrayOf& argument = argIn[6 + k];
            GpuArrayObject* g = AsGpuArrayObject(argument);
            bool ours = false;
            if (g == nullptr) {
                g = UploadGpuArray(argument);
                temporaries.push_back(g);
                ours = true;
            }
            if (g == nullptr || !g->isValid()) {
                RaiseError("WGSLKernel: invalid argument " + std::to_string(k + 1) + ".",
                    "Nelson:WGSLKernel:invalidArgument");
            }
            if (g->isComplex() || g->isRawIntStorage()) {
                RaiseError("WGSLKernel: argument " + std::to_string(k + 1)
                        + " must be real and stored as single precision values.",
                    "Nelson:WGSLKernel:unsupportedClass");
            }
            if (bindings[k].readWrite) {
                if (ours) {
                    // the upload is private: it becomes the output
                    temporaries.pop_back();
                    outputs << ArrayOf::handle(g);
                } else {
                    GpuArrayObject* copy = CloneGpuArray(g);
                    outputs << ArrayOf::handle(copy);
                    g = copy;
                }
            }
            buffers.push_back(g->buffer());
        }
        GpuDispatchUserKernel(pipeline, buffers, grid[0], grid[1], grid[2], uniforms);
    } catch (...) {
        for (auto* t : temporaries) {
            delete t;
        }
        throw;
    }
    for (auto* t : temporaries) {
        delete t;
    }
    return outputs;
}
//=============================================================================
