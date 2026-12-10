//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <string>
#include <vector>
#include <cstring>
#include "GpuKernels.hpp"
#include "GpuElementwiseMath.hpp"
#include "GpuExprCompiler.hpp"
#include "GpuDispatch.hpp"
#include "GpuContext.hpp"
#include "GpuTransfer.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Build the WGSL for an N-input fused elementwise kernel. Inputs are bound as
// in0..in{N-1} (read), the output as outv (read_write), then a uniform holding
// the element count and one broadcast stride per input.
static std::string
buildArrayfunWgsl(const std::string& wgslExpr, size_t inputCount, size_t constantCount)
{
    std::string params = "struct Params { n : u32";
    std::string bindings;
    std::string prologue;
    for (size_t k = 0; k < inputCount; ++k) {
        std::string sk = std::to_string(k);
        params += ", s" + sk + " : u32";
        bindings
            += "@group(0) @binding(" + sk + ") var<storage, read> in" + sk + " : array<f32>;\n";
        prologue += "        let p" + sk + " : f32 = in" + sk + "[i * params.s" + sk + "];\n";
    }
    for (size_t k = 0; k < constantCount; ++k) {
        params += ", c" + std::to_string(k) + " : f32";
    }
    params += " };\n";
    std::string outBinding = "@group(0) @binding(" + std::to_string(inputCount)
        + ") var<storage, read_write> outv : array<f32>;\n";
    std::string uniformBinding = "@group(0) @binding(" + std::to_string(inputCount + 1)
        + ") var<uniform> params : Params;\n";

    return GpuMathHelpersWgsl() + params + bindings + outBinding + uniformBinding
        + "@compute @workgroup_size(256)\n"
          "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {\n"
          "    let i = gid.x;\n"
          "    if (i < params.n) {\n"
        + prologue + "        outv[i] = " + wgslExpr + ";\n    }\n}\n";
}
//=============================================================================
// Same layout, but each parameter is read as an i32 (small integer stored as an
// exact f32 value) and the saturating-integer expression is stored back as an
// f32 value. The result buffer keeps the integer (or logical) class tag.
static std::string
buildArrayfunIntegerWgsl(const std::string& wgslExpr, size_t inputCount)
{
    std::string params = "struct Params { n : u32";
    std::string bindings;
    std::string prologue;
    for (size_t k = 0; k < inputCount; ++k) {
        std::string sk = std::to_string(k);
        params += ", s" + sk + " : u32";
        bindings
            += "@group(0) @binding(" + sk + ") var<storage, read> in" + sk + " : array<f32>;\n";
        prologue += "        let p" + sk + " : i32 = i32(in" + sk + "[i * params.s" + sk + "]);\n";
    }
    params += " };\n";
    std::string outBinding = "@group(0) @binding(" + std::to_string(inputCount)
        + ") var<storage, read_write> outv : array<f32>;\n";
    std::string uniformBinding = "@group(0) @binding(" + std::to_string(inputCount + 1)
        + ") var<uniform> params : Params;\n";

    return params + bindings + outBinding + uniformBinding
        + "@compute @workgroup_size(256)\n"
          "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {\n"
          "    let i = gid.x;\n"
          "    if (i < params.n) {\n"
        + prologue + "        outv[i] = f32(" + wgslExpr + ");\n    }\n}\n";
}
//=============================================================================
ArrayOf
GpuArrayfun(const std::string& wgslExpr, bool logicalResult,
    const std::vector<GpuArrayObject*>& inputs, const std::vector<float>& constants)
{
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    if (inputs.empty()) {
        Error(L"Nelson:arrayfun:noArrayInput", L"arrayfun: at least one array input is required.");
    }
    for (auto* input : inputs) {
        if (input == nullptr || !input->isValid()) {
            Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
        }
        if (input->isComplex()) {
            Error(L"Nelson:gpuArray:complexUnsupported",
                L"This operation is not supported for complex gpuArray yet.");
        }
        if (input->isRawIntStorage()) {
            Error(L"Nelson:gpuArray:int32Unsupported",
                L"This operation is not supported for int32 gpuArray yet.");
        }
    }
    // output shape = the shape of the non-scalar inputs (which must agree);
    // scalar inputs broadcast (read stride 0).
    Dimensions outputDims = inputs[0]->dimensions();
    bool haveNonScalar = false;
    for (auto* input : inputs) {
        if (!input->dimensions().isScalar()) {
            if (!haveNonScalar) {
                outputDims = input->dimensions();
                haveNonScalar = true;
            } else if (!input->dimensions().equals(outputDims)) {
                Error(L"Nelson:arrayfun:sizeMismatch",
                    L"arrayfun: all non-scalar inputs must have the same size.");
            }
        }
    }

    std::string source = buildArrayfunWgsl(wgslExpr, inputs.size(), constants.size());
    std::string key = "gpuArray:arrayfun:" + std::to_string(inputs.size()) + ":" + wgslExpr;
    WGPUComputePipeline pipeline = context->pipelineFor(key, source.c_str(), "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:arrayfun:kernelCompilationFailed",
            L"arrayfun: cannot compile the generated GPU kernel.");
    }

    GpuArrayObject* output
        = AllocateGpuArrayForOverwrite(outputDims, logicalResult ? "logical" : "single");
    uint32_t elementCount = (uint32_t)outputDims.elementCount();

    std::vector<WGPUBuffer> buffers;
    std::vector<uint32_t> params;
    params.push_back(elementCount);
    for (auto* input : inputs) {
        buffers.push_back(input->buffer());
        params.push_back(input->dimensions().isScalar() ? 0u : 1u);
    }
    for (float constant : constants) {
        uint32_t bits;
        std::memcpy(&bits, &constant, sizeof(bits));
        params.push_back(bits);
    }
    buffers.push_back(output->buffer());

    if (elementCount > 0) {
        uint32_t workgroupCountX = (elementCount + 255u) / 256u;
        GpuDispatchKernel(pipeline, buffers, params.data(), params.size(), workgroupCountX, 1);
    }
    return ArrayOf::handle(output);
}
//=============================================================================
ArrayOf
GpuArrayfunInteger(const std::string& wgslExpr, bool logicalResult, const std::string& className,
    const std::vector<GpuArrayObject*>& inputs)
{
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    if (inputs.empty()) {
        Error(L"Nelson:arrayfun:noArrayInput", L"arrayfun: at least one array input is required.");
    }
    for (auto* input : inputs) {
        if (input == nullptr || !input->isValid()) {
            Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
        }
    }
    Dimensions outputDims = inputs[0]->dimensions();
    bool haveNonScalar = false;
    for (auto* input : inputs) {
        if (!input->dimensions().isScalar()) {
            if (!haveNonScalar) {
                outputDims = input->dimensions();
                haveNonScalar = true;
            } else if (!input->dimensions().equals(outputDims)) {
                Error(L"Nelson:arrayfun:sizeMismatch",
                    L"arrayfun: all non-scalar inputs must have the same size.");
            }
        }
    }

    std::string source = buildArrayfunIntegerWgsl(wgslExpr, inputs.size());
    std::string key = "gpuArray:arrayfun:int:" + std::to_string(inputs.size()) + ":" + wgslExpr;
    WGPUComputePipeline pipeline = context->pipelineFor(key, source.c_str(), "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:arrayfun:kernelCompilationFailed",
            L"arrayfun: cannot compile the generated GPU kernel.");
    }

    // integer expressions saturate to the class range; a comparison / logical
    // root yields a logical result, everything else keeps the integer class
    GpuArrayObject* output
        = AllocateGpuArrayForOverwrite(outputDims, logicalResult ? "logical" : className);
    uint32_t elementCount = (uint32_t)outputDims.elementCount();

    std::vector<WGPUBuffer> buffers;
    std::vector<uint32_t> params;
    params.push_back(elementCount);
    for (auto* input : inputs) {
        buffers.push_back(input->buffer());
        params.push_back(input->dimensions().isScalar() ? 0u : 1u);
    }
    buffers.push_back(output->buffer());

    if (elementCount > 0) {
        uint32_t workgroupCountX = (elementCount + 255u) / 256u;
        GpuDispatchKernel(pipeline, buffers, params.data(), params.size(), workgroupCountX, 1);
    }
    return ArrayOf::handle(output);
}
//=============================================================================
// A whole function: nlsBody(a0, a1, ...) returns the outputs of one element. The kernel binds the
// inputs, the outputs and a uniform; rand and randn draw from a stream private to the element.
static std::string
buildFunctionWgsl(const GpuFunctionCompileResult& compiled)
{
    std::string params = "struct Params { n : u32, seed : u32";
    std::string bindings;
    std::string call;
    for (size_t k = 0; k < compiled.inputCount; ++k) {
        std::string sk = std::to_string(k);
        params += ", s" + sk + " : u32";
        bindings
            += "@group(0) @binding(" + sk + ") var<storage, read> in" + sk + " : array<f32>;\n";
        call += (k == 0 ? "" : ", ") + std::string("in") + sk + "[i * params.s" + sk + "]";
    }
    params += " };\n";
    std::string stores;
    for (size_t k = 0; k < compiled.outputCount; ++k) {
        std::string sk = std::to_string(k);
        bindings += "@group(0) @binding(" + std::to_string(compiled.inputCount + k)
            + ") var<storage, read_write> out" + sk + " : array<f32>;\n";
        stores += "        out" + sk + "[i] = r.o" + sk + ";\n";
    }
    std::string uniformBinding = "@group(0) @binding("
        + std::to_string(compiled.inputCount + compiled.outputCount)
        + ") var<uniform> params : Params;\n";
    const char* helpers
        = "var<private> nlsRng : u32;\n"
          "fn pcg(v : u32) -> u32 {\n"
          "    var state : u32 = v * 747796405u + 2891336453u;\n"
          "    var word : u32 = ((state >> ((state >> 28u) + 4u)) ^ state) * 277803737u;\n"
          "    return (word >> 22u) ^ word;\n"
          "}\n"
          "fn nlsNext() -> u32 {\n"
          "    nlsRng = pcg(nlsRng + 0x9E3779B9u);\n"
          "    return nlsRng;\n"
          "}\n"
          "fn nlsRand() -> f32 {\n"
          "    return min(f32(nlsNext()) / 4294967296.0, 0.99999994);\n"
          "}\n"
          "fn nlsRandn() -> f32 {\n"
          "    let u1 = max(f32(nlsNext()) / 4294967296.0, 1e-7);\n"
          "    let u2 = f32(nlsNext()) / 4294967296.0;\n"
          "    return sqrt(-2.0 * log(u1)) * cos(6.28318530718 * u2);\n"
          "}\n"
          "fn nlsRangeCount(lo : f32, st : f32, hi : f32) -> u32 {\n"
          "    if (nlsIsNan(lo) || nlsIsNan(st) || nlsIsNan(hi) || st == 0.0) { return 0u; }\n"
          "    if ((st > 0.0 && lo > hi) || (st < 0.0 && lo < hi)) { return 0u; }\n"
          "    let q = (hi - lo) / st;\n"
          "    if (nlsIsInf(q)) { return 0u; }\n"
          "    return u32(floor(q * (1.0 + 4.0e-7) + 1.0e-6)) + 1u;\n"
          "}\n";
    return GpuMathHelpersWgsl() + params + bindings + uniformBinding + helpers
        + compiled.wgslFunction
        + "@compute @workgroup_size(256)\n"
          "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {\n"
          "    let i = gid.x;\n"
          "    if (i < params.n) {\n"
          "        nlsRng = pcg(i + params.seed);\n"
          "        let r = nlsBody("
        + call + ");\n" + stores + "    }\n}\n";
}
//=============================================================================
ArrayOfVector
GpuArrayfunFunction(
    const GpuFunctionCompileResult& compiled, const std::vector<GpuArrayObject*>& inputs)
{
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    if (inputs.empty()) {
        Error(L"Nelson:arrayfun:noArrayInput", L"arrayfun: at least one array input is required.");
    }
    if (inputs.size() + compiled.outputCount + 1 > context->maxStorageBuffersPerShaderStage() + 1) {
        Error(L"Nelson:arrayfun:tooManyArguments",
            L"arrayfun: too many inputs and outputs for one GPU kernel on this device.");
    }
    for (auto* input : inputs) {
        if (input == nullptr || !input->isValid()) {
            Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
        }
        if (input->isComplex()) {
            Error(L"Nelson:gpuArray:complexUnsupported",
                L"This operation is not supported for complex gpuArray yet.");
        }
        if (input->isRawIntStorage()) {
            Error(L"Nelson:gpuArray:int32Unsupported",
                L"This operation is not supported for int32 gpuArray yet.");
        }
    }
    Dimensions outputDims = inputs[0]->dimensions();
    bool haveNonScalar = false;
    for (auto* input : inputs) {
        if (!input->dimensions().isScalar()) {
            if (!haveNonScalar) {
                outputDims = input->dimensions();
                haveNonScalar = true;
            } else if (!input->dimensions().equals(outputDims)) {
                Error(L"Nelson:arrayfun:sizeMismatch",
                    L"arrayfun: all non-scalar inputs must have the same size.");
            }
        }
    }
    std::string source = buildFunctionWgsl(compiled);
    std::string key
        = "gpuArray:arrayfunfn:" + std::to_string(inputs.size()) + ":" + compiled.wgslFunction;
    WGPUComputePipeline pipeline = context->pipelineFor(key, source.c_str(), "main");
    if (pipeline == nullptr) {
        RaiseError(
            "arrayfun: cannot compile the generated GPU kernel. " + context->lastPipelineError(),
            "Nelson:arrayfun:kernelCompilationFailed");
    }
    uint32_t elementCount = (uint32_t)outputDims.elementCount();
    ArrayOfVector outputs;
    std::vector<WGPUBuffer> buffers;
    std::vector<uint32_t> params;
    params.push_back(elementCount);
    params.push_back(GpuRandomNextSeed());
    for (auto* input : inputs) {
        buffers.push_back(input->buffer());
        params.push_back(input->dimensions().isScalar() ? 0u : 1u);
    }
    for (size_t k = 0; k < compiled.outputCount; ++k) {
        GpuArrayObject* output = AllocateGpuArrayForOverwrite(
            outputDims, compiled.logicalOutputs[k] ? "logical" : "single");
        outputs << ArrayOf::handle(output);
        buffers.push_back(output->buffer());
    }
    if (elementCount > 0) {
        GpuDispatchKernel(
            pipeline, buffers, params.data(), params.size(), (elementCount + 255u) / 256u, 1);
    }
    return outputs;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
