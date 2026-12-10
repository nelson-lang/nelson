//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cstring>
#include <vector>
#include "GpuKernels.hpp"
#include "GpuDispatch.hpp"
#include "GpuContext.hpp"
#include "GpuTransfer.hpp"
#include "GpuFusion.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// nComp = 1 for real, 2 for complex (interleaved re/im). conj negates the
// imaginary component (complex conjugate transpose).
static const char* TRANSPOSE_WGSL = R"WGSL(
struct Params { m : u32, n : u32, nComp : u32, conj : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read_write> c : array<f32>;
@group(0) @binding(2) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let o = gid.x;
    let total = params.m * params.n;
    if (o < total) {
        // output is n x m (column-major): r in [0,n), col in [0,m)
        let r = o % params.n;
        let col = o / params.n;
        let src = col + r * params.m;
        for (var k : u32 = 0u; k < params.nComp; k = k + 1u) {
            var v = a[src * params.nComp + k];
            if (params.conj != 0u && k == 1u) { v = -v; }
            c[o * params.nComp + k] = v;
        }
    }
}
)WGSL";
//=============================================================================
static const char* GATHER_INDEX_WGSL = R"WGSL(
struct Params { n : u32, nComp : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> idx : array<u32>;
@group(0) @binding(2) var<storage, read_write> c : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let o = gid.x;
    if (o < params.n) {
        let src = idx[o];
        for (var k : u32 = 0u; k < params.nComp; k = k + 1u) {
            c[o * params.nComp + k] = a[src * params.nComp + k];
        }
    }
}
)WGSL";
//=============================================================================
static ArrayOf
gatherByLinearIndex(
    GpuArrayObject* a, const std::vector<uint32_t>& zeroBasedIndices, const Dimensions& outDims);
//=============================================================================
ArrayOf
GpuTranspose(GpuArrayObject* a, bool conjugate)
{
    GpuContext* context = GpuContext::getInstance();
    if (a == nullptr || !a->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    Dimensions dims = a->dimensions();
    if (!dims.is2D()) {
        Error(L"Nelson:transpose:not2D", L"transpose on gpuArray supports 2-D arrays only.");
    }
    uint32_t m = (uint32_t)dims.rows();
    uint32_t n = (uint32_t)dims.columns();
    uint32_t nComp = a->isComplex() ? 2u : 1u;
    WGPUComputePipeline pipeline
        = context->pipelineFor("gpuArray:transpose", TRANSPOSE_WGSL, "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    Dimensions outputDims(n, m);
    // a vector keeps its elements in the same order: only its dimensions change
    if ((m == 1 || n == 1) && !(conjugate && a->isComplex())) {
        return ArrayOf::handle(GpuArrayObject::view(a, outputDims));
    }
    if (context->fusionLevel2() && (uint64_t)m * n > 1 && !(conjugate && a->isComplex())) {
        // the transpose is a view: output(c0, c1) is a(c1, c0)
        auto map = std::make_shared<GpuViewMap>();
        map->axisStart = { 0u, n };
        map->axisLength = { n, m };
        map->lists.reserve((size_t)n + m);
        for (uint32_t c = 0; c < n; ++c) {
            map->lists.push_back(c * m);
        }
        for (uint32_t c = 0; c < m; ++c) {
            map->lists.push_back(c);
        }
        ArrayOf view;
        if (GpuMakeView(a, map, outputDims, view)) {
            return view;
        }
    }
    GpuArrayObject* output
        = AllocateGpuArrayForOverwrite(outputDims, a->underlyingType(), a->isComplex());
    uint32_t total = m * n;
    if (total > 0) {
        uint32_t params[4] = { m, n, nComp, (conjugate && a->isComplex()) ? 1u : 0u };
        uint32_t workgroupCountX = (total + 255u) / 256u;
        GpuDispatchKernel(
            pipeline, { a->buffer(), output->buffer() }, params, 4, workgroupCountX, 1);
    }
    return ArrayOf::handle(output);
}
//=============================================================================
ArrayOf
GpuReshape(GpuArrayObject* a, const Dimensions& newDims)
{
    GpuContext* context = GpuContext::getInstance();
    if (a == nullptr || !a->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    if (newDims.elementCount() != a->dimensions().elementCount()) {
        Error(L"Nelson:reshape:elementCountMismatch",
            L"reshape: the number of elements must not change.");
    }
    if (context->fusionLevel2() && !a->isRawIntStorage()) {
        // the data stays where it is: the new array reads the same values
        return ArrayOf::handle(GpuArrayObject::view(a, newDims));
    }
    GpuArrayObject* output
        = AllocateGpuArrayForOverwrite(newDims, a->underlyingType(), a->isComplex());
    indexType elementCount = newDims.elementCount();
    if (elementCount > 0) {
        size_t byteSize = (size_t)output->floatCount() * sizeof(float);
        WGPUCommandEncoderDescriptor encoderDesc = WGPU_COMMAND_ENCODER_DESCRIPTOR_INIT;
        WGPUCommandEncoder encoder
            = wgpuDeviceCreateCommandEncoder(context->device(), &encoderDesc);
        wgpuCommandEncoderCopyBufferToBuffer(
            encoder, a->buffer(), 0, output->buffer(), 0, byteSize);
        WGPUCommandBufferDescriptor commandDesc = WGPU_COMMAND_BUFFER_DESCRIPTOR_INIT;
        WGPUCommandBuffer commands = wgpuCommandEncoderFinish(encoder, &commandDesc);
        wgpuQueueSubmit(context->queue(), 1, &commands);
        wgpuCommandBufferRelease(commands);
        wgpuCommandEncoderRelease(encoder);
    }
    return ArrayOf::handle(output);
}
//=============================================================================
ArrayOf
GpuIndexLinear(
    GpuArrayObject* a, const std::vector<double>& oneBasedLinearIdx, const Dimensions& outDims)
{
    indexType total = a->dimensions().elementCount();
    std::vector<uint32_t> zeroBased(oneBasedLinearIdx.size());
    for (size_t k = 0; k < oneBasedLinearIdx.size(); ++k) {
        double value = oneBasedLinearIdx[k];
        if (value < 1.0 || value > (double)total || value != (double)(indexType)value) {
            Error(L"Nelson:gpuArray:indexOutOfBound", L"Index exceeds gpuArray dimensions.");
        }
        zeroBased[k] = (uint32_t)((indexType)value - 1);
    }
    return gatherByLinearIndex(a, zeroBased, outDims);
}
//=============================================================================
ArrayOf
GpuIndex2D(GpuArrayObject* a, const std::vector<double>& oneBasedRows,
    const std::vector<double>& oneBasedCols)
{
    if (a == nullptr || !a->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    Dimensions dims = a->dimensions();
    if (!dims.is2D()) {
        Error(L"Nelson:gpuArray:indexNot2D",
            L"Two-subscript indexing on gpuArray supports 2-D arrays only.");
    }
    indexType rows = dims.rows();
    indexType columns = dims.columns();
    size_t outRows = oneBasedRows.size();
    size_t outCols = oneBasedCols.size();
    for (size_t q = 0; q < outCols; ++q) {
        double cValue = oneBasedCols[q];
        if (cValue < 1.0 || cValue > (double)columns || cValue != (double)(indexType)cValue) {
            Error(L"Nelson:gpuArray:columnIndexOutOfBound",
                L"Column index exceeds gpuArray dimensions.");
        }
        for (size_t p = 0; q == 0 && p < outRows; ++p) {
            double rValue = oneBasedRows[p];
            if (rValue < 1.0 || rValue > (double)rows || rValue != (double)(indexType)rValue) {
                Error(L"Nelson:gpuArray:rowIndexOutOfBound",
                    L"Row index exceeds gpuArray dimensions.");
            }
        }
    }
    if (outRows == 0 || outCols == 0) {
        return ArrayOf::handle(AllocateGpuArray(Dimensions((indexType)outRows, (indexType)outCols),
            a->underlyingType(), a->isComplex()));
    }
    // rows and columns are combined on the device
    return GpuIndexND(a, { oneBasedRows, oneBasedCols });
}
//=============================================================================
// most subscripts one kernel combines on the device
static const size_t GPU_INDEX_MAX_AXES = 8;
//=============================================================================
// Cartesian product of the subscript lists formed on the device: idx holds, for each axis, the
// offsets its subscripts add to the linear position; output element o picks one per axis.
static const char* GATHER_AXES_WGSL = R"WGSL(
struct Params { n : u32, nComp : u32, rank : u32, pad0 : u32,
    counts : array<vec4<u32>, 2>, starts : array<vec4<u32>, 2> };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> idx : array<u32>;
@group(0) @binding(2) var<storage, read_write> c : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let o = gid.x;
    if (o < params.n) {
        var rest = o;
        var src = 0u;
        for (var d = 0u; d < params.rank; d = d + 1u) {
            let count = params.counts[d / 4u][d % 4u];
            src = src + idx[params.starts[d / 4u][d % 4u] + rest % count];
            rest = rest / count;
        }
        for (var k : u32 = 0u; k < params.nComp; k = k + 1u) {
            c[o * params.nComp + k] = a[src * params.nComp + k];
        }
    }
}
)WGSL";
//=============================================================================
// Offsets added to the linear position by each one-based subscript of each axis (first axis
// varies fastest); the last subscript spans the trailing dimensions, extra subscripts must be 1.
static std::vector<std::vector<uint32_t>>
subscriptOffsets(
    const Dimensions& dims, const std::vector<std::vector<double>>& subs, Dimensions& outDims)
{
    Dimensions workingDims = dims.foldForSubscriptCount((indexType)subs.size());
    indexType rank = (indexType)workingDims.length();
    indexType nbSubs = (indexType)subs.size();
    // effective size along each subscript axis, and the array's natural strides
    std::vector<indexType> effective((size_t)nbSubs, 1);
    std::vector<indexType> strides((size_t)nbSubs, 1);
    indexType runningStride = 1;
    for (indexType i = 0; i < nbSubs; ++i) {
        indexType axisSize = (i < rank) ? (indexType)workingDims[i] : (indexType)1;
        effective[(size_t)i] = axisSize;
        strides[(size_t)i] = runningStride;
        runningStride *= axisSize;
    }
    std::vector<std::vector<uint32_t>> offsets((size_t)nbSubs);
    std::vector<indexType> outVec((size_t)nbSubs);
    for (indexType i = 0; i < nbSubs; ++i) {
        const std::vector<double>& list = subs[(size_t)i];
        offsets[(size_t)i].resize(list.size());
        for (size_t k = 0; k < list.size(); ++k) {
            double value = list[k];
            if (value < 1.0 || value > (double)effective[(size_t)i]
                || value != (double)(indexType)value) {
                Error(L"Nelson:gpuArray:indexOutOfBound", L"Index exceeds gpuArray dimensions.");
            }
            offsets[(size_t)i][k] = (uint32_t)(((indexType)value - 1) * strides[(size_t)i]);
        }
        outVec[(size_t)i] = (indexType)list.size();
    }
    outDims = Dimensions(outVec);
    outDims.simplify();
    return offsets;
}
//=============================================================================
// Linear indices of the cartesian product of N one-based subscript lists (first varies fastest).
std::vector<uint32_t>
GpuCartesianLinearIndices(
    const Dimensions& dims, const std::vector<std::vector<double>>& subs, Dimensions& outDims)
{
    std::vector<std::vector<uint32_t>> offsets = subscriptOffsets(dims, subs, outDims);
    indexType nbSubs = (indexType)subs.size();
    indexType outCount = 1;
    std::vector<indexType> counts((size_t)nbSubs, 0);
    for (indexType i = 0; i < nbSubs; ++i) {
        counts[(size_t)i] = (indexType)offsets[(size_t)i].size();
        outCount *= counts[(size_t)i];
    }
    std::vector<uint32_t> linear((size_t)outCount);
    std::vector<size_t> odometer((size_t)nbSubs, 0);
    for (indexType out = 0; out < outCount; ++out) {
        uint32_t position = 0;
        for (indexType i = 0; i < nbSubs; ++i) {
            position += offsets[(size_t)i][odometer[(size_t)i]];
        }
        linear[(size_t)out] = position;
        for (indexType i = 0; i < nbSubs; ++i) {
            if (++odometer[(size_t)i] < (size_t)counts[(size_t)i]) {
                break;
            }
            odometer[(size_t)i] = 0;
        }
    }
    return linear;
}
//=============================================================================
ArrayOf
GpuIndexND(GpuArrayObject* a, const std::vector<std::vector<double>>& subs)
{
    if (a == nullptr || !a->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    Dimensions outDims;
    if (subs.size() < 2 || subs.size() > GPU_INDEX_MAX_AXES) {
        std::vector<uint32_t> linear = GpuCartesianLinearIndices(a->dimensions(), subs, outDims);
        return gatherByLinearIndex(a, linear, outDims);
    }
    // the device combines the subscript lists: the host only sends one offset per subscript
    GpuContext* context = GpuContext::getInstance();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    std::vector<std::vector<uint32_t>> offsets = subscriptOffsets(a->dimensions(), subs, outDims);
    const size_t R = GPU_INDEX_MAX_AXES;
    std::vector<uint32_t> params(4 + 2 * R, 0u);
    std::vector<uint32_t> lists;
    uint64_t count = 1;
    for (size_t d = 0; d < offsets.size(); ++d) {
        params[4 + d] = (uint32_t)offsets[d].size();
        params[4 + R + d] = (uint32_t)lists.size();
        lists.insert(lists.end(), offsets[d].begin(), offsets[d].end());
        count *= offsets[d].size();
    }
    GpuArrayObject* output
        = AllocateGpuArrayForOverwrite(outDims, a->underlyingType(), a->isComplex());
    ArrayOf result = ArrayOf::handle(output);
    uint32_t n = (uint32_t)count;
    if (n == 0) {
        return result;
    }
    if (context->fusionLevel2() && n > 1) {
        // a view: the same sum of one offset per subscript, read where the result is used
        auto map = std::make_shared<GpuViewMap>();
        for (size_t d = 0; d < offsets.size(); ++d) {
            map->axisStart.push_back((uint32_t)map->lists.size());
            map->axisLength.push_back((uint32_t)offsets[d].size());
            map->lists.insert(map->lists.end(), offsets[d].begin(), offsets[d].end());
        }
        ArrayOf view;
        if (GpuMakeView(a, map, outDims, view)) {
            return view;
        }
    }
    WGPUComputePipeline pipeline
        = context->pipelineFor("gpuArray:gather_axes", GATHER_AXES_WGSL, "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    params[0] = n;
    params[1] = a->isComplex() ? 2u : 1u;
    params[2] = (uint32_t)offsets.size();
    WGPUBuffer indexBuffer = GpuCreateIndexBuffer(lists);
    GpuDispatchKernel(pipeline, { a->buffer(), indexBuffer, output->buffer() }, params.data(),
        params.size(), (n + 255u) / 256u, 1);
    // the queued kernel keeps its own reference to the temporary index buffer
    wgpuBufferRelease(indexBuffer);
    return result;
}
//=============================================================================
// static helper functions
//=============================================================================
static ArrayOf
gatherByLinearIndex(
    GpuArrayObject* a, const std::vector<uint32_t>& zeroBasedIndices, const Dimensions& outDims)
{
    GpuContext* context = GpuContext::getInstance();
    if (a == nullptr || !a->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    GpuArrayObject* output
        = AllocateGpuArrayForOverwrite(outDims, a->underlyingType(), a->isComplex());
    uint32_t n = (uint32_t)zeroBasedIndices.size();
    if (n == 0) {
        return ArrayOf::handle(output);
    }
    WGPUComputePipeline pipeline
        = context->pipelineFor("gpuArray:gather_index", GATHER_INDEX_WGSL, "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    WGPUBuffer indexBuffer = GpuCreateIndexBuffer(zeroBasedIndices);
    uint32_t params[2] = { n, a->isComplex() ? 2u : 1u };
    uint32_t workgroupCountX = (n + 255u) / 256u;
    GpuDispatchKernel(
        pipeline, { a->buffer(), indexBuffer, output->buffer() }, params, 2, workgroupCountX, 1);
    // the queued kernel keeps its own reference to the temporary index buffer
    wgpuBufferRelease(indexBuffer);
    return ArrayOf::handle(output);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
