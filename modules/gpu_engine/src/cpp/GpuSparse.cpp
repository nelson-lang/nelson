//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <Eigen/Sparse>
#include <algorithm>
#include <complex>
#include <cstring>
#include <string>
#include <vector>
#include "GpuSparse.hpp"
#include "GpuContext.hpp"
#include "GpuDispatch.hpp"
#include "GpuTransfer.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// entries of a row up to which one thread sorts it; a workgroup sorts the longer ones
static const uint32_t SORTED_ROW_LIMIT = 512u;
// mean entries per row from which a workgroup shares a row in S * x
static const uint32_t SHARED_ROW_LENGTH = 32u;
//=============================================================================
static GpuArrayObject*
allocateIndices(indexType count, bool zeroFilled)
{
    Dimensions dims(std::max<indexType>(count, 1), 1);
    return zeroFilled ? AllocateGpuArray(dims, "uint32")
                      : AllocateGpuArrayForOverwrite(dims, "uint32");
}
//=============================================================================
static GpuArrayObject*
allocateValues(indexType count, const std::string& type, bool complex, bool zeroFilled)
{
    Dimensions dims(std::max<indexType>(count, 1), 1);
    return zeroFilled ? AllocateGpuArray(dims, type, complex)
                      : AllocateGpuArrayForOverwrite(dims, type, complex);
}
//=============================================================================
static WGPUComputePipeline
sparsePipeline(const std::string& key, const std::string& source)
{
    GpuContext* context = GpuContext::getInstance();
    WGPUComputePipeline pipeline = context->pipelineFor("sparse:" + key, source.c_str(), "main");
    if (pipeline == nullptr) {
        Error("Cannot compile GPU kernel (sparse:" + key + "). " + context->lastPipelineError());
    }
    return pipeline;
}
//=============================================================================
static uint32_t
groupsFor(uint64_t threads)
{
    return (uint32_t)std::max<uint64_t>(1u, (threads + 255u) / 256u);
}
//=============================================================================
static void
checkDevice()
{
    GpuContext* context = GpuContext::getInstance();
    context->throwIfFailed();
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
}
//=============================================================================
// below this many entries a result is sized to a bound known on the host, its count is read
// only when it is needed: a chain of small sparse operations then never waits for the device
static constexpr uint64_t SMALL_SPARSE_ENTRIES = 1ull << 20;
//=============================================================================
static uint32_t
readIndex(GpuArrayObject* indices, uint64_t position)
{
    GpuContext* context = GpuContext::getInstance();
    std::unique_ptr<GpuArrayObject> one(AllocateGpuArrayForOverwrite(Dimensions(1, 1), "uint32"));
    WGPUCommandEncoderDescriptor encoderDesc = WGPU_COMMAND_ENCODER_DESCRIPTOR_INIT;
    WGPUCommandEncoder encoder = wgpuDeviceCreateCommandEncoder(context->device(), &encoderDesc);
    wgpuCommandEncoderCopyBufferToBuffer(encoder, indices->buffer(), position * sizeof(uint32_t),
        one->buffer(), 0, sizeof(uint32_t));
    WGPUCommandBufferDescriptor commandDesc = WGPU_COMMAND_BUFFER_DESCRIPTOR_INIT;
    WGPUCommandBuffer commands = wgpuCommandEncoderFinish(encoder, &commandDesc);
    wgpuQueueSubmit(context->queue(), 1, &commands);
    wgpuCommandBufferRelease(commands);
    wgpuCommandEncoderRelease(encoder);
    ArrayOf value = GatherGpuArray(one.get());
    return static_cast<const uint32_t*>(value.dataPointer())[0];
}
//=============================================================================
static void
copyBuffer(WGPUBuffer from, WGPUBuffer to, uint64_t bytes)
{
    if (bytes == 0) {
        return;
    }
    GpuContext* context = GpuContext::getInstance();
    WGPUCommandEncoderDescriptor encoderDesc = WGPU_COMMAND_ENCODER_DESCRIPTOR_INIT;
    WGPUCommandEncoder encoder = wgpuDeviceCreateCommandEncoder(context->device(), &encoderDesc);
    wgpuCommandEncoderCopyBufferToBuffer(encoder, from, 0, to, 0, bytes);
    WGPUCommandBufferDescriptor commandDesc = WGPU_COMMAND_BUFFER_DESCRIPTOR_INIT;
    WGPUCommandBuffer commands = wgpuCommandEncoderFinish(encoder, &commandDesc);
    wgpuQueueSubmit(context->queue(), 1, &commands);
    wgpuCommandBufferRelease(commands);
    wgpuCommandEncoderRelease(encoder);
}
//=============================================================================
static ArrayOf
wrapSparse(const std::shared_ptr<GpuSparseData>& data, const std::string& type, bool complex)
{
    return ArrayOf::handle(
        new GpuArrayObject(data, Dimensions(data->rows, data->columns), type, complex));
}
//=============================================================================
static std::shared_ptr<GpuSparseData>
sparseData(GpuArrayObject* sparse)
{
    if (sparse == nullptr || !sparse->isSparse()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    checkDevice();
    return sparse->sparse();
}
//=============================================================================
// values read as complex pairs (re, im): vals or the second operand x
static std::string
complexReaders(bool sparseComplex, bool denseComplex)
{
    std::string s;
    s += sparseComplex
        ? "fn sv(e : u32) -> vec2<f32> { return vec2<f32>(vals[2u * e], vals[2u * e + "
          "1u]); }\n"
        : "fn sv(e : u32) -> vec2<f32> { return vec2<f32>(vals[e], 0.0); }\n";
    s += denseComplex
        ? "fn xv(k : u32) -> vec2<f32> { return vec2<f32>(x[2u * k], x[2u * k + 1u]); }\n"
        : "fn xv(k : u32) -> vec2<f32> { return vec2<f32>(x[k], 0.0); }\n";
    s += "fn cmul(a : vec2<f32>, b : vec2<f32>) -> vec2<f32> {\n"
         "    return vec2<f32>(a.x * b.x - a.y * b.y, a.x * b.y + a.y * b.x);\n}\n";
    return s;
}
//=============================================================================
// exclusive scan of 32-bit counts: out[0] = 0, out[k] = in[0] + ... + in[k - 1] for k <= n
static const char* SCAN_BLOCKS_WGSL = R"WGSL(
struct Params { n : u32, blocks : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> src : array<u32>;
@group(0) @binding(1) var<storage, read_write> dst : array<u32>;
@group(0) @binding(2) var<storage, read_write> sums : array<u32>;
@group(0) @binding(3) var<uniform> params : Params;
var<workgroup> tile : array<u32, 256>;
@compute @workgroup_size(256)
fn main(@builtin(workgroup_id) wid : vec3<u32>, @builtin(num_workgroups) nwg : vec3<u32>,
        @builtin(local_invocation_index) t : u32) {
    let b = wid.x + wid.y * nwg.x;
    let i = b * 256u + t;
    var v = 0u;
    if (i < params.n) {
        v = src[i];
    }
    tile[t] = v;
    workgroupBarrier();
    for (var s = 1u; s < 256u; s = s << 1u) {
        var add = 0u;
        if (t >= s) {
            add = tile[t - s];
        }
        workgroupBarrier();
        tile[t] = tile[t] + add;
        workgroupBarrier();
    }
    if (i < params.n) {
        dst[i + 1u] = tile[t];
    }
    if (i == 0u) {
        dst[0] = 0u;
    }
    if (t == 255u && b < params.blocks) {
        sums[b] = tile[255];
    }
}
)WGSL";
//=============================================================================
static const char* SCAN_ADD_WGSL = R"WGSL(
struct Params { n : u32, p1 : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read_write> dst : array<u32>;
@group(0) @binding(1) var<storage, read> offsets : array<u32>;
@group(0) @binding(2) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i >= params.n) {
        return;
    }
    dst[i + 1u] = dst[i + 1u] + offsets[i / 256u];
}
)WGSL";
//=============================================================================
static void
exclusiveScan(WGPUBuffer input, WGPUBuffer output, uint32_t n)
{
    uint32_t blocks = (n + 255u) / 256u;
    std::unique_ptr<GpuArrayObject> sums(allocateIndices(blocks, false));
    uint32_t params[4] = { n, blocks, 0, 0 };
    GpuDispatchKernel(sparsePipeline("scanBlocks", SCAN_BLOCKS_WGSL),
        { input, output, sums->buffer() }, params, 4, std::max<uint32_t>(blocks, 1u), 1);
    if (blocks > 1u) {
        std::unique_ptr<GpuArrayObject> offsets(allocateIndices(blocks + 1u, false));
        exclusiveScan(sums->buffer(), offsets->buffer(), blocks);
        uint32_t addParams[4] = { n, 0, 0, 0 };
        GpuDispatchKernel(sparsePipeline("scanAdd", SCAN_ADD_WGSL), { output, offsets->buffer() },
            addParams, 4, groupsFor(n), 1);
    }
}
//=============================================================================
// keeps the entries in use whose value is not zero (NaN stays)
static const char* PRUNE_FLAGS_WGSL = R"WGSL(
struct Params { capacity : u32, rows : u32, complex : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> vals : array<f32>;
@group(0) @binding(2) var<storage, read_write> flags : array<u32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let e = gid.x;
    if (e >= params.capacity) {
        return;
    }
    var keep = 0u;
    if (e < rowStart[params.rows]) {
        if (params.complex == 1u) {
            keep = select(0u, 1u, vals[2u * e] != 0.0 || vals[2u * e + 1u] != 0.0);
        } else {
            keep = select(0u, 1u, vals[e] != 0.0);
        }
    }
    flags[e] = keep;
}
)WGSL";
//=============================================================================
static const char* PRUNE_SCATTER_WGSL = R"WGSL(
struct Params { capacity : u32, rows : u32, complex : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> column : array<u32>;
@group(0) @binding(2) var<storage, read> vals : array<f32>;
@group(0) @binding(3) var<storage, read> pos : array<u32>;
@group(0) @binding(4) var<storage, read_write> newRowStart : array<u32>;
@group(0) @binding(5) var<storage, read_write> newColumn : array<u32>;
@group(0) @binding(6) var<storage, read_write> newVals : array<f32>;
@group(0) @binding(7) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i <= params.rows) {
        newRowStart[i] = pos[rowStart[i]];
    }
    if (i < params.capacity) {
        let p = pos[i];
        if (pos[i + 1u] > p) {
            newColumn[p] = column[i];
            if (params.complex == 1u) {
                newVals[2u * p] = vals[2u * i];
                newVals[2u * p + 1u] = vals[2u * i + 1u];
            } else {
                newVals[p] = vals[i];
            }
        }
    }
}
)WGSL";
//=============================================================================
// keeps the entries whose flag is 1 (a flag is 0 past the entries in use, and for an entry
// between rows); shrink reads the count back and sizes the new buffers to it
static std::shared_ptr<GpuSparseData>
compactEntries(const std::shared_ptr<GpuSparseData>& data, GpuArrayObject* flags, bool shrink)
{
    bool complex = data->values->isComplex();
    uint32_t capacity = data->capacity;
    uint32_t rows = (uint32_t)data->rows;
    std::unique_ptr<GpuArrayObject> pos(allocateIndices((indexType)capacity + 1, false));
    exclusiveScan(flags->buffer(), pos->buffer(), capacity);
    auto result = std::make_shared<GpuSparseData>();
    result->rows = data->rows;
    result->columns = data->columns;
    result->capacity = capacity;
    if (shrink && capacity > SMALL_SPARSE_ENTRIES) {
        result->count = readIndex(pos.get(), capacity);
        result->capacity = std::max<uint32_t>((uint32_t)result->count, 1u);
    }
    result->rowStart.reset(allocateIndices((indexType)rows + 1, false));
    bool zero = result->capacity != capacity;
    result->column.reset(allocateIndices(result->capacity, zero));
    result->values.reset(
        allocateValues(result->capacity, data->values->underlyingType(), complex, zero));
    uint32_t params[4] = { capacity, rows, complex ? 1u : 0u, 0 };
    GpuDispatchKernel(sparsePipeline("pruneScatter", PRUNE_SCATTER_WGSL),
        { data->rowStart->buffer(), data->column->buffer(), data->values->buffer(), pos->buffer(),
            result->rowStart->buffer(), result->column->buffer(), result->values->buffer() },
        params, 4, groupsFor(std::max<uint64_t>(capacity, (uint64_t)rows + 1u)), 1);
    return result;
}
//=============================================================================
static std::shared_ptr<GpuSparseData>
pruneZeros(const std::shared_ptr<GpuSparseData>& data)
{
    bool complex = data->values->isComplex();
    uint32_t capacity = data->capacity;
    uint32_t rows = (uint32_t)data->rows;
    std::unique_ptr<GpuArrayObject> flags(allocateIndices(capacity, false));
    uint32_t params[4] = { capacity, rows, complex ? 1u : 0u, 0 };
    GpuDispatchKernel(sparsePipeline("pruneFlags", PRUNE_FLAGS_WGSL),
        { data->rowStart->buffer(), data->values->buffer(), flags->buffer() }, params, 4,
        groupsFor(capacity), 1);
    return compactEntries(data, flags.get(), false);
}
//=============================================================================
// host sparse to rows
//=============================================================================
static void
pushValue(std::vector<float>& values, double v)
{
    values.push_back((float)v);
}
//=============================================================================
static void
pushValue(std::vector<float>& values, const std::complex<double>& v)
{
    values.push_back((float)v.real());
    values.push_back((float)v.imag());
}
//=============================================================================
static void
pushValue(std::vector<float>& values, logical v)
{
    values.push_back(v ? 1.0f : 0.0f);
}
//=============================================================================
template <class T>
static void
hostRows(const ArrayOf& host, std::vector<uint32_t>& starts, std::vector<uint32_t>& columns,
    std::vector<float>& values)
{
    indexType m = host.rows();
    starts.assign(m + 1, 0u);
    const auto* matrix
        = static_cast<const Eigen::SparseMatrix<T, 0, signedIndexType>*>(host.sparseDataPointer());
    if (matrix == nullptr || matrix->nonZeros() == 0) {
        return;
    }
    Eigen::SparseMatrix<T, Eigen::RowMajor, signedIndexType> byRows(*matrix);
    byRows.makeCompressed();
    for (indexType r = 0; r <= m; ++r) {
        starts[r] = (uint32_t)byRows.outerIndexPtr()[r];
    }
    indexType count = (indexType)byRows.nonZeros();
    columns.resize(count);
    values.reserve(count * 2);
    for (indexType e = 0; e < count; ++e) {
        columns[e] = (uint32_t)byRows.innerIndexPtr()[e];
        pushValue(values, byRows.valuePtr()[e]);
    }
}
//=============================================================================
// the double policy (warn, silent, error) applies to the values of a sparse matrix too
template <class T>
static void
checkSparseValues(const ArrayOf& host, NelsonType denseClass)
{
    const auto* matrix
        = static_cast<const Eigen::SparseMatrix<T, 0, signedIndexType>*>(host.sparseDataPointer());
    if (matrix == nullptr || matrix->nonZeros() == 0) {
        return;
    }
    indexType count = (indexType)matrix->nonZeros();
    T* copied = (T*)ArrayOf::allocateArrayOf(denseClass, count);
    std::copy(matrix->valuePtr(), matrix->valuePtr() + count, copied);
    GpuCheckDoubleToSingle(ArrayOf(denseClass, Dimensions(count, 1), copied));
}
//=============================================================================
ArrayOf
GpuUploadSparse(const ArrayOf& hostSparse)
{
    checkDevice();
    NelsonType hostClass = hostSparse.dataClass();
    if (hostClass != NLS_DOUBLE && hostClass != NLS_DCOMPLEX && hostClass != NLS_LOGICAL) {
        Error(L"Nelson:gpuArray:invalidInputType", L"gpuArray: numeric or logical input expected.");
    }
    indexType m = hostSparse.rows();
    indexType n = hostSparse.columns();
    if (m >= 0xFFFFFFFFu || n >= 0xFFFFFFFFu) {
        Error(L"Nelson:gpuArray:sparseTooLarge",
            L"gpuArray: a sparse matrix needs fewer than 2^32 rows and columns.");
    }
    std::vector<uint32_t> starts, columns;
    std::vector<float> values;
    bool complex = (hostClass == NLS_DCOMPLEX);
    std::string type = (hostClass == NLS_LOGICAL) ? "logical" : "single";
    if (hostClass == NLS_LOGICAL) {
        hostRows<logical>(hostSparse, starts, columns, values);
    } else if (complex) {
        checkSparseValues<std::complex<double>>(hostSparse, NLS_DCOMPLEX);
        hostRows<std::complex<double>>(hostSparse, starts, columns, values);
    } else {
        checkSparseValues<double>(hostSparse, NLS_DOUBLE);
        hostRows<double>(hostSparse, starts, columns, values);
    }
    auto data = std::make_shared<GpuSparseData>();
    data->rows = m;
    data->columns = n;
    data->count = (int64_t)columns.size();
    data->capacity = (uint32_t)std::max<size_t>(columns.size(), 1);
    data->rowStart.reset(allocateIndices(m + 1, false));
    data->column.reset(allocateIndices(data->capacity, true));
    data->values.reset(allocateValues(data->capacity, type, complex, true));
    GpuContext* context = GpuContext::getInstance();
    wgpuQueueWriteBuffer(context->queue(), data->rowStart->buffer(), 0, starts.data(),
        starts.size() * sizeof(uint32_t));
    if (!columns.empty()) {
        wgpuQueueWriteBuffer(context->queue(), data->column->buffer(), 0, columns.data(),
            columns.size() * sizeof(uint32_t));
        wgpuQueueWriteBuffer(context->queue(), data->values->buffer(), 0, values.data(),
            values.size() * sizeof(float));
    }
    return wrapSparse(data, type, complex);
}
//=============================================================================
uint32_t
GpuSparseCount(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    if (data->count < 0) {
        data->count = readIndex(data->rowStart.get(), data->rows);
    }
    return (uint32_t)data->count;
}
//=============================================================================
template <class T>
static ArrayOf
hostFromRows(NelsonType hostClass, indexType m, indexType n, const uint32_t* starts,
    const uint32_t* columns, const T* values, indexType count)
{
    Eigen::SparseMatrix<T, Eigen::RowMajor, signedIndexType> byRows(m, n);
    byRows.resizeNonZeros(count);
    for (indexType r = 0; r <= m; ++r) {
        byRows.outerIndexPtr()[r] = (signedIndexType)starts[r];
    }
    for (indexType e = 0; e < count; ++e) {
        byRows.innerIndexPtr()[e] = (signedIndexType)columns[e];
        byRows.valuePtr()[e] = values[e];
    }
    auto* byColumns = new Eigen::SparseMatrix<T, 0, signedIndexType>(byRows);
    byColumns->makeCompressed();
    return ArrayOf(hostClass, Dimensions(m, n), (void*)byColumns, true);
}
//=============================================================================
ArrayOf
GpuGatherSparse(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    uint32_t count = GpuSparseCount(sparse);
    ArrayOf starts = GatherGpuArray(data->rowStart.get());
    ArrayOf columns = GatherGpuArray(data->column.get());
    ArrayOf values = GatherGpuArray(data->values.get());
    const uint32_t* startPtr = static_cast<const uint32_t*>(starts.dataPointer());
    const uint32_t* columnPtr = static_cast<const uint32_t*>(columns.dataPointer());
    indexType m = data->rows;
    indexType n = data->columns;
    if (sparse->isLogical()) {
        const logical* v = static_cast<const logical*>(values.dataPointer());
        return hostFromRows<logical>(NLS_LOGICAL, m, n, startPtr, columnPtr, v, count);
    }
    const float* v = static_cast<const float*>(values.dataPointer());
    if (sparse->isComplex()) {
        std::vector<std::complex<double>> converted(count);
        for (uint32_t e = 0; e < count; ++e) {
            converted[e] = std::complex<double>(v[2 * e], v[2 * e + 1]);
        }
        return hostFromRows<std::complex<double>>(
            NLS_DCOMPLEX, m, n, startPtr, columnPtr, converted.data(), count);
    }
    std::vector<double> converted(v, v + count);
    return hostFromRows<double>(NLS_DOUBLE, m, n, startPtr, columnPtr, converted.data(), count);
}
//=============================================================================
// dense to sparse: the elements are numbered by rows (r * n + c) so that a scan of the nonzero
// flags gives each entry its place
//=============================================================================
static const char* DENSE_FLAGS_WGSL = R"WGSL(
struct Params { m : u32, n : u32, complex : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> x : array<f32>;
@group(0) @binding(1) var<storage, read_write> flags : array<u32>;
@group(0) @binding(2) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i >= params.m * params.n) {
        return;
    }
    let src = (i % params.n) * params.m + i / params.n;
    if (params.complex == 1u) {
        flags[i] = select(0u, 1u, x[2u * src] != 0.0 || x[2u * src + 1u] != 0.0);
    } else {
        flags[i] = select(0u, 1u, x[src] != 0.0);
    }
}
)WGSL";
//=============================================================================
static const char* DENSE_SCATTER_WGSL = R"WGSL(
struct Params { m : u32, n : u32, complex : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> x : array<f32>;
@group(0) @binding(1) var<storage, read> pos : array<u32>;
@group(0) @binding(2) var<storage, read_write> rowStart : array<u32>;
@group(0) @binding(3) var<storage, read_write> column : array<u32>;
@group(0) @binding(4) var<storage, read_write> vals : array<f32>;
@group(0) @binding(5) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    let total = params.m * params.n;
    if (i == 0u) {
        rowStart[params.m] = pos[total];
    }
    if (i >= total) {
        return;
    }
    let r = i / params.n;
    let c = i % params.n;
    let p = pos[i];
    if (c == 0u) {
        rowStart[r] = p;
    }
    if (pos[i + 1u] > p) {
        column[p] = c;
        let src = c * params.m + r;
        if (params.complex == 1u) {
            vals[2u * p] = x[2u * src];
            vals[2u * p + 1u] = x[2u * src + 1u];
        } else {
            vals[p] = x[src];
        }
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuDenseToSparse(GpuArrayObject* dense)
{
    checkDevice();
    if (dense == nullptr || !dense->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    Dimensions dims = dense->dimensions();
    if (!dims.is2D()) {
        Error(L"Nelson:sparse:inputNot2D", L"Input must be 2-D.");
    }
    std::string type = dense->underlyingType();
    if (dense->isRawIntStorage() || (type != "single" && type != "logical")) {
        Error(L"Nelson:gpuArray:sparseClass",
            L"gpuArray: a sparse gpuArray holds single, complex or logical values.");
    }
    uint64_t m = dims.rows();
    uint64_t n = dims.columns();
    if (m * n >= 0xFFFFFFFFull) {
        Error(L"Nelson:gpuArray:sparseTooLarge",
            L"gpuArray: a sparse matrix needs fewer than 2^32 rows and columns.");
    }
    bool complex = dense->isComplex();
    uint32_t total = (uint32_t)(m * n);
    auto data = std::make_shared<GpuSparseData>();
    data->rows = (indexType)m;
    data->columns = (indexType)n;
    if (total == 0) {
        data->count = 0;
        data->capacity = 1;
        data->rowStart.reset(allocateIndices((indexType)m + 1, true));
        data->column.reset(allocateIndices(1, true));
        data->values.reset(allocateValues(1, type, complex, true));
        return wrapSparse(data, type, complex);
    }
    std::unique_ptr<GpuArrayObject> flags(allocateIndices(total, false));
    std::unique_ptr<GpuArrayObject> pos(allocateIndices((indexType)total + 1, false));
    uint32_t params[4] = { (uint32_t)m, (uint32_t)n, complex ? 1u : 0u, 0 };
    GpuDispatchKernel(sparsePipeline("denseFlags", DENSE_FLAGS_WGSL),
        { dense->buffer(), flags->buffer() }, params, 4, groupsFor(total), 1);
    exclusiveScan(flags->buffer(), pos->buffer(), total);
    if (total <= SMALL_SPARSE_ENTRIES) {
        data->count = -1;
        data->capacity = total;
    } else {
        uint32_t count = readIndex(pos.get(), total);
        data->count = count;
        data->capacity = std::max<uint32_t>(count, 1u);
    }
    data->rowStart.reset(allocateIndices((indexType)m + 1, false));
    data->column.reset(allocateIndices(data->capacity, true));
    data->values.reset(allocateValues(data->capacity, type, complex, true));
    GpuDispatchKernel(sparsePipeline("denseScatter", DENSE_SCATTER_WGSL),
        { dense->buffer(), pos->buffer(), data->rowStart->buffer(), data->column->buffer(),
            data->values->buffer() },
        params, 4, groupsFor(total), 1);
    return wrapSparse(data, type, complex);
}
//=============================================================================
static const char* TO_DENSE_WGSL = R"WGSL(
struct Params { rows : u32, complex : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> column : array<u32>;
@group(0) @binding(2) var<storage, read> vals : array<f32>;
@group(0) @binding(3) var<storage, read_write> y : array<f32>;
@group(0) @binding(4) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    for (var e = rowStart[r]; e < rowStart[r + 1u]; e = e + 1u) {
        let d = column[e] * params.rows + r;
        if (params.complex == 1u) {
            y[2u * d] = vals[2u * e];
            y[2u * d + 1u] = vals[2u * e + 1u];
        } else {
            y[d] = vals[e];
        }
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseToDense(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    GpuArrayObject* output = AllocateGpuArray(
        Dimensions(data->rows, data->columns), sparse->underlyingType(), sparse->isComplex());
    ArrayOf result = ArrayOf::handle(output);
    if (data->rows > 0 && data->columns > 0) {
        uint32_t params[4] = { (uint32_t)data->rows, sparse->isComplex() ? 1u : 0u, 0, 0 };
        GpuDispatchKernel(sparsePipeline("toDense", TO_DENSE_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), data->values->buffer(),
                output->buffer() },
            params, 4, groupsFor(data->rows), 1);
    }
    return result;
}
//=============================================================================
// transpose: count the entries of each column, scan the counts, place every entry, then sort
// each new row by its column (the places are taken in any order)
//=============================================================================
static const char* COUNT_COLUMNS_WGSL = R"WGSL(
struct Params { capacity : u32, rows : u32, cols : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> column : array<u32>;
@group(0) @binding(2) var<storage, read_write> counts : array<atomic<u32>>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let e = gid.x;
    if (e >= params.capacity || e >= rowStart[params.rows]) {
        return;
    }
    let k = atomicAdd(&counts[column[e]], 1u) + 1u;
    atomicMax(&counts[params.cols], k);
}
)WGSL";
//=============================================================================
static const char* PLACE_WGSL = R"WGSL(
struct Params { rows : u32, complex : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> column : array<u32>;
@group(0) @binding(2) var<storage, read> vals : array<f32>;
@group(0) @binding(3) var<storage, read> tStart : array<u32>;
@group(0) @binding(4) var<storage, read_write> fill : array<atomic<u32>>;
@group(0) @binding(5) var<storage, read_write> tColumn : array<u32>;
@group(0) @binding(6) var<storage, read_write> tVals : array<f32>;
@group(0) @binding(7) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    for (var e = rowStart[r]; e < rowStart[r + 1u]; e = e + 1u) {
        let c = column[e];
        let p = tStart[c] + atomicAdd(&fill[c], 1u);
        tColumn[p] = r;
        if (params.complex == 1u) {
            tVals[2u * p] = vals[2u * e];
            tVals[2u * p + 1u] = vals[2u * e + 1u];
        } else {
            tVals[p] = vals[e];
        }
    }
}
)WGSL";
//=============================================================================
static const char* SORT_ROWS_WGSL = R"WGSL(
struct Params { rows : u32, complex : u32, limit : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> tStart : array<u32>;
@group(0) @binding(1) var<storage, read_write> tColumn : array<u32>;
@group(0) @binding(2) var<storage, read_write> tVals : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    let a = tStart[r];
    let b = tStart[r + 1u];
    if (b - a > params.limit) {
        return;
    }
    for (var i = a + 1u; i < b; i = i + 1u) {
        let key = tColumn[i];
        var v = vec2<f32>(0.0, 0.0);
        if (params.complex == 1u) {
            v = vec2<f32>(tVals[2u * i], tVals[2u * i + 1u]);
        } else {
            v.x = tVals[i];
        }
        var j = i;
        loop {
            if (j <= a) {
                break;
            }
            let previous = tColumn[j - 1u];
            if (previous <= key) {
                break;
            }
            tColumn[j] = previous;
            if (params.complex == 1u) {
                tVals[2u * j] = tVals[2u * j - 2u];
                tVals[2u * j + 1u] = tVals[2u * j - 1u];
            } else {
                tVals[j] = tVals[j - 1u];
            }
            j = j - 1u;
        }
        tColumn[j] = key;
        if (params.complex == 1u) {
            tVals[2u * j] = v.x;
            tVals[2u * j + 1u] = v.y;
        } else {
            tVals[j] = v.x;
        }
    }
}
)WGSL";
//=============================================================================
// rows longer than SORTED_ROW_LIMIT: one workgroup sorts a row in place (bitonic network whose
// first step of each stage mirrors the block, so that every comparison sorts upwards and the
// places past the row end, read as +inf, are never touched); a workgroup takes every groups-th row
static const char* SORT_LONG_ROWS_WGSL = R"WGSL(
struct Params { rows : u32, complex : u32, limit : u32, groups : u32 };
@group(0) @binding(0) var<storage, read> tStart : array<u32>;
@group(0) @binding(1) var<storage, read_write> tColumn : array<u32>;
@group(0) @binding(2) var<storage, read_write> tVals : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(workgroup_id) wid : vec3<u32>, @builtin(num_workgroups) nwg : vec3<u32>,
        @builtin(local_invocation_index) t : u32) {
    let g = wid.x + wid.y * nwg.x;
    for (var r = g; r < params.rows; r = r + params.groups) {
        let a = tStart[r];
        let len = tStart[r + 1u] - a;
        if (len > params.limit) {
            var p = 1u;
            loop {
                if (p >= len) {
                    break;
                }
                p = p << 1u;
            }
            for (var k = 2u; k <= p; k = k << 1u) {
                for (var j = k >> 1u; j > 0u; j = j >> 1u) {
                    for (var i = t; i < p; i = i + 256u) {
                        var l = i ^ j;
                        if (j == (k >> 1u)) {
                            l = i ^ (k - 1u);
                        }
                        if (l > i && l < len) {
                            let x = a + i;
                            let y = a + l;
                            let cx = tColumn[x];
                            let cy = tColumn[y];
                            if (cx > cy) {
                                tColumn[x] = cy;
                                tColumn[y] = cx;
                                if (params.complex == 1u) {
                                    let re = tVals[2u * x];
                                    let im = tVals[2u * x + 1u];
                                    tVals[2u * x] = tVals[2u * y];
                                    tVals[2u * x + 1u] = tVals[2u * y + 1u];
                                    tVals[2u * y] = re;
                                    tVals[2u * y + 1u] = im;
                                } else {
                                    let v = tVals[x];
                                    tVals[x] = tVals[y];
                                    tVals[y] = v;
                                }
                            }
                        }
                    }
                    storageBarrier();
                }
            }
        }
    }
}
)WGSL";
//=============================================================================
// sorts the entries of every row by column, whatever the row lengths
static void
sortRows(GpuArrayObject* rowStart, GpuArrayObject* column, GpuArrayObject* values, uint32_t rows,
    bool complex)
{
    if (rows == 0) {
        return;
    }
    uint32_t params[4] = { rows, complex ? 1u : 0u, SORTED_ROW_LIMIT, 0 };
    GpuDispatchKernel(sparsePipeline("sortRows", SORT_ROWS_WGSL),
        { rowStart->buffer(), column->buffer(), values->buffer() }, params, 4, groupsFor(rows), 1);
    uint32_t groups = std::min<uint32_t>(rows, 1024u);
    uint32_t longParams[4] = { rows, complex ? 1u : 0u, SORTED_ROW_LIMIT, groups };
    GpuDispatchKernel(sparsePipeline("sortLongRows", SORT_LONG_ROWS_WGSL),
        { rowStart->buffer(), column->buffer(), values->buffer() }, longParams, 4, groups, 1);
}
//=============================================================================
static std::shared_ptr<GpuSparseData>
transposedRows(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    if (data->transposed != nullptr) {
        return data->transposed;
    }
    std::shared_ptr<GpuSparseData> origin = data->transposeOf.lock();
    if (origin != nullptr) {
        return origin;
    }
    bool complex = sparse->isComplex();
    uint32_t rows = (uint32_t)data->rows;
    uint32_t cols = (uint32_t)data->columns;
    uint32_t capacity = data->capacity;
    std::unique_ptr<GpuArrayObject> counts(allocateIndices((indexType)cols + 1, true));
    uint32_t countParams[4] = { capacity, rows, cols, 0 };
    GpuDispatchKernel(sparsePipeline("countColumns", COUNT_COLUMNS_WGSL),
        { data->rowStart->buffer(), data->column->buffer(), counts->buffer() }, countParams, 4,
        groupsFor(capacity), 1);
    std::shared_ptr<GpuSparseData> result;
    {
        result = std::make_shared<GpuSparseData>();
        result->rows = data->columns;
        result->columns = data->rows;
        result->capacity = capacity;
        result->count = data->count;
        result->rowStart.reset(allocateIndices((indexType)cols + 1, false));
        result->column.reset(allocateIndices(capacity, true));
        result->values.reset(allocateValues(capacity, sparse->underlyingType(), complex, true));
        exclusiveScan(counts->buffer(), result->rowStart->buffer(), cols);
        std::unique_ptr<GpuArrayObject> fill(allocateIndices(cols, true));
        uint32_t placeParams[4] = { rows, complex ? 1u : 0u, 0, 0 };
        GpuDispatchKernel(sparsePipeline("place", PLACE_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), data->values->buffer(),
                result->rowStart->buffer(), fill->buffer(), result->column->buffer(),
                result->values->buffer() },
            placeParams, 4, groupsFor(rows), 1);
        sortRows(result->rowStart.get(), result->column.get(), result->values.get(), cols, complex);
    }
    result->transposeOf = data;
    data->transposed = result;
    return result;
}
//=============================================================================
static const char* CONJUGATE_WGSL = R"WGSL(
struct Params { capacity : u32, p1 : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> vals : array<f32>;
@group(0) @binding(1) var<storage, read_write> out : array<f32>;
@group(0) @binding(2) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let e = gid.x;
    if (e >= params.capacity) {
        return;
    }
    out[2u * e] = vals[2u * e];
    out[2u * e + 1u] = -vals[2u * e + 1u];
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseTranspose(GpuArrayObject* sparse, bool conjugate)
{
    std::shared_ptr<GpuSparseData> transposed = transposedRows(sparse);
    if (!conjugate || !sparse->isComplex()) {
        return wrapSparse(transposed, sparse->underlyingType(), sparse->isComplex());
    }
    auto result = std::make_shared<GpuSparseData>(*transposed);
    result->transposed.reset();
    result->transposeOf.reset();
    result->values.reset(allocateValues(result->capacity, sparse->underlyingType(), true, false));
    uint32_t params[4] = { result->capacity, 0, 0, 0 };
    GpuDispatchKernel(sparsePipeline("conjugate", CONJUGATE_WGSL),
        { transposed->values->buffer(), result->values->buffer() }, params, 4,
        groupsFor(result->capacity), 1);
    return wrapSparse(result, sparse->underlyingType(), true);
}
//=============================================================================
// S * X: one thread per row and column of X, or one workgroup per row for long rows
//=============================================================================
static const char* TIMES_BINDINGS_WGSL = R"WGSL(
struct Params { rows : u32, rhs : u32, xRows : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> column : array<u32>;
@group(0) @binding(2) var<storage, read> vals : array<f32>;
@group(0) @binding(3) var<storage, read> x : array<f32>;
@group(0) @binding(4) var<storage, read_write> y : array<f32>;
@group(0) @binding(5) var<uniform> params : Params;
)WGSL";
//=============================================================================
static std::string
timesThreadWgsl(bool sparseComplex, bool denseComplex)
{
    bool complex = sparseComplex || denseComplex;
    std::string s = TIMES_BINDINGS_WGSL;
    if (complex) {
        s += complexReaders(sparseComplex, denseComplex);
    }
    s += "@compute @workgroup_size(256)\n"
         "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {\n"
         "    let i = gid.x;\n"
         "    if (i >= params.rows * params.rhs) {\n"
         "        return;\n"
         "    }\n"
         "    let r = i % params.rows;\n"
         "    let base = (i / params.rows) * params.xRows;\n"
         "    let stop = rowStart[r + 1u];\n";
    if (complex) {
        s += "    var acc = vec2<f32>(0.0, 0.0);\n"
             "    for (var e = rowStart[r]; e < stop; e = e + 1u) {\n"
             "        acc = acc + cmul(sv(e), xv(base + column[e]));\n"
             "    }\n"
             "    y[2u * i] = acc.x;\n"
             "    y[2u * i + 1u] = acc.y;\n}\n";
    } else {
        s += "    var acc : f32 = 0.0;\n"
             "    for (var e = rowStart[r]; e < stop; e = e + 1u) {\n"
             "        acc = acc + vals[e] * x[base + column[e]];\n"
             "    }\n"
             "    y[i] = acc;\n}\n";
    }
    return s;
}
//=============================================================================
static std::string
timesGroupWgsl(bool sparseComplex, bool denseComplex)
{
    bool complex = sparseComplex || denseComplex;
    std::string s = TIMES_BINDINGS_WGSL;
    s += complexReaders(sparseComplex, denseComplex);
    s += "var<workgroup> partial : array<vec2<f32>, 64>;\n"
         "@compute @workgroup_size(64)\n"
         "fn main(@builtin(workgroup_id) wid : vec3<u32>,\n"
         "        @builtin(num_workgroups) nwg : vec3<u32>,\n"
         "        @builtin(local_invocation_index) t : u32) {\n"
         "    let w = wid.x + wid.y * nwg.x;\n"
         "    let active = w < params.rows * params.rhs;\n"
         "    var acc = vec2<f32>(0.0, 0.0);\n"
         "    if (active) {\n"
         "        let r = w % params.rows;\n"
         "        let base = (w / params.rows) * params.xRows;\n"
         "        let stop = rowStart[r + 1u];\n"
         "        for (var e = rowStart[r] + t; e < stop; e = e + 64u) {\n"
         "            acc = acc + cmul(sv(e), xv(base + column[e]));\n"
         "        }\n"
         "    }\n"
         "    partial[t] = acc;\n"
         "    workgroupBarrier();\n"
         "    for (var s = 32u; s > 0u; s = s >> 1u) {\n"
         "        if (t < s) {\n"
         "            partial[t] = partial[t] + partial[t + s];\n"
         "        }\n"
         "        workgroupBarrier();\n"
         "    }\n"
         "    if (active && t == 0u) {\n";
    if (complex) {
        s += "        y[2u * w] = partial[0].x;\n"
             "        y[2u * w + 1u] = partial[0].y;\n";
    } else {
        s += "        y[w] = partial[0].x;\n";
    }
    s += "    }\n}\n";
    return s;
}
//=============================================================================
ArrayOf
GpuSparseTimesDense(GpuArrayObject* sparse, GpuArrayObject* dense)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    if (dense == nullptr || !dense->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    Dimensions dims = dense->dimensions();
    if (!dims.is2D()) {
        Error(L"Nelson:mtimes:inputsNot2D",
            L"Inputs must be 2-D, or at least one input must be scalar.");
    }
    if (dense->isRawIntStorage()) {
        Error(L"Nelson:mtimes:integerRequiresScalar",
            L"Integer matrix multiplication requires at least one scalar operand.");
    }
    if ((indexType)dims.rows() != data->columns) {
        Error(L"Nelson:innerdim", L"Incorrect dimensions for matrix multiplication.");
    }
    bool sparseComplex = sparse->isComplex();
    bool denseComplex = dense->isComplex();
    bool complex = sparseComplex || denseComplex;
    uint32_t rows = (uint32_t)data->rows;
    uint32_t rhs = (uint32_t)dims.columns();
    GpuArrayObject* output
        = AllocateGpuArrayForOverwrite(Dimensions(data->rows, dims.columns()), "single", complex);
    ArrayOf result = ArrayOf::handle(output);
    if ((uint64_t)rows * rhs == 0) {
        return result;
    }
    uint32_t params[4] = { rows, rhs, (uint32_t)dims.rows(), 0 };
    std::string flavour = std::string(sparseComplex ? "c" : "r") + (denseComplex ? "c" : "r");
    std::vector<WGPUBuffer> buffers = { data->rowStart->buffer(), data->column->buffer(),
        data->values->buffer(), dense->buffer(), output->buffer() };
    bool longRows = rows > 0 && (data->capacity / rows) >= SHARED_ROW_LENGTH;
    if (longRows) {
        GpuDispatchKernel(
            sparsePipeline("timesGroup" + flavour, timesGroupWgsl(sparseComplex, denseComplex)),
            buffers, params, 4, rows * rhs, 1);
    } else {
        GpuDispatchKernel(
            sparsePipeline("timesThread" + flavour, timesThreadWgsl(sparseComplex, denseComplex)),
            buffers, params, 4, groupsFor((uint64_t)rows * rhs), 1);
    }
    return result;
}
//=============================================================================
GpuArrayObject*
GpuSparseValuesView(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    return GpuArrayObject::view(data->values.get(), Dimensions(data->capacity, 1));
}
//=============================================================================
ArrayOf
GpuSparseWithValues(GpuArrayObject* sparse, GpuArrayObject* values, bool prune)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    if (values == nullptr || values->isSparse()
        || values->dimensions().elementCount() != data->capacity) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (values->isRawIntStorage()) {
        Error(L"Nelson:gpuArray:sparseClass",
            L"gpuArray: a sparse gpuArray holds single, complex or logical values.");
    }
    auto result = std::make_shared<GpuSparseData>();
    result->rows = data->rows;
    result->columns = data->columns;
    result->capacity = data->capacity;
    result->count = data->count;
    result->rowStart = data->rowStart;
    result->column = data->column;
    result->values.reset(GpuArrayObject::view(values, Dimensions(data->capacity, 1)));
    std::string type = values->underlyingType();
    if (type != "logical") {
        type = "single";
    }
    if (prune) {
        result = pruneZeros(result);
    }
    return wrapSparse(result, type, values->isComplex());
}
//=============================================================================
static const char* ROW_SUMS_WGSL = R"WGSL(
struct Params { rows : u32, complex : u32, absolute : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> vals : array<f32>;
@group(0) @binding(2) var<storage, read_write> y : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    var acc = vec2<f32>(0.0, 0.0);
    for (var e = rowStart[r]; e < rowStart[r + 1u]; e = e + 1u) {
        var v = vec2<f32>(vals[e], 0.0);
        if (params.complex == 1u) {
            v = vec2<f32>(vals[2u * e], vals[2u * e + 1u]);
        }
        if (params.absolute == 1u) {
            acc.x = acc.x + length(v);
        } else {
            acc = acc + v;
        }
    }
    if (params.complex == 1u && params.absolute == 0u) {
        y[2u * r] = acc.x;
        y[2u * r + 1u] = acc.y;
    } else {
        y[r] = acc.x;
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseSum(GpuArrayObject* sparse, int dim, bool absolute)
{
    std::shared_ptr<GpuSparseData> data = (dim == 1) ? transposedRows(sparse) : sparseData(sparse);
    bool complexOut = sparse->isComplex() && !absolute;
    uint32_t lanes = (uint32_t)data->rows;
    Dimensions outDims = (dim == 1) ? Dimensions(1, lanes) : Dimensions(lanes, 1);
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(outDims, "single", complexOut);
    ArrayOf result = ArrayOf::handle(output);
    if (lanes > 0) {
        uint32_t params[4] = { lanes, sparse->isComplex() ? 1u : 0u, absolute ? 1u : 0u, 0 };
        GpuDispatchKernel(sparsePipeline("rowSums", ROW_SUMS_WGSL),
            { data->rowStart->buffer(), data->values->buffer(), output->buffer() }, params, 4,
            groupsFor(lanes), 1);
    }
    return result;
}
//=============================================================================
static const char* SQUARES_WGSL = R"WGSL(
struct Params { capacity : u32, rows : u32, complex : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> vals : array<f32>;
@group(0) @binding(2) var<storage, read_write> y : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let e = gid.x;
    if (e >= params.capacity) {
        return;
    }
    var s : f32 = 0.0;
    if (e < rowStart[params.rows]) {
        if (params.complex == 1u) {
            s = vals[2u * e] * vals[2u * e] + vals[2u * e + 1u] * vals[2u * e + 1u];
        } else {
            s = vals[e] * vals[e];
        }
    }
    y[e] = s;
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseSquaredValues(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(Dimensions(data->capacity, 1));
    ArrayOf result = ArrayOf::handle(output);
    uint32_t params[4] = { data->capacity, (uint32_t)data->rows, sparse->isComplex() ? 1u : 0u, 0 };
    GpuDispatchKernel(sparsePipeline("squares", SQUARES_WGSL),
        { data->rowStart->buffer(), data->values->buffer(), output->buffer() }, params, 4,
        groupsFor(data->capacity), 1);
    return result;
}
//=============================================================================
static const char* DIAGONAL_WGSL = R"WGSL(
struct Params { len : u32, rowOffset : u32, colOffset : u32, complex : u32 };
@group(0) @binding(0) var<storage, read> rowStart : array<u32>;
@group(0) @binding(1) var<storage, read> column : array<u32>;
@group(0) @binding(2) var<storage, read> vals : array<f32>;
@group(0) @binding(3) var<storage, read_write> y : array<f32>;
@group(0) @binding(4) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i >= params.len) {
        return;
    }
    let r = i + params.rowOffset;
    let c = i + params.colOffset;
    var v = vec2<f32>(0.0, 0.0);
    for (var e = rowStart[r]; e < rowStart[r + 1u]; e = e + 1u) {
        if (column[e] == c) {
            if (params.complex == 1u) {
                v = vec2<f32>(vals[2u * e], vals[2u * e + 1u]);
            } else {
                v.x = vals[e];
            }
            break;
        }
    }
    if (params.complex == 1u) {
        y[2u * i] = v.x;
        y[2u * i + 1u] = v.y;
    } else {
        y[i] = v.x;
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseDiagonal(GpuArrayObject* sparse, int64_t k)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    int64_t m = (int64_t)data->rows;
    int64_t n = (int64_t)data->columns;
    int64_t len = (k >= 0) ? std::min(m, n - k) : std::min(m + k, n);
    len = std::max<int64_t>(len, 0);
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(
        Dimensions((indexType)len, 1), sparse->underlyingType(), sparse->isComplex());
    ArrayOf result = ArrayOf::handle(output);
    if (len > 0) {
        uint32_t params[4] = { (uint32_t)len, (uint32_t)(k < 0 ? -k : 0), (uint32_t)(k > 0 ? k : 0),
            sparse->isComplex() ? 1u : 0u };
        GpuDispatchKernel(sparsePipeline("diagonal", DIAGONAL_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), data->values->buffer(),
                output->buffer() },
            params, 4, groupsFor((uint64_t)len), 1);
    }
    return result;
}
//=============================================================================
ArrayOf
GpuSparseNonzeros(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> transposed = transposedRows(sparse);
    uint32_t count = GpuSparseCount(sparse);
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(
        Dimensions(count, 1), sparse->underlyingType(), sparse->isComplex());
    ArrayOf result = ArrayOf::handle(output);
    copyBuffer(transposed->values->buffer(), output->buffer(),
        (uint64_t)count * (sparse->isComplex() ? 2u : 1u) * sizeof(float));
    return result;
}
//=============================================================================
static const char* FIND_WGSL = R"WGSL(
struct Params { rows : u32, m : u32, pairs : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> tStart : array<u32>;
@group(0) @binding(1) var<storage, read> tColumn : array<u32>;
@group(0) @binding(2) var<storage, read_write> first : array<f32>;
@group(0) @binding(3) var<storage, read_write> second : array<f32>;
@group(0) @binding(4) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let c = gid.x;
    if (c >= params.rows) {
        return;
    }
    for (var e = tStart[c]; e < tStart[c + 1u]; e = e + 1u) {
        if (params.pairs == 1u) {
            first[e] = f32(tColumn[e] + 1u);
            second[e] = f32(c + 1u);
        } else {
            first[e] = f32(c * params.m + tColumn[e] + 1u);
        }
    }
}
)WGSL";
//=============================================================================
ArrayOfVector
GpuSparseFind(GpuArrayObject* sparse, int nLhs)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    std::shared_ptr<GpuSparseData> transposed = transposedRows(sparse);
    uint32_t count = GpuSparseCount(sparse);
    // a row vector gives rows, anything else columns
    Dimensions outDims = (data->rows == 1) ? Dimensions(1, count) : Dimensions(count, 1);
    bool pairs = nLhs >= 2;
    GpuArrayObject* first = AllocateGpuArrayForOverwrite(outDims);
    ArrayOfVector outputs;
    outputs << ArrayOf::handle(first);
    std::unique_ptr<GpuArrayObject> unused;
    GpuArrayObject* second = nullptr;
    if (pairs) {
        second = AllocateGpuArrayForOverwrite(outDims);
        outputs << ArrayOf::handle(second);
    } else {
        unused.reset(AllocateGpuArrayForOverwrite(Dimensions(1, 1)));
        second = unused.get();
    }
    if (count > 0) {
        uint32_t params[4]
            = { (uint32_t)transposed->rows, (uint32_t)data->rows, pairs ? 1u : 0u, 0 };
        GpuDispatchKernel(sparsePipeline("find", FIND_WGSL),
            { transposed->rowStart->buffer(), transposed->column->buffer(), first->buffer(),
                second->buffer() },
            params, 4, groupsFor(transposed->rows), 1);
    }
    if (nLhs >= 3) {
        GpuArrayObject* values
            = AllocateGpuArrayForOverwrite(outDims, sparse->underlyingType(), sparse->isComplex());
        outputs << ArrayOf::handle(values);
        copyBuffer(transposed->values->buffer(), values->buffer(),
            (uint64_t)count * (sparse->isComplex() ? 2u : 1u) * sizeof(float));
    }
    return outputs;
}
//=============================================================================
// operations between sparse matrices: the rows of both operands are read through one buffer of
// starts (those of A, then those of B from offB), so that a kernel needs eight storage bindings
// at most
//=============================================================================
static std::shared_ptr<GpuSparseData>
makeData(indexType rows, indexType columns, uint32_t capacity, const std::string& type,
    bool complex, bool zeroFilled)
{
    auto data = std::make_shared<GpuSparseData>();
    data->rows = rows;
    data->columns = columns;
    data->capacity = std::max<uint32_t>(capacity, 1u);
    data->rowStart.reset(allocateIndices(rows + 1, false));
    data->column.reset(allocateIndices(data->capacity, zeroFilled));
    data->values.reset(allocateValues(data->capacity, type, complex, zeroFilled));
    return data;
}
//=============================================================================
static std::shared_ptr<GpuArrayObject>
bothStarts(const std::shared_ptr<GpuSparseData>& a, const std::shared_ptr<GpuSparseData>& b)
{
    uint64_t sizeA = (uint64_t)a->rows + 1u;
    uint64_t sizeB = (uint64_t)b->rows + 1u;
    std::shared_ptr<GpuArrayObject> starts(allocateIndices((indexType)(sizeA + sizeB), false));
    GpuContext* context = GpuContext::getInstance();
    WGPUCommandEncoderDescriptor encoderDesc = WGPU_COMMAND_ENCODER_DESCRIPTOR_INIT;
    WGPUCommandEncoder encoder = wgpuDeviceCreateCommandEncoder(context->device(), &encoderDesc);
    wgpuCommandEncoderCopyBufferToBuffer(
        encoder, a->rowStart->buffer(), 0, starts->buffer(), 0, sizeA * sizeof(uint32_t));
    wgpuCommandEncoderCopyBufferToBuffer(encoder, b->rowStart->buffer(), 0, starts->buffer(),
        sizeA * sizeof(uint32_t), sizeB * sizeof(uint32_t));
    WGPUCommandBufferDescriptor commandDesc = WGPU_COMMAND_BUFFER_DESCRIPTOR_INIT;
    WGPUCommandBuffer commands = wgpuCommandEncoderFinish(encoder, &commandDesc);
    wgpuQueueSubmit(context->queue(), 1, &commands);
    wgpuCommandBufferRelease(commands);
    wgpuCommandEncoderRelease(encoder);
    return starts;
}
//=============================================================================
static const char* PAIR_BINDINGS_WGSL = R"WGSL(
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> colA : array<u32>;
@group(0) @binding(2) var<storage, read> valA : array<f32>;
@group(0) @binding(3) var<storage, read> colB : array<u32>;
@group(0) @binding(4) var<storage, read> valB : array<f32>;
@group(0) @binding(5) var<storage, read_write> rsC : array<u32>;
@group(0) @binding(6) var<storage, read_write> colC : array<u32>;
@group(0) @binding(7) var<storage, read_write> valC : array<f32>;
@group(0) @binding(8) var<uniform> params : Params;
)WGSL";
//=============================================================================
// av(e), bv(e): values of A and B as (re, im); cset(p, v): stores a value of C
static std::string
pairReaders(bool aComplex, bool bComplex, bool cComplex)
{
    std::string s;
    s += aComplex
        ? "fn av(e : u32) -> vec2<f32> { return vec2<f32>(valA[2u * e], valA[2u * e + 1u]); }\n"
        : "fn av(e : u32) -> vec2<f32> { return vec2<f32>(valA[e], 0.0); }\n";
    s += bComplex
        ? "fn bv(e : u32) -> vec2<f32> { return vec2<f32>(valB[2u * e], valB[2u * e + 1u]); }\n"
        : "fn bv(e : u32) -> vec2<f32> { return vec2<f32>(valB[e], 0.0); }\n";
    s += cComplex ? "fn cset(p : u32, v : vec2<f32>) { valC[2u * p] = v.x; valC[2u * p + 1u] = "
                    "v.y; }\n"
                  : "fn cset(p : u32, v : vec2<f32>) { valC[p] = v.x; }\n";
    s += "fn cmul(a : vec2<f32>, b : vec2<f32>) -> vec2<f32> {\n"
         "    return vec2<f32>(a.x * b.x - a.y * b.y, a.x * b.y + a.y * b.x);\n}\n";
    return s;
}
//=============================================================================
static std::string
flavour(bool a, bool b, bool c)
{
    return std::string(a ? "c" : "r") + (b ? "c" : "r") + (c ? "c" : "r");
}
//=============================================================================
static WGPUComputePipeline
pairPipeline(const std::string& key, const char* params, const char* body, bool a, bool b, bool c)
{
    std::string source = std::string(params) + PAIR_BINDINGS_WGSL + pairReaders(a, b, c) + body;
    return sparsePipeline(key + ":" + flavour(a, b, c), source);
}
//=============================================================================
// runs of equal columns inside a sorted row become one entry: their sum (mode 0), the product
// of a pair (1, a lone entry gives 0), their largest (2) or smallest (3) value, a lone entry
// being compared with the zero of the other operand; flags[e] = 1 for each entry that stays
static const char* MERGE_RUNS_WGSL = R"WGSL(
struct Params { rows : u32, mode : u32, complex : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> col : array<u32>;
@group(0) @binding(2) var<storage, read_write> vals : array<f32>;
@group(0) @binding(3) var<storage, read_write> flags : array<u32>;
@group(0) @binding(4) var<uniform> params : Params;
fn load(e : u32) -> vec2<f32> {
    if (params.complex == 1u) {
        return vec2<f32>(vals[2u * e], vals[2u * e + 1u]);
    }
    return vec2<f32>(vals[e], 0.0);
}
fn store(e : u32, v : vec2<f32>) {
    if (params.complex == 1u) {
        vals[2u * e] = v.x;
        vals[2u * e + 1u] = v.y;
    } else {
        vals[e] = v.x;
    }
}
fn isNan(x : f32) -> bool {
    return (bitcast<u32>(x) & 0x7fffffffu) > 0x7f800000u;
}
fn pick(a : f32, b : f32, largest : bool) -> f32 {
    if (isNan(a)) {
        return b;
    }
    if (isNan(b)) {
        return a;
    }
    if (largest) {
        return max(a, b);
    }
    return min(a, b);
}
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    let b = rs[r + 1u];
    var e = rs[r];
    loop {
        if (e >= b) {
            break;
        }
        let c = col[e];
        var acc = load(e);
        var n = 1u;
        var f = e + 1u;
        loop {
            if (f >= b) {
                break;
            }
            if (col[f] != c) {
                break;
            }
            let v = load(f);
            if (params.mode == 1u) {
                acc = vec2<f32>(acc.x * v.x - acc.y * v.y, acc.x * v.y + acc.y * v.x);
            } else if (params.mode == 2u) {
                acc.x = pick(acc.x, v.x, true);
            } else if (params.mode == 3u) {
                acc.x = pick(acc.x, v.x, false);
            } else {
                acc = acc + v;
            }
            flags[f] = 0u;
            n = n + 1u;
            f = f + 1u;
        }
        if (n == 1u) {
            if (params.mode == 1u) {
                acc = vec2<f32>(0.0, 0.0);
            } else if (params.mode == 2u) {
                acc.x = pick(acc.x, 0.0, true);
            } else if (params.mode == 3u) {
                acc.x = pick(acc.x, 0.0, false);
            }
        }
        store(e, acc);
        flags[e] = select(0u, 1u, acc.x != 0.0 || acc.y != 0.0 || isNan(acc.x) || isNan(acc.y));
        e = f;
    }
}
)WGSL";
//=============================================================================
// sorted rows with repeated columns to the final matrix
static std::shared_ptr<GpuSparseData>
mergeRuns(const std::shared_ptr<GpuSparseData>& data, uint32_t mode, bool shrink)
{
    std::unique_ptr<GpuArrayObject> flags(allocateIndices(data->capacity, true));
    uint32_t params[4] = { (uint32_t)data->rows, mode, data->values->isComplex() ? 1u : 0u, 0 };
    if (data->rows > 0) {
        GpuDispatchKernel(sparsePipeline("mergeRuns", MERGE_RUNS_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), data->values->buffer(),
                flags->buffer() },
            params, 4, groupsFor(data->rows), 1);
    }
    return compactEntries(data, flags.get(), shrink);
}
//=============================================================================
static const char* STARTS_SUM_WGSL = R"WGSL(
struct Params { rows : u32, offB : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read_write> rsC : array<u32>;
@group(0) @binding(2) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i <= params.rows) {
        rsC[i] = rs[i] + rs[params.offB + i];
    }
}
)WGSL";
//=============================================================================
// row r of C gets the entries of row r of A (times alpha) and of B (times beta), by columns
static const char* MERGE_PAIR_PARAMS_WGSL = R"WGSL(
struct Params { rows : u32, offB : u32, alpha : f32, beta : f32 };
)WGSL";
static const char* MERGE_PAIR_BODY_WGSL = R"WGSL(
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    var i = rs[r];
    let ie = rs[r + 1u];
    var j = rs[params.offB + r];
    let je = rs[params.offB + r + 1u];
    var p = rsC[r];
    loop {
        let hasA = i < ie;
        let hasB = j < je;
        if (!hasA && !hasB) {
            break;
        }
        var takeA = hasA;
        if (hasA && hasB) {
            takeA = colA[i] <= colB[j];
        }
        if (takeA) {
            colC[p] = colA[i];
            cset(p, params.alpha * av(i));
            i = i + 1u;
        } else {
            colC[p] = colB[j];
            cset(p, params.beta * bv(j));
            j = j + 1u;
        }
        p = p + 1u;
    }
}
)WGSL";
//=============================================================================
static uint32_t
floatBits(float value)
{
    uint32_t bits = 0;
    std::memcpy(&bits, &value, sizeof(bits));
    return bits;
}
//=============================================================================
static void
checkSameSize(GpuArrayObject* a, GpuArrayObject* b)
{
    if (a->dimensions().rows() != b->dimensions().rows()
        || a->dimensions().columns() != b->dimensions().columns()) {
        Error(L"Nelson:sizeMismatch", L"Arrays have incompatible sizes for this operation.");
    }
}
//=============================================================================
static std::string
resultType(GpuArrayObject* a, GpuArrayObject* b, uint32_t mode)
{
    // max and min of two logical matrices stay logical; everything else is single
    if ((mode == 2u || mode == 3u) && a->isLogical() && b->isLogical()) {
        return "logical";
    }
    return "single";
}
//=============================================================================
static ArrayOf
combineSparse(GpuArrayObject* a, GpuArrayObject* b, float alpha, float beta, uint32_t mode)
{
    std::shared_ptr<GpuSparseData> da = sparseData(a);
    std::shared_ptr<GpuSparseData> db = sparseData(b);
    checkSameSize(a, b);
    bool aComplex = a->isComplex();
    bool bComplex = b->isComplex();
    bool complex = aComplex || bComplex;
    if (complex && (mode == 2u || mode == 3u)) {
        Error(L"Nelson:gpuArray:sparseUnsupported",
            L"gpuArray: this operation does not take a sparse gpuArray.");
    }
    uint32_t rows = (uint32_t)da->rows;
    uint64_t capacity = (uint64_t)da->capacity + db->capacity;
    if (capacity >= 0xFFFFFFFFull) {
        Error(L"Nelson:gpuArray:sparseTooLarge",
            L"gpuArray: a sparse matrix needs fewer than 2^32 rows and columns.");
    }
    std::string type = resultType(a, b, mode);
    auto merged = makeData(da->rows, da->columns, (uint32_t)capacity, type, complex, false);
    std::shared_ptr<GpuArrayObject> starts = bothStarts(da, db);
    uint32_t sumParams[4] = { rows, rows + 1u, 0, 0 };
    GpuDispatchKernel(sparsePipeline("startsSum", STARTS_SUM_WGSL),
        { starts->buffer(), merged->rowStart->buffer() }, sumParams, 4, groupsFor(rows + 1u), 1);
    if (rows > 0) {
        uint32_t params[4] = { rows, rows + 1u, floatBits(alpha), floatBits(beta) };
        GpuDispatchKernel(pairPipeline("mergePair", MERGE_PAIR_PARAMS_WGSL, MERGE_PAIR_BODY_WGSL,
                              aComplex, bComplex, complex),
            { starts->buffer(), da->column->buffer(), da->values->buffer(), db->column->buffer(),
                db->values->buffer(), merged->rowStart->buffer(), merged->column->buffer(),
                merged->values->buffer() },
            params, 4, groupsFor(rows), 1);
    }
    return wrapSparse(mergeRuns(merged, mode, false), type, complex);
}
//=============================================================================
ArrayOf
GpuSparseAdd(GpuArrayObject* a, GpuArrayObject* b, double alpha, double beta)
{
    return combineSparse(a, b, (float)alpha, (float)beta, 0u);
}
//=============================================================================
ArrayOf
GpuSparseCombine(GpuArrayObject* a, GpuArrayObject* b, int mode)
{
    return combineSparse(a, b, 1.0f, 1.0f, (uint32_t)mode);
}
//=============================================================================
// A * B: each row of C lists the products a(r, k) * b(k, c) (counted first, with a 48-bit total
// so that an overflow is seen), its entries are sorted by column and the equal ones summed
//=============================================================================
static const char* PRODUCT_COUNT_WGSL = R"WGSL(
struct Params { rows : u32, offB : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> colA : array<u32>;
@group(0) @binding(2) var<storage, read_write> counts : array<u32>;
@group(0) @binding(3) var<storage, read_write> total : array<atomic<u32>>;
@group(0) @binding(4) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    var s = 0u;
    for (var e = rs[r]; e < rs[r + 1u]; e = e + 1u) {
        let k = colA[e];
        s = s + (rs[params.offB + k + 1u] - rs[params.offB + k]);
    }
    counts[r] = s;
    atomicAdd(&total[0], s >> 16u);
    atomicAdd(&total[1], s & 0xffffu);
}
)WGSL";
//=============================================================================
static const char* PRODUCT_PARAMS_WGSL = R"WGSL(
struct Params { rows : u32, offB : u32, p2 : u32, p3 : u32 };
)WGSL";
static const char* PRODUCT_EXPAND_WGSL = R"WGSL(
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    var p = rsC[r];
    for (var e = rs[r]; e < rs[r + 1u]; e = e + 1u) {
        let k = colA[e];
        let a = av(e);
        for (var f = rs[params.offB + k]; f < rs[params.offB + k + 1u]; f = f + 1u) {
            colC[p] = colB[f];
            cset(p, cmul(a, bv(f)));
            p = p + 1u;
        }
    }
}
)WGSL";
//=============================================================================
// entries of an intermediate result the device may hold
static uint64_t
entryLimit(bool complex)
{
    uint64_t bytes = GpuContext::getInstance()->maxBufferSize() / (complex ? 8u : 4u);
    return std::min<uint64_t>(bytes, 0x7FFFFFFFull);
}
//=============================================================================
static uint64_t
readTotal48(GpuArrayObject* total)
{
    ArrayOf value = GatherGpuArray(total);
    const uint32_t* parts = static_cast<const uint32_t*>(value.dataPointer());
    return ((uint64_t)parts[0] << 16) + (uint64_t)parts[1];
}
//=============================================================================
bool
GpuSparseTimesSparse(GpuArrayObject* a, GpuArrayObject* b, ArrayOf& result)
{
    std::shared_ptr<GpuSparseData> da = sparseData(a);
    std::shared_ptr<GpuSparseData> db = sparseData(b);
    if (da->columns != db->rows) {
        Error(L"Nelson:innerdim", L"Incorrect dimensions for matrix multiplication.");
    }
    bool aComplex = a->isComplex();
    bool bComplex = b->isComplex();
    bool complex = aComplex || bComplex;
    uint32_t rows = (uint32_t)da->rows;
    std::shared_ptr<GpuArrayObject> starts = bothStarts(da, db);
    std::unique_ptr<GpuArrayObject> counts(allocateIndices(rows, false));
    std::unique_ptr<GpuArrayObject> total(allocateIndices(2, true));
    uint32_t params[4] = { rows, rows + 1u, 0, 0 };
    if (rows > 0) {
        GpuDispatchKernel(sparsePipeline("productCount", PRODUCT_COUNT_WGSL),
            { starts->buffer(), da->column->buffer(), counts->buffer(), total->buffer() }, params,
            4, groupsFor(rows), 1);
    }
    uint64_t entries = readTotal48(total.get());
    if (entries > entryLimit(complex)) {
        return false;
    }
    auto expanded
        = makeData(da->rows, db->columns, (uint32_t)entries, "single", complex, entries == 0);
    exclusiveScan(counts->buffer(), expanded->rowStart->buffer(), rows);
    if (rows > 0 && entries > 0) {
        GpuDispatchKernel(pairPipeline("productExpand", PRODUCT_PARAMS_WGSL, PRODUCT_EXPAND_WGSL,
                              aComplex, bComplex, complex),
            { starts->buffer(), da->column->buffer(), da->values->buffer(), db->column->buffer(),
                db->values->buffer(), expanded->rowStart->buffer(), expanded->column->buffer(),
                expanded->values->buffer() },
            params, 4, groupsFor(rows), 1);
        sortRows(expanded->rowStart.get(), expanded->column.get(), expanded->values.get(), rows,
            complex);
    }
    result = wrapSparse(mergeRuns(expanded, 0u, true), "single", complex);
    return true;
}
//=============================================================================
// kron(A, B): row ra * mB + rb of C holds the products of row ra of A and row rb of B, already
// in column order (ca * nB + cb)
//=============================================================================
static const char* KRON_COUNT_WGSL = R"WGSL(
struct Params { rows : u32, mB : u32, offB : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read_write> counts : array<u32>;
@group(0) @binding(2) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let R = gid.x;
    if (R >= params.rows) {
        return;
    }
    let ra = R / params.mB;
    let rb = R % params.mB;
    counts[R] = (rs[ra + 1u] - rs[ra]) * (rs[params.offB + rb + 1u] - rs[params.offB + rb]);
}
)WGSL";
static const char* KRON_PARAMS_WGSL = R"WGSL(
struct Params { rows : u32, mB : u32, offB : u32, nB : u32 };
)WGSL";
static const char* KRON_FILL_WGSL = R"WGSL(
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let R = gid.x;
    if (R >= params.rows) {
        return;
    }
    let ra = R / params.mB;
    let rb = R % params.mB;
    var p = rsC[R];
    for (var e = rs[ra]; e < rs[ra + 1u]; e = e + 1u) {
        let a = av(e);
        let base = colA[e] * params.nB;
        for (var f = rs[params.offB + rb]; f < rs[params.offB + rb + 1u]; f = f + 1u) {
            colC[p] = base + colB[f];
            cset(p, cmul(a, bv(f)));
            p = p + 1u;
        }
    }
}
)WGSL";
//=============================================================================
bool
GpuSparseKron(GpuArrayObject* a, GpuArrayObject* b, ArrayOf& result)
{
    std::shared_ptr<GpuSparseData> da = sparseData(a);
    std::shared_ptr<GpuSparseData> db = sparseData(b);
    uint64_t rows64 = (uint64_t)da->rows * (uint64_t)db->rows;
    uint64_t cols64 = (uint64_t)da->columns * (uint64_t)db->columns;
    bool aComplex = a->isComplex();
    bool bComplex = b->isComplex();
    bool complex = aComplex || bComplex;
    uint64_t entries = (uint64_t)GpuSparseCount(a) * (uint64_t)GpuSparseCount(b);
    if (rows64 >= 0xFFFFFFFFull || cols64 >= 0xFFFFFFFFull || entries > entryLimit(complex)) {
        return false;
    }
    uint32_t rows = (uint32_t)rows64;
    auto data = makeData(
        (indexType)rows64, (indexType)cols64, (uint32_t)entries, "single", complex, entries == 0);
    data->count = (int64_t)entries;
    std::shared_ptr<GpuArrayObject> starts = bothStarts(da, db);
    std::unique_ptr<GpuArrayObject> counts(allocateIndices(rows, false));
    uint32_t mB = (uint32_t)db->rows;
    uint32_t offB = (uint32_t)da->rows + 1u;
    if (rows > 0) {
        uint32_t countParams[4] = { rows, mB, offB, 0 };
        GpuDispatchKernel(sparsePipeline("kronCount", KRON_COUNT_WGSL),
            { starts->buffer(), counts->buffer() }, countParams, 4, groupsFor(rows), 1);
    }
    exclusiveScan(counts->buffer(), data->rowStart->buffer(), rows);
    if (rows > 0 && entries > 0) {
        uint32_t params[4] = { rows, mB, offB, (uint32_t)db->columns };
        GpuDispatchKernel(
            pairPipeline("kronFill", KRON_PARAMS_WGSL, KRON_FILL_WGSL, aComplex, bComplex, complex),
            { starts->buffer(), da->column->buffer(), da->values->buffer(), db->column->buffer(),
                db->values->buffer(), data->rowStart->buffer(), data->column->buffer(),
                data->values->buffer() },
            params, 4, groupsFor(rows), 1);
    }
    result = wrapSparse(data, "single", complex);
    return true;
}
//=============================================================================
// [A; B] (vertical) or [A, B]: one thread per row of C writes its start and copies its entries
//=============================================================================
static const char* CONCAT_PARAMS_WGSL = R"WGSL(
struct Params { rows : u32, rowsA : u32, offB : u32, vertical : u32, colOffset : u32, p5 : u32,
    p6 : u32, p7 : u32 };
)WGSL";
static const char* CONCAT_BODY_WGSL = R"WGSL(
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i > params.rows) {
        return;
    }
    if (params.vertical == 1u) {
        let countA = rs[params.rowsA];
        if (i <= params.rowsA) {
            rsC[i] = rs[i];
        } else {
            rsC[i] = countA + rs[params.offB + i - params.rowsA];
        }
        if (i == params.rows) {
            return;
        }
        if (i < params.rowsA) {
            for (var e = rs[i]; e < rs[i + 1u]; e = e + 1u) {
                colC[e] = colA[e];
                cset(e, av(e));
            }
        } else {
            let rb = i - params.rowsA;
            for (var f = rs[params.offB + rb]; f < rs[params.offB + rb + 1u]; f = f + 1u) {
                colC[countA + f] = colB[f];
                cset(countA + f, bv(f));
            }
        }
        return;
    }
    var p = rs[i] + rs[params.offB + i];
    rsC[i] = p;
    if (i == params.rows) {
        return;
    }
    for (var e = rs[i]; e < rs[i + 1u]; e = e + 1u) {
        colC[p] = colA[e];
        cset(p, av(e));
        p = p + 1u;
    }
    for (var f = rs[params.offB + i]; f < rs[params.offB + i + 1u]; f = f + 1u) {
        colC[p] = colB[f] + params.colOffset;
        cset(p, bv(f));
        p = p + 1u;
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseConcat(GpuArrayObject* a, GpuArrayObject* b, bool vertical)
{
    std::shared_ptr<GpuSparseData> da = sparseData(a);
    std::shared_ptr<GpuSparseData> db = sparseData(b);
    if (vertical ? da->columns != db->columns : da->rows != db->rows) {
        Error(L"Nelson:catenate:dimensionMismatch",
            L"Dimensions of arrays being concatenated are not consistent.");
    }
    bool aComplex = a->isComplex();
    bool bComplex = b->isComplex();
    bool complex = aComplex || bComplex;
    uint64_t capacity = (uint64_t)da->capacity + db->capacity;
    uint64_t rows64 = vertical ? (uint64_t)da->rows + db->rows : (uint64_t)da->rows;
    uint64_t cols64 = vertical ? (uint64_t)da->columns : (uint64_t)da->columns + db->columns;
    if (capacity >= 0xFFFFFFFFull || rows64 >= 0xFFFFFFFFull || cols64 >= 0xFFFFFFFFull) {
        Error(L"Nelson:gpuArray:sparseTooLarge",
            L"gpuArray: a sparse matrix needs fewer than 2^32 rows and columns.");
    }
    std::string type = (a->isLogical() && b->isLogical()) ? "logical" : "single";
    auto data
        = makeData((indexType)rows64, (indexType)cols64, (uint32_t)capacity, type, complex, true);
    if (da->count >= 0 && db->count >= 0) {
        data->count = da->count + db->count;
    }
    std::shared_ptr<GpuArrayObject> starts = bothStarts(da, db);
    uint32_t rows = (uint32_t)rows64;
    uint32_t params[8] = { rows, (uint32_t)da->rows, (uint32_t)da->rows + 1u, vertical ? 1u : 0u,
        (uint32_t)da->columns, 0, 0, 0 };
    GpuDispatchKernel(
        pairPipeline("concat", CONCAT_PARAMS_WGSL, CONCAT_BODY_WGSL, aComplex, bComplex, complex),
        { starts->buffer(), da->column->buffer(), da->values->buffer(), db->column->buffer(),
            db->values->buffer(), data->rowStart->buffer(), data->column->buffer(),
            data->values->buffer() },
        params, 8, groupsFor((uint64_t)rows + 1u), 1);
    return wrapSparse(data, type, complex);
}
//=============================================================================
// band: keeps the entries with lo <= c - r <= hi (tril, triu)
//=============================================================================
static const char* BAND_FLAGS_WGSL = R"WGSL(
struct Params { rows : u32, lo : i32, hi : i32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> col : array<u32>;
@group(0) @binding(2) var<storage, read_write> flags : array<u32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    for (var e = rs[r]; e < rs[r + 1u]; e = e + 1u) {
        let d = i32(col[e]) - i32(r);
        flags[e] = select(0u, 1u, d >= params.lo && d <= params.hi);
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseBand(GpuArrayObject* sparse, int64_t lo, int64_t hi)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    if (data->rows >= 0x7FFFFFFF || data->columns >= 0x7FFFFFFF) {
        Error(L"Nelson:gpuArray:sparseTooLarge",
            L"gpuArray: a sparse matrix needs fewer than 2^32 rows and columns.");
    }
    lo = std::max<int64_t>(std::min<int64_t>(lo, 0x7FFFFFFF), -0x7FFFFFFF);
    hi = std::max<int64_t>(std::min<int64_t>(hi, 0x7FFFFFFF), -0x7FFFFFFF);
    std::unique_ptr<GpuArrayObject> flags(allocateIndices(data->capacity, true));
    if (data->rows > 0) {
        int32_t lo32 = (int32_t)lo;
        int32_t hi32 = (int32_t)hi;
        uint32_t params[4] = { (uint32_t)data->rows, 0, 0, 0 };
        std::memcpy(&params[1], &lo32, sizeof(lo32));
        std::memcpy(&params[2], &hi32, sizeof(hi32));
        GpuDispatchKernel(sparsePipeline("bandFlags", BAND_FLAGS_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), flags->buffer() }, params, 4,
            groupsFor(data->rows), 1);
    }
    return wrapSparse(
        compactEntries(data, flags.get(), false), sparse->underlyingType(), sparse->isComplex());
}
//=============================================================================
// lower (max r - c) and upper (max c - r) bandwidths of the entries
static const char* BANDWIDTH_WGSL = R"WGSL(
struct Params { rows : u32, p1 : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> col : array<u32>;
@group(0) @binding(2) var<storage, read_write> widths : array<atomic<u32>>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    let a = rs[r];
    let b = rs[r + 1u];
    if (b == a) {
        return;
    }
    let first = col[a];
    let last = col[b - 1u];
    if (first < r) {
        atomicMax(&widths[0], r - first);
    }
    if (last > r) {
        atomicMax(&widths[1], last - r);
    }
}
)WGSL";
//=============================================================================
void
GpuSparseBandwidth(GpuArrayObject* sparse, uint64_t& lower, uint64_t& upper)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    std::unique_ptr<GpuArrayObject> widths(allocateIndices(2, true));
    if (data->rows > 0) {
        uint32_t params[4] = { (uint32_t)data->rows, 0, 0, 0 };
        GpuDispatchKernel(sparsePipeline("bandwidth", BANDWIDTH_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), widths->buffer() }, params, 4,
            groupsFor(data->rows), 1);
    }
    ArrayOf value = GatherGpuArray(widths.get());
    const uint32_t* parts = static_cast<const uint32_t*>(value.dataPointer());
    lower = parts[0];
    upper = parts[1];
}
//=============================================================================
// largest or smallest element of each row, the zeros of the row counted (NaN ignored)
static const char* ROW_EXTREMES_WGSL = R"WGSL(
struct Params { rows : u32, columns : u32, largest : u32, nanBits : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> vals : array<f32>;
@group(0) @binding(2) var<storage, read_write> y : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
fn isNan(x : f32) -> bool {
    return (bitcast<u32>(x) & 0x7fffffffu) > 0x7f800000u;
}
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    let a = rs[r];
    let b = rs[r + 1u];
    var best = 0.0;
    var have = false;
    for (var e = a; e < b; e = e + 1u) {
        let v = vals[e];
        if (isNan(v)) {
            continue;
        }
        if (!have || (params.largest == 1u && v > best) || (params.largest == 0u && v < best)) {
            best = v;
            have = true;
        }
    }
    if (b - a < params.columns) {
        if (!have || (params.largest == 1u && 0.0 > best) || (params.largest == 0u && 0.0 < best)) {
            best = 0.0;
        }
        have = true;
    }
    if (!have) {
        best = bitcast<f32>(params.nanBits);
    }
    y[r] = best;
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseExtremes(GpuArrayObject* sparse, int dim, bool largest)
{
    std::shared_ptr<GpuSparseData> data = (dim == 1) ? transposedRows(sparse) : sparseData(sparse);
    uint32_t lanes = (uint32_t)data->rows;
    Dimensions outDims = (dim == 1) ? Dimensions(1, lanes) : Dimensions(lanes, 1);
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(outDims);
    ArrayOf result = ArrayOf::handle(output);
    if (lanes > 0) {
        uint32_t params[4] = { lanes, (uint32_t)data->columns, largest ? 1u : 0u, 0x7fc00000u };
        GpuDispatchKernel(sparsePipeline("rowExtremes", ROW_EXTREMES_WGSL),
            { data->rowStart->buffer(), data->values->buffer(), output->buffer() }, params, 4,
            groupsFor(lanes), 1);
    }
    return result;
}
//=============================================================================
// S(r1 + 1 : r2, c1 + 1 : c2): columns found by binary search in each row
//=============================================================================
static const char* LOWER_BOUND_WGSL = R"WGSL(
fn lowerBound(a : u32, b : u32, key : u32) -> u32 {
    var lo = a;
    var hi = b;
    loop {
        if (lo >= hi) {
            break;
        }
        let mid = (lo + hi) >> 1u;
        if (col[mid] < key) {
            lo = mid + 1u;
        } else {
            hi = mid;
        }
    }
    return lo;
}
)WGSL";
static const char* BLOCK_COUNT_WGSL = R"WGSL(
struct Params { rows : u32, r1 : u32, c1 : u32, c2 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> col : array<u32>;
@group(0) @binding(2) var<storage, read_write> counts : array<u32>;
@group(0) @binding(3) var<uniform> params : Params;
)WGSL";
static const char* BLOCK_COUNT_BODY_WGSL = R"WGSL(
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i >= params.rows) {
        return;
    }
    let r = params.r1 + i;
    let a = rs[r];
    let b = rs[r + 1u];
    counts[i] = lowerBound(a, b, params.c2) - lowerBound(a, b, params.c1);
}
)WGSL";
static const char* BLOCK_FILL_WGSL = R"WGSL(
struct Params { rows : u32, r1 : u32, c1 : u32, c2 : u32, complex : u32, p5 : u32, p6 : u32,
    p7 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> col : array<u32>;
@group(0) @binding(2) var<storage, read> vals : array<f32>;
@group(0) @binding(3) var<storage, read> rsC : array<u32>;
@group(0) @binding(4) var<storage, read_write> colC : array<u32>;
@group(0) @binding(5) var<storage, read_write> valC : array<f32>;
@group(0) @binding(6) var<uniform> params : Params;
)WGSL";
static const char* BLOCK_FILL_BODY_WGSL = R"WGSL(
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i >= params.rows) {
        return;
    }
    let r = params.r1 + i;
    let a = rs[r];
    let b = rs[r + 1u];
    let first = lowerBound(a, b, params.c1);
    let last = lowerBound(a, b, params.c2);
    var p = rsC[i];
    for (var e = first; e < last; e = e + 1u) {
        colC[p] = col[e] - params.c1;
        if (params.complex == 1u) {
            valC[2u * p] = vals[2u * e];
            valC[2u * p + 1u] = vals[2u * e + 1u];
        } else {
            valC[p] = vals[e];
        }
        p = p + 1u;
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseBlock(GpuArrayObject* sparse, indexType r1, indexType r2, indexType c1, indexType c2)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    if (r2 < r1 || c2 < c1 || r2 > data->rows || c2 > data->columns) {
        Error(L"Nelson:gpuArray:badsubscript", L"Index exceeds matrix dimensions.");
    }
    uint32_t rows = (uint32_t)(r2 - r1);
    bool complex = sparse->isComplex();
    std::unique_ptr<GpuArrayObject> counts(allocateIndices(rows, false));
    if (rows > 0) {
        uint32_t countParams[4] = { rows, (uint32_t)r1, (uint32_t)c1, (uint32_t)c2 };
        GpuDispatchKernel(
            sparsePipeline("blockCount",
                std::string(BLOCK_COUNT_WGSL) + LOWER_BOUND_WGSL + BLOCK_COUNT_BODY_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), counts->buffer() }, countParams, 4,
            groupsFor(rows), 1);
    }
    auto result = std::make_shared<GpuSparseData>();
    result->rows = r2 - r1;
    result->columns = c2 - c1;
    result->rowStart.reset(allocateIndices((indexType)rows + 1, false));
    exclusiveScan(counts->buffer(), result->rowStart->buffer(), rows);
    // a block holds at most the entries of the matrix, and at most rows x columns
    uint64_t bound
        = std::min<uint64_t>(data->capacity, (uint64_t)result->rows * (uint64_t)result->columns);
    uint32_t count = 0;
    if (bound <= SMALL_SPARSE_ENTRIES) {
        result->count = -1;
        result->capacity = std::max<uint32_t>((uint32_t)bound, 1u);
        count = (uint32_t)bound;
    } else {
        count = readIndex(result->rowStart.get(), rows);
        result->count = count;
        result->capacity = std::max<uint32_t>(count, 1u);
    }
    result->column.reset(allocateIndices(result->capacity, count == 0));
    result->values.reset(
        allocateValues(result->capacity, sparse->underlyingType(), complex, count == 0));
    if (rows > 0 && count > 0) {
        uint32_t params[8]
            = { rows, (uint32_t)r1, (uint32_t)c1, (uint32_t)c2, complex ? 1u : 0u, 0, 0, 0 };
        GpuDispatchKernel(
            sparsePipeline("blockFill",
                std::string(BLOCK_FILL_WGSL) + LOWER_BOUND_WGSL + BLOCK_FILL_BODY_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), data->values->buffer(),
                result->rowStart->buffer(), result->column->buffer(), result->values->buffer() },
            params, 8, groupsFor(rows), 1);
    }
    return wrapSparse(result, sparse->underlyingType(), complex);
}
//=============================================================================
// entries given by coordinates (0-based row and column per entry): counted by rows, placed,
// sorted by columns, the repeated ones summed
//=============================================================================
static const char* COO_COUNT_WGSL = R"WGSL(
struct Params { total : u32, iStride : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> iu : array<u32>;
@group(0) @binding(1) var<storage, read_write> counts : array<atomic<u32>>;
@group(0) @binding(2) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let k = gid.x;
    if (k >= params.total) {
        return;
    }
    atomicAdd(&counts[iu[k * params.iStride]], 1u);
}
)WGSL";
static const char* COO_PLACE_WGSL = R"WGSL(
struct Params { total : u32, iStride : u32, jStride : u32, vStride : u32, vComplex : u32,
    p5 : u32, p6 : u32, p7 : u32 };
@group(0) @binding(0) var<storage, read> iu : array<u32>;
@group(0) @binding(1) var<storage, read> ju : array<u32>;
@group(0) @binding(2) var<storage, read> v : array<f32>;
@group(0) @binding(3) var<storage, read> rsC : array<u32>;
@group(0) @binding(4) var<storage, read_write> fill : array<atomic<u32>>;
@group(0) @binding(5) var<storage, read_write> colC : array<u32>;
@group(0) @binding(6) var<storage, read_write> valC : array<f32>;
@group(0) @binding(7) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let k = gid.x;
    if (k >= params.total) {
        return;
    }
    let r = iu[k * params.iStride];
    let p = rsC[r] + atomicAdd(&fill[r], 1u);
    colC[p] = ju[k * params.jStride];
    let q = k * params.vStride;
    if (params.vComplex == 1u) {
        valC[2u * p] = v[2u * q];
        valC[2u * p + 1u] = v[2u * q + 1u];
    } else {
        valC[p] = v[q];
    }
}
)WGSL";
//=============================================================================
static ArrayOf
fromCoordinates(GpuArrayObject* iu, GpuArrayObject* ju, GpuArrayObject* values, uint32_t total,
    bool iScalar, bool jScalar, bool vScalar, indexType m, indexType n, bool sumRepeated)
{
    bool complex = values->isComplex();
    std::string type = values->isLogical() ? "logical" : "single";
    uint32_t rows = (uint32_t)m;
    std::unique_ptr<GpuArrayObject> counts(allocateIndices(rows, true));
    if (total > 0) {
        uint32_t countParams[4] = { total, iScalar ? 0u : 1u, 0, 0 };
        GpuDispatchKernel(sparsePipeline("cooCount", COO_COUNT_WGSL),
            { iu->buffer(), counts->buffer() }, countParams, 4, groupsFor(total), 1);
    }
    auto data = makeData(m, n, total, type, complex, total == 0);
    exclusiveScan(counts->buffer(), data->rowStart->buffer(), rows);
    if (total > 0) {
        std::unique_ptr<GpuArrayObject> fill(allocateIndices(rows, true));
        uint32_t params[8] = { total, iScalar ? 0u : 1u, jScalar ? 0u : 1u, vScalar ? 0u : 1u,
            complex ? 1u : 0u, 0, 0, 0 };
        GpuDispatchKernel(sparsePipeline("cooPlace", COO_PLACE_WGSL),
            { iu->buffer(), ju->buffer(), values->buffer(), data->rowStart->buffer(),
                fill->buffer(), data->column->buffer(), data->values->buffer() },
            params, 8, groupsFor(total), 1);
        sortRows(data->rowStart.get(), data->column.get(), data->values.get(), rows, complex);
    }
    if (!sumRepeated) {
        data->count = total;
        return wrapSparse(data, type, complex);
    }
    return wrapSparse(mergeRuns(data, 0u, true), type, complex);
}
//=============================================================================
// 1-based indices (single values) to 0-based ones; a bad index sets the error flag
static const char* INDICES_WGSL = R"WGSL(
struct Params { total : u32, limit : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> x : array<f32>;
@group(0) @binding(1) var<storage, read_write> out : array<u32>;
@group(0) @binding(2) var<storage, read_write> bad : array<atomic<u32>>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let k = gid.x;
    if (k >= params.total) {
        return;
    }
    let v = x[k];
    if (!(v >= 1.0) || v != floor(v) || v > f32(params.limit)) {
        atomicMax(&bad[0], 1u);
        out[k] = 0u;
        return;
    }
    out[k] = u32(v) - 1u;
}
)WGSL";
//=============================================================================
static std::unique_ptr<GpuArrayObject>
zeroBasedIndices(GpuArrayObject* x, uint32_t total, indexType limit, GpuArrayObject* bad)
{
    std::unique_ptr<GpuArrayObject> out(allocateIndices(total, false));
    if (total > 0) {
        uint32_t params[4] = { total, (uint32_t)std::min<indexType>(limit, 0xFFFFFFFE), 0, 0 };
        GpuDispatchKernel(sparsePipeline("indices", INDICES_WGSL),
            { x->buffer(), out->buffer(), bad->buffer() }, params, 4, groupsFor(total), 1);
    }
    return out;
}
//=============================================================================
ArrayOf
GpuSparseFromTriplets(
    GpuArrayObject* i, GpuArrayObject* j, GpuArrayObject* v, indexType m, indexType n)
{
    checkDevice();
    for (GpuArrayObject* x : { i, j, v }) {
        if (x == nullptr || !x->isValid() || x->isRawIntStorage()) {
            Error(L"Nelson:gpuArray:sparseClass",
                L"gpuArray: a sparse gpuArray holds single, complex or logical values.");
        }
    }
    if (i->isComplex() || j->isComplex()) {
        Error(L"Nelson:sparse:indexMustBePositive", L"Index into matrix must be positive.");
    }
    if (m >= 0xFFFFFFFF || n >= 0xFFFFFFFF) {
        Error(L"Nelson:gpuArray:sparseTooLarge",
            L"gpuArray: a sparse matrix needs fewer than 2^32 rows and columns.");
    }
    indexType ni = i->elementCount();
    indexType nj = j->elementCount();
    indexType nv = v->elementCount();
    indexType total = std::max(ni, std::max(nj, nv));
    if ((ni != total && ni != 1) || (nj != total && nj != 1) || (nv != total && nv != 1)) {
        Error(L"Nelson:sparse:vectorsSameLength", L"Vectors must be the same length.");
    }
    if (ni == 0 || nj == 0 || nv == 0) {
        total = 0;
    }
    std::unique_ptr<GpuArrayObject> bad(allocateIndices(1, true));
    std::unique_ptr<GpuArrayObject> iu = zeroBasedIndices(i, (uint32_t)ni, m, bad.get());
    std::unique_ptr<GpuArrayObject> ju = zeroBasedIndices(j, (uint32_t)nj, n, bad.get());
    if (readIndex(bad.get(), 0) != 0) {
        Error(L"Nelson:sparse:indexMustBePositive", L"Index into matrix must be positive.");
    }
    return fromCoordinates(
        iu.get(), ju.get(), v, (uint32_t)total, ni == 1, nj == 1, nv == 1, m, n, true);
}
//=============================================================================
// reshape: linear index of each entry (column major) to its place in the new shape
static const char* RESHAPE_COORDS_WGSL = R"WGSL(
struct Params { rows : u32, newRows : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read> rs : array<u32>;
@group(0) @binding(1) var<storage, read> col : array<u32>;
@group(0) @binding(2) var<storage, read_write> iu : array<u32>;
@group(0) @binding(3) var<storage, read_write> ju : array<u32>;
@group(0) @binding(4) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let r = gid.x;
    if (r >= params.rows) {
        return;
    }
    for (var e = rs[r]; e < rs[r + 1u]; e = e + 1u) {
        let linear = r + col[e] * params.rows;
        iu[e] = linear % params.newRows;
        ju[e] = linear / params.newRows;
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseReshape(GpuArrayObject* sparse, indexType m, indexType n)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    if ((uint64_t)m * (uint64_t)n != (uint64_t)data->rows * (uint64_t)data->columns) {
        Error(L"Nelson:reshape:sizeMismatch", L"Number of elements must not change.");
    }
    if ((uint64_t)m * (uint64_t)n >= 0xFFFFFFFFull) {
        Error(L"Nelson:gpuArray:sparseTooLarge",
            L"gpuArray: a sparse matrix needs fewer than 2^32 rows and columns.");
    }
    uint32_t count = GpuSparseCount(sparse);
    std::unique_ptr<GpuArrayObject> iu(allocateIndices(count, false));
    std::unique_ptr<GpuArrayObject> ju(allocateIndices(count, false));
    if (data->rows > 0 && count > 0) {
        uint32_t params[4] = { (uint32_t)data->rows, (uint32_t)std::max<indexType>(m, 1), 0, 0 };
        GpuDispatchKernel(sparsePipeline("reshapeCoords", RESHAPE_COORDS_WGSL),
            { data->rowStart->buffer(), data->column->buffer(), iu->buffer(), ju->buffer() },
            params, 4, groupsFor(data->rows), 1);
    }
    return fromCoordinates(
        iu.get(), ju.get(), data->values.get(), count, false, false, false, m, n, false);
}
//=============================================================================
static const char* ONES_WGSL = R"WGSL(
struct Params { capacity : u32, p1 : u32, p2 : u32, p3 : u32 };
@group(0) @binding(0) var<storage, read_write> vals : array<f32>;
@group(0) @binding(1) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    if (gid.x < params.capacity) {
        vals[gid.x] = 1.0;
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuSparseOnes(GpuArrayObject* sparse)
{
    std::shared_ptr<GpuSparseData> data = sparseData(sparse);
    auto result = std::make_shared<GpuSparseData>();
    result->rows = data->rows;
    result->columns = data->columns;
    result->capacity = data->capacity;
    result->count = data->count;
    result->rowStart = data->rowStart;
    result->column = data->column;
    result->values.reset(allocateValues(data->capacity, "single", false, false));
    uint32_t params[4] = { data->capacity, 0, 0, 0 };
    GpuDispatchKernel(sparsePipeline("ones", ONES_WGSL), { result->values->buffer() }, params, 4,
        groupsFor(data->capacity), 1);
    return wrapSparse(result, "single", false);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
