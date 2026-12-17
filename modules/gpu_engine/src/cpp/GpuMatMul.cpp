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
#include <chrono>
#include <memory>
#include <string>
#include "GpuKernels.hpp"
#include "GpuComplexKernels.hpp"
#include "GpuDispatch.hpp"
#include "GpuContext.hpp"
#include "GpuDiskCache.hpp"
#include "GpuTransfer.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// GEMM: C(MxN) = A(MxK) * B(KxN), all column-major. Each thread accumulates a 4x4 block of C:
// 8 loads feed 16 products per step of k. Slice gid.z computes the k range of one chunk into its
// own slice of c.
static const char* MTIMES_BLOCK_WGSL = R"WGSL(
struct Params { m : u32, k : u32, n : u32, kChunk : u32, rowOffset : u32, colOffset : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> b : array<f32>;
@group(0) @binding(2) var<storage, read_write> c : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(8, 8)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let row = gid.x * 4u + params.rowOffset;
    let col = gid.y * 4u + params.colOffset;
    if (row >= params.m || col >= params.n) { return; }
    let kBegin = gid.z * params.kChunk;
    let kEnd = min(params.k, kBegin + params.kChunk);
    // rows and columns past the edge repeat the last one: computed, never stored
    let r1 = min(row + 1u, params.m - 1u);
    let r2 = min(row + 2u, params.m - 1u);
    let r3 = min(row + 3u, params.m - 1u);
    let b0 = col * params.k;
    let b1 = min(col + 1u, params.n - 1u) * params.k;
    let b2 = min(col + 2u, params.n - 1u) * params.k;
    let b3 = min(col + 3u, params.n - 1u) * params.k;
    var acc0 = vec4<f32>(0.0);
    var acc1 = vec4<f32>(0.0);
    var acc2 = vec4<f32>(0.0);
    var acc3 = vec4<f32>(0.0);
    for (var l = kBegin; l < kEnd; l = l + 1u) {
        let base = l * params.m;
        let av = vec4<f32>(a[base + row], a[base + r1], a[base + r2], a[base + r3]);
        acc0 = acc0 + av * b[b0 + l];
        acc1 = acc1 + av * b[b1 + l];
        acc2 = acc2 + av * b[b2 + l];
        acc3 = acc3 + av * b[b3 + l];
    }
    let slice = gid.z * params.m * params.n;
    let rowCount = min(4u, params.m - row);
    for (var i = 0u; i < rowCount; i = i + 1u) {
        c[slice + col * params.m + row + i] = acc0[i];
        if (col + 1u < params.n) { c[slice + (col + 1u) * params.m + row + i] = acc1[i]; }
        if (col + 2u < params.n) { c[slice + (col + 2u) * params.m + row + i] = acc2[i]; }
        if (col + 3u < params.n) { c[slice + (col + 3u) * params.m + row + i] = acc3[i]; }
    }
}
)WGSL";
//=============================================================================
// like MTIMES_BLOCK_WGSL with 8 rows per thread (two vec4 of A) and 4 columns
static const char* MTIMES_BLOCK8_WGSL = R"WGSL(
struct Params { m : u32, k : u32, n : u32, kChunk : u32, rowOffset : u32, colOffset : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> b : array<f32>;
@group(0) @binding(2) var<storage, read_write> c : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(8, 8)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let row = gid.x * 8u + params.rowOffset;
    let col = gid.y * 4u + params.colOffset;
    if (row >= params.m || col >= params.n) { return; }
    let kBegin = gid.z * params.kChunk;
    let kEnd = min(params.k, kBegin + params.kChunk);
    let last = params.m - 1u;
    let b0 = col * params.k;
    let b1 = min(col + 1u, params.n - 1u) * params.k;
    let b2 = min(col + 2u, params.n - 1u) * params.k;
    let b3 = min(col + 3u, params.n - 1u) * params.k;
    var p0 = vec4<f32>(0.0); var p1 = vec4<f32>(0.0); var p2 = vec4<f32>(0.0); var p3 = vec4<f32>(0.0);
    var q0 = vec4<f32>(0.0); var q1 = vec4<f32>(0.0); var q2 = vec4<f32>(0.0); var q3 = vec4<f32>(0.0);
    for (var l = kBegin; l < kEnd; l = l + 1u) {
        let base = l * params.m;
        let av = vec4<f32>(a[base + row], a[base + min(row + 1u, last)], a[base + min(row + 2u, last)],
            a[base + min(row + 3u, last)]);
        let aw = vec4<f32>(a[base + min(row + 4u, last)], a[base + min(row + 5u, last)],
            a[base + min(row + 6u, last)], a[base + min(row + 7u, last)]);
        let x0 = b[b0 + l]; let x1 = b[b1 + l]; let x2 = b[b2 + l]; let x3 = b[b3 + l];
        p0 = p0 + av * x0; p1 = p1 + av * x1; p2 = p2 + av * x2; p3 = p3 + av * x3;
        q0 = q0 + aw * x0; q1 = q1 + aw * x1; q2 = q2 + aw * x2; q3 = q3 + aw * x3;
    }
    let slice = gid.z * params.m * params.n;
    let rowCount = min(8u, params.m - row);
    for (var i = 0u; i < rowCount; i = i + 1u) {
        var v0 : f32; var v1 : f32; var v2 : f32; var v3 : f32;
        if (i < 4u) { v0 = p0[i]; v1 = p1[i]; v2 = p2[i]; v3 = p3[i]; }
        else { v0 = q0[i - 4u]; v1 = q1[i - 4u]; v2 = q2[i - 4u]; v3 = q3[i - 4u]; }
        c[slice + col * params.m + row + i] = v0;
        if (col + 1u < params.n) { c[slice + (col + 1u) * params.m + row + i] = v1; }
        if (col + 2u < params.n) { c[slice + (col + 2u) * params.m + row + i] = v2; }
        if (col + 3u < params.n) { c[slice + (col + 3u) * params.m + row + i] = v3; }
    }
}
)WGSL";
//=============================================================================
// GEMM by tiles: a workgroup of 16 x 16 threads computes a 64 x 64 block of C; slices of 16 values
// of k of A (64 x 16) and B (16 x 64) are read side by side into shared memory, then each thread
// accumulates the 4 x 4 elements of C at rows tx + 16 i and columns ty + 16 j
static const char* MTIMES_TILED_WGSL = R"WGSL(
struct Params { m : u32, k : u32, n : u32, kChunk : u32, rowOffset : u32, colOffset : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> b : array<f32>;
@group(0) @binding(2) var<storage, read_write> c : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
var<workgroup> sa : array<f32, 1024>;
var<workgroup> sb : array<f32, 1024>;
@compute @workgroup_size(16, 16)
fn main(@builtin(workgroup_id) wid : vec3<u32>, @builtin(local_invocation_id) lid : vec3<u32>,
        @builtin(local_invocation_index) t : u32) {
    let r0 = wid.x * 64u + params.rowOffset;
    let c0 = wid.y * 64u + params.colOffset;
    let kBegin = wid.z * params.kChunk;
    let kEnd = min(params.k, kBegin + params.kChunk);
    let tx = lid.x;
    let ty = lid.y;
    var acc0 = vec4<f32>(0.0);
    var acc1 = vec4<f32>(0.0);
    var acc2 = vec4<f32>(0.0);
    var acc3 = vec4<f32>(0.0);
    for (var kBase = kBegin; kBase < kEnd; kBase = kBase + 16u) {
        for (var q = 0u; q < 4u; q = q + 1u) {
            let li = t + 256u * q;
            let row = r0 + li % 64u;
            let ka = kBase + li / 64u;
            var va = 0.0;
            if (row < params.m && ka < kEnd) { va = a[ka * params.m + row]; }
            sa[li] = va;
            let kb = kBase + li % 16u;
            let col = c0 + li / 16u;
            var vb = 0.0;
            if (col < params.n && kb < kEnd) { vb = b[col * params.k + kb]; }
            sb[(li % 16u) * 64u + li / 16u] = vb;
        }
        workgroupBarrier();
        for (var kk = 0u; kk < 16u; kk = kk + 1u) {
            let o = kk * 64u;
            let av = vec4<f32>(sa[o + tx], sa[o + tx + 16u], sa[o + tx + 32u], sa[o + tx + 48u]);
            acc0 = acc0 + av * sb[o + ty];
            acc1 = acc1 + av * sb[o + ty + 16u];
            acc2 = acc2 + av * sb[o + ty + 32u];
            acc3 = acc3 + av * sb[o + ty + 48u];
        }
        workgroupBarrier();
    }
    let slice = wid.z * params.m * params.n;
    for (var i = 0u; i < 4u; i = i + 1u) {
        let row = r0 + tx + 16u * i;
        if (row < params.m) {
            let col0 = c0 + ty;
            if (col0 < params.n) { c[slice + col0 * params.m + row] = acc0[i]; }
            if (col0 + 16u < params.n) { c[slice + (col0 + 16u) * params.m + row] = acc1[i]; }
            if (col0 + 32u < params.n) { c[slice + (col0 + 32u) * params.m + row] = acc2[i]; }
            if (col0 + 48u < params.n) { c[slice + (col0 + 48u) * params.m + row] = acc3[i]; }
        }
    }
}
)WGSL";
//=============================================================================
static const char* MTIMES_COMPLEX_WGSL = R"WGSL(
struct Params { m : u32, k : u32, n : u32, kChunk : u32, rowOffset : u32, colOffset : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> b : array<f32>;
@group(0) @binding(2) var<storage, read_write> c : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(16, 16)
fn main(@builtin(global_invocation_id) gid : vec3<u32>,
        @builtin(workgroup_id) wid : vec3<u32>) {
    let row = gid.x + params.rowOffset;
    let col = gid.y + params.colOffset;
    if (row < params.m && col < params.n) {
        let kBegin = wid.z * params.kChunk;
        let kEnd = min(params.k, kBegin + params.kChunk);
        var accRe : f32 = 0.0;
        var accIm : f32 = 0.0;
        for (var l : u32 = kBegin; l < kEnd; l = l + 1u) {
            let ia = l * params.m + row;
            let ib = col * params.k + l;
            let ar = a[2u * ia]; let aim = a[2u * ia + 1u];
            let br = b[2u * ib]; let bim = b[2u * ib + 1u];
            accRe = accRe + ar * br - aim * bim;
            accIm = accIm + ar * bim + aim * br;
        }
        let ic = wid.z * params.m * params.n + col * params.m + row;
        c[2u * ic] = accRe;
        c[2u * ic + 1u] = accIm;
    }
}
)WGSL";
//=============================================================================
// split k when one thread would loop too long or the output alone cannot fill the GPU
static uint32_t
chooseChunkCount(uint32_t m, uint32_t k, uint32_t n)
{
    const uint32_t chunkLength = 4096u;
    uint64_t outputs = (uint64_t)m * (uint64_t)n;
    if (k <= chunkLength || (outputs >= 65536u && k <= 65536u)) {
        return 1u;
    }
    uint64_t chunks = ((uint64_t)k + chunkLength - 1u) / chunkLength;
    return (uint32_t)std::min<uint64_t>(chunks, 65535u);
}
//=============================================================================
// group is the number of rows (and columns) of the output one workgroup covers
static void
dispatchMtimes(const std::string& key, const char* source, GpuArrayObject* a, GpuArrayObject* b,
    GpuArrayObject* output, uint32_t m, uint32_t k, uint32_t n, bool complex, uint32_t group,
    uint32_t groupCols = 0)
{
    GpuContext* context = GpuContext::getInstance();
    WGPUComputePipeline pipeline = context->pipelineFor(key, source, "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    uint32_t chunks = chooseChunkCount(m, k, n);
    uint32_t kChunk = (k + chunks - 1u) / chunks;
    kChunk = std::max<uint32_t>(16u, (kChunk + 15u) & ~15u);
    chunks = (k + kChunk - 1u) / kChunk;

    GpuArrayObject* partial = nullptr;
    if (chunks > 1) {
        partial
            = AllocateGpuArrayForOverwrite(Dimensions((indexType)m * n, chunks), "single", complex);
    }
    WGPUBuffer target = partial ? partial->buffer() : output->buffer();
    try {
        // large outputs are covered in blocks that fit the grid limits
        if (groupCols == 0) {
            groupCols = group;
        }
        uint32_t span = context->maxWorkgroupsPerDimension() * group;
        uint32_t spanCols = context->maxWorkgroupsPerDimension() * groupCols;
        for (uint32_t colOffset = 0; colOffset < n;
            colOffset += std::min(spanCols, n - colOffset)) {
            uint32_t cols = std::min(spanCols, n - colOffset);
            for (uint32_t rowOffset = 0; rowOffset < m;
                rowOffset += std::min(span, m - rowOffset)) {
                uint32_t rows = std::min(span, m - rowOffset);
                uint32_t params[6] = { m, k, n, kChunk, rowOffset, colOffset };
                GpuDispatchKernel(pipeline, { a->buffer(), b->buffer(), target }, params, 6,
                    (rows + group - 1u) / group, (cols + groupCols - 1u) / groupCols,
                    std::max(chunks, 1u));
            }
        }
        if (partial != nullptr) {
            // add the chunk results of every output element
            GpuLaneGeometry lane;
            lane.laneCount = m * n;
            lane.redLen = chunks;
            lane.before = m * n;
            GpuLaneSpec spec;
            if (complex) {
                spec.state = { { "accRe", "f32" }, { "accIm", "f32" } };
                spec.load = "    let vRe = a[2u * e];\n    let vIm = a[2u * e + 1u];\n";
                spec.mergeLoad = "    let vRe = other_accRe;\n    let vIm = other_accIm;\n";
                spec.init = "    accRe = vRe;\n    accIm = vIm;\n";
                spec.update = "    accRe = accRe + vRe;\n    accIm = accIm + vIm;\n";
                spec.store = "    c[2u * o] = accRe;\n    c[2u * o + 1u] = accIm;\n";
            } else {
                spec.state = { { "acc", "f32" } };
                spec.load = "    let v = a[e];\n";
                spec.mergeLoad = "    let v = other_acc;\n";
                spec.init = "    acc = v;\n";
                spec.update = "    acc = acc + v;\n";
                spec.store = "    c[o] = acc;\n";
            }
            spec.outputs = { "c" };
            GpuRunLaneReduce(complex ? "gpuArray:mtimes:csplit" : "gpuArray:mtimes:split", spec,
                lane, partial->buffer(), { output->buffer() });
        }
    } catch (...) {
        delete partial;
        throw;
    }
    delete partial;
}
//=============================================================================
static ArrayOf
complexMtimes(GpuArrayObject* a, GpuArrayObject* b, uint32_t m, uint32_t k, uint32_t n)
{
    GpuArrayObject* aTemp = a->isComplex() ? nullptr : GpuPromoteToComplex(a);
    GpuArrayObject* bTemp = b->isComplex() ? nullptr : GpuPromoteToComplex(b);
    GpuArrayObject* aC = aTemp ? aTemp : a;
    GpuArrayObject* bC = bTemp ? bTemp : b;
    ArrayOf result;
    try {
        GpuArrayObject* output = AllocateGpuArrayForOverwrite(Dimensions(m, n), "single", true);
        result = ArrayOf::handle(output);
        if (m > 0 && n > 0) {
            dispatchMtimes(
                "gpuArray:mtimes_complex", MTIMES_COMPLEX_WGSL, aC, bC, output, m, k, n, true, 16u);
        }
    } catch (...) {
        delete aTemp;
        delete bTemp;
        throw;
    }
    delete aTemp;
    delete bTemp;
    return result;
}
//=============================================================================
// the real kernels of a large product: the fastest one on this device is chosen at the first large
// product, by timing each once on an internal 1024 x 1024 x 1024 product
struct MtimesVariant
{
    const char* key;
    const char* source;
    const char* workgroupSize;
    uint32_t groupRows;
    uint32_t groupCols;
};
static const MtimesVariant MTIMES_VARIANTS[] = {
    { "gpuArray:mtimes_block", nullptr, nullptr, 32u, 32u },
    { "gpuArray:mtimes_block8", nullptr, nullptr, 64u, 32u },
    { "gpuArray:mtimes_block8:16x4", nullptr, "@workgroup_size(16, 4)", 128u, 16u },
    { "gpuArray:mtimes_tiled", nullptr, nullptr, 64u, 64u },
};
static const int MTIMES_VARIANT_COUNT = 4;
static int g_mtimesVariant = -1;
static uint32_t g_mtimesVariantGeneration = 0;
//=============================================================================
static std::string
mtimesVariantSource(int variant)
{
    std::string source = variant == 0 ? MTIMES_BLOCK_WGSL
        : variant == 3                ? MTIMES_TILED_WGSL
                                      : MTIMES_BLOCK8_WGSL;
    if (MTIMES_VARIANTS[variant].workgroupSize != nullptr) {
        size_t pos = source.find("@workgroup_size(8, 8)");
        source.replace(pos, 21, MTIMES_VARIANTS[variant].workgroupSize);
    }
    return source;
}
//=============================================================================
static void
runMtimesVariant(int variant, GpuArrayObject* a, GpuArrayObject* b, GpuArrayObject* output,
    uint32_t m, uint32_t k, uint32_t n)
{
    std::string source = mtimesVariantSource(variant);
    dispatchMtimes(MTIMES_VARIANTS[variant].key, source.c_str(), a, b, output, m, k, n, false,
        MTIMES_VARIANTS[variant].groupRows, MTIMES_VARIANTS[variant].groupCols);
}
//=============================================================================
static int
chooseMtimesVariant()
{
    GpuContext* context = GpuContext::getInstance();
    if (g_mtimesVariant >= 0 && g_mtimesVariantGeneration == context->deviceGeneration()) {
        return g_mtimesVariant;
    }
    // the choice made in an earlier session on this device, kept by its kernel name
    std::string saved;
    if (GpuDiskCacheReadText("mtimes-variant", saved)) {
        for (int variant = 0; variant < MTIMES_VARIANT_COUNT; ++variant) {
            if (saved == MTIMES_VARIANTS[variant].key) {
                g_mtimesVariant = variant;
                g_mtimesVariantGeneration = context->deviceGeneration();
                return variant;
            }
        }
    }
    const uint32_t size = 1024u;
    GpuArrayObject* x = AllocateGpuArrayForOverwrite(Dimensions(size, size));
    ArrayOf xOwner = ArrayOf::handle(x);
    GpuArrayObject* y = AllocateGpuArrayForOverwrite(Dimensions(size, size));
    ArrayOf yOwner = ArrayOf::handle(y);
    GpuArrayObject* z = AllocateGpuArrayForOverwrite(Dimensions(size, size));
    ArrayOf zOwner = ArrayOf::handle(z);
    int best = 1;
    double bestTime = 0;
    for (int variant = 0; variant < MTIMES_VARIANT_COUNT; ++variant) {
        // the first run compiles the kernel and warms the caches
        runMtimesVariant(variant, x, y, z, size, size, size);
        context->waitIdle();
        auto begin = std::chrono::steady_clock::now();
        runMtimesVariant(variant, x, y, z, size, size, size);
        context->waitIdle();
        double elapsed
            = std::chrono::duration<double>(std::chrono::steady_clock::now() - begin).count();
        if (variant == 0 || elapsed < bestTime) {
            best = variant;
            bestTime = elapsed;
        }
    }
    g_mtimesVariant = best;
    g_mtimesVariantGeneration = context->deviceGeneration();
    GpuDiskCacheWriteText("mtimes-variant", MTIMES_VARIANTS[best].key);
    return best;
}
//=============================================================================
static void
realMtimes(GpuArrayObject* a, GpuArrayObject* b, GpuArrayObject* output, uint32_t m, uint32_t k,
    uint32_t n)
{
    // small or thin products keep the 4 x 4 block: the choice is made for large ones
    bool large = (uint64_t)m * (uint64_t)n >= 262144u && k >= 256u && m >= 64u && n >= 64u;
    runMtimesVariant(large ? chooseMtimesVariant() : 0, a, b, output, m, k, n);
}
//=============================================================================
// a few outputs over a long inner dimension (x' * y, x' * A with few columns): thread g sums the
// terms g, g + G, g + 2G... of each output (neighbour threads read neighbour elements), then the
// G partial sums of each output are added by a reduction
static const uint32_t SPLIT_THREADS = 16384u;
static const char* MTIMES_SPLIT_WGSL = R"WGSL(
struct Params { m : u32, n : u32, k : u32, threads : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> b : array<f32>;
@group(0) @binding(2) var<storage, read_write> partial : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
fn av(i : u32) -> vec2<f32> {
    @AV@
}
fn bv(i : u32) -> vec2<f32> {
    @BV@
}
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let mn = params.m * params.n;
    let g = gid.x;
    if (g >= params.threads) {
        return;
    }
    for (var ij = 0u; ij < mn; ij = ij + 1u) {
        let i = ij % params.m;
        let j = ij / params.m;
        var acc = vec2<f32>(0.0, 0.0);
        for (var l = g; l < params.k; l = l + params.threads) {
            let x = av(i + l * params.m);
            let y = bv(l + j * params.k);
            acc = acc + vec2<f32>(x.x * y.x - x.y * y.y, x.x * y.y + x.y * y.x);
        }
        let t = ij + mn * g;
        @STORE@
    }
}
)WGSL";
//=============================================================================
static bool
useSplitProduct(uint32_t m, uint32_t k, uint32_t n)
{
    return (uint64_t)m * n <= 64u && k >= 4096u;
}
//=============================================================================
static ArrayOf
splitMtimes(GpuArrayObject* a, GpuArrayObject* b, uint32_t m, uint32_t k, uint32_t n)
{
    bool aComplex = a->isComplex();
    bool bComplex = b->isComplex();
    bool complex = aComplex || bComplex;
    std::string source = MTIMES_SPLIT_WGSL;
    auto put = [&source](const std::string& key, const std::string& text) {
        size_t pos;
        while ((pos = source.find(key)) != std::string::npos) {
            source.replace(pos, key.size(), text);
        }
    };
    put("@AV@",
        aComplex ? "return vec2<f32>(a[2u * i], a[2u * i + 1u]);" : "return vec2<f32>(a[i], 0.0);");
    put("@BV@",
        bComplex ? "return vec2<f32>(b[2u * i], b[2u * i + 1u]);" : "return vec2<f32>(b[i], 0.0);");
    put("@STORE@",
        complex ? "partial[2u * t] = acc.x;\n    partial[2u * t + 1u] = acc.y;"
                : "partial[t] = acc.x;");
    std::string key
        = std::string("gpuArray:mtimes_split:") + (aComplex ? "c" : "r") + (bComplex ? "c" : "r");
    WGPUComputePipeline pipeline
        = GpuContext::getInstance()->pipelineFor(key, source.c_str(), "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    uint32_t threads = std::min<uint32_t>(SPLIT_THREADS, (k + 7u) / 8u);
    uint32_t mn = m * n;
    std::unique_ptr<GpuArrayObject> partial(
        AllocateGpuArrayForOverwrite(Dimensions(mn, threads), "single", complex));
    uint32_t params[4] = { m, n, k, threads };
    GpuDispatchKernel(pipeline, { a->buffer(), b->buffer(), partial->buffer() }, params, 4,
        (threads + 255u) / 256u, 1);
    ArrayOf sums = GpuSum(partial.get(), 2);
    GpuArrayObject* summed = AsGpuArrayObject(sums);
    return ArrayOf::handle(GpuArrayObject::view(summed, Dimensions(m, n)));
}
//=============================================================================
ArrayOf
GpuMtimes(GpuArrayObject* a, GpuArrayObject* b)
{
    GpuContext* context = GpuContext::getInstance();
    if (a == nullptr || b == nullptr || !a->isValid() || !b->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    // scalar * matrix routes to the elementwise kernel (handles complex and
    // int32, which the tiled f32 GEMM below cannot)
    if (a->dimensions().isScalar() || b->dimensions().isScalar()) {
        return GpuTimes(a, b);
    }
    // integer matrix * matrix is not defined (the scalar case was handled just
    // above); this matches the host, which requires a scalar operand
    if (a->isRawIntStorage() || b->isRawIntStorage() || !GpuIntegerResultType(a, a).empty()
        || !GpuIntegerResultType(b, b).empty()) {
        Error(L"Nelson:mtimes:integerRequiresScalar",
            L"Integer matrix multiplication requires at least one scalar operand.");
    }
    Dimensions dimsA = a->dimensions();
    Dimensions dimsB = b->dimensions();
    if (!dimsA.is2D() || !dimsB.is2D()) {
        Error(L"Nelson:mtimes:inputsNot2D",
            L"Inputs must be 2-D, or at least one input must be scalar.");
    }
    uint32_t m = (uint32_t)dimsA.rows();
    uint32_t k = (uint32_t)dimsA.columns();
    uint32_t n = (uint32_t)dimsB.columns();
    if ((uint32_t)dimsB.rows() != k) {
        Error(L"Nelson:innerdim", L"Incorrect dimensions for matrix multiplication.");
    }
    if (m > 0 && n > 0 && useSplitProduct(m, k, n)) {
        return splitMtimes(a, b, m, k, n);
    }
    if (a->isComplex() || b->isComplex()) {
        return complexMtimes(a, b, m, k, n);
    }
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(Dimensions(m, n));
    ArrayOf result = ArrayOf::handle(output);
    if (m > 0 && n > 0) {
        realMtimes(a, b, output, m, k, n);
    }
    return result;
}
//=============================================================================
// Z(:, :, p) = X(:, :, p) * Y(:, :, p): one thread per element of Z, a single page is repeated
static const char* PAGEMTIMES_WGSL = R"WGSL(
struct Params { n : u32, m : u32, k : u32, cols : u32, aPages : u32, bPages : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> b : array<f32>;
@group(0) @binding(2) var<storage, read_write> c : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let o = gid.x;
    if (o < params.n) {
        let pageSize = params.m * params.cols;
        let page = o / pageSize;
        let e = o % pageSize;
        let aBase = min(page, params.aPages - 1u) * params.m * params.k + e % params.m;
        let bBase = min(page, params.bPages - 1u) * params.k * params.cols
            + (e / params.m) * params.k;
        var acc : f32 = 0.0;
        for (var l = 0u; l < params.k; l = l + 1u) {
            acc = acc + a[aBase + l * params.m] * b[bBase + l];
        }
        c[o] = acc;
    }
}
)WGSL";
//=============================================================================
ArrayOf
GpuPageMtimes(GpuArrayObject* a, GpuArrayObject* b)
{
    GpuContext* context = GpuContext::getInstance();
    if (a == nullptr || b == nullptr || !a->isValid() || !b->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    if (a->isComplex() || b->isComplex()) {
        Error(L"Nelson:gpuArray:complexUnsupported",
            L"This operation is not supported for complex gpuArray yet.");
    }
    if (a->isRawIntStorage() || b->isRawIntStorage() || !GpuIntegerResultType(a, a).empty()
        || !GpuIntegerResultType(b, b).empty()) {
        Error(L"Nelson:mtimes:integerRequiresScalar",
            L"Integer matrix multiplication requires at least one scalar operand.");
    }
    Dimensions dimsA = a->dimensions();
    Dimensions dimsB = b->dimensions();
    indexType m = dimsA.dimensionLength(0);
    indexType k = dimsA.dimensionLength(1);
    indexType n = dimsB.dimensionLength(1);
    if (dimsB.dimensionLength(0) != k) {
        Error(L"Nelson:innerdim", L"Incorrect dimensions for matrix multiplication.");
    }
    // pages of both operands match, or one operand is a single page
    indexType aPages = (m * k == 0) ? 0 : dimsA.elementCount() / (m * k);
    indexType bPages = (k * n == 0) ? 0 : dimsB.elementCount() / (k * n);
    const Dimensions& pageSource = (aPages >= bPages) ? dimsA : dimsB;
    bool samePages = (dimsA.length() == dimsB.length());
    for (indexType d = 2; samePages && d < dimsA.length(); ++d) {
        samePages = (dimsA.dimensionLength(d) == dimsB.dimensionLength(d));
    }
    if (!samePages && aPages != 1 && bPages != 1) {
        Error(
            L"Nelson:gpuArray:sizeMismatch", L"Arrays have incompatible sizes for this operation.");
    }
    std::vector<indexType> outVec = { m, n };
    for (indexType d = 2; d < pageSource.length(); ++d) {
        outVec.push_back(pageSource.dimensionLength(d));
    }
    Dimensions outDims(outVec);
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(outDims);
    ArrayOf result = ArrayOf::handle(output);
    uint64_t count = (uint64_t)outDims.elementCount();
    if (count == 0) {
        return result;
    }
    WGPUComputePipeline pipeline
        = context->pipelineFor("gpuArray:pagemtimes", PAGEMTIMES_WGSL, "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    uint32_t params[6] = { (uint32_t)count, (uint32_t)m, (uint32_t)k, (uint32_t)n, (uint32_t)aPages,
        (uint32_t)bPages };
    GpuDispatchKernel(pipeline, { a->buffer(), b->buffer(), output->buffer() }, params, 6,
        (uint32_t)((count + 255u) / 256u), 1);
    return result;
}
//=============================================================================
// X(:, :, p) = A(:, :, p) \ B(:, :, p), or inv(A(:, :, p)): one thread per page, Gauss-Jordan
// elimination with partial pivoting on the augmented matrix [A B], n <= 16 and n + k <= 32.
// A singular page gives Inf, like the host. A single page is repeated over the pages.
static const char* PAGESOLVE_WGSL = R"WGSL(
struct Params { pages : u32, n : u32, k : u32, aPages : u32, bPages : u32, inverse : u32,
    p0 : u32, p1 : u32 };
@group(0) @binding(0) var<storage, read> a : array<f32>;
@group(0) @binding(1) var<storage, read> b : array<f32>;
@group(0) @binding(2) var<storage, read_write> x : array<f32>;
@group(0) @binding(3) var<uniform> params : Params;
const N : u32 = @N@u;
const K : u32 = @K@u;
var<private> w : array<f32, @SIZE@>;
@compute @workgroup_size(64)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let page = gid.x;
    if (page >= params.pages) {
        return;
    }
    let n = N;
    let k = K;
    let width = n + k;
    let aBase = min(page, params.aPages - 1u) * n * n;
    let bBase = min(page, params.bPages - 1u) * n * k;
    for (var r = 0u; r < n; r = r + 1u) {
        for (var c = 0u; c < n; c = c + 1u) {
            w[r * width + c] = a[aBase + c * n + r];
        }
        for (var c = 0u; c < k; c = c + 1u) {
            var v : f32 = 0.0;
            if (params.inverse != 0u) {
                if (c == r) {
                    v = 1.0;
                }
            } else {
                v = b[bBase + c * n + r];
            }
            w[r * width + n + c] = v;
        }
    }
    var singular = false;
    for (var col = 0u; col < n; col = col + 1u) {
        var piv = col;
        var best = abs(w[col * width + col]);
        for (var r = col + 1u; r < n; r = r + 1u) {
            let v = abs(w[r * width + col]);
            if (v > best) {
                best = v;
                piv = r;
            }
        }
        if (!(best > 0.0)) {
            singular = true;
            break;
        }
        if (piv != col) {
            for (var c = 0u; c < width; c = c + 1u) {
                let t = w[col * width + c];
                w[col * width + c] = w[piv * width + c];
                w[piv * width + c] = t;
            }
        }
        let d = w[col * width + col];
        for (var c = 0u; c < width; c = c + 1u) {
            w[col * width + c] = w[col * width + c] / d;
        }
        for (var r = 0u; r < n; r = r + 1u) {
            if (r != col) {
                let f = w[r * width + col];
                if (f != 0.0) {
                    for (var c = 0u; c < width; c = c + 1u) {
                        w[r * width + c] = w[r * width + c] - f * w[col * width + c];
                    }
                }
            }
        }
    }
    var infBits = 0x7F800000u;
    let inf = bitcast<f32>(infBits);
    let xBase = page * n * k;
    for (var r = 0u; r < n; r = r + 1u) {
        for (var c = 0u; c < k; c = c + 1u) {
            x[xBase + c * n + r] = select(w[r * width + n + c], inf, singular);
        }
    }
}
)WGSL";
//=============================================================================
static ArrayOf
pageSolve(GpuArrayObject* a, GpuArrayObject* b, bool inverse)
{
    GpuContext* context = GpuContext::getInstance();
    if (a == nullptr || !a->isValid() || (!inverse && (b == nullptr || !b->isValid()))) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    if (a->isComplex() || (!inverse && b->isComplex())) {
        Error(L"Nelson:gpuArray:complexUnsupported",
            L"This operation is not supported for complex gpuArray yet.");
    }
    Dimensions dimsA = a->dimensions();
    indexType n = dimsA.dimensionLength(0);
    if (dimsA.dimensionLength(1) != n) {
        Error(L"Nelson:gpuArray:squareMatrixRequired", L"Pages must be square matrices.");
    }
    if (n < 1 || n > 16) {
        Error(L"Nelson:gpuArray:pageSizeUnsupported:rowCount",
            L"Pages of 1 to 16 rows are supported on the device.");
    }
    Dimensions dimsB = inverse ? dimsA : b->dimensions();
    indexType k = inverse ? n : dimsB.dimensionLength(1);
    if (dimsB.dimensionLength(0) != n) {
        Error(
            L"Nelson:gpuArray:sizeMismatch", L"Arrays have incompatible sizes for this operation.");
    }
    if (n + k > 32) {
        Error(L"Nelson:gpuArray:pageSizeUnsupported:columnCount",
            L"At most 32 columns in the pages of the system are supported on the device.");
    }
    indexType aPages = dimsA.elementCount() / (n * n);
    indexType bPages = (k == 0) ? 0 : dimsB.elementCount() / (n * k);
    bool samePages = (dimsA.length() == dimsB.length());
    for (indexType d = 2; samePages && d < dimsA.length(); ++d) {
        samePages = (dimsA.dimensionLength(d) == dimsB.dimensionLength(d));
    }
    if (!samePages && aPages != 1 && bPages != 1) {
        Error(
            L"Nelson:gpuArray:sizeMismatch", L"Arrays have incompatible sizes for this operation.");
    }
    const Dimensions& pageSource = (aPages >= bPages) ? dimsA : dimsB;
    std::vector<indexType> outVec = { n, k };
    for (indexType d = 2; d < pageSource.length(); ++d) {
        outVec.push_back(pageSource.dimensionLength(d));
    }
    Dimensions outDims(outVec);
    GpuArrayObject* output = AllocateGpuArrayForOverwrite(outDims);
    ArrayOf result = ArrayOf::handle(output);
    indexType pages = std::max(aPages, bPages);
    if (outDims.elementCount() == 0 || pages == 0) {
        return result;
    }
    // the sizes of the pages are constants of the kernel: the loops unroll and the working
    // matrix of a thread has exactly the size it needs
    std::string source = PAGESOLVE_WGSL;
    auto replaceAll = [&source](const std::string& token, const std::string& value) {
        for (size_t at = source.find(token); at != std::string::npos; at = source.find(token)) {
            source.replace(at, token.size(), value);
        }
    };
    replaceAll("@N@", std::to_string(n));
    replaceAll("@K@", std::to_string(k));
    replaceAll("@SIZE@", std::to_string(n * (n + k)));
    std::string key = "gpuArray:pagesolve:" + std::to_string(n) + ":" + std::to_string(k);
    WGPUComputePipeline pipeline = context->pipelineFor(key, source.c_str(), "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    uint32_t params[8] = { (uint32_t)pages, (uint32_t)n, (uint32_t)k, (uint32_t)aPages,
        (uint32_t)bPages, inverse ? 1u : 0u, 0u, 0u };
    GpuArrayObject* second = inverse ? a : b;
    GpuDispatchKernel(pipeline, { a->buffer(), second->buffer(), output->buffer() }, params, 8,
        (uint32_t)((pages + 63u) / 64u), 1);
    return result;
}
//=============================================================================
ArrayOf
GpuPageInv(GpuArrayObject* a)
{
    return pageSolve(a, nullptr, true);
}
//=============================================================================
ArrayOf
GpuPageMldivide(GpuArrayObject* a, GpuArrayObject* b)
{
    return pageSolve(a, b, false);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
