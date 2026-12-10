//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <vector>
#include "GpuKernels.hpp"
#include <algorithm>
#include "GpuDispatch.hpp"
#include "GpuContext.hpp"
#include "GpuTransfer.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// stable order of two elements given by value (xr, xi: real and imaginary parts, or raw integer
// bits in xr) and lane position: value, then NaN placement, then original position
static std::string
orderWgsl(GpuStorage storage, bool complex)
{
    std::string s
        = "fn isNan(x : f32) -> bool {\n"
          "    return (bitcast<u32>(x) & 0x7fffffffu) > 0x7f800000u;\n"
          "}\n"
          "fn order(xr : f32, xi : f32, kx : u32, yr : f32, yi : f32, ky : u32) -> bool {\n";
    if (storage != GpuStorage::Float32) {
        std::string T = (storage == GpuStorage::Uint32) ? "u32" : "i32";
        return s + "    let x = bitcast<" + T + ">(xr);\n    let y = bitcast<" + T
            + ">(yr);\n"
              "    if (x != y) { if (params.descend != 0u) { return x > y; } return x < y; }\n"
              "    return kx < ky;\n}\n";
    }
    // NaN goes last in ascending order and first in descending order
    std::string nanRule
        = "    if (nx != ny) { if (params.descend != 0u) { return nx; } return ny; }\n";
    if (complex) {
        // by magnitude, then by angle
        return s
            + "    let x = xr * xr + xi * xi;\n    let y = yr * yr + yi * yi;\n"
              "    let nx = isNan(x);\n    let ny = isNan(y);\n"
            + nanRule
            + "    if (!nx) {\n"
              "        if (x != y) { if (params.descend != 0u) { return x > y; } return x < y; }\n"
              "        let gx = atan2(xi, xr);\n        let gy = atan2(yi, yr);\n"
              "        if (gx != gy) { if (params.descend != 0u) { return gx > gy; } return gx < "
              "gy; }\n"
              "    }\n    return kx < ky;\n}\n";
    }
    return s
        + "    let x = xr;\n    let y = yr;\n"
          "    let nx = isNan(x);\n    let ny = isNan(y);\n"
        + nanRule
        + "    if (!nx && x != y) { if (params.descend != 0u) { return x > y; } return x < y; }\n"
          "    return kx < ky;\n}\n";
}
//=============================================================================
static const char* SORT_PARAMS_WGSL
    = "struct Params { pairCount : u32, redLen : u32, before : u32, half : u32,\n"
      "    block : u32, dist : u32, flip : u32, descend : u32 };\n"
      "@group(0) @binding(0) var<storage, read_write> vals : array<f32>;\n"
      "@group(0) @binding(1) var<storage, read_write> idx : array<f32>;\n"
      "@group(0) @binding(2) var<uniform> params : Params;\n";
//=============================================================================
// one compare-exchange per thread for one step of a bitonic sort along every lane
static std::string
buildBitonicStepWgsl(GpuStorage storage, bool complex)
{
    std::string swap = complex
        ? "        let tr = vals[2u * pi]; vals[2u * pi] = vals[2u * pl]; vals[2u * pl] = tr;\n"
          "        let ti = vals[2u * pi + 1u]; vals[2u * pi + 1u] = vals[2u * pl + 1u];\n"
          "        vals[2u * pl + 1u] = ti;\n"
        : "        let tv = vals[pi]; vals[pi] = vals[pl]; vals[pl] = tv;\n";
    std::string precedes = complex
        ? "    if (order(vals[2u * pl], vals[2u * pl + 1u], bitcast<u32>(idx[pl]), vals[2u * pi],\n"
          "        vals[2u * pi + 1u], bitcast<u32>(idx[pi]))) {\n"
        : "    if (order(vals[pl], 0.0, bitcast<u32>(idx[pl]), vals[pi], 0.0, "
          "bitcast<u32>(idx[pi]))) {\n";
    return std::string(SORT_PARAMS_WGSL) + orderWgsl(storage, complex)
        + "@compute @workgroup_size(256)\n"
          "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {\n"
          "    let t = gid.x;\n"
          "    if (t >= params.pairCount) { return; }\n"
          "    let lane = t / params.half;\n"
          "    let p = t % params.half;\n"
          "    var i : u32;\n"
          "    var l : u32;\n"
          "    if (params.flip != 0u) {\n"
          "        let h = params.block / 2u;\n"
          "        let first = (p / h) * params.block;\n"
          "        i = first + p % h;\n"
          "        l = first + params.block - 1u - p % h;\n"
          "    } else {\n"
          "        i = 2u * params.dist * (p / params.dist) + p % params.dist;\n"
          "        l = i + params.dist;\n"
          "    }\n"
          // positions past the lane end act as +infinity and never move
          "    if (l >= params.redLen) { return; }\n"
          "    let iB = lane % params.before;\n"
          "    let iA = lane / params.before;\n"
          "    let start = iB + iA * (params.before * params.redLen);\n"
          "    let pi = start + i * params.before;\n"
          "    let pl = start + l * params.before;\n"
        + precedes + swap
        + "        let tk = idx[pi]; idx[pi] = idx[pl]; idx[pl] = tk;\n"
          "    }\n}\n";
}
//=============================================================================
// two steps of a bitonic merge in one pass, distances params.dist and params.dist / 2: each
// thread holds the four positions b, b + d/2, b + d, b + 3d/2 and compares them in registers, so
// the array is read and written once instead of twice (positions past the lane end act as
// +infinity and never move)
static std::string
buildBitonicDoubleStepWgsl(GpuStorage storage, bool complex)
{
    std::string T = complex ? "vec2<f32>" : "f32";
    std::string load = complex ? "vec2<f32>(vals[2u * q], vals[2u * q + 1u])" : "vals[q]";
    std::string precedes
        = complex ? "order(y.x, y.y, ky, x.x, x.y, kx)" : "order(y, 0.0, ky, x, 0.0, kx)";
    std::string store = complex
        ? "        vals[2u * q] = v[k].x;\n        vals[2u * q + 1u] = v[k].y;\n"
        : "        vals[q] = v[k];\n";
    return std::string(SORT_PARAMS_WGSL) + orderWgsl(storage, complex) + "var<private> v : array<"
        + T
        + ", 4>;\n"
          "var<private> key : array<u32, 4>;\n"
          "var<private> live : array<bool, 4>;\n"
          "fn exchange(a : u32, b : u32) {\n"
          "    if (!live[b]) { return; }\n"
          "    let x = v[a];\n    let y = v[b];\n"
          "    let kx = key[a];\n    let ky = key[b];\n"
          "    if ("
        + precedes
        + ") {\n"
          "        v[a] = y; v[b] = x; key[a] = ky; key[b] = kx;\n"
          "    }\n"
          "}\n"
          "@compute @workgroup_size(256)\n"
          "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {\n"
          "    let t = gid.x;\n"
          "    let quarter = params.half / 2u;\n"
          "    if (t >= params.pairCount / 2u) { return; }\n"
          "    let lane = t / quarter;\n"
          "    let p = t % quarter;\n"
          "    let d2 = params.dist / 2u;\n"
          "    let b = 4u * d2 * (p / d2) + p % d2;\n"
          "    let iB = lane % params.before;\n"
          "    let iA = lane / params.before;\n"
          "    let start = iB + iA * (params.before * params.redLen);\n"
          "    var at : array<u32, 4>;\n"
          "    at[0] = b; at[1] = b + d2; at[2] = b + params.dist; at[3] = b + params.dist + d2;\n"
          "    for (var k = 0u; k < 4u; k = k + 1u) {\n"
          "        live[k] = at[k] < params.redLen;\n"
          "        if (live[k]) {\n"
          "            let q = start + at[k] * params.before;\n"
          "            v[k] = "
        + load
        + ";\n"
          "            key[k] = bitcast<u32>(idx[q]);\n"
          "        }\n"
          "    }\n"
          "    exchange(0u, 2u);\n    exchange(1u, 3u);\n"
          "    exchange(0u, 1u);\n    exchange(2u, 3u);\n"
          "    for (var k = 0u; k < 4u; k = k + 1u) {\n"
          "        if (!live[k]) { continue; }\n"
          "        let q = start + at[k] * params.before;\n"
        + store
        + "        idx[q] = bitcast<f32>(key[k]);\n"
          "    }\n"
          "}\n";
}
//=============================================================================
// `tile` (params.dist, a power of two up to SORT_TILE) consecutive lane positions sorted by one
// workgroup in shared memory: with flip, every bitonic step up to blocks of `tile`; without, the
// steps of distance tile / 2 down to 1 of the current block (larger distances run as global steps)
static const uint32_t SORT_TILE = 1024u;
static std::string
buildBitonicTileWgsl(GpuStorage storage, bool complex)
{
    std::string imagDecl = complex ? "var<workgroup> si : array<f32, 1024>;\n" : "";
    std::string loadImag = complex ? "            si[li] = vals[2u * p + 1u];\n" : "";
    std::string loadReal
        = complex ? "            sr[li] = vals[2u * p];\n" : "            sr[li] = vals[p];\n";
    std::string storeVal = complex
        ? "            vals[2u * p] = sr[li];\n            vals[2u * p + 1u] = si[li];\n"
        : "            vals[p] = sr[li];\n";
    std::string imagI = complex ? "si[i]" : "0.0";
    std::string imagL = complex ? "si[l]" : "0.0";
    std::string swapImag = complex ? "        let ti = si[i]; si[i] = si[l]; si[l] = ti;\n" : "";
    return std::string(SORT_PARAMS_WGSL) + orderWgsl(storage, complex)
        + "var<workgroup> sr : array<f32, 1024>;\n" + imagDecl
        + "var<workgroup> sk : array<u32, 1024>;\n"
          "fn exchange(i : u32, l : u32, base : u32) {\n"
          "    if (base + l >= params.redLen) { return; }\n"
          "    if (order(sr[l], "
        + imagL + ", sk[l], sr[i], " + imagI
        + ", sk[i])) {\n"
          "        let tr = sr[i]; sr[i] = sr[l]; sr[l] = tr;\n"
        + swapImag
        + "        let tk = sk[i]; sk[i] = sk[l]; sk[l] = tk;\n"
          "    }\n"
          "}\n"
          "@compute @workgroup_size(256)\n"
          "fn main(@builtin(workgroup_id) wid : vec3<u32>, @builtin(num_workgroups) nwg : "
          "vec3<u32>,\n"
          "        @builtin(local_invocation_index) t : u32) {\n"
          "    let w = wid.x + wid.y * nwg.x;\n"
          "    let tile = params.dist;\n"
          "    let pairs = tile / 2u;\n"
          "    let tilesPerLane = 2u * params.half / tile;\n"
          "    if (w >= params.pairCount / pairs) { return; }\n"
          "    let lane = w / tilesPerLane;\n"
          "    let base = (w % tilesPerLane) * tile;\n"
          "    let iB = lane % params.before;\n"
          "    let iA = lane / params.before;\n"
          "    let start = iB + iA * (params.before * params.redLen);\n"
          "    for (var li = t; li < tile; li = li + 256u) {\n"
          "        if (base + li < params.redLen) {\n"
          "            let p = start + (base + li) * params.before;\n"
        + loadReal + loadImag
        + "            sk[li] = bitcast<u32>(idx[p]);\n"
          "        }\n"
          "    }\n"
          "    workgroupBarrier();\n"
          "    if (params.flip != 0u) {\n"
          "        for (var block = 2u; block <= tile; block = block * 2u) {\n"
          "            let h = block / 2u;\n"
          "            for (var q = t; q < pairs; q = q + 256u) {\n"
          "                let first = (q / h) * block;\n"
          "                exchange(first + q % h, first + block - 1u - q % h, base);\n"
          "            }\n"
          "            workgroupBarrier();\n"
          "            for (var dist = block / 4u; dist >= 1u; dist = dist / 2u) {\n"
          "                for (var q = t; q < pairs; q = q + 256u) {\n"
          "                    let i = 2u * dist * (q / dist) + q % dist;\n"
          "                    exchange(i, i + dist, base);\n"
          "                }\n"
          "                workgroupBarrier();\n"
          "            }\n"
          "        }\n"
          "    } else {\n"
          "        for (var dist = pairs; dist >= 1u; dist = dist / 2u) {\n"
          "            for (var q = t; q < pairs; q = q + 256u) {\n"
          "                let i = 2u * dist * (q / dist) + q % dist;\n"
          "                exchange(i, i + dist, base);\n"
          "            }\n"
          "            workgroupBarrier();\n"
          "        }\n"
          "    }\n"
          "    for (var li = t; li < tile; li = li + 256u) {\n"
          "        if (base + li < params.redLen) {\n"
          "            let p = start + (base + li) * params.before;\n"
        + storeVal
        + "            idx[p] = bitcast<f32>(sk[li]);\n"
          "        }\n"
          "    }\n"
          "}\n";
}
//=============================================================================
// idx holds the lane position as raw u32 bits while sorting, then 1-based f32
static const char* SORT_INDEX_INIT_WGSL = R"WGSL(
struct Params { n : u32, redLen : u32, before : u32 };
@group(0) @binding(0) var<storage, read_write> idx : array<f32>;
@group(0) @binding(1) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i < params.n) {
        idx[i] = bitcast<f32>((i / params.before) % params.redLen);
    }
}
)WGSL";
//=============================================================================
static const char* SORT_INDEX_FINISH_WGSL = R"WGSL(
struct Params { n : u32 };
@group(0) @binding(0) var<storage, read_write> idx : array<f32>;
@group(0) @binding(1) var<uniform> params : Params;
@compute @workgroup_size(256)
fn main(@builtin(global_invocation_id) gid : vec3<u32>) {
    let i = gid.x;
    if (i < params.n) {
        idx[i] = f32(bitcast<u32>(idx[i]) + 1u);
    }
}
)WGSL";
//=============================================================================
static WGPUComputePipeline
sortPipeline(const std::string& key, const char* source)
{
    WGPUComputePipeline pipeline = GpuContext::getInstance()->pipelineFor(key, source, "main");
    if (pipeline == nullptr) {
        Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
    }
    return pipeline;
}
//=============================================================================
static void
bitonicSort(GpuArrayObject* values, GpuArrayObject* indices, const GpuLaneGeometry& lane,
    GpuStorage storage, bool complex, bool descend)
{
    uint32_t n = (uint32_t)values->elementCount();
    uint32_t workgroups = (n + 255u) / 256u;
    uint32_t initParams[3] = { n, lane.redLen, lane.before };
    GpuDispatchKernel(sortPipeline("gpuArray:sort:index", SORT_INDEX_INIT_WGSL),
        { indices->buffer() }, initParams, 3, workgroups, 1);

    uint32_t padded = 1;
    while (padded < lane.redLen) {
        padded <<= 1;
    }
    uint32_t half = padded / 2u;
    uint32_t pairCount = lane.laneCount * half;
    uint32_t descendFlag = descend ? 1u : 0u;
    std::string kind = complex
        ? "complex"
        : (storage == GpuStorage::Float32 ? "real"
                                          : (storage == GpuStorage::Uint32 ? "u32" : "i32"));
    WGPUComputePipeline global = sortPipeline(
        "gpuArray:sort:step:" + kind, buildBitonicStepWgsl(storage, complex).c_str());
    uint32_t groupCount = (pairCount + 255u) / 256u;
    WGPUComputePipeline twoSteps = nullptr;
    std::vector<GpuDispatchStep> steps;
    auto globalStep = [&](uint32_t block, uint32_t dist, uint32_t flip) {
        steps.push_back(
            { global, { pairCount, lane.redLen, lane.before, half, block, dist, flip, descendFlag },
                groupCount, 1, 1 });
    };
    // the steps of distances from `dist` down to `last`, two at a time while both are >= last
    auto descendSteps = [&](uint32_t block, uint32_t dist, uint32_t last) {
        while (dist >= 2u * last && half >= 2u) {
            if (twoSteps == nullptr) {
                twoSteps = sortPipeline("gpuArray:sort:twostep:" + kind,
                    buildBitonicDoubleStepWgsl(storage, complex).c_str());
            }
            steps.push_back({ twoSteps,
                { pairCount, lane.redLen, lane.before, half, block, dist, 0u, descendFlag },
                (pairCount / 2u + 255u) / 256u, 1, 1 });
            dist >>= 2;
        }
        if (dist >= last) {
            globalStep(block, dist, 0u);
        }
    };
    if (padded >= 32u) {
        // tiles sorted in shared memory, then each larger merge ends in shared memory too
        WGPUComputePipeline tile = sortPipeline(
            "gpuArray:sort:tile:" + kind, buildBitonicTileWgsl(storage, complex).c_str());
        uint32_t tileLength = std::min(padded, SORT_TILE);
        auto tileStep = [&](uint32_t block, uint32_t flip) {
            steps.push_back({ tile,
                { pairCount, lane.redLen, lane.before, half, block, tileLength, flip, descendFlag },
                pairCount / (tileLength / 2u), 1, 1 });
        };
        tileStep(tileLength, 1u);
        for (uint32_t block = 2u * tileLength; block <= padded; block <<= 1) {
            globalStep(block, block / 2u, 1u);
            if (block / 4u >= tileLength) {
                descendSteps(block, block / 4u, tileLength);
            }
            tileStep(block, 0u);
        }
    } else {
        // the first step of each merge compares mirrored pairs so every step sorts upward
        for (uint32_t block = 2; block <= padded; block <<= 1) {
            globalStep(block, block / 2u, 1u);
            if (block / 4u >= 1u) {
                descendSteps(block, block / 4u, 1u);
            }
        }
    }
    GpuDispatchSteps({ values->buffer(), indices->buffer() }, steps);

    uint32_t finishParams[1] = { n };
    GpuDispatchKernel(sortPipeline("gpuArray:sort:indexfinish", SORT_INDEX_FINISH_WGSL),
        { indices->buffer() }, finishParams, 1, workgroups, 1);
}
//=============================================================================
ArrayOfVector
GpuSort(GpuArrayObject* a, int dim, bool descend)
{
    GpuContext* context = GpuContext::getInstance();
    if (a == nullptr || !a->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    if (!context->isAvailable()) {
        Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
    }
    Dimensions dims = a->dimensions();
    ArrayOfVector retval;
    GpuLaneGeometry lane = GpuComputeLaneGeometry(dims, dim);

    if (lane.identity || lane.redLen <= 1 || dims.elementCount() == 0) {
        // nothing to reorder along a singleton dimension: indices are all 1
        indexType elementCount = dims.elementCount();
        single* ones = (single*)ArrayOf::allocateArrayOf(NLS_SINGLE, elementCount);
        for (indexType k = 0; k < elementCount; ++k) {
            ones[k] = 1.0f;
        }
        retval << ArrayOf::handle(CloneGpuArray(a));
        retval << CreateGpuArray(ArrayOf(NLS_SINGLE, dims, ones));
        return retval;
    }
    // sorted values start as a copy of the input (sorted in place on device)
    GpuArrayObject* values = CloneGpuArray(a);
    GpuArrayObject* indices = nullptr;
    try {
        indices = AllocateGpuArray(dims);
        bitonicSort(values, indices, lane, a->storageKind(), a->isComplex(), descend);
    } catch (...) {
        delete values;
        delete indices;
        throw;
    }
    retval << ArrayOf::handle(values);
    retval << ArrayOf::handle(indices);
    return retval;
}
//=============================================================================
ArrayOf
GpuFind(GpuArrayObject* a)
{
    if (a == nullptr || !a->isValid()) {
        Error(L"Nelson:gpuArray:invalidHandle", L"Invalid gpuArray handle.");
    }
    // find is not a natural data-parallel primitive (variable-size output):
    // read back the values and collect the non-zero linear positions on host,
    // then upload the resulting index list back to the device.
    ArrayOf host = GatherGpuArray(a);
    bool complex = a->isComplex();
    // gather may return a logical or integer class (int8/16/int32); read the
    // magnitudes as single so the non-zero test below is class-agnostic (the
    // != 0 test is exact for any integer, precision loss cannot turn a non-zero
    // value into zero). Complex stays interleaved (re, im) single.
    if (!complex) {
        host.promoteType(NLS_SINGLE);
    }
    Dimensions dims = host.dimensions();
    indexType elementCount = dims.elementCount();
    const single* values = (const single*)host.dataPointer();

    std::vector<single> found;
    for (indexType k = 0; k < elementCount; ++k) {
        // a complex element is non-zero when its real or imaginary part is
        bool nonzero
            = complex ? (values[2 * k] != 0.0f || values[2 * k + 1] != 0.0f) : (values[k] != 0.0f);
        if (nonzero) {
            found.push_back((single)(k + 1));
        }
    }
    // orientation: row vector input -> row result, else column
    bool rowInput = (dims.rows() == 1 && dims.length() <= 2);
    Dimensions outDims = rowInput ? Dimensions(1, (indexType)found.size())
                                  : Dimensions((indexType)found.size(), 1);
    single* destination = (single*)ArrayOf::allocateArrayOf(NLS_SINGLE, (indexType)found.size());
    for (size_t k = 0; k < found.size(); ++k) {
        destination[k] = found[k];
    }
    ArrayOf indicesHost(NLS_SINGLE, outDims, destination);
    return CreateGpuArray(indicesHost);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
