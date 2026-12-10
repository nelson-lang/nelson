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
#include <cctype>
#include <cstdio>
#include <map>
#include <mutex>
#include <set>
#include "GpuFusion.hpp"
#include "GpuArrayObject.hpp"
#include "GpuContext.hpp"
#include "GpuDispatch.hpp"
#include "GpuElementwiseMath.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// a chain longer than this runs before it grows (the kernel source grows with it)
static const uint32_t GPU_FUSION_MAX_DEPTH = 16;
//=============================================================================
static std::mutex&
registryMutex()
{
    static std::mutex mutex;
    return mutex;
}
//=============================================================================
static std::set<GpuArrayObject*>&
registry()
{
    static std::set<GpuArrayObject*> objects;
    return objects;
}
//=============================================================================
void
GpuFusionRegister(GpuArrayObject* object)
{
    std::lock_guard<std::mutex> lock(registryMutex());
    registry().insert(object);
}
//=============================================================================
void
GpuFusionUnregister(GpuArrayObject* object)
{
    std::lock_guard<std::mutex> lock(registryMutex());
    registry().erase(object);
}
//=============================================================================
GpuValue::GpuValue(WGPUBuffer buffer, uint32_t generation, uint64_t elementCount)
    : m_buffer(buffer), m_generation(generation), m_elementCount(elementCount)
{
}
//=============================================================================
GpuValue::GpuValue(std::shared_ptr<GpuFusedNode> node, uint64_t elementCount)
    : m_node(std::move(node)), m_elementCount(elementCount)
{
}
//=============================================================================
GpuValue::~GpuValue()
{
    if (m_buffer != nullptr) {
        // kept for the next array of the same size
        GpuContext::getInstance()->recycleBuffer(m_buffer, m_generation);
        m_buffer = nullptr;
    }
}
//=============================================================================
uint32_t
GpuValue::depth() const
{
    return isPending() ? m_node->depth : 0u;
}
//=============================================================================
bool
GpuFusionEnabled()
{
    return GpuContext::getInstance()->fusionEnabled();
}
//=============================================================================
static std::string
dimsKey(const Dimensions& dims)
{
    std::string text;
    for (indexType k = 0; k < dims.length(); ++k) {
        text += std::to_string(dims.dimensionLength(k)) + "x";
    }
    return text;
}
//=============================================================================
// one buffer read by the kernel
struct GpuFusionLeaf
{
    GpuValue* value;
    Dimensions dims;
    bool complex;
    std::shared_ptr<const GpuViewMap> view;
};
//=============================================================================
// WGSL of one fused kernel and the buffers it reads
struct GpuFusionEmission
{
    std::vector<GpuFusionLeaf> leaves;
    std::map<std::string, std::string> names;
    std::string body;
    bool helpers = false;
    size_t counter = 0;
    // functions the statements call, once each, and the seeds of the generators in order
    std::string functions;
    std::set<std::string> functionSet;
    std::vector<uint32_t> seeds;

    // name of the WGSL variable holding the value of `input` for the current element
    std::string
    emit(const GpuFusedInput& input)
    {
        GpuValue* value = input.value.get();
        bool pending = value->isPending();
        char address[32];
        std::snprintf(address, sizeof(address), "%p", (void*)value);
        std::string key = address;
        if (!pending) {
            key += ":" + dimsKey(input.dims);
            if (input.view != nullptr) {
                std::snprintf(address, sizeof(address), "%p", (const void*)input.view.get());
                key += ":v" + std::string(address);
            }
        }
        auto found = names.find(key);
        if (found != names.end()) {
            return found->second;
        }
        std::string name;
        if (!pending) {
            name = "l" + std::to_string(leaves.size());
            leaves.push_back({ value, input.dims, input.complex, input.view });
        } else {
            const GpuFusedNode& node = *value->node();
            std::vector<std::string> arguments;
            for (const GpuFusedInput& child : node.inputs) {
                arguments.push_back(emit(child));
            }
            name = "t" + std::to_string(counter++);
            body += std::string("    var ") + name + " : "
                + (node.complexResult ? "vec2<f32>" : "f32") + ";\n    {\n";
            std::string statement = node.statement;
            for (size_t s = 0; s < node.seeds.size(); ++s) {
                std::string marker = "$S" + std::to_string(s);
                std::string field = "params.g" + std::to_string(seeds.size());
                seeds.push_back(node.seeds[s]);
                for (size_t at = statement.find(marker); at != std::string::npos;
                    at = statement.find(marker, at + field.size())) {
                    statement.replace(at, marker.size(), field);
                }
            }
            if (!node.functions.empty() && functionSet.insert(node.functions).second) {
                functions += node.functions;
            }
            for (size_t k = 0; k < arguments.size(); ++k) {
                const std::string& prefix = node.inputNames[k];
                if (!node.pairInputs) {
                    body += "        let " + prefix + " : f32 = " + arguments[k] + ";\n";
                } else if (node.inputs[k].complex) {
                    body += "        let " + prefix + "r : f32 = " + arguments[k] + ".x;\n"
                        + "        let " + prefix + "i : f32 = " + arguments[k] + ".y;\n";
                } else {
                    body += "        let " + prefix + "r : f32 = " + arguments[k] + ";\n"
                        + "        let " + prefix + "i : f32 = 0.0;\n";
                }
            }
            if (node.complexResult) {
                body += "        var rr : f32 = 0.0;\n        var ri : f32 = 0.0;\n        "
                    + statement + "\n        " + name + " = vec2<f32>(rr, ri);\n    }\n";
            } else {
                body += "        var r : f32 = 0.0;\n        " + statement + "\n        " + name
                    + " = r;\n    }\n";
            }
            helpers = helpers || node.helpers;
        }
        names[key] = name;
        return name;
    }
};
//=============================================================================
// the kernel reads every operand with one step per dimension of the result when some operand is
// repeated along a dimension; otherwise with a single step (0 for a scalar, 1 for the others)
static bool
needsExpansion(const GpuFusionEmission& emission, const Dimensions& rootDims)
{
    for (const GpuFusionLeaf& leaf : emission.leaves) {
        if (leaf.view != nullptr || (!leaf.dims.isScalar() && !leaf.dims.equals(rootDims))) {
            return true;
        }
    }
    return false;
}
//=============================================================================
static bool
hasViews(const GpuFusionEmission& emission)
{
    for (const GpuFusionLeaf& leaf : emission.leaves) {
        if (leaf.view != nullptr) {
            return true;
        }
    }
    return false;
}
//=============================================================================
// WGSL of the fused kernel: one thread per element, one buffer per distinct operand
struct GpuFusionOutput
{
    std::string result;
    bool complex = false;
};
//=============================================================================
static std::string
fusedSource(
    const GpuFusionEmission& emission, const std::vector<GpuFusionOutput>& outputs, bool expand)
{
    size_t leafCount = emission.leaves.size();
    std::string source;
    if (emission.helpers) {
        source += GpuMathHelpersWgsl();
    }
    if (expand) {
        source += "struct Params { n : u32, rank : u32, pad0 : u32, pad1 : u32,\n"
                  "    lengths : array<vec4<u32>, 2>";
        for (size_t k = 0; k < leafCount; ++k) {
            source += ", steps" + std::to_string(k) + " : array<vec4<u32>, 2>";
            if (emission.leaves[k].view != nullptr) {
                source += ", starts" + std::to_string(k) + " : array<vec4<u32>, 2>";
            }
        }
        for (size_t g = 0; g < emission.seeds.size(); ++g) {
            source += ", g" + std::to_string(g) + " : u32";
        }
        source += " };\n";
    } else {
        source += "struct Params { n : u32";
        for (size_t k = 0; k < leafCount; ++k) {
            source += ", s" + std::to_string(k) + " : u32";
        }
        for (size_t g = 0; g < emission.seeds.size(); ++g) {
            source += ", g" + std::to_string(g) + " : u32";
        }
        source += " };\n";
    }
    source += emission.functions;
    for (size_t k = 0; k < leafCount; ++k) {
        source += "@group(0) @binding(" + std::to_string(k) + ") var<storage, read> in"
            + std::to_string(k) + " : array<f32>;\n";
    }
    size_t outBinding = leafCount;
    if (hasViews(emission)) {
        source += "@group(0) @binding(" + std::to_string(leafCount)
            + ") var<storage, read> lists : array<u32>;\n";
        outBinding = leafCount + 1;
    }
    for (size_t o = 0; o < outputs.size(); ++o) {
        source += "@group(0) @binding(" + std::to_string(outBinding + o)
            + ") var<storage, read_write> outv" + (o == 0 ? std::string() : std::to_string(o))
            + " : array<f32>;\n";
    }
    source += "@group(0) @binding(" + std::to_string(outBinding + outputs.size())
        + ") var<uniform> params : Params;\n"
          "@compute @workgroup_size(256)\n"
          "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {\n"
          "    let i = gid.x;\n"
          "    if (i >= params.n) { return; }\n"
          "    let idx = i;\n";
    if (expand) {
        for (size_t k = 0; k < leafCount; ++k) {
            source += "    var j" + std::to_string(k) + " = 0u;\n";
        }
        source += "    var rest = i;\n"
                  "    for (var d = 0u; d < params.rank; d = d + 1u) {\n"
                  "        let len = params.lengths[d / 4u][d % 4u];\n"
                  "        let c = rest % len;\n"
                  "        rest = rest / len;\n";
        for (size_t k = 0; k < leafCount; ++k) {
            std::string sk = std::to_string(k);
            if (emission.leaves[k].view != nullptr) {
                source += "        j" + sk + " = j" + sk + " + lists[params.starts" + sk
                    + "[d / 4u][d % 4u] + c * params.steps" + sk + "[d / 4u][d % 4u]];\n";
            } else {
                source += "        j" + sk + " = j" + sk + " + c * params.steps" + sk
                    + "[d / 4u][d % 4u];\n";
            }
        }
        source += "    }\n";
    }
    for (size_t k = 0; k < leafCount; ++k) {
        std::string sk = std::to_string(k);
        std::string index = expand ? "j" + sk : "i * params.s" + sk;
        if (emission.leaves[k].complex) {
            source += "    let l" + sk + " : vec2<f32> = vec2<f32>(in" + sk + "[2u * (" + index
                + ")], in" + sk + "[2u * (" + index + ") + 1u]);\n";
        } else {
            source += "    let l" + sk + " : f32 = in" + sk + "[" + index + "];\n";
        }
    }
    source += emission.body;
    for (size_t o = 0; o < outputs.size(); ++o) {
        std::string out = "outv" + (o == 0 ? std::string() : std::to_string(o));
        if (outputs[o].complex) {
            source += "    " + out + "[2u * i] = " + outputs[o].result + ".x;\n    " + out
                + "[2u * i + 1u] = " + outputs[o].result + ".y;\n";
        } else {
            source += "    " + out + "[i] = " + outputs[o].result + ";\n";
        }
    }
    source += "}\n";
    return source;
}
//=============================================================================
// uniform values of a kernel that reads each operand with its own steps: the lengths of the
// result (neighbouring dimensions merged when every operand walks them alike), then for every
// operand its steps, and for a view its list starts. The lists of all the views, one after
// the other and a zero at the end, go to `lists`.
static bool
expansionParameters(const GpuFusionEmission& emission, const Dimensions& rootDims,
    std::vector<uint32_t>& params, std::vector<uint32_t>& lists)
{
    const size_t maxRank = 8;
    const bool views = hasViews(emission);
    size_t rank = (size_t)rootDims.length();
    for (const GpuFusionLeaf& leaf : emission.leaves) {
        rank = std::max(rank, (size_t)leaf.dims.length());
        if (leaf.view != nullptr) {
            rank = std::max(rank, leaf.view->axisLength.size());
        }
    }
    size_t leafCount = emission.leaves.size();
    std::vector<uint64_t> outLength(rank, 1);
    for (size_t d = 0; d < rank; ++d) {
        outLength[d] = (d < (size_t)rootDims.length()) ? (uint64_t)rootDims.dimensionLength(d) : 1;
    }
    // where the lists of each view begin
    std::map<const GpuViewMap*, uint32_t> base;
    lists.clear();
    for (const GpuFusionLeaf& leaf : emission.leaves) {
        if (leaf.view != nullptr && base.find(leaf.view.get()) == base.end()) {
            base[leaf.view.get()] = (uint32_t)lists.size();
            lists.insert(lists.end(), leaf.view->lists.begin(), leaf.view->lists.end());
        }
    }
    uint32_t padding = (uint32_t)lists.size();
    lists.push_back(0u);
    std::vector<std::vector<uint64_t>> step(leafCount, std::vector<uint64_t>(rank, 0));
    std::vector<std::vector<uint64_t>> start(leafCount, std::vector<uint64_t>(rank, padding));
    for (size_t k = 0; k < leafCount; ++k) {
        const GpuFusionLeaf& leaf = emission.leaves[k];
        if (leaf.view != nullptr) {
            const GpuViewMap& map = *leaf.view;
            for (size_t d = 0; d < rank; ++d) {
                if (d < map.axisLength.size()) {
                    step[k][d] = (map.axisLength[d] == 1) ? 0 : 1;
                    start[k][d] = base[leaf.view.get()] + map.axisStart[d];
                }
            }
            continue;
        }
        const Dimensions& dims = leaf.dims;
        uint64_t stride = 1;
        for (size_t d = 0; d < rank; ++d) {
            uint64_t length = (d < (size_t)dims.length()) ? (uint64_t)dims.dimensionLength(d) : 1;
            step[k][d] = (length == 1) ? 0 : stride;
            stride *= length;
        }
    }
    std::vector<uint64_t> lengths;
    std::vector<std::vector<uint64_t>> steps(leafCount);
    std::vector<std::vector<uint64_t>> starts(leafCount);
    for (size_t d = 0; d < rank; ++d) {
        if (outLength[d] == 1 && !views) {
            continue;
        }
        if (!views && !lengths.empty()) {
            bool merge = true;
            for (size_t k = 0; k < leafCount && merge; ++k) {
                merge = (step[k][d] == steps[k].back() * lengths.back());
            }
            if (merge) {
                lengths.back() *= outLength[d];
                continue;
            }
        }
        lengths.push_back(outLength[d]);
        for (size_t k = 0; k < leafCount; ++k) {
            steps[k].push_back(step[k][d]);
            starts[k].push_back(start[k][d]);
        }
    }
    if (lengths.size() > maxRank) {
        return false;
    }
    // per operand: steps, and the list starts of a view
    size_t blocks = 0;
    for (const GpuFusionLeaf& leaf : emission.leaves) {
        blocks += (leaf.view != nullptr) ? 2 : 1;
    }
    params.assign(4 + maxRank + blocks * maxRank, 0u);
    params[0] = (uint32_t)rootDims.elementCount();
    params[1] = (uint32_t)lengths.size();
    for (size_t d = 0; d < lengths.size(); ++d) {
        params[4 + d] = (uint32_t)lengths[d];
    }
    size_t block = 0;
    for (size_t k = 0; k < leafCount; ++k) {
        for (size_t d = 0; d < lengths.size(); ++d) {
            params[4 + maxRank + block * maxRank + d] = (uint32_t)steps[k][d];
        }
        ++block;
        if (emission.leaves[k].view != nullptr) {
            for (size_t d = 0; d < lengths.size(); ++d) {
                params[4 + maxRank + block * maxRank + d] = (uint32_t)starts[k][d];
            }
            ++block;
        }
    }
    return true;
}
//=============================================================================
// number of evaluations running on this thread: an evaluation may run the operations below it
// first, and those never take siblings (an outer evaluation still reads its own operation)
static thread_local int g_evaluationDepth = 0;
//=============================================================================
class GpuFusionEvaluator
{
public:
    static void
    evaluate(GpuValue& root)
    {
        struct DepthGuard
        {
            DepthGuard() { ++g_evaluationDepth; }
            ~DepthGuard() { --g_evaluationDepth; }
        } depthGuard;
        GpuContext* context = GpuContext::getInstance();
        context->throwIfFailed();
        if (!context->isAvailable()) {
            Error(L"Nelson:GPU:noDeviceAvailable", L"No compatible GPU device found.");
        }
        size_t maxBuffers = context->maxStorageBuffersPerShaderStage();
        const Dimensions rootDims = root.m_node->dims;
        const bool complexResult = root.m_node->complexResult;
        GpuFusionEmission emission;
        std::string result;
        for (;;) {
            emission = GpuFusionEmission();
            result = emitRoot(emission, root);
            if (emission.leaves.size() + 1 <= maxBuffers) {
                break;
            }
            // too many buffers for one kernel: the operations below run first
            bool progressed = false;
            for (const GpuFusedInput& input : root.m_node->inputs) {
                if (input.value->isPending()) {
                    input.value->buffer();
                    progressed = true;
                }
            }
            if (!progressed) {
                Error(L"Nelson:GPU:tooManyBuffers", L"Too many gpuArray operands for one kernel.");
            }
        }
        uint64_t n = root.m_elementCount;
        std::vector<GpuFusionOutput> outputs = { { result, complexResult } };
        std::vector<GpuValue*> siblings;
        if (context->fusionLevel2() && g_evaluationDepth == 1) {
            addSiblings(emission, root, maxBuffers, outputs, siblings);
        }
        bool expand = needsExpansion(emission, rootDims);
        std::vector<uint32_t> params;
        std::vector<uint32_t> lists;
        if (expand) {
            if (!expansionParameters(emission, rootDims, params, lists)) {
                Error(L"Nelson:gpuArray:expansionRankUnsupported",
                    L"Implicit expansion over more than 8 dimensions is not supported for "
                    L"gpuArray.");
            }
        } else {
            params = { (uint32_t)n };
            for (const GpuFusionLeaf& leaf : emission.leaves) {
                params.push_back(leaf.dims.isScalar() && n != 1 ? 0u : 1u);
            }
        }
        for (uint32_t seed : emission.seeds) {
            params.push_back(seed);
        }
        if (expand && !emission.seeds.empty()) {
            // the uniform block is a multiple of 16 bytes
            while (params.size() % 4 != 0) {
                params.push_back(0u);
            }
        }
        // the kernel is told apart by its body: the library and the bindings follow from it
        std::string key = std::string("gpuArray:fused:") + (emission.helpers ? "h" : "p")
            + (expand ? "e" : "s");
        for (const GpuFusionOutput& out : outputs) {
            key += out.complex ? "c" : "r";
        }
        key += ":";
        for (const GpuFusionLeaf& leaf : emission.leaves) {
            key += std::string(leaf.complex ? "c" : "r") + (leaf.view != nullptr ? "v" : "");
        }
        for (const GpuFusionOutput& out : outputs) {
            key += ":" + out.result;
        }
        key += ":" + emission.body;

        uint32_t generation = context->deviceGeneration();
        std::vector<WGPUBuffer> outputBuffers;
        for (const GpuFusionOutput& out : outputs) {
            uint64_t byteSize
                = std::max<uint64_t>(n * sizeof(float) * (out.complex ? 2 : 1), sizeof(float));
            WGPUBuffer buffer = context->acquireBuffer(
                WGPUBufferUsage_Storage | WGPUBufferUsage_CopyDst | WGPUBufferUsage_CopySrc,
                byteSize, "gpuArray", true);
            if (buffer == nullptr) {
                for (WGPUBuffer b : outputBuffers) {
                    context->recycleBuffer(b, generation);
                }
                Error(L"Nelson:GPU:allocationFailed", L"Cannot allocate GPU buffer.");
            }
            outputBuffers.push_back(buffer);
        }
        WGPUBuffer output = outputBuffers[0];
        if (n > 0) {
            try {
                WGPUComputePipeline pipeline = context->cachedPipeline(key);
                if (pipeline == nullptr) {
                    std::string source = fusedSource(emission, outputs, expand);
                    pipeline = context->pipelineFor(key, source.c_str(), "main");
                }
                if (pipeline == nullptr) {
                    Error(L"Nelson:GPU:kernelCompilationFailed", L"Cannot compile GPU kernel.");
                }
                std::vector<WGPUBuffer> buffers;
                for (const GpuFusionLeaf& leaf : emission.leaves) {
                    buffers.push_back(leaf.value->buffer());
                }
                WGPUBuffer listBuffer = nullptr;
                if (hasViews(emission)) {
                    listBuffer = GpuCreateIndexBuffer(lists);
                    buffers.push_back(listBuffer);
                }
                for (WGPUBuffer b : outputBuffers) {
                    buffers.push_back(b);
                }
                try {
                    GpuDispatchKernel(pipeline, buffers, params.data(), params.size(),
                        (uint32_t)((n + 255u) / 256u), 1);
                } catch (...) {
                    if (listBuffer != nullptr) {
                        wgpuBufferRelease(listBuffer);
                    }
                    throw;
                }
                // the queued kernel keeps its own reference to the temporary list buffer
                if (listBuffer != nullptr) {
                    wgpuBufferRelease(listBuffer);
                }
            } catch (...) {
                for (WGPUBuffer b : outputBuffers) {
                    context->recycleBuffer(b, generation);
                }
                throw;
            }
        }
        root.m_buffer = output;
        root.m_generation = generation;
        // the operands are no longer needed: their buffers go back to the pool
        root.m_node.reset();
        for (size_t k = 0; k < siblings.size(); ++k) {
            siblings[k]->m_buffer = outputBuffers[k + 1];
            siblings[k]->m_generation = generation;
            siblings[k]->m_node.reset();
        }
    }

private:
    // the values a waiting operation reads, down to the buffers (their addresses)
    static void
    collectValues(const GpuFusedNode& node, std::set<const GpuValue*>& seen, int depth)
    {
        for (const GpuFusedInput& input : node.inputs) {
            const GpuValue* value = input.value.get();
            if (!seen.insert(value).second) {
                continue;
            }
            if (value->isPending() && depth > 0) {
                collectValues(*value->node(), seen, depth - 1);
            }
        }
    }
    //=============================================================================
    // other waiting arrays of the same size that read what this kernel reads are written by the
    // same kernel (sorties multiples): they need not read those values again later. A generator
    // never joins (its numbers are drawn once, by whoever runs it first).
    static void
    addSiblings(GpuFusionEmission& emission, GpuValue& root, size_t maxBuffers,
        std::vector<GpuFusionOutput>& outputs, std::vector<GpuValue*>& siblings)
    {
        const size_t maxSiblings = 3;
        if (root.m_node->hasGenerator) {
            return;
        }
        std::vector<GpuArrayObject*> waiting;
        {
            std::lock_guard<std::mutex> lock(registryMutex());
            waiting.assign(registry().begin(), registry().end());
        }
        std::set<const GpuValue*> rootValues;
        rootValues.insert(&root);
        collectValues(*root.m_node, rootValues, (int)GPU_FUSION_MAX_DEPTH);
        std::set<const GpuValue*> taken;
        taken.insert(&root);
        for (GpuArrayObject* object : waiting) {
            if (siblings.size() >= maxSiblings) {
                break;
            }
            if (object == nullptr) {
                continue;
            }
            const std::shared_ptr<GpuValue>& shared = object->value();
            GpuValue* value = shared.get();
            if (value == nullptr || taken.count(value) != 0 || !value->isPending()
                || value->m_elementCount != root.m_elementCount
                || !value->m_node->dims.equals(root.m_node->dims) || value->m_node->hasGenerator) {
                continue;
            }
            taken.insert(value);
            std::set<const GpuValue*> values;
            collectValues(*value->m_node, values, (int)GPU_FUSION_MAX_DEPTH);
            bool shares = false;
            for (const GpuValue* v : values) {
                if (rootValues.count(v) != 0) {
                    shares = true;
                    break;
                }
            }
            if (!shares) {
                continue;
            }
            GpuFusionEmission trial = emission;
            GpuFusedInput input;
            input.value = shared;
            input.dims = value->m_node->dims;
            input.complex = value->m_node->complexResult;
            std::string name = trial.emit(input);
            size_t storage = trial.leaves.size() + (hasViews(trial) ? 1 : 0) + outputs.size() + 1;
            if (storage > maxBuffers) {
                continue;
            }
            emission = trial;
            outputs.push_back({ name, value->m_node->complexResult });
            siblings.push_back(value);
        }
    }
    //=============================================================================
    // emits the operation held by `root` itself (the root is always pending)
    static std::string
    emitRoot(GpuFusionEmission& emission, GpuValue& root)
    {
        GpuFusedInput input;
        input.value = std::shared_ptr<GpuValue>(&root, [](GpuValue*) { });
        input.dims = root.m_node->dims;
        input.complex = root.m_node->complexResult;
        return emission.emit(input);
    }
};
//=============================================================================
WGPUBuffer
GpuValue::buffer()
{
    if (m_buffer == nullptr && m_node != nullptr) {
        GpuFusionEvaluator::evaluate(*this);
    }
    return m_buffer;
}
//=============================================================================
// a dimension of the operand is the one of the result or 1
static bool
readableAs(const Dimensions& operand, const Dimensions& result)
{
    size_t rank = std::max((size_t)operand.length(), (size_t)result.length());
    for (size_t d = 0; d < rank; ++d) {
        indexType lo = (d < (size_t)operand.length()) ? operand.dimensionLength(d) : 1;
        indexType lr = (d < (size_t)result.length()) ? result.dimensionLength(d) : 1;
        if (lo != lr && lo != 1) {
            return false;
        }
    }
    return true;
}
//=============================================================================
bool
GpuFuseComplexOperation(const std::vector<GpuArrayObject*>& inputs,
    const std::vector<std::string>& inputNames, const std::string& statement, bool helpers,
    bool pairInputs, bool complexResult, const Dimensions& outputDims,
    const std::string& resultType, ArrayOf& result)
{
    GpuContext* context = GpuContext::getInstance();
    if (!context->fusionEnabled() || inputs.empty() || inputs.size() != inputNames.size()) {
        return false;
    }
    for (GpuArrayObject* input : inputs) {
        if (input == nullptr || !input->isValid() || input->isRawIntStorage()
            || (input->isComplex() && !pairInputs)) {
            return false;
        }
        if (!readableAs(input->dimensions(), outputDims)) {
            return false;
        }
    }
    uint64_t n = (uint64_t)outputDims.elementCount();
    if (n * sizeof(float) * (complexResult ? 2 : 1) > context->maxBufferSize()) {
        Error(L"Nelson:gpuArray:exceedsMaxBufferSize",
            L"Requested gpuArray exceeds the GPU maximum buffer size.");
    }
    auto node = std::make_shared<GpuFusedNode>();
    node->inputNames = inputNames;
    node->statement = statement;
    node->helpers = helpers;
    node->pairInputs = pairInputs;
    node->complexResult = complexResult;
    node->dims = outputDims;
    std::set<GpuValue*> seen;
    uint32_t depth = 0;
    for (GpuArrayObject* input : inputs) {
        const std::shared_ptr<GpuValue>& value = input->value();
        if (value->isPending()) {
            // a waiting value read through a view of another size runs first
            if (!value->node()->dims.equals(input->dimensions())
                || (value->node()->hasGenerator && !input->dimensions().equals(outputDims))) {
                value->buffer();
            } else if (seen.insert(value.get()).second) {
                // read twice, or at the end of a long chain: it runs once, then is read as a buffer
                if (value->consumers() >= 1 || value->depth() >= GPU_FUSION_MAX_DEPTH) {
                    value->buffer();
                } else {
                    value->addConsumer();
                }
            }
        }
        GpuFusedInput record;
        record.value = value;
        record.dims = input->dimensions();
        record.complex = input->isComplex();
        node->inputs.push_back(record);
        depth = std::max(depth, value->depth());
        if (value->isPending() && value->node()->hasGenerator) {
            node->hasGenerator = true;
        }
    }
    node->depth = depth + 1;
    auto value = std::make_shared<GpuValue>(node, n);
    result = ArrayOf::handle(new GpuArrayObject(value, outputDims, resultType, complexResult));
    return true;
}
//=============================================================================
bool
GpuMakeGenerator(const Dimensions& dims, const std::string& statement, const std::string& functions,
    const std::vector<uint32_t>& seeds, const std::string& underlyingType, ArrayOf& result)
{
    GpuContext* context = GpuContext::getInstance();
    if (!context->fusionLevel2() || dims.elementCount() == 0 || seeds.size() > 4) {
        return false;
    }
    uint64_t n = (uint64_t)dims.elementCount();
    if (n * sizeof(float) > context->maxBufferSize()) {
        return false;
    }
    auto node = std::make_shared<GpuFusedNode>();
    node->statement = statement;
    node->functions = functions;
    node->seeds = seeds;
    node->hasGenerator = true;
    node->dims = dims;
    node->depth = 1;
    auto value = std::make_shared<GpuValue>(node, n);
    result = ArrayOf::handle(new GpuArrayObject(value, dims, underlyingType, false));
    return true;
}
//=============================================================================
bool
GpuMakeView(GpuArrayObject* source, const std::shared_ptr<const GpuViewMap>& map,
    const Dimensions& outDims, ArrayOf& result)
{
    GpuContext* context = GpuContext::getInstance();
    if (!context->fusionLevel2() || source == nullptr || !source->isValid()
        || source->isRawIntStorage() || map == nullptr || map->axisLength.size() > 8
        || outDims.elementCount() == 0 || source->elementCount() == 0) {
        return false;
    }
    bool complex = source->isComplex();
    auto node = std::make_shared<GpuFusedNode>();
    node->inputNames = { complex ? "a" : "ai" };
    node->statement = complex ? "rr = ar; ri = ai;" : "r = ai;";
    node->pairInputs = complex;
    node->complexResult = complex;
    node->dims = outDims;
    GpuFusedInput record;
    // the source is read as a buffer: a waiting source runs first
    source->buffer();
    record.value = source->value();
    record.dims = outDims;
    record.complex = complex;
    record.view = map;
    node->inputs.push_back(record);
    node->depth = 1;
    auto value = std::make_shared<GpuValue>(node, (uint64_t)outDims.elementCount());
    result = ArrayOf::handle(new GpuArrayObject(value, outDims, source->underlyingType(), complex));
    return true;
}
//=============================================================================
bool
GpuFuseOperation(const std::vector<GpuArrayObject*>& inputs,
    const std::vector<std::string>& inputNames, const std::string& statement, bool helpers,
    const Dimensions& outputDims, const std::string& resultType, ArrayOf& result)
{
    return GpuFuseComplexOperation(
        inputs, inputNames, statement, helpers, false, false, outputDims, resultType, result);
}
//=============================================================================
// An operation that waits, read by a kernel that visits its elements (a reduction): the kernel
// calls fusedValue(e) in place of reading a buffer.
struct GpuFusedReader
{
    std::string declarations;
    std::string function;
    bool helpers = false;
    std::string key;
    std::vector<WGPUBuffer> buffers;
};
//=============================================================================
static bool
buildReader(GpuArrayObject* array, size_t reservedBuffers, GpuFusedReader& reader)
{
    const std::shared_ptr<GpuValue>& value = array->value();
    if (value == nullptr || !value->isPending() || value->node()->complexResult
        || !value->node()->dims.equals(array->dimensions())) {
        return false;
    }
    GpuFusedInput root;
    root.value = value;
    root.dims = array->dimensions();
    GpuFusionEmission emission;
    std::string result = emission.emit(root);
    if (needsExpansion(emission, root.dims) || hasViews(emission) || !emission.seeds.empty()
        || emission.leaves.size() + reservedBuffers
            > GpuContext::getInstance()->maxStorageBuffersPerShaderStage()) {
        return false;
    }
    uint64_t n = (uint64_t)array->dimensions().elementCount();
    std::string loads;
    reader.key = std::string(emission.helpers ? "h" : "p") + ":" + result + ":";
    for (size_t k = 0; k < emission.leaves.size(); ++k) {
        const GpuFusionLeaf& leaf = emission.leaves[k];
        std::string sk = std::to_string(k);
        std::string index = (leaf.dims.isScalar() && n != 1) ? "0u" : "e";
        reader.key += std::string(leaf.complex ? "c" : "r") + (index == "e" ? "v" : "s");
        reader.declarations
            += "@group(0) @binding(" + sk + ") var<storage, read> in" + sk + " : array<f32>;\n";
        if (leaf.complex) {
            loads += "    let l" + sk + " : vec2<f32> = vec2<f32>(in" + sk + "[2u * " + index
                + "], in" + sk + "[2u * " + index + " + 1u]);\n";
        } else {
            loads += "    let l" + sk + " : f32 = in" + sk + "[" + index + "];\n";
        }
        reader.buffers.push_back(leaf.value->buffer());
    }
    reader.helpers = emission.helpers;
    reader.function = "fn fusedValue(e : u32) -> f32 {\n" + loads + emission.body + "    return "
        + result + ";\n}\n";
    reader.key += ":" + emission.body;
    return true;
}
//=============================================================================
// `text` with every read of the input `a[e]` replaced; false when it reads `a` any other way
static bool
replaceElementReads(std::string& text)
{
    size_t position = 0;
    while ((position = text.find("a[", position)) != std::string::npos) {
        bool identifier = position > 0
            && (std::isalnum((unsigned char)text[position - 1]) || text[position - 1] == '_');
        if (identifier) {
            position += 2;
            continue;
        }
        if (text.compare(position, 4, "a[e]") != 0) {
            return false;
        }
        text.replace(position, 4, "fusedValue(e)");
        position += 13;
    }
    return true;
}
//=============================================================================
void
GpuRunLaneReduce(const std::string& opKey, const GpuLaneSpec& spec, const GpuLaneGeometry& lane,
    GpuArrayObject* input, const std::vector<WGPUBuffer>& outputs,
    const std::vector<uint32_t>& extraParams)
{
    GpuContext* context = GpuContext::getInstance();
    GpuFusedReader reader;
    if (context->fusionLevel2() && input->isPending() && !input->isComplex()
        && buildReader(input, outputs.size(), reader) && (spec.helpers.empty() || !reader.helpers)
        && spec.inputDecls.empty()) {
        GpuLaneSpec fused = spec;
        bool readsElementOnly = replaceElementReads(fused.load);
        for (std::string* other : { &fused.mergeLoad, &fused.init, &fused.update, &fused.store }) {
            std::string copy = *other;
            readsElementOnly = readsElementOnly && replaceElementReads(copy);
            readsElementOnly = readsElementOnly && copy == *other;
        }
        if (readsElementOnly) {
            fused.inputDecls = reader.declarations;
            fused.inputCount = reader.buffers.size();
            fused.functions = reader.function;
            if (reader.helpers) {
                fused.helpers = GpuMathHelpersWgsl();
            }
            GpuRunLaneReduceInputs(
                opKey + ":fused:" + reader.key, fused, lane, reader.buffers, outputs, extraParams);
            return;
        }
    }
    GpuRunLaneReduce(opKey, spec, lane, input->buffer(), outputs, extraParams);
}
//=============================================================================
void
GpuEvaluatePending()
{
    std::vector<GpuArrayObject*> waiting;
    {
        std::lock_guard<std::mutex> lock(registryMutex());
        waiting.assign(registry().begin(), registry().end());
    }
    for (GpuArrayObject* object : waiting) {
        object->buffer();
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
