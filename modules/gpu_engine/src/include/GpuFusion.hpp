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
#include <cstdint>
#include <memory>
#include <string>
#include <vector>
#include "GpuWebGpu.hpp"
#include "ArrayOf.hpp"
#include "Dimensions.hpp"
#include "nlsGpu_engine_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class GpuArrayObject;
class GpuValue;
//=============================================================================
// An element-by-element operation waiting to run. `statement` sets `r` from the values named in
// `inputNames`; the inputs are the arrays it reads, in the same order.
// A view without copy: the element of coordinates (c0, c1, ...) comes from the source element
// lists[axisStart[0] + c0] + lists[axisStart[1] + c1] + ... (a separable gather: ranges, index
// vectors, permutations, shifts and repetitions are all of that form)
struct GpuViewMap
{
    std::vector<uint32_t> lists;
    std::vector<uint32_t> axisStart;
    std::vector<uint32_t> axisLength;
};
//=============================================================================
struct GpuFusedInput
{
    std::shared_ptr<GpuValue> value;
    // size of the array that was read (a view may differ from the size of the value)
    Dimensions dims;
    bool complex = false;
    // read through a view of `value` (the source, always a buffer)
    std::shared_ptr<const GpuViewMap> view;
};
//=============================================================================
struct GpuFusedNode
{
    // real inputs are named; with pairInputs an input named `a` is read as `ar` and `ai`
    // (a real input has a zero imaginary part)
    std::vector<std::string> inputNames;
    // sets `r`, or `rr` and `ri` when the result is complex
    std::string statement;
    // the statement calls the exact math library (nlsSin, nlsGamma...)
    bool helpers = false;
    bool pairInputs = false;
    bool complexResult = false;
    std::vector<GpuFusedInput> inputs;
    Dimensions dims;
    // a generator (random numbers...) reads its own element number as `idx`, and its seeds as
    // $S0, $S1...; `functions` are WGSL functions the statement calls
    std::vector<uint32_t> seeds;
    std::string functions;
    // this operation or one below it is a generator: it is only read as an array of its own size
    bool hasGenerator = false;
    // longest chain of waiting operations below this one, this one included
    uint32_t depth = 1;
};
//=============================================================================
// What a gpuArray stores: a device buffer, or an operation that makes it. The buffer of a waiting
// operation is made the first time somebody asks for it (buffer()), so a chain of
// element-by-element operations runs as one kernel. Views of the same array share one value.
class NLSGPU_ENGINE_IMPEXP GpuValue
{
public:
    // a buffer taken from the device (owned: it goes back to the pool when the value dies)
    GpuValue(WGPUBuffer buffer, uint32_t generation, uint64_t elementCount);
    // an operation that has not run yet
    GpuValue(std::shared_ptr<GpuFusedNode> node, uint64_t elementCount);
    ~GpuValue();
    GpuValue(const GpuValue&) = delete;
    GpuValue&
    operator=(const GpuValue&)
        = delete;

    // the device buffer; runs the waiting operation first when there is one
    WGPUBuffer
    buffer();
    bool
    isPending() const
    {
        return m_buffer == nullptr && m_node != nullptr;
    }
    uint64_t
    elementCount() const
    {
        return m_elementCount;
    }
    uint32_t
    depth() const;
    // number of operations that already read this waiting value
    uint32_t
    consumers() const
    {
        return m_consumers;
    }
    void
    addConsumer()
    {
        ++m_consumers;
    }
    const std::shared_ptr<GpuFusedNode>&
    node() const
    {
        return m_node;
    }

private:
    friend class GpuFusionEvaluator;
    WGPUBuffer m_buffer = nullptr;
    uint32_t m_generation = 0;
    std::shared_ptr<GpuFusedNode> m_node;
    uint64_t m_elementCount = 0;
    uint32_t m_consumers = 0;
};
//=============================================================================
// true when element-by-element operations wait for a consumer instead of running at once
NLSGPU_ENGINE_IMPEXP bool
GpuFusionEnabled();
//=============================================================================
// Make the array a op b ... as a waiting operation. Returns false (and does nothing) when fusion
// is off or the operands cannot be read at the size of the result (equal sizes, a scalar, or a
// dimension of length 1 repeated); the caller then runs its own kernel.
NLSGPU_ENGINE_IMPEXP bool
GpuFuseOperation(const std::vector<GpuArrayObject*>& inputs,
    const std::vector<std::string>& inputNames, const std::string& statement, bool helpers,
    const Dimensions& outputDims, const std::string& resultType, ArrayOf& result);
// same, for complex values: `pairInputs` reads each input as (name)r and (name)i, and the
// statement sets rr and ri when `complexResult` is true
NLSGPU_ENGINE_IMPEXP bool
GpuFuseComplexOperation(const std::vector<GpuArrayObject*>& inputs,
    const std::vector<std::string>& inputNames, const std::string& statement, bool helpers,
    bool pairInputs, bool complexResult, const Dimensions& outputDims,
    const std::string& resultType, ArrayOf& result);
//=============================================================================
// A view of `source` as an array of size `outDims`, made without copy: it waits like any
// operation and is read where it is used. Returns false when this is not possible (second level
// fusion off, a class stored as raw bits, a rank above 8): the caller then copies.
NLSGPU_ENGINE_IMPEXP bool
GpuMakeView(GpuArrayObject* source, const std::shared_ptr<const GpuViewMap>& map,
    const Dimensions& outDims, ArrayOf& result);
//=============================================================================
// An array made by a statement of the element number `idx`, waiting like any operation (random
// numbers). Returns false when second level fusion is off: the caller makes the array itself.
NLSGPU_ENGINE_IMPEXP bool
GpuMakeGenerator(const Dimensions& dims, const std::string& statement, const std::string& functions,
    const std::vector<uint32_t>& seeds, const std::string& underlyingType, ArrayOf& result);
//=============================================================================
// run every operation that still waits (wait(gpuDevice) measures real work)
NLSGPU_ENGINE_IMPEXP void
GpuEvaluatePending();
//=============================================================================
// registry of the arrays that hold a waiting operation (used by GpuEvaluatePending)
void
GpuFusionRegister(GpuArrayObject* object);
void
GpuFusionUnregister(GpuArrayObject* object);
//=============================================================================
} // namespace Nelson
//=============================================================================
