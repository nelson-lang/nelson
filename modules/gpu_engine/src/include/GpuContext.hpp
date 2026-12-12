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
#if _MSC_VER
#pragma warning(disable : 4251)
#endif
//=============================================================================
#include <atomic>
#include <cstdint>
#include <map>
#include <mutex>
#include <string>
#include <vector>
#include "GpuWebGpu.hpp"
#include "nlsGpu_engine_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
/**
 * Lazy-initialized WebGPU (Dawn) device context.
 *
 * The context is NOT initialized when the module loads: the first call to
 * isAvailable() (or any accessor) triggers a single initialization attempt.
 * When no compatible adapter/device is found, the context stays unavailable
 * and every query reports that without crashing or throwing.
 */
class NLSGPU_ENGINE_IMPEXP GpuContext
{
public:
    static GpuContext*
    getInstance();
    static void
    destroy();

    /** Trigger lazy initialization; true when a WebGPU device is usable. */
    bool
    isAvailable();
    /** 0 when no usable adapter, 1 otherwise (single adapter for now). */
    int
    deviceCount();

    std::string
    deviceName();
    std::string
    vendorName();
    std::string
    architectureName();
    std::string
    backendName();
    uint64_t
    maxBufferSize();
    // largest workgroup count accepted on one dispatch axis
    uint32_t
    maxWorkgroupsPerDimension();

    // raise a Nelson error for a lost device or a GPU error left by an earlier call
    void
    throwIfFailed();
    // called from the device callbacks
    void
    reportUncapturedError(const std::string& message);
    void
    reportDeviceLost(const std::string& message);

    WGPUInstance
    instance();
    WGPUDevice
    device();
    WGPUQueue
    queue();

    /** Block until the future completes (TimedWaitAny). */
    bool
    waitForFuture(WGPUFuture future);
    /** Block until all submitted GPU work completed. */
    void
    waitIdle();

    /** Compile (once) and cache a compute pipeline keyed by name. */
    WGPUComputePipeline
    pipelineFor(const std::string& key, const char* wgslSource, const char* entryPoint,
        bool linearize = true);

    /** The pipeline already compiled for `key`, or nullptr (no compilation). */
    WGPUComputePipeline
    cachedPipeline(const std::string& key);

    /** WGSL validation message from the last failed pipelineFor(), if any. */
    std::string
    lastPipelineError() const;

    /**
     * Device buffer of this usage and exact size. With reuse, a released buffer is returned
     * when the pool holds a match: its content is whatever its last user left. Otherwise the
     * buffer is new, and the device zero-fills it on first use.
     */
    WGPUBuffer
    acquireBuffer(WGPUBufferUsage usage, uint64_t byteSize, const char* label, bool reuse);
    /** Give a buffer back for reuse; generation is deviceGeneration() at its creation. */
    void
    recycleBuffer(WGPUBuffer buffer, uint32_t generation);
    /** Destroy the pooled buffers until at most keepBytes remain. */
    void
    trimBufferPool(uint64_t keepBytes = 0);
    // bytes of the buffers in use by gpuArrays, and bytes kept for reuse
    uint64_t
    liveBytes() const
    {
        return m_liveBytes;
    }
    uint64_t
    pooledBytes() const
    {
        return m_pooledBytes;
    }
    // releases the reusable buffers and the compiled kernels (the arrays in use are kept)
    void
    resetCaches();
    /**
     * Diagnostic switches, for tests and for chasing a wrong result. Off by default; the
     * nelson.gpu.internal.debug function changes them while running.
     * Poison: a reused storage buffer is filled with NaN before it is handed out, so an
     * output element that a kernel does not write shows up in the result. No pool: every
     * released buffer is destroyed at once.
     */
    bool
    poisonBuffers() const
    {
        return m_poisonBuffers;
    }
    void
    setPoisonBuffers(bool value)
    {
        m_poisonBuffers = value;
    }
    bool
    poolEnabled() const
    {
        return m_poolEnabled;
    }
    // element-by-element operations wait for a consumer and run as one kernel
    bool
    fusionEnabled() const
    {
        return m_fusionEnabled;
    }
    void
    setFusionEnabled(bool value)
    {
        m_fusionEnabled = value;
    }
    // reductions, views and generators join the fused kernel (needs fusionEnabled)
    bool
    fusionLevel2() const
    {
        return m_fusionEnabled && m_fusionLevel2;
    }
    void
    setFusionLevel2(bool value)
    {
        m_fusionLevel2 = value;
    }
    // storage buffers one kernel can read and write
    uint32_t
    maxStorageBuffersPerShaderStage() const
    {
        return m_maxStorageBuffers;
    }

    /** Threads of one workgroup, in all and along x, y, z. */
    uint32_t
    maxInvocationsPerWorkgroup() const
    {
        return m_maxInvocationsPerWorkgroup;
    }
    uint32_t
    maxWorkgroupSize(int dimension) const
    {
        return m_maxWorkgroupSize[dimension];
    }
    void
    setPoolEnabled(bool value);
    /** Number of devices created so far: buffers never move from one device to another. */
    uint32_t
    deviceGeneration() const
    {
        return m_deviceGeneration;
    }

private:
    GpuContext() = default;
    ~GpuContext();
    GpuContext(const GpuContext&) = delete;
    GpuContext&
    operator=(const GpuContext&)
        = delete;

    void
    tryInitialize();
    void
    releaseDevice();

    static GpuContext* m_instance;

    bool m_initialized = false;
    bool m_available = false;

    WGPUInstance m_wgpuInstance = nullptr;
    WGPUAdapter m_wgpuAdapter = nullptr;
    WGPUDevice m_wgpuDevice = nullptr;
    WGPUQueue m_wgpuQueue = nullptr;

    std::string m_deviceName;
    std::string m_vendorName;
    std::string m_architectureName;
    std::string m_backendName;
    uint64_t m_maxBufferSize = 0;
    uint32_t m_maxWorkgroupsPerDimension = 65535;
    uint32_t m_maxInvocationsPerWorkgroup = 256;
    uint32_t m_maxWorkgroupSize[3] = { 256, 256, 64 };

    // compiled pipelines by key; the least recently used one leaves when the cache is full
    struct PipelineEntry
    {
        WGPUComputePipeline pipeline;
        uint64_t lastUse;
    };
    std::map<std::string, PipelineEntry> m_pipelineCache;
    uint64_t m_pipelineClock = 0;
    std::string m_lastPipelineError;

    // released buffers, oldest first
    struct PooledBuffer
    {
        WGPUBuffer buffer;
        WGPUBufferUsage usage;
        uint64_t size;
    };
    std::vector<PooledBuffer> m_bufferPool;
    std::mutex m_bufferPoolMutex;
    uint64_t m_pooledBytes = 0;
    std::atomic<uint64_t> m_liveBytes { 0 };
    uint64_t m_poolLimitBytes = 0;
    uint32_t m_deviceGeneration = 0;
    std::atomic<bool> m_poisonBuffers { false };
    std::atomic<bool> m_poolEnabled { true };
    std::atomic<bool> m_fusionEnabled { true };
    std::atomic<bool> m_fusionLevel2 { true };
    uint32_t m_maxStorageBuffers = 8;
    void
    poisonBuffer(WGPUBuffer buffer, uint64_t byteSize);

    std::mutex m_errorMutex;
    std::string m_pendingError;
    std::atomic<bool> m_hasPendingError { false };
    std::atomic<bool> m_deviceLost { false };
    std::string m_deviceLostMessage;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
