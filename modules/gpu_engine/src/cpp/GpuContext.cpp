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
#include <cstdlib>
#include <cstring>
#include "GpuContext.hpp"
#include "GpuDiskCache.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#ifdef __EMSCRIPTEN__
#include <emscripten.h>
#endif
//=============================================================================
namespace Nelson {
//=============================================================================
static std::string
toStdString(WGPUStringView view);
static std::string
backendTypeToString(WGPUBackendType backendType);
static void
onAdapterRequestEnded(WGPURequestAdapterStatus status, WGPUAdapter adapter, WGPUStringView message,
    void* userdata1, void* userdata2);
static void
onDeviceRequestEnded(WGPURequestDeviceStatus status, WGPUDevice device, WGPUStringView message,
    void* userdata1, void* userdata2);
static void
onQueueWorkDone(
    WGPUQueueWorkDoneStatus status, WGPUStringView message, void* userdata1, void* userdata2);
static void
onPipelineErrorScope(WGPUPopErrorScopeStatus status, WGPUErrorType type, WGPUStringView message,
    void* userdata1, void* userdata2);
static void
onUncapturedError(WGPUDevice const* device, WGPUErrorType type, WGPUStringView message,
    void* userdata1, void* userdata2);
static void
onDeviceLost(WGPUDevice const* device, WGPUDeviceLostReason reason, WGPUStringView message,
    void* userdata1, void* userdata2);
static std::string
linearizeEntryPoint(const char* wgslSource);
//=============================================================================
GpuContext* GpuContext::m_instance = nullptr;
//=============================================================================
GpuContext*
GpuContext::getInstance()
{
    if (m_instance == nullptr) {
        m_instance = new GpuContext();
    }
    return m_instance;
}
//=============================================================================
void
GpuContext::destroy()
{
    if (m_instance != nullptr) {
        delete m_instance;
        m_instance = nullptr;
    }
}
//=============================================================================
GpuContext::~GpuContext() { releaseDevice(); }
//=============================================================================
void
GpuContext::releaseDevice()
{
    trimBufferPool(0);
    for (auto& entry : m_pipelineCache) {
        if (entry.second.pipeline != nullptr) {
            wgpuComputePipelineRelease(entry.second.pipeline);
        }
    }
    m_pipelineCache.clear();
    m_available = false;
    if (m_wgpuQueue != nullptr) {
        wgpuQueueRelease(m_wgpuQueue);
        m_wgpuQueue = nullptr;
    }
    if (m_wgpuDevice != nullptr) {
        wgpuDeviceRelease(m_wgpuDevice);
        m_wgpuDevice = nullptr;
    }
    if (m_wgpuAdapter != nullptr) {
        wgpuAdapterRelease(m_wgpuAdapter);
        m_wgpuAdapter = nullptr;
    }
    if (m_wgpuInstance != nullptr) {
        wgpuInstanceRelease(m_wgpuInstance);
        m_wgpuInstance = nullptr;
    }
}
//=============================================================================
bool
GpuContext::isAvailable()
{
    tryInitialize();
    return m_available;
}
//=============================================================================
int
GpuContext::deviceCount()
{
    return isAvailable() ? 1 : 0;
}
//=============================================================================
std::string
GpuContext::deviceName()
{
    tryInitialize();
    return m_deviceName;
}
//=============================================================================
std::string
GpuContext::vendorName()
{
    tryInitialize();
    return m_vendorName;
}
//=============================================================================
std::string
GpuContext::architectureName()
{
    tryInitialize();
    return m_architectureName;
}
//=============================================================================
std::string
GpuContext::backendName()
{
    tryInitialize();
    return m_backendName;
}
//=============================================================================
uint64_t
GpuContext::maxBufferSize()
{
    tryInitialize();
    return m_maxBufferSize;
}
//=============================================================================
uint32_t
GpuContext::maxWorkgroupsPerDimension()
{
    tryInitialize();
    return m_maxWorkgroupsPerDimension;
}
//=============================================================================
void
GpuContext::reportUncapturedError(const std::string& message)
{
    std::scoped_lock<std::mutex> lock(m_errorMutex);
    // keep the first error: the next ones are usually its consequences
    if (!m_hasPendingError) {
        m_pendingError = message;
        m_hasPendingError = true;
    }
}
//=============================================================================
void
GpuContext::reportDeviceLost(const std::string& message)
{
    std::scoped_lock<std::mutex> lock(m_errorMutex);
    m_deviceLostMessage = message;
    m_deviceLost = true;
}
//=============================================================================
void
GpuContext::throwIfFailed()
{
    if (!m_deviceLost && !m_hasPendingError) {
        return;
    }
    std::string message;
    bool lost = false;
    {
        std::scoped_lock<std::mutex> lock(m_errorMutex);
        lost = m_deviceLost;
        message = lost ? m_deviceLostMessage : m_pendingError;
        m_pendingError.clear();
        m_hasPendingError = false;
        m_deviceLost = false;
        m_deviceLostMessage.clear();
    }
    if (lost) {
        // the next GPU call creates a new device; old gpuArray data is gone
        releaseDevice();
        m_initialized = false;
        Error(std::string("Nelson:GPU:deviceLost"),
            std::string("The GPU device was lost (%s). Existing gpuArray data is no longer valid."),
            message);
    }
    Error(std::string("Nelson:GPU:operationFailed"), std::string("A GPU operation failed: %s"),
        message);
}
//=============================================================================
WGPUInstance
GpuContext::instance()
{
    tryInitialize();
    return m_wgpuInstance;
}
//=============================================================================
WGPUDevice
GpuContext::device()
{
    tryInitialize();
    return m_wgpuDevice;
}
//=============================================================================
WGPUQueue
GpuContext::queue()
{
    tryInitialize();
    return m_wgpuQueue;
}
//=============================================================================
bool
GpuContext::waitForFuture(WGPUFuture future)
{
    if (m_wgpuInstance == nullptr) {
        return false;
    }
    WGPUFutureWaitInfo waitInfo = WGPU_FUTURE_WAIT_INFO_INIT;
    waitInfo.future = future;
    WGPUWaitStatus status = wgpuInstanceWaitAny(m_wgpuInstance, 1, &waitInfo, UINT64_MAX);
    return (status == WGPUWaitStatus_Success);
}
//=============================================================================
void
GpuContext::waitIdle()
{
    if (!isAvailable()) {
        return;
    }
    WGPUQueueWorkDoneCallbackInfo callbackInfo = WGPU_QUEUE_WORK_DONE_CALLBACK_INFO_INIT;
    callbackInfo.mode = WGPUCallbackMode_WaitAnyOnly;
    callbackInfo.callback = onQueueWorkDone;
    waitForFuture(wgpuQueueOnSubmittedWorkDone(m_wgpuQueue, callbackInfo));
}
//=============================================================================
WGPUComputePipeline
GpuContext::cachedPipeline(const std::string& key)
{
    auto found = m_pipelineCache.find(key);
    if (found == m_pipelineCache.end()) {
        return nullptr;
    }
    found->second.lastUse = ++m_pipelineClock;
    return found->second.pipeline;
}
//=============================================================================
WGPUComputePipeline
GpuContext::pipelineFor(
    const std::string& key, const char* wgslSource, const char* entryPoint, bool linearize)
{
    if (!isAvailable()) {
        return nullptr;
    }
    auto found = m_pipelineCache.find(key);
    if (found != m_pipelineCache.end()) {
        found->second.lastUse = ++m_pipelineClock;
        return found->second.pipeline;
    }
    // the kernels written by the user are compiled as they are
    std::string linearSource
        = linearize ? linearizeEntryPoint(wgslSource) : std::string(wgslSource);
    WGPUShaderSourceWGSL wgslDesc = WGPU_SHADER_SOURCE_WGSL_INIT;
    wgslDesc.code.data = linearSource.c_str();
    wgslDesc.code.length = linearSource.size();

    WGPUShaderModuleDescriptor shaderDesc = WGPU_SHADER_MODULE_DESCRIPTOR_INIT;
    shaderDesc.nextInChain = &wgslDesc.chain;
    shaderDesc.label.data = key.c_str();
    shaderDesc.label.length = key.size();

    // capture WGSL validation errors instead of failing silently
    wgpuDevicePushErrorScope(m_wgpuDevice, WGPUErrorFilter_Validation);

    WGPUShaderModule shaderModule = wgpuDeviceCreateShaderModule(m_wgpuDevice, &shaderDesc);

    WGPUComputePipeline pipeline = nullptr;
    if (shaderModule != nullptr) {
        WGPUComputePipelineDescriptor pipelineDesc = WGPU_COMPUTE_PIPELINE_DESCRIPTOR_INIT;
        pipelineDesc.label.data = key.c_str();
        pipelineDesc.label.length = key.size();
        pipelineDesc.compute.module = shaderModule;
        pipelineDesc.compute.entryPoint.data = entryPoint;
        pipelineDesc.compute.entryPoint.length = strlen(entryPoint);
        pipeline = wgpuDeviceCreateComputePipeline(m_wgpuDevice, &pipelineDesc);
        wgpuShaderModuleRelease(shaderModule);
    }

    m_lastPipelineError.clear();
    WGPUPopErrorScopeCallbackInfo popCallbackInfo = WGPU_POP_ERROR_SCOPE_CALLBACK_INFO_INIT;
    popCallbackInfo.mode = WGPUCallbackMode_WaitAnyOnly;
    popCallbackInfo.callback = onPipelineErrorScope;
    popCallbackInfo.userdata1 = &m_lastPipelineError;
    waitForFuture(wgpuDevicePopErrorScope(m_wgpuDevice, popCallbackInfo));
    if (!m_lastPipelineError.empty()) {
        // a validation error means the pipeline is unusable (dispatch no-ops)
        if (pipeline != nullptr) {
            wgpuComputePipelineRelease(pipeline);
        }
        return nullptr;
    }
    if (pipeline != nullptr) {
        const size_t maxPipelines = 512;
        while (m_pipelineCache.size() >= maxPipelines) {
            auto oldest = m_pipelineCache.begin();
            for (auto it = m_pipelineCache.begin(); it != m_pipelineCache.end(); ++it) {
                if (it->second.lastUse < oldest->second.lastUse) {
                    oldest = it;
                }
            }
            wgpuComputePipelineRelease(oldest->second.pipeline);
            m_pipelineCache.erase(oldest);
        }
        m_pipelineCache[key] = { pipeline, ++m_pipelineClock };
    }
    return pipeline;
}
//=============================================================================
std::string
GpuContext::lastPipelineError() const
{
    return m_lastPipelineError;
}
//=============================================================================
void
GpuContext::tryInitialize()
{
    if (m_initialized) {
        return;
    }
    m_initialized = true;
    m_available = false;

#ifdef __EMSCRIPTEN__
    if (!EM_ASM_INT({ return typeof navigator != = 'undefined' && !!navigator.gpu; })) {
        return;
    }
#endif

    WGPUInstanceFeatureName requiredFeature = WGPUInstanceFeatureName_TimedWaitAny;
    WGPUInstanceDescriptor instanceDesc = WGPU_INSTANCE_DESCRIPTOR_INIT;
    instanceDesc.requiredFeatureCount = 1;
    instanceDesc.requiredFeatures = &requiredFeature;
    m_wgpuInstance = wgpuCreateInstance(&instanceDesc);
    if (m_wgpuInstance == nullptr) {
        return;
    }

    WGPURequestAdapterOptions adapterOptions = WGPU_REQUEST_ADAPTER_OPTIONS_INIT;
    adapterOptions.powerPreference = WGPUPowerPreference_HighPerformance;

    WGPURequestAdapterCallbackInfo adapterCallbackInfo = WGPU_REQUEST_ADAPTER_CALLBACK_INFO_INIT;
    adapterCallbackInfo.mode = WGPUCallbackMode_WaitAnyOnly;
    adapterCallbackInfo.callback = onAdapterRequestEnded;
    adapterCallbackInfo.userdata1 = &m_wgpuAdapter;

#ifdef _WIN32
    // Direct3D 12 first (its software adapter too): looking for the other back-ends only prints
    // messages about their missing libraries
    adapterOptions.backendType = WGPUBackendType_D3D12;
    waitForFuture(wgpuInstanceRequestAdapter(m_wgpuInstance, &adapterOptions, adapterCallbackInfo));
    adapterOptions.backendType = WGPUBackendType_Undefined;
#endif
    if (m_wgpuAdapter == nullptr) {
        waitForFuture(
            wgpuInstanceRequestAdapter(m_wgpuInstance, &adapterOptions, adapterCallbackInfo));
    }
    if (m_wgpuAdapter == nullptr) {
        return;
    }

    WGPUAdapterInfo adapterInfo = WGPU_ADAPTER_INFO_INIT;
    if (wgpuAdapterGetInfo(m_wgpuAdapter, &adapterInfo) == WGPUStatus_Success) {
        m_deviceName = toStdString(adapterInfo.device);
        if (m_deviceName.empty()) {
            m_deviceName = toStdString(adapterInfo.description);
        }
        m_vendorName = toStdString(adapterInfo.vendor);
        m_architectureName = toStdString(adapterInfo.architecture);
        m_backendName = backendTypeToString(adapterInfo.backendType);
        wgpuAdapterInfoFreeMembers(adapterInfo);
    }

    // ask for the adapter limits: the defaults cap a storage binding at 128 MiB
    WGPULimits adapterLimits = WGPU_LIMITS_INIT;
    bool haveAdapterLimits
        = (wgpuAdapterGetLimits(m_wgpuAdapter, &adapterLimits) == WGPUStatus_Success);
    adapterLimits.nextInChain = nullptr;

    WGPUDeviceDescriptor deviceDesc = WGPU_DEVICE_DESCRIPTOR_INIT;
    if (haveAdapterLimits) {
        deviceDesc.requiredLimits = &adapterLimits;
    }
    deviceDesc.deviceLostCallbackInfo.mode = WGPUCallbackMode_AllowSpontaneous;
    deviceDesc.deviceLostCallbackInfo.callback = onDeviceLost;
    deviceDesc.deviceLostCallbackInfo.userdata1 = this;
    deviceDesc.uncapturedErrorCallbackInfo.callback = onUncapturedError;
    deviceDesc.uncapturedErrorCallbackInfo.userdata1 = this;
#ifndef __EMSCRIPTEN__
    // compiled pipelines are kept on disk between sessions, one folder per device
    GpuDiskCacheOpen(m_backendName + "-" + m_vendorName + "-" + m_deviceName);
    WGPUDawnCacheDeviceDescriptor cacheDesc = WGPU_DAWN_CACHE_DEVICE_DESCRIPTOR_INIT;
    std::string isolationKey = "nelson-gpu-engine";
    if (GpuDiskCacheEnabled()) {
        cacheDesc.isolationKey = { isolationKey.data(), isolationKey.size() };
        cacheDesc.dawnLoadCacheDataCallbackInfo.callback = GpuDiskCacheLoad;
        cacheDesc.dawnStoreCacheDataCallbackInfo.callback = GpuDiskCacheStore;
        deviceDesc.nextInChain = &cacheDesc.chain;
    }
#endif

    WGPURequestDeviceCallbackInfo deviceCallbackInfo = WGPU_REQUEST_DEVICE_CALLBACK_INFO_INIT;
    deviceCallbackInfo.mode = WGPUCallbackMode_WaitAnyOnly;
    deviceCallbackInfo.callback = onDeviceRequestEnded;
    deviceCallbackInfo.userdata1 = &m_wgpuDevice;

    waitForFuture(wgpuAdapterRequestDevice(m_wgpuAdapter, &deviceDesc, deviceCallbackInfo));
    if (m_wgpuDevice == nullptr) {
        return;
    }

    m_wgpuQueue = wgpuDeviceGetQueue(m_wgpuDevice);
    if (m_wgpuQueue == nullptr) {
        return;
    }
    // a gpuArray is bound as one storage buffer, so both limits bound its size
    WGPULimits deviceLimits = WGPU_LIMITS_INIT;
    if (wgpuDeviceGetLimits(m_wgpuDevice, &deviceLimits) == WGPUStatus_Success) {
        m_maxBufferSize
            = std::min(deviceLimits.maxBufferSize, deviceLimits.maxStorageBufferBindingSize);
        m_maxWorkgroupsPerDimension = deviceLimits.maxComputeWorkgroupsPerDimension;
        m_maxStorageBuffers = std::max<uint32_t>(deviceLimits.maxStorageBuffersPerShaderStage, 4u);
        m_maxInvocationsPerWorkgroup = deviceLimits.maxComputeInvocationsPerWorkgroup;
        m_maxWorkgroupSize[0] = deviceLimits.maxComputeWorkgroupSizeX;
        m_maxWorkgroupSize[1] = deviceLimits.maxComputeWorkgroupSizeY;
        m_maxWorkgroupSize[2] = deviceLimits.maxComputeWorkgroupSizeZ;
    }
    // released buffers are kept up to twice the largest array, 1 GiB at most
    m_poolLimitBytes = std::min<uint64_t>(2 * m_maxBufferSize, (uint64_t)1 << 30);
    ++m_deviceGeneration;
    m_available = true;
}
//=============================================================================
WGPUBuffer
GpuContext::acquireBuffer(WGPUBufferUsage usage, uint64_t byteSize, const char* label, bool reuse)
{
    // a result buffer that a kernel must overwrite: filled with NaN when poisoning is on
    const bool poison = reuse && m_poisonBuffers && (usage & WGPUBufferUsage_Storage) != 0;
    if (reuse && m_poolEnabled) {
        WGPUBuffer pooled = nullptr;
        {
            std::scoped_lock<std::mutex> lock(m_bufferPoolMutex);
            // the most recently released match first
            for (size_t k = m_bufferPool.size(); k > 0; --k) {
                const PooledBuffer& entry = m_bufferPool[k - 1];
                if (entry.size == byteSize && entry.usage == usage) {
                    pooled = entry.buffer;
                    m_pooledBytes -= entry.size;
                    m_bufferPool.erase(m_bufferPool.begin() + (k - 1));
                    break;
                }
            }
        }
        if (pooled != nullptr) {
            if (poison) {
                poisonBuffer(pooled, byteSize);
            }
            m_liveBytes += byteSize;
            return pooled;
        }
    }
    // released buffers and the new one stay together within the pool limit
    trimBufferPool(m_poolLimitBytes > byteSize ? m_poolLimitBytes - byteSize : 0);
    WGPUBufferDescriptor bufferDesc = WGPU_BUFFER_DESCRIPTOR_INIT;
    bufferDesc.label.data = label;
    bufferDesc.label.length = strlen(label);
    bufferDesc.usage = usage;
    bufferDesc.size = byteSize;
    WGPUBuffer buffer = wgpuDeviceCreateBuffer(m_wgpuDevice, &bufferDesc);
    if (poison && buffer != nullptr) {
        poisonBuffer(buffer, byteSize);
    }
    if (buffer != nullptr) {
        m_liveBytes += byteSize;
    }
    return buffer;
}
//=============================================================================
void
GpuContext::poisonBuffer(WGPUBuffer buffer, uint64_t byteSize)
{
    const uint64_t chunkBytes = 4u << 20;
    static const std::vector<uint32_t> nanWords(chunkBytes / sizeof(uint32_t), 0x7FC00000u);
    for (uint64_t offset = 0; offset < byteSize; offset += chunkBytes) {
        uint64_t count = std::min<uint64_t>(chunkBytes, byteSize - offset) & ~(uint64_t)3;
        if (count == 0) {
            break;
        }
        wgpuQueueWriteBuffer(m_wgpuQueue, buffer, offset, nanWords.data(), (size_t)count);
    }
}
//=============================================================================
void
GpuContext::setPoolEnabled(bool value)
{
    m_poolEnabled = value;
    if (!value) {
        trimBufferPool(0);
    }
}
//=============================================================================
void
GpuContext::recycleBuffer(WGPUBuffer buffer, uint32_t generation)
{
    if (buffer == nullptr) {
        return;
    }
    // no lazy initialization here: this also runs while the application shuts down
    if (generation == m_deviceGeneration) {
        uint64_t held = wgpuBufferGetSize(buffer);
        uint64_t live = m_liveBytes;
        m_liveBytes -= std::min(held, live);
    }
    uint64_t size = (m_available && m_poolEnabled && generation == m_deviceGeneration)
        ? wgpuBufferGetSize(buffer)
        : 0;
    if (size == 0 || size > m_poolLimitBytes) {
        wgpuBufferDestroy(buffer);
        wgpuBufferRelease(buffer);
        return;
    }
    {
        std::scoped_lock<std::mutex> lock(m_bufferPoolMutex);
        m_bufferPool.push_back({ buffer, wgpuBufferGetUsage(buffer), size });
        m_pooledBytes += size;
    }
    // the oldest buffers leave first
    trimBufferPool(m_poolLimitBytes);
}
//=============================================================================
void
GpuContext::resetCaches()
{
    trimBufferPool(0);
    for (auto& entry : m_pipelineCache) {
        if (entry.second.pipeline != nullptr) {
            wgpuComputePipelineRelease(entry.second.pipeline);
        }
    }
    m_pipelineCache.clear();
}
//=============================================================================
void
GpuContext::trimBufferPool(uint64_t keepBytes)
{
    const size_t maxPooledBuffers = 256;
    std::scoped_lock<std::mutex> lock(m_bufferPoolMutex);
    size_t removed = 0;
    while (removed < m_bufferPool.size()
        && (m_pooledBytes > keepBytes || m_bufferPool.size() - removed > maxPooledBuffers)) {
        const PooledBuffer& entry = m_bufferPool[removed];
        m_pooledBytes -= entry.size;
        wgpuBufferDestroy(entry.buffer);
        wgpuBufferRelease(entry.buffer);
        ++removed;
    }
    m_bufferPool.erase(m_bufferPool.begin(), m_bufferPool.begin() + removed);
}
//=============================================================================
// static helper functions
//=============================================================================
static std::string
toStdString(WGPUStringView view)
{
    if (view.data == nullptr || view.length == 0) {
        return {};
    }
    return std::string(view.data, view.length);
}
//=============================================================================
static std::string
backendTypeToString(WGPUBackendType backendType)
{
    switch (backendType) {
    case WGPUBackendType_D3D11:
        return "D3D11";
    case WGPUBackendType_D3D12:
        return "D3D12";
    case WGPUBackendType_Metal:
        return "Metal";
    case WGPUBackendType_Vulkan:
        return "Vulkan";
    case WGPUBackendType_OpenGL:
        return "OpenGL";
    case WGPUBackendType_OpenGLES:
        return "OpenGLES";
    case WGPUBackendType_WebGPU:
        return "WebGPU";
    default:
        return "Unknown";
    }
}
//=============================================================================
static void
onAdapterRequestEnded(WGPURequestAdapterStatus status, WGPUAdapter adapter, WGPUStringView message,
    void* userdata1, void* userdata2)
{
    auto* destination = static_cast<WGPUAdapter*>(userdata1);
    if (status == WGPURequestAdapterStatus_Success) {
        *destination = adapter;
    } else {
        *destination = nullptr;
    }
}
//=============================================================================
static void
onDeviceRequestEnded(WGPURequestDeviceStatus status, WGPUDevice device, WGPUStringView message,
    void* userdata1, void* userdata2)
{
    auto* destination = static_cast<WGPUDevice*>(userdata1);
    if (status == WGPURequestDeviceStatus_Success) {
        *destination = device;
    } else {
        *destination = nullptr;
    }
}
//=============================================================================
static void
onQueueWorkDone(
    WGPUQueueWorkDoneStatus status, WGPUStringView message, void* userdata1, void* userdata2)
{
}
//=============================================================================
static void
onPipelineErrorScope(WGPUPopErrorScopeStatus status, WGPUErrorType type, WGPUStringView message,
    void* userdata1, void* userdata2)
{
    auto* destination = static_cast<std::string*>(userdata1);
    if (type != WGPUErrorType_NoError && message.data != nullptr && message.length > 0) {
        destination->assign(message.data, message.length);
    }
}
//=============================================================================
static void
onUncapturedError(WGPUDevice const* device, WGPUErrorType type, WGPUStringView message,
    void* userdata1, void* userdata2)
{
    if (type == WGPUErrorType_NoError || userdata1 == nullptr) {
        return;
    }
    static_cast<GpuContext*>(userdata1)->reportUncapturedError(toStdString(message));
}
//=============================================================================
static void
onDeviceLost(WGPUDevice const* device, WGPUDeviceLostReason reason, WGPUStringView message,
    void* userdata1, void* userdata2)
{
    // our own release at shutdown also ends here
    if (reason == WGPUDeviceLostReason_Destroyed || reason == WGPUDeviceLostReason_CallbackCancelled
        || userdata1 == nullptr) {
        return;
    }
    static_cast<GpuContext*>(userdata1)->reportDeviceLost(toStdString(message));
}
//=============================================================================
static std::string
linearizeEntryPoint(const char* wgslSource)
{
    // 1-D kernels index with gid.x: rebuild it from a 2-D grid so large arrays fit
    static const std::string entry = "fn main(@builtin(global_invocation_id) gid : vec3<u32>) {";
    std::string source(wgslSource);
    size_t pos = source.find(entry);
    if (pos == std::string::npos || source.find("@workgroup_size(256)") == std::string::npos) {
        return source;
    }
    source.replace(pos, entry.size(),
        "fn main(@builtin(global_invocation_id) gridId : vec3<u32>,\n"
        "        @builtin(num_workgroups) gridSize : vec3<u32>) {\n"
        "    let gid = vec3<u32>(gridId.x + gridId.y * gridSize.x * 256u, 0u, 0u);");
    return source;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
