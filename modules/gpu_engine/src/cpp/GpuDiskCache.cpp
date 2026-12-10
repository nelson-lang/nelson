//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <atomic>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <mutex>
#include <sstream>
#include <vector>
#include "GpuDiskCache.hpp"
#include "NelsonConfiguration.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// entries beyond this count are not written: the folder cannot grow without bound
static const size_t MAX_ENTRIES = 4096;
static std::mutex g_folderMutex;
static std::filesystem::path g_folder;
static std::atomic<size_t> g_entryCount { 0 };
static std::atomic<uint64_t> g_writeSerial { 0 };
//=============================================================================
static uint64_t
hashBytes(const uint8_t* data, size_t size)
{
    uint64_t hash = 1469598103934665603ULL;
    for (size_t k = 0; k < size; ++k) {
        hash = (hash ^ data[k]) * 1099511628211ULL;
    }
    return hash;
}
//=============================================================================
static std::string
hexName(uint64_t value)
{
    static const char* digits = "0123456789abcdef";
    std::string name(16, '0');
    for (int k = 15; k >= 0; --k) {
        name[k] = digits[value & 15u];
        value >>= 4;
    }
    return name;
}
//=============================================================================
static std::filesystem::path
folder()
{
    std::lock_guard<std::mutex> lock(g_folderMutex);
    return g_folder;
}
//=============================================================================
static bool
readFile(const std::filesystem::path& path, std::vector<uint8_t>& bytes)
{
    std::ifstream stream(path, std::ios::binary);
    if (!stream) {
        return false;
    }
    bytes.assign(std::istreambuf_iterator<char>(stream), std::istreambuf_iterator<char>());
    return true;
}
//=============================================================================
// written beside, then renamed: a reader never sees half a file
static void
writeFile(const std::filesystem::path& path, const std::vector<uint8_t>& bytes)
{
    std::error_code ec;
    std::filesystem::path temporary = path;
    temporary += "." + std::to_string(g_writeSerial.fetch_add(1)) + ".tmp";
    {
        std::ofstream stream(temporary, std::ios::binary | std::ios::trunc);
        if (!stream) {
            return;
        }
        stream.write(reinterpret_cast<const char*>(bytes.data()), (std::streamsize)bytes.size());
        if (!stream) {
            stream.close();
            std::filesystem::remove(temporary, ec);
            return;
        }
    }
    std::filesystem::rename(temporary, path, ec);
    if (ec) {
        std::filesystem::remove(temporary, ec);
    }
}
//=============================================================================
static std::string
sanitize(const std::string& text)
{
    std::string name;
    for (char c : text) {
        bool keep = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
            || c == '-' || c == '_';
        name += keep ? c : '_';
    }
    return name.substr(0, 64);
}
//=============================================================================
void
GpuDiskCacheOpen(const std::string& deviceKey)
{
    std::filesystem::path selected;
    std::wstring preferences = NelsonConfiguration::getInstance()->getNelsonPreferencesDirectory();
    if (!preferences.empty()) {
        std::error_code ec;
        selected = std::filesystem::path(preferences) / "gpu_cache"
            / (sanitize(deviceKey) + "-"
                + hexName(hashBytes(
                    reinterpret_cast<const uint8_t*>(deviceKey.data()), deviceKey.size())));
        std::filesystem::create_directories(selected, ec);
        if (ec || !std::filesystem::is_directory(selected, ec)) {
            selected.clear();
        }
    }
    size_t count = 0;
    if (!selected.empty()) {
        std::error_code ec;
        for (auto it = std::filesystem::directory_iterator(selected, ec);
            !ec && it != std::filesystem::directory_iterator(); it.increment(ec)) {
            ++count;
        }
    }
    std::lock_guard<std::mutex> lock(g_folderMutex);
    g_folder = selected;
    g_entryCount = count;
}
//=============================================================================
bool
GpuDiskCacheEnabled()
{
    return !folder().empty();
}
//=============================================================================
// an entry is the key length (8 bytes), the key, then the value: the key is compared on load, so
// two keys with the same hash never mix
size_t
GpuDiskCacheLoad(size_t keySize, const uint8_t* key, size_t valueSize, uint8_t* value,
    void* userdata1, void* userdata2)
{
    std::filesystem::path dir = folder();
    if (dir.empty() || key == nullptr) {
        return 0;
    }
    std::vector<uint8_t> bytes;
    if (!readFile(dir / (hexName(hashBytes(key, keySize)) + ".bin"), bytes)) {
        return 0;
    }
    uint64_t storedKeySize = 0;
    if (bytes.size() < sizeof(storedKeySize)) {
        return 0;
    }
    std::memcpy(&storedKeySize, bytes.data(), sizeof(storedKeySize));
    size_t header = sizeof(storedKeySize) + (size_t)storedKeySize;
    if (storedKeySize != keySize || bytes.size() < header
        || std::memcmp(bytes.data() + sizeof(storedKeySize), key, keySize) != 0) {
        return 0;
    }
    size_t stored = bytes.size() - header;
    if (value != nullptr && valueSize >= stored) {
        std::memcpy(value, bytes.data() + header, stored);
    }
    return stored;
}
//=============================================================================
void
GpuDiskCacheStore(size_t keySize, const uint8_t* key, size_t valueSize, const uint8_t* value,
    void* userdata1, void* userdata2)
{
    std::filesystem::path dir = folder();
    if (dir.empty() || key == nullptr || value == nullptr || g_entryCount >= MAX_ENTRIES) {
        return;
    }
    uint64_t storedKeySize = keySize;
    std::vector<uint8_t> bytes(sizeof(storedKeySize) + keySize + valueSize);
    std::memcpy(bytes.data(), &storedKeySize, sizeof(storedKeySize));
    std::memcpy(bytes.data() + sizeof(storedKeySize), key, keySize);
    std::memcpy(bytes.data() + sizeof(storedKeySize) + keySize, value, valueSize);
    std::filesystem::path path = dir / (hexName(hashBytes(key, keySize)) + ".bin");
    std::error_code ec;
    bool existed = std::filesystem::exists(path, ec);
    writeFile(path, bytes);
    if (!existed) {
        ++g_entryCount;
    }
}
//=============================================================================
bool
GpuDiskCacheReadText(const std::string& name, std::string& text)
{
    std::filesystem::path dir = folder();
    std::vector<uint8_t> bytes;
    if (dir.empty() || !readFile(dir / (sanitize(name) + ".txt"), bytes)) {
        return false;
    }
    text.assign(bytes.begin(), bytes.end());
    return true;
}
//=============================================================================
void
GpuDiskCacheWriteText(const std::string& name, const std::string& text)
{
    std::filesystem::path dir = folder();
    if (!dir.empty()) {
        writeFile(dir / (sanitize(name) + ".txt"), std::vector<uint8_t>(text.begin(), text.end()));
    }
}
//=============================================================================
std::wstring
GpuDiskCacheFolder()
{
    return folder().make_preferred().wstring();
}
//=============================================================================
uint64_t
GpuDiskCacheBytes()
{
    std::filesystem::path dir = folder();
    uint64_t total = 0;
    if (dir.empty()) {
        return total;
    }
    std::error_code ec;
    for (auto it = std::filesystem::directory_iterator(dir, ec);
        !ec && it != std::filesystem::directory_iterator(); it.increment(ec)) {
        std::error_code sizeError;
        uint64_t size = it->is_regular_file(sizeError) ? it->file_size(sizeError) : 0;
        if (!sizeError) {
            total += size;
        }
    }
    return total;
}
//=============================================================================
void
GpuDiskCacheClear()
{
    std::filesystem::path dir = folder();
    if (dir.empty()) {
        return;
    }
    std::error_code ec;
    std::vector<std::filesystem::path> files;
    for (auto it = std::filesystem::directory_iterator(dir, ec);
        !ec && it != std::filesystem::directory_iterator(); it.increment(ec)) {
        files.push_back(it->path());
    }
    for (const auto& file : files) {
        std::error_code removeError;
        std::filesystem::remove(file, removeError);
    }
    g_entryCount = 0;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
