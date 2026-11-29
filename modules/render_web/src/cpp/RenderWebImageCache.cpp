//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "RenderWebInternal.hpp"
#include <algorithm>
#include <cstdint>
#include <cstring>
#include <vector>
#define STBI_WRITE_NO_STDIO
#define STB_IMAGE_WRITE_STATIC
#define STB_IMAGE_WRITE_IMPLEMENTATION
#include "stb_image_write.h"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::string
base64Encode(const unsigned char* data, size_t length);
//=============================================================================
namespace {
    //=============================================================================
    struct EncodedImage
    {
        uint64_t hash = 0;
        int width = 0;
        int height = 0;
        uint64_t lastUse = 0;
        std::string pngBase64;
    };
    //=============================================================================
    void
    mixHashWord(uint64_t& hash, uint64_t value)
    {
        // SplitMix64 avalanche followed by boost-style hash combine. The token stays
        // content-based, with fewer operations per frame by hashing RGBA as 64-bit
        // blocks.
        value += 0x9e3779b97f4a7c15ULL;
        value = (value ^ (value >> 30)) * 0xbf58476d1ce4e5b9ULL;
        value = (value ^ (value >> 27)) * 0x94d049bb133111ebULL;
        value ^= value >> 31;
        hash ^= value + 0x9e3779b97f4a7c15ULL + (hash << 6) + (hash >> 2);
    }
    //=============================================================================
} // namespace
//=============================================================================
uint64_t
renderWebRgbaContentHash(const unsigned char* rgba, int width, int height, int stride)
{
    uint64_t hash = 1469598103934665603ULL;
    mixHashWord(hash, static_cast<uint64_t>(static_cast<uint32_t>(width)));
    mixHashWord(hash, static_cast<uint64_t>(static_cast<uint32_t>(height)));
    if (rgba == nullptr || width <= 0 || height <= 0) {
        return hash;
    }
    const size_t rowBytes = static_cast<size_t>(width) * 4;
    for (int row = 0; row < height; ++row) {
        const unsigned char* source = rgba + static_cast<size_t>(row) * stride;
        size_t index = 0;
        for (; index + sizeof(uint64_t) <= rowBytes; index += sizeof(uint64_t)) {
            uint64_t block = 0;
            std::memcpy(&block, source + index, sizeof(block));
            mixHashWord(hash, block);
        }
        if (index < rowBytes) {
            uint64_t tail = static_cast<uint64_t>(rowBytes - index);
            int shift = 8;
            for (; index < rowBytes; ++index, shift += 8) {
                tail |= static_cast<uint64_t>(source[index]) << shift;
            }
            mixHashWord(hash, tail);
        }
    }
    return hash;
}
//=============================================================================
namespace {
    //=============================================================================
    std::vector<EncodedImage>&
    imageCache()
    {
        static thread_local auto* cache = new std::vector<EncodedImage>;
        return *cache;
    }
    //=============================================================================
    uint64_t&
    imageCacheClock()
    {
        static thread_local uint64_t clock = 0;
        return clock;
    }
    //=============================================================================
} // namespace
//=============================================================================
bool
renderWebCachedRgbaToPngBase64(const unsigned char* rgba, int width, int height, int stride,
    std::string& base64, std::string& token, bool& includePayload)
{
#ifndef __EMSCRIPTEN__
    token.clear();
    includePayload = true;
    return renderWebRgbaToPngBase64(rgba, width, height, stride, base64);
#else
    constexpr size_t maximumEntries = 12;
    const uint64_t hash = renderWebRgbaContentHash(rgba, width, height, stride);
    token = std::to_string(hash);
    const uint64_t use = ++imageCacheClock();
    std::vector<EncodedImage>& cache = imageCache();
    const auto found = std::find_if(cache.begin(), cache.end(), [&](const EncodedImage& entry) {
        return entry.hash == hash && entry.width == width && entry.height == height;
    });
    if (found != cache.end()) {
        found->lastUse = use;
        base64 = found->pngBase64;
        includePayload = false;
    } else {
        if (!renderWebRgbaToPngBase64(rgba, width, height, stride, base64)) {
            return false;
        }
        if (cache.size() >= maximumEntries) {
            const auto oldest = std::min_element(cache.begin(), cache.end(),
                [](const EncodedImage& left, const EncodedImage& right) {
                    return left.lastUse < right.lastUse;
                });
            cache.erase(oldest);
        }
        cache.push_back({ hash, width, height, use, base64 });
        includePayload = true;
    }
    return true;
#endif
}
//=============================================================================
bool
renderWebRgbaToPngBase64(
    const unsigned char* rgba, int width, int height, int stride, std::string& base64)
{
    if (!rgba || width <= 0 || height <= 0 || stride < width * 4) {
        return false;
    }
    // Frames are encoded again at every change: a fast zlib level and no row filter
    // keep the encoding short, and PNG stays lossless.
    stbi_write_png_compression_level = 2;
    stbi_write_force_png_filter = 0;
    std::vector<unsigned char> png;
    auto sink = [](void* context, void* data, int size) {
        auto* output = static_cast<std::vector<unsigned char>*>(context);
        const auto* bytes = static_cast<const unsigned char*>(data);
        output->insert(output->end(), bytes, bytes + size);
    };
    if (!stbi_write_png_to_func(sink, &png, width, height, 4, rgba, stride)) {
        return false;
    }
    base64 = base64Encode(png.data(), png.size());
    return true;
}
//=============================================================================
static std::string
base64Encode(const unsigned char* data, size_t length)
{
    static const char alphabet[]
        = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    std::string out;
    out.reserve(((length + 2) / 3) * 4);
    for (size_t i = 0; i < length; i += 3) {
        const unsigned int b0 = data[i];
        const unsigned int b1 = i + 1 < length ? data[i + 1] : 0;
        const unsigned int b2 = i + 2 < length ? data[i + 2] : 0;
        const unsigned int triple = (b0 << 16) | (b1 << 8) | b2;
        out.push_back(alphabet[(triple >> 18) & 0x3F]);
        out.push_back(alphabet[(triple >> 12) & 0x3F]);
        out.push_back(i + 1 < length ? alphabet[(triple >> 6) & 0x3F] : '=');
        out.push_back(i + 2 < length ? alphabet[triple & 0x3F] : '=');
    }
    return out;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
