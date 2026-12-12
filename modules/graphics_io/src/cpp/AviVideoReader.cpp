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
#include <cstring>
#include <filesystem>
#include "AviVideo.hpp"
#include "RasterCodec.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static uint32_t
getU32(const uint8_t* bytes);
static uint16_t
getU16(const uint8_t* bytes);
//=============================================================================
bool
AviVideoReader::open(const std::wstring& filename, std::string& error)
{
    file.open(std::filesystem::path(filename), std::ios::binary);
    if (!file.is_open()) {
        error = "cannot open the file";
        return false;
    }
    file.seekg(0, std::ios::end);
    const auto fileSize = static_cast<uint64_t>(file.tellg());
    // an AVI list, then the AVIX lists of an OpenDML file
    uint64_t offset = 0;
    bool first = true;
    while (offset + 12 <= fileSize) {
        uint8_t header[12];
        file.seekg(static_cast<std::streamoff>(offset));
        file.read(reinterpret_cast<char*>(header), 12);
        const std::string type(reinterpret_cast<const char*>(header + 8), 4);
        if (std::memcmp(header, "RIFF", 4) != 0 || (first && type != "AVI ")
            || (!first && type != "AVIX")) {
            if (first) {
                error = "not an AVI file";
                return false;
            }
            break;
        }
        const uint64_t end = std::min<uint64_t>(fileSize, offset + 8 + getU32(header + 4));
        if (!readList(offset + 12, end, type, error)) {
            return false;
        }
        offset = end + (end & 1);
        first = false;
    }
    if (details.width <= 0 || details.height <= 0) {
        error = "the file has no video stream";
        return false;
    }
    return true;
}
//=============================================================================
bool
AviVideoReader::readList(
    uint64_t start, uint64_t end, const std::string& listType, std::string& error)
{
    uint64_t offset = start;
    bool streamSeen = false;
    while (offset + 8 <= end) {
        uint8_t header[12] = { 0 };
        file.seekg(static_cast<std::streamoff>(offset));
        file.read(reinterpret_cast<char*>(header), 12);
        const std::string id(reinterpret_cast<const char*>(header), 4);
        const uint32_t size = getU32(header + 4);
        const uint64_t next = offset + 8 + size + (size & 1);
        if (id == "LIST") {
            const std::string type(reinterpret_cast<const char*>(header + 8), 4);
            // the first stream list describes the video; the others are skipped
            if (type == "strl" && streamSeen) {
                offset = next;
                continue;
            }
            if (type == "strl") {
                streamSeen = true;
            }
            if (!readList(offset + 12, std::min(end, offset + 8 + size), type, error)) {
                return false;
            }
        } else if (listType == "strl" && (id == "strh" || id == "strf")) {
            std::vector<uint8_t> data(size);
            file.seekg(static_cast<std::streamoff>(offset + 8));
            file.read(reinterpret_cast<char*>(data.data()), size);
            if (id == "strh" && size >= 36) {
                if (std::memcmp(data.data(), "vids", 4) != 0) {
                    error = "the first stream is not a video";
                    return false;
                }
                const uint32_t scale = getU32(data.data() + 20);
                const uint32_t rate = getU32(data.data() + 24);
                details.frameRate = scale == 0 ? 0 : static_cast<double>(rate) / scale;
            } else if (id == "strf" && size >= 40) {
                details.width = static_cast<int>(getU32(data.data() + 4));
                const auto height = static_cast<int32_t>(getU32(data.data() + 8));
                details.topDown = height < 0;
                details.height = height < 0 ? -height : height;
                details.bitsPerPixel = getU16(data.data() + 14);
                const uint32_t compression = getU32(data.data() + 16);
                details.motionJpeg = std::memcmp(data.data() + 16, "MJPG", 4) == 0
                    || std::memcmp(data.data() + 16, "mjpg", 4) == 0;
                if (!details.motionJpeg && compression != 0) {
                    error = "the video compression is not supported";
                    return false;
                }
                if (!details.motionJpeg && details.bitsPerPixel != 8
                    && details.bitsPerPixel != 24) {
                    error = "the video bit depth is not supported";
                    return false;
                }
                uint32_t colors = getU32(data.data() + 32);
                if (details.bitsPerPixel == 8 && colors == 0) {
                    colors = 256;
                }
                details.palette.clear();
                for (uint32_t k = 0; k < colors && 40 + 4 * k + 3 <= size; k++) {
                    const uint8_t* entry = data.data() + 40 + 4 * k;
                    details.palette.push_back(entry[2]);
                    details.palette.push_back(entry[1]);
                    details.palette.push_back(entry[0]);
                }
            }
        } else if (listType == "movi" && size > 0 && id[0] == '0' && id[1] == '0'
            && (id.compare(2, 2, "dc") == 0 || id.compare(2, 2, "db") == 0)) {
            frames.push_back({ offset + 8, size });
        } else if (listType == "movi" && size == 0 && !frames.empty() && id[0] == '0'
            && id[1] == '0' && (id.compare(2, 2, "dc") == 0 || id.compare(2, 2, "db") == 0)) {
            // an empty chunk repeats the frame before it
            frames.push_back(frames.back());
        }
        offset = next;
    }
    return true;
}
//=============================================================================
bool
AviVideoReader::readFrame(
    size_t index, std::vector<uint8_t>& pixels, int& channels, std::string& error)
{
    if (index >= frames.size()) {
        error = "no such frame";
        return false;
    }
    std::vector<uint8_t> bytes(frames[index].size);
    file.clear();
    file.seekg(static_cast<std::streamoff>(frames[index].offset));
    file.read(reinterpret_cast<char*>(bytes.data()), bytes.size());
    if (!file.good()) {
        error = "cannot read the frame";
        return false;
    }
    const int width = details.width;
    const int height = details.height;
    if (details.motionJpeg) {
        RasterImage image;
        if (!decodeRasterImage(bytes, "jpg", image, error)) {
            return false;
        }
        if (image.width != width || image.height != height) {
            error = "the frame size does not match the stream";
            return false;
        }
        if (image.format == RasterPixelFormat::RGB8) {
            pixels = std::move(image.pixels);
        } else {
            pixels = expandedRasterPixels(image, 3);
        }
        channels = 3;
        return true;
    }
    channels = details.bitsPerPixel == 8 ? 1 : 3;
    const size_t stride = ((static_cast<size_t>(width) * channels) + 3) & ~static_cast<size_t>(3);
    if (bytes.size() < stride * height) {
        error = "the frame is truncated";
        return false;
    }
    pixels.assign(static_cast<size_t>(width) * height * channels, 0);
    for (int row = 0; row < height; row++) {
        const uint8_t* source = bytes.data() + (details.topDown ? row : height - 1 - row) * stride;
        uint8_t* target = pixels.data() + static_cast<size_t>(row) * width * channels;
        if (channels == 1) {
            std::memcpy(target, source, width);
            continue;
        }
        for (int column = 0; column < width; column++) {
            target[3 * column] = source[3 * column + 2];
            target[3 * column + 1] = source[3 * column + 1];
            target[3 * column + 2] = source[3 * column];
        }
    }
    return true;
}
//=============================================================================
static uint32_t
getU32(const uint8_t* bytes)
{
    return static_cast<uint32_t>(bytes[0]) | (static_cast<uint32_t>(bytes[1]) << 8)
        | (static_cast<uint32_t>(bytes[2]) << 16) | (static_cast<uint32_t>(bytes[3]) << 24);
}
//=============================================================================
static uint16_t
getU16(const uint8_t* bytes)
{
    return static_cast<uint16_t>(bytes[0] | (bytes[1] << 8));
}
//=============================================================================
} // namespace Nelson
//=============================================================================
