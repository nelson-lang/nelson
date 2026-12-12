//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include <cstring>
#include <filesystem>
#include "AviVideo.hpp"
#include "RasterCodec.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// The header list is padded so that the movie list starts at the same offset whatever
// the number of segments: their index entries take the padding.
static constexpr uint32_t HEADER_LIST_SIZE = 65792;
static constexpr uint64_t MOVIE_LIST_OFFSET = 12 + 8 + HEADER_LIST_SIZE;
static constexpr uint32_t AVIF_HASINDEX = 0x10;
static constexpr uint32_t AVIF_TRUSTCKTYPE = 0x800;
//=============================================================================
static void
putU16(std::vector<uint8_t>& out, uint16_t value);
static void
putU32(std::vector<uint8_t>& out, uint32_t value);
static void
putU64(std::vector<uint8_t>& out, uint64_t value);
static void
putTag(std::vector<uint8_t>& out, const char* tag);
static void
writeU32At(std::fstream& file, uint64_t offset, uint32_t value);
static uint32_t
rowStride(int width, int bitsPerPixel);
//=============================================================================
AviVideoWriter::~AviVideoWriter()
{
    std::string error;
    close(error);
}
//=============================================================================
void
AviVideoWriter::setSegmentBytes(uint64_t bytes)
{
    segmentBytes = bytes;
}
//=============================================================================
void
AviVideoWriter::setPalette(const std::vector<uint8_t>& paletteRgb)
{
    if (format == AviVideoFormat::Indexed) {
        palette = paletteRgb;
    }
}
//=============================================================================
bool
AviVideoWriter::open(const std::wstring& filename, AviVideoFormat videoFormat, double rate,
    int jpegQuality, const std::vector<uint8_t>& paletteRgb, std::string& error)
{
    file.open(std::filesystem::path(filename),
        std::ios::binary | std::ios::in | std::ios::out | std::ios::trunc);
    if (!file.is_open()) {
        error = "cannot create the file";
        return false;
    }
    format = videoFormat;
    frameRate = rate;
    quality = jpegQuality;
    palette = paletteRgb;
    if (format == AviVideoFormat::Grayscale) {
        palette.clear();
        for (int k = 0; k < 256; k++) {
            palette.insert(palette.end(), 3, static_cast<uint8_t>(k));
        }
    }
    // the headers, written once the size of the frames is known
    std::vector<uint8_t> blank(MOVIE_LIST_OFFSET, 0);
    file.write(reinterpret_cast<const char*>(blank.data()), blank.size());
    opened = true;
    beginSegment();
    return file.good();
}
//=============================================================================
bool
AviVideoWriter::writeFrame(
    const uint8_t* pixels, int frameWidth, int frameHeight, std::string& error)
{
    if (!opened) {
        error = "the file is not open";
        return false;
    }
    if (frameCount == 0) {
        width = frameWidth;
        height = frameHeight;
    } else if (frameWidth != width || frameHeight != height) {
        error = "the frame size changed";
        return false;
    }
    if (!encode(pixels, error)) {
        return false;
    }
    const auto size = static_cast<uint32_t>(buffer.size());
    file.seekp(0, std::ios::end);
    uint64_t position = static_cast<uint64_t>(file.tellp());
    Segment& current = segments.back();
    if (!current.frames.empty() && position + 8 + size - current.riffOffset > segmentBytes) {
        endSegment();
        beginSegment();
        file.seekp(0, std::ios::end);
        position = static_cast<uint64_t>(file.tellp());
    }
    std::vector<uint8_t> header;
    putTag(header, format == AviVideoFormat::MotionJpeg ? "00dc" : "00db");
    putU32(header, size);
    file.write(reinterpret_cast<const char*>(header.data()), header.size());
    file.write(reinterpret_cast<const char*>(buffer.data()), buffer.size());
    if (size & 1) {
        file.put(0);
    }
    segments.back().frames.push_back({ position, size });
    frameCount++;
    if (!file.good()) {
        error = "cannot write the file";
        return false;
    }
    return true;
}
//=============================================================================
bool
AviVideoWriter::close(std::string& error)
{
    if (!opened) {
        return true;
    }
    opened = false;
    endSegment();
    writeHeaders();
    file.close();
    if (file.fail()) {
        error = "cannot write the file";
        return false;
    }
    return true;
}
//=============================================================================
bool
AviVideoWriter::encode(const uint8_t* pixels, std::string& error)
{
    buffer.clear();
    if (format == AviVideoFormat::MotionJpeg) {
        RasterImage image;
        image.width = width;
        image.height = height;
        image.format = RasterPixelFormat::RGB8;
        image.pixels.assign(pixels, pixels + static_cast<size_t>(width) * height * 3);
        if (!encodeRasterImage("jpg", image, quality, buffer, error)) {
            return false;
        }
        // the image keeps an even size: a zero byte ends an odd one
        if (buffer.size() & 1) {
            buffer.push_back(0);
        }
        return true;
    }
    // a bitmap: rows from the bottom, padded to 4 bytes, BGR for 24 bits
    const int bytesPerPixel = format == AviVideoFormat::Rgb24 ? 3 : 1;
    const uint32_t stride = rowStride(width, bytesPerPixel * 8);
    buffer.assign(static_cast<size_t>(stride) * height, 0);
    for (int row = 0; row < height; row++) {
        const uint8_t* source = pixels + static_cast<size_t>(row) * width * bytesPerPixel;
        uint8_t* target = buffer.data() + static_cast<size_t>(height - 1 - row) * stride;
        if (bytesPerPixel == 1) {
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
void
AviVideoWriter::beginSegment()
{
    // the first segment is the AVI list after the headers, the next ones AVIX lists
    file.seekp(0, std::ios::end);
    Segment segment;
    std::vector<uint8_t> header;
    if (segments.empty()) {
        segment.riffOffset = 0;
        segment.moviOffset = MOVIE_LIST_OFFSET;
    } else {
        segment.riffOffset = static_cast<uint64_t>(file.tellp());
        segment.moviOffset = segment.riffOffset + 12;
        putTag(header, "RIFF");
        putU32(header, 0);
        putTag(header, "AVIX");
    }
    putTag(header, "LIST");
    putU32(header, 0);
    putTag(header, "movi");
    file.write(reinterpret_cast<const char*>(header.data()), header.size());
    segments.push_back(segment);
}
//=============================================================================
void
AviVideoWriter::endSegment()
{
    Segment& segment = segments.back();
    const char* chunkId = format == AviVideoFormat::MotionJpeg ? "00dc" : "00db";
    const uint64_t base = segment.moviOffset + 8;
    // the standard index of the segment closes its movie list
    std::vector<uint8_t> index;
    putTag(index, "ix00");
    putU32(index, static_cast<uint32_t>(24 + 8 * segment.frames.size()));
    putU16(index, 2);
    index.push_back(0);
    index.push_back(1);
    putU32(index, static_cast<uint32_t>(segment.frames.size()));
    putTag(index, chunkId);
    putU64(index, base);
    putU32(index, 0);
    for (const IndexEntry& entry : segment.frames) {
        putU32(index, static_cast<uint32_t>(entry.offset + 8 - base));
        putU32(index, entry.size);
    }
    file.seekp(0, std::ios::end);
    segment.indexOffset = static_cast<uint64_t>(file.tellp());
    segment.indexSize = static_cast<uint32_t>(index.size());
    file.write(reinterpret_cast<const char*>(index.data()), index.size());
    const uint64_t moviEnd = static_cast<uint64_t>(file.tellp());
    writeU32At(
        file, segment.moviOffset + 4, static_cast<uint32_t>(moviEnd - segment.moviOffset - 8));
    file.seekp(0, std::ios::end);
    if (segments.size() == 1) {
        // the legacy index covers the first segment
        std::vector<uint8_t> legacy;
        putTag(legacy, "idx1");
        putU32(legacy, static_cast<uint32_t>(16 * segment.frames.size()));
        for (const IndexEntry& entry : segment.frames) {
            putTag(legacy, chunkId);
            putU32(legacy, 0);
            putU32(legacy, static_cast<uint32_t>(entry.offset - base));
            putU32(legacy, entry.size);
        }
        file.write(reinterpret_cast<const char*>(legacy.data()), legacy.size());
    }
    const uint64_t end = static_cast<uint64_t>(file.tellp());
    segment.riffSize = end - segment.riffOffset - 8;
    writeU32At(file, segment.riffOffset + 4, static_cast<uint32_t>(segment.riffSize));
    file.seekp(0, std::ios::end);
}
//=============================================================================
void
AviVideoWriter::writeHeaders()
{
    const bool jpeg = format == AviVideoFormat::MotionJpeg;
    const int bitsPerPixel = format == AviVideoFormat::Rgb24 || jpeg ? 24 : 8;
    const uint32_t imageSize = rowStride(width, bitsPerPixel) * static_cast<uint32_t>(height);
    const auto paletteCount = static_cast<uint32_t>(bitsPerPixel == 8 ? palette.size() / 3 : 0);
    const auto firstFrames = static_cast<uint32_t>(segments.front().frames.size());
    std::vector<uint8_t> h;
    putTag(h, "RIFF");
    putU32(h, static_cast<uint32_t>(segments.front().riffSize));
    putTag(h, "AVI ");
    putTag(h, "LIST");
    putU32(h, HEADER_LIST_SIZE);
    putTag(h, "hdrl");
    putTag(h, "avih");
    putU32(h, 56);
    putU32(h, static_cast<uint32_t>(std::lround(1e6 / frameRate)));
    putU32(h, 0);
    putU32(h, 0);
    putU32(h, AVIF_HASINDEX | AVIF_TRUSTCKTYPE);
    putU32(h, firstFrames);
    putU32(h, 0);
    putU32(h, 1);
    putU32(h, imageSize);
    putU32(h, static_cast<uint32_t>(width));
    putU32(h, static_cast<uint32_t>(height));
    for (int k = 0; k < 4; k++) {
        putU32(h, 0);
    }
    const uint32_t formatSize = 40 + 4 * paletteCount;
    const auto superIndexSize = static_cast<uint32_t>(24 + 16 * segments.size());
    putTag(h, "LIST");
    putU32(h, 4 + 8 + 56 + 8 + formatSize + 8 + superIndexSize);
    putTag(h, "strl");
    putTag(h, "strh");
    putU32(h, 56);
    putTag(h, "vids");
    putTag(h, "DIB ");
    putU32(h, 0);
    putU16(h, 0);
    putU16(h, 0);
    putU32(h, 0);
    putU32(h, 1000000);
    putU32(h, static_cast<uint32_t>(std::llround(frameRate * 1e6)));
    putU32(h, 0);
    putU32(h, frameCount);
    putU32(h, imageSize);
    putU32(h, 0);
    putU32(h, 0);
    for (int k = 0; k < 4; k++) {
        putU16(h, 0);
    }
    putTag(h, "strf");
    putU32(h, formatSize);
    putU32(h, 40);
    putU32(h, static_cast<uint32_t>(width));
    putU32(h, static_cast<uint32_t>(height));
    putU16(h, 1);
    putU16(h, static_cast<uint16_t>(bitsPerPixel));
    if (jpeg) {
        putTag(h, "MJPG");
    } else {
        putU32(h, 0);
    }
    putU32(h, imageSize);
    putU32(h, 0);
    putU32(h, 0);
    putU32(h, paletteCount);
    putU32(h, 0);
    for (uint32_t k = 0; k < paletteCount; k++) {
        h.push_back(palette[3 * k + 2]);
        h.push_back(palette[3 * k + 1]);
        h.push_back(palette[3 * k]);
        h.push_back(0);
    }
    // the super index: one entry per segment, pointing to its standard index
    putTag(h, "indx");
    putU32(h, superIndexSize);
    putU16(h, 4);
    h.push_back(0);
    h.push_back(0);
    putU32(h, static_cast<uint32_t>(segments.size()));
    putTag(h, jpeg ? "00dc" : "00db");
    for (int k = 0; k < 3; k++) {
        putU32(h, 0);
    }
    for (const Segment& segment : segments) {
        putU64(h, segment.indexOffset);
        putU32(h, segment.indexSize);
        putU32(h, static_cast<uint32_t>(segment.frames.size()));
    }
    putTag(h, "LIST");
    putU32(h, 16);
    putTag(h, "odml");
    putTag(h, "dmlh");
    putU32(h, 4);
    putU32(h, frameCount);
    putTag(h, "JUNK");
    putU32(h, static_cast<uint32_t>(MOVIE_LIST_OFFSET - h.size() - 4));
    h.resize(MOVIE_LIST_OFFSET, 0);
    file.seekp(0);
    file.write(reinterpret_cast<const char*>(h.data()), h.size());
}
//=============================================================================
static void
putU16(std::vector<uint8_t>& out, uint16_t value)
{
    out.push_back(static_cast<uint8_t>(value & 0xFF));
    out.push_back(static_cast<uint8_t>(value >> 8));
}
//=============================================================================
static void
putU32(std::vector<uint8_t>& out, uint32_t value)
{
    for (int k = 0; k < 4; k++) {
        out.push_back(static_cast<uint8_t>((value >> (8 * k)) & 0xFF));
    }
}
//=============================================================================
static void
putU64(std::vector<uint8_t>& out, uint64_t value)
{
    for (int k = 0; k < 8; k++) {
        out.push_back(static_cast<uint8_t>((value >> (8 * k)) & 0xFF));
    }
}
//=============================================================================
static void
putTag(std::vector<uint8_t>& out, const char* tag)
{
    out.insert(out.end(), tag, tag + 4);
}
//=============================================================================
static void
writeU32At(std::fstream& file, uint64_t offset, uint32_t value)
{
    std::vector<uint8_t> bytes;
    putU32(bytes, value);
    file.seekp(static_cast<std::streamoff>(offset));
    file.write(reinterpret_cast<const char*>(bytes.data()), bytes.size());
}
//=============================================================================
static uint32_t
rowStride(int width, int bitsPerPixel)
{
    return ((static_cast<uint32_t>(width) * bitsPerPixel / 8) + 3) & ~3U;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
