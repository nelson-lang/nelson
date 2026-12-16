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
#include <fstream>
#include <string>
#include <vector>
#include "VideoFile.hpp"
#include "nlsGraphics_io_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
enum class AviVideoFormat
{
    MotionJpeg,
    Rgb24,
    Grayscale,
    Indexed
};
//=============================================================================
// An AVI file with one video stream, written frame by frame. Frames are rows from the
// top, RGB triplets for Motion JPEG and RGB24, one byte (gray level or 0-based index)
// for the 8-bit formats. Past segmentBytes, the frames go to OpenDML AVIX segments.
#ifdef _MSC_VER
#pragma warning(push)
// The AVI implementation and its callers use the same MSVC runtime.
#pragma warning(disable : 4251)
#endif
class NLSGRAPHICS_IO_IMPEXP AviVideoWriter : public VideoFileWriter
{
public:
    AviVideoWriter() = default;
    ~AviVideoWriter() override;
    AviVideoWriter(const AviVideoWriter&) = delete;
    AviVideoWriter&
    operator=(const AviVideoWriter&)
        = delete;

    bool
    open(const std::wstring& filename, AviVideoFormat format, double frameRate, int quality,
        const std::vector<uint8_t>& paletteRgb, std::string& error);
    bool
    writeFrame(const uint8_t* pixels, int width, int height, std::string& error) override;
    bool
    close(std::string& error) override;
    void
    setSegmentBytes(uint64_t bytes);
    void
    setPalette(const std::vector<uint8_t>& paletteRgb) override;

private:
    struct IndexEntry
    {
        uint64_t offset;
        uint32_t size;
    };
    struct Segment
    {
        uint64_t riffOffset;
        uint64_t moviOffset;
        uint64_t riffSize { 0 };
        uint64_t indexOffset { 0 };
        uint32_t indexSize { 0 };
        std::vector<IndexEntry> frames;
    };
    std::fstream file;
    AviVideoFormat format { AviVideoFormat::MotionJpeg };
    double frameRate { 30 };
    int quality { 75 };
    std::vector<uint8_t> palette;
    int width { 0 };
    int height { 0 };
    uint32_t frameCount { 0 };
    uint64_t segmentBytes { 0x40000000 };
    std::vector<Segment> segments;
    std::vector<uint8_t> buffer;
    bool opened { false };

    bool
    encode(const uint8_t* pixels, std::string& error);
    void
    beginSegment();
    void
    endSegment();
    void
    writeHeaders();
};
//=============================================================================
// The frames of the video stream of an AVI file: RGB triplets for 24-bit and Motion JPEG
// streams, one byte per pixel for 8-bit ones, rows from the top.
class NLSGRAPHICS_IO_IMPEXP AviVideoReader : public VideoFileReader
{
public:
    bool
    open(const std::wstring& filename, std::string& error);
    const VideoStreamInfo&
    info() const override
    {
        return details;
    }
    size_t
    frameCount() const override
    {
        return frames.size();
    }
    bool
    readFrame(
        size_t index, std::vector<uint8_t>& pixels, int& channels, std::string& error) override;

private:
    struct Chunk
    {
        uint64_t offset;
        uint32_t size;
    };
    std::ifstream file;
    VideoStreamInfo details;
    std::vector<Chunk> frames;

    bool
    readList(uint64_t start, uint64_t end, const std::string& listType, std::string& error);
};
//=============================================================================
} // namespace Nelson
#ifdef _MSC_VER
#pragma warning(pop)
#endif
//=============================================================================
