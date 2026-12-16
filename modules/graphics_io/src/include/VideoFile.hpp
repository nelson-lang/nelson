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
#include <cstddef>
#include <cstdint>
#include <string>
#include <vector>
#include "nlsGraphics_io_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
struct VideoStreamInfo
{
    int width { 0 };
    int height { 0 };
    double frameRate { 0 };
    // in seconds; 0 when it is the number of frames over the frame rate
    double duration { 0 };
    int bitsPerPixel { 0 };
    bool motionJpeg { false };
    bool topDown { false };
    // RGB triplets of the palette of an 8-bit stream
    std::vector<uint8_t> palette;
};
//=============================================================================
// A video file written frame by frame: rows from the top, RGB triplets or one byte per pixel.
#ifdef _MSC_VER
#pragma warning(push)
// Video classes are passed only between modules built with the same MSVC runtime.
#pragma warning(disable : 4251)
#endif
class NLSGRAPHICS_IO_IMPEXP VideoFileWriter
{
public:
    virtual ~VideoFileWriter() = default;
    virtual bool
    writeFrame(const uint8_t* pixels, int width, int height, std::string& error)
        = 0;
    // a frame stored by columns, one plane per channel (an HxWxC array)
    virtual bool
    writePlanarFrame(
        const uint8_t* planes, int width, int height, int channels, std::string& error);
    virtual bool
    close(std::string& error)
        = 0;
    // the palette of an indexed stream, until the file is closed
    virtual void
    setPalette(const std::vector<uint8_t>& paletteRgb)
    {
    }

private:
    std::vector<uint8_t> rows;
};
//=============================================================================
// The frames of the video stream of a file, rows from the top: RGB triplets, or one byte per
// pixel for 8-bit streams.
class NLSGRAPHICS_IO_IMPEXP VideoFileReader
{
public:
    virtual ~VideoFileReader() = default;
    virtual const VideoStreamInfo&
    info() const
        = 0;
    virtual size_t
    frameCount() const
        = 0;
    virtual bool
    readFrame(size_t index, std::vector<uint8_t>& pixels, int& channels, std::string& error)
        = 0;
    // into an HxWxC array stored by columns, C being 1 for 8-bit streams, else 3
    virtual bool
    readPlanarFrame(size_t index, uint8_t* planes, std::string& error);

private:
    std::vector<uint8_t> rows;
};
//=============================================================================
} // namespace Nelson
#ifdef _MSC_VER
#pragma warning(pop)
#endif
//=============================================================================
