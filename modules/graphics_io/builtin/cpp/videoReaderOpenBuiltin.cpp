//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "videoReaderOpenBuiltin.hpp"
#include "VideoFileSessions.hpp"
#include "AviVideo.hpp"
#include "Mp4Container.hpp"
#include "Mp4Video.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static std::string
videoFormatOf(const VideoStreamInfo& info);
//=============================================================================
// s = nelson.graphics.internal.videoReaderOpen(filename): the identifier and the properties
// of the video stream of an AVI or MPEG-4 file.
ArrayOfVector
Nelson::GraphicsIoGateway::videoReaderOpenBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    const std::wstring filename = argIn[0].asWideString();
    std::unique_ptr<VideoFileReader> reader;
    std::string error;
    if (isMp4File(filename)) {
        if (!isMpeg4DecoderAvailable()) {
            Error(L"Nelson:VideoReader:codecUnavailable",
                L"No H.264 decoder is available on this system.");
        }
        reader = openMpeg4VideoReader(filename, error);
    } else {
        auto avi = std::make_unique<AviVideoReader>();
        if (avi->open(filename, error)) {
            reader = std::move(avi);
        }
    }
    if (!reader) {
        Error(L"Nelson:VideoReader:cannotRead", L"Cannot read the video file %s: %s", filename,
            utf8_to_wstring(error));
    }
    const VideoStreamInfo info = reader->info();
    const auto frameCount = static_cast<double>(reader->frameCount());
    const size_t colors = info.bitsPerPixel == 8 && !info.motionJpeg ? info.palette.size() / 3 : 0;
    Dimensions mapDims(colors, colors == 0 ? 0 : 3);
    auto* map = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, colors * 3));
    for (size_t k = 0; k < colors; k++) {
        for (size_t channel = 0; channel < 3; channel++) {
            map[k + channel * colors] = info.palette[3 * k + channel] / 255.0;
        }
    }
    const double bits = info.motionJpeg ? 24 : info.bitsPerPixel;
    const std::string format = videoFormatOf(info);
    const uint64_t id = VideoFileSessions::addReader(std::move(reader));
    ArrayOfVector values;
    values << ArrayOf::doubleScalar(static_cast<double>(id));
    values << ArrayOf::doubleScalar(info.width);
    values << ArrayOf::doubleScalar(info.height);
    values << ArrayOf::doubleScalar(info.frameRate);
    values << ArrayOf::doubleScalar(frameCount);
    values << ArrayOf::doubleScalar(
        info.duration > 0 ? info.duration : frameCount / info.frameRate);
    values << ArrayOf::doubleScalar(bits);
    values << ArrayOf::characterArray(format);
    values << ArrayOf(NLS_DOUBLE, mapDims, map);
    const stringVector fields = { "Id", "Width", "Height", "FrameRate", "NumFrames", "Duration",
        "BitsPerPixel", "VideoFormat", "Colormap" };
    ArrayOfVector retval;
    retval << ArrayOf::structScalar(fields, values);
    return retval;
}
//=============================================================================
static std::string
videoFormatOf(const VideoStreamInfo& info)
{
    if (info.motionJpeg || info.bitsPerPixel == 24) {
        return "RGB24";
    }
    // a palette of the 256 gray levels in order is a gray video
    if (info.palette.size() == 256 * 3) {
        bool gray = true;
        for (size_t k = 0; k < 256 && gray; k++) {
            gray = info.palette[3 * k] == k && info.palette[3 * k + 1] == k
                && info.palette[3 * k + 2] == k;
        }
        if (gray) {
            return "Grayscale";
        }
    }
    return "Indexed";
}
//=============================================================================
