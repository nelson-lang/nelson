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
#include <filesystem>
#include <fstream>
#include "videoWriterOpenBuiltin.hpp"
#include "videoBuiltinHelpers.hpp"
#include "VideoFileSessions.hpp"
#include "AviVideo.hpp"
#include "Mp4Video.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// id = nelson.graphics.internal.videoWriterOpen(filename, profile, frameRate, quality,
// colormap[, segmentBytes]): an AVI or MPEG-4 file open for writing; colormap is the Px3
// palette of an Indexed AVI, segmentBytes the size past which frames go to a new OpenDML
// segment.
ArrayOfVector
Nelson::GraphicsIoGateway::videoWriterOpenBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5, 6);
    nargoutcheck(nLhs, 0, 1);
    const std::wstring filename = argIn[0].asWideString();
    const std::string profile = argIn[1].asUtf8String();
    const double frameRate = argIn[2].asDoubleScalar();
    const int quality = static_cast<int>(argIn[3].asDoubleScalar());
    if (profile == "MPEG-4") {
        // the encoder creates the file at the first frame
        if (!std::ofstream(std::filesystem::path(filename), std::ios::binary)) {
            Error(L"Nelson:VideoWriter:cannotOpen", L"Cannot create the video file: %s", filename);
        }
        std::string error;
        std::unique_ptr<VideoFileWriter> writer
            = createMpeg4VideoWriter(filename, frameRate, quality, error);
        if (!writer) {
            Error(L"Nelson:VideoWriter:codecUnavailable",
                L"No H.264 encoder is available on this system.");
        }
        ArrayOfVector retval;
        retval << ArrayOf::doubleScalar(
            static_cast<double>(VideoFileSessions::addWriter(std::move(writer))));
        return retval;
    }
    AviVideoFormat format;
    if (profile == "Motion JPEG AVI") {
        format = AviVideoFormat::MotionJpeg;
    } else if (profile == "Uncompressed AVI") {
        format = AviVideoFormat::Rgb24;
    } else if (profile == "Grayscale AVI") {
        format = AviVideoFormat::Grayscale;
    } else if (profile == "Indexed AVI") {
        format = AviVideoFormat::Indexed;
    } else {
        Error(L"Nelson:VideoWriter:unknownProfile", L"Unknown video profile.");
    }
    const std::vector<uint8_t> palette = colormapPalette(argIn[4]);
    auto writer = std::make_unique<AviVideoWriter>();
    if (argIn.size() > 5) {
        writer->setSegmentBytes(static_cast<uint64_t>(argIn[5].asDoubleScalar()));
    }
    std::string error;
    if (!writer->open(filename, format, frameRate, quality, palette, error)) {
        Error(L"Nelson:VideoWriter:cannotOpen", L"Cannot create the video file: %s", filename);
    }
    ArrayOfVector retval;
    retval << ArrayOf::doubleScalar(
        static_cast<double>(VideoFileSessions::addWriter(std::move(writer))));
    return retval;
}
//=============================================================================
