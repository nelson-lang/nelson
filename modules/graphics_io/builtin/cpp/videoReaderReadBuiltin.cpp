//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "videoReaderReadBuiltin.hpp"
#include "VideoFileSessions.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// frames = nelson.graphics.internal.videoReaderRead(id, first, last): frames first to last
// (1-based) as a uint8 HxWxCxF array.
ArrayOfVector
Nelson::GraphicsIoGateway::videoReaderReadBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 3);
    nargoutcheck(nLhs, 0, 1);
    VideoFileReader* reader
        = VideoFileSessions::reader(static_cast<uint64_t>(argIn[0].asDoubleScalar()));
    if (reader == nullptr) {
        Error(L"Nelson:VideoReader:notOpen", L"The video file is not open.");
    }
    const auto first = static_cast<size_t>(argIn[1].asDoubleScalar());
    const auto last = static_cast<size_t>(argIn[2].asDoubleScalar());
    if (first < 1 || last > reader->frameCount() || last < first) {
        Error(L"Nelson:VideoReader:frameOutOfRange", L"Frame index is out of range.");
    }
    const VideoStreamInfo& info = reader->info();
    const auto height = static_cast<size_t>(info.height);
    const auto width = static_cast<size_t>(info.width);
    const size_t channels = info.bitsPerPixel == 8 && !info.motionJpeg ? 1 : 3;
    const size_t count = last - first + 1;
    const size_t plane = height * width;
    Dimensions dims(std::vector<indexType> { height, width, channels, count });
    // no trailing singleton dimensions: one RGB frame is HxWx3
    dims.simplify();
    auto* output
        = static_cast<uint8*>(ArrayOf::allocateArrayOf(NLS_UINT8, plane * channels * count));
    // owned by the result, released if a frame fails
    ArrayOf result(NLS_UINT8, dims, output);
    for (size_t frame = 0; frame < count; frame++) {
        std::string error;
        if (!reader->readPlanarFrame(first - 1 + frame, output + frame * plane * channels, error)) {
            Error(L"Nelson:VideoReader:cannotReadFrame", L"Cannot read the video frame: %s",
                utf8_to_wstring(error));
        }
    }
    ArrayOfVector retval;
    retval << result;
    return retval;
}
//=============================================================================
