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
#include "videoWriterWriteBuiltin.hpp"
#include "videoBuiltinHelpers.hpp"
#include "VideoFileSessions.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// nelson.graphics.internal.videoWriterWrite(id, frames[, colormap]): frames is a uint8 HxWxCxF
// array, C being 3 (RGB) or 1 (gray levels or 0-based indices); colormap is the Px3 palette of
// an Indexed AVI.
ArrayOfVector
Nelson::GraphicsIoGateway::videoWriterWriteBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 3);
    nargoutcheck(nLhs, 0, 0);
    VideoFileWriter* writer
        = VideoFileSessions::writer(static_cast<uint64_t>(argIn[0].asDoubleScalar()));
    if (writer == nullptr) {
        Error(L"Nelson:VideoWriter:notOpen",
            L"Call open before writeVideo: the video file is not open.");
    }
    if (argIn.size() > 2) {
        writer->setPalette(colormapPalette(argIn[2]));
    }
    const ArrayOf& frames = argIn[1];
    if (frames.dataClass() != NLS_UINT8) {
        Error(L"Nelson:VideoWriter:invalidFrameType", L"Frames must be uint8.");
    }
    Dimensions dims = frames.dimensions();
    const auto height = static_cast<size_t>(dims.dimensionLength(0));
    const auto width = static_cast<size_t>(dims.dimensionLength(1));
    const auto channels = static_cast<size_t>(dims.dimensionLength(2));
    const size_t count = dims.elementCount() / std::max<size_t>(1, height * width * channels);
    const auto* data = static_cast<const uint8*>(frames.dataPointer());
    const size_t plane = height * width;
    for (size_t frame = 0; frame < count; frame++) {
        std::string error;
        if (!writer->writePlanarFrame(data + frame * plane * channels, static_cast<int>(width),
                static_cast<int>(height), static_cast<int>(channels), error)) {
            Error(L"Nelson:VideoWriter:cannotWrite", L"Cannot write the video frame: %s",
                utf8_to_wstring(error));
        }
    }
    return {};
}
//=============================================================================
