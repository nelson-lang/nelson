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
#include <memory>
#include <string>
#include "VideoFile.hpp"
#include "nlsGraphics_io_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// H.264 in MP4 files through a codec of the system: Media Foundation on Windows, openh264
// (libopenh264, loaded at run time) on Linux and macOS, or wherever the environment variable
// NELSON_VIDEO_OPENH264 gives the path of that library. Setting NELSON_VIDEO_WITHOUT_H264 makes
// them unavailable.
NLSGRAPHICS_IO_IMPEXP bool
isMpeg4EncoderAvailable();
NLSGRAPHICS_IO_IMPEXP bool
isMpeg4DecoderAvailable();
//=============================================================================
// The file is created at the first frame, which sets the size of all of them; sides must be
// even.
NLSGRAPHICS_IO_IMPEXP std::unique_ptr<VideoFileWriter>
createMpeg4VideoWriter(
    const std::wstring& filename, double frameRate, int quality, std::string& error);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP std::unique_ptr<VideoFileReader>
openMpeg4VideoReader(const std::wstring& filename, std::string& error);
//=============================================================================
} // namespace Nelson
//=============================================================================
