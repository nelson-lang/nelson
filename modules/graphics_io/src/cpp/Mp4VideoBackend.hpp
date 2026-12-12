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
//=============================================================================
namespace Nelson {
//=============================================================================
bool
isMediaFoundationH264Available(bool encoder);
std::unique_ptr<VideoFileWriter>
createMediaFoundationMp4Writer(
    const std::wstring& filename, double frameRate, int quality, std::string& error);
std::unique_ptr<VideoFileReader>
openMediaFoundationMp4Reader(const std::wstring& filename, std::string& error);
//=============================================================================
// openh264 loaded at run time: the library NELSON_VIDEO_OPENH264 names, else the one of the
// system packages (Linux, macOS)
bool
isOpenH264Available();
bool
isOpenH264Requested();
std::unique_ptr<VideoFileWriter>
createOpenH264Mp4Writer(
    const std::wstring& filename, double frameRate, int quality, std::string& error);
std::unique_ptr<VideoFileReader>
openOpenH264Mp4Reader(const std::wstring& filename, std::string& error);
//=============================================================================
// average bit rate of the H.264 stream: about 0.02 to 0.12 bit per pixel and frame
inline double
mpeg4BitRate(int width, int height, double frameRate, int quality)
{
    return double(width) * height * frameRate * (0.02 + 0.1 * quality / 100.0);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
