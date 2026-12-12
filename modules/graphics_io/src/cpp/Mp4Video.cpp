//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cstdlib>
#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#endif
#include "Mp4Video.hpp"
#include "Mp4VideoBackend.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static bool
h264Disabled()
{
#ifdef _WIN32
    // the process environment, as setenv changes it
    wchar_t value[2] = { 0 };
    return GetEnvironmentVariableW(L"NELSON_VIDEO_WITHOUT_H264", value, 2) > 0;
#else
    const char* value = std::getenv("NELSON_VIDEO_WITHOUT_H264");
    return value != nullptr && value[0] != 0;
#endif
}
//=============================================================================
// Media Foundation on Windows, openh264 elsewhere or when NELSON_VIDEO_OPENH264 names it
static bool
useOpenH264(bool encoder)
{
    return isOpenH264Requested() || !isMediaFoundationH264Available(encoder);
}
//=============================================================================
bool
isMpeg4EncoderAvailable()
{
    return !h264Disabled() && (useOpenH264(true) ? isOpenH264Available() : true);
}
//=============================================================================
bool
isMpeg4DecoderAvailable()
{
    return !h264Disabled() && (useOpenH264(false) ? isOpenH264Available() : true);
}
//=============================================================================
std::unique_ptr<VideoFileWriter>
createMpeg4VideoWriter(
    const std::wstring& filename, double frameRate, int quality, std::string& error)
{
    if (!isMpeg4EncoderAvailable()) {
        error = "no H.264 encoder";
        return nullptr;
    }
    if (useOpenH264(true)) {
        return createOpenH264Mp4Writer(filename, frameRate, quality, error);
    }
    return createMediaFoundationMp4Writer(filename, frameRate, quality, error);
}
//=============================================================================
std::unique_ptr<VideoFileReader>
openMpeg4VideoReader(const std::wstring& filename, std::string& error)
{
    if (!isMpeg4DecoderAvailable()) {
        error = "no H.264 decoder";
        return nullptr;
    }
    if (useOpenH264(false)) {
        return openOpenH264Mp4Reader(filename, error);
    }
    return openMediaFoundationMp4Reader(filename, error);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
