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
#include "nlsGraphics_io_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// The first video track of an MP4 (ISO base media) file: its samples in decoding order.
struct Mp4VideoTrack
{
    int width { 0 };
    int height { 0 };
    uint32_t timescale { 0 };
    uint64_t duration { 0 };
    // the most common sample duration, in timescale units
    uint32_t sampleDelta { 0 };
    // the sample entry: avc1, hvc1...
    std::string codec;
    // the avcC configuration record of an H.264 track
    std::vector<uint8_t> avcConfiguration;
    std::vector<uint64_t> offsets;
    std::vector<uint32_t> sizes;
    std::vector<int64_t> decodingTimes;
    std::vector<int32_t> compositionOffsets;
    std::vector<bool> keyFrames;
    // presentation time of each sample minus the earliest one
    int64_t
    presentationTime(size_t sample) const;
};
//=============================================================================
// An MP4 file of one H.264 video track: samples go to the media data as they come, the movie
// box with the sample tables is written at the end.
#ifdef _MSC_VER
#pragma warning(push)
// The muxer and its callers use the same MSVC runtime.
#pragma warning(disable : 4251)
#endif
class NLSGRAPHICS_IO_IMPEXP Mp4VideoMuxer
{
public:
    bool
    open(const std::wstring& filename, std::string& error);
    // one access unit: NAL units with 4-byte big-endian lengths
    bool
    addSample(const std::vector<uint8_t>& sample, bool keyFrame, std::string& error);
    // avcConfiguration: the avcC record; each sample lasts sampleDelta units of timescale, the
    // track lasts duration
    bool
    finish(int width, int height, uint32_t timescale, uint32_t sampleDelta, uint64_t duration,
        const std::vector<uint8_t>& avcConfiguration, std::string& error);

private:
    std::ofstream file;
    uint64_t dataStart { 0 };
    uint64_t position { 0 };
    std::vector<uint64_t> offsets;
    std::vector<uint32_t> sizes;
    std::vector<uint32_t> keyFrames;
};
//=============================================================================
// the avcC record of an SPS and a PPS (NAL units without start codes)
NLSGRAPHICS_IO_IMPEXP std::vector<uint8_t>
avcConfigurationRecord(const std::vector<uint8_t>& sps, const std::vector<uint8_t>& pps);
//=============================================================================
// the SPS and PPS NAL units of an avcC record
NLSGRAPHICS_IO_IMPEXP bool
avcParameterSets(const std::vector<uint8_t>& record, std::vector<std::vector<uint8_t>>& units);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP bool
isMp4File(const std::wstring& filename);
//=============================================================================
// samples per second; a rate within 0.001 of an NTSC rate (29.97) is that rate (30000/1001)
NLSGRAPHICS_IO_IMPEXP double
mp4FrameRate(const Mp4VideoTrack& track);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP bool
readMp4VideoTrack(const std::wstring& filename, Mp4VideoTrack& track, std::string& error);
//=============================================================================
} // namespace Nelson
#ifdef _MSC_VER
#pragma warning(pop)
#endif
//=============================================================================
