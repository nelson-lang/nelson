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
#include <cmath>
#include <filesystem>
#include <fstream>
#include <map>
#include "Mp4Container.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    struct Box
    {
        std::string type;
        size_t start; // first byte of the content
        size_t end;
    };
    //=============================================================================
    uint32_t
    be32(const std::vector<uint8_t>& data, size_t at)
    {
        return (uint32_t(data[at]) << 24) | (uint32_t(data[at + 1]) << 16)
            | (uint32_t(data[at + 2]) << 8) | uint32_t(data[at + 3]);
    }
    //=============================================================================
    uint64_t
    be64(const std::vector<uint8_t>& data, size_t at)
    {
        return (uint64_t(be32(data, at)) << 32) | be32(data, at + 4);
    }
    //=============================================================================
    // the boxes directly inside [start, end)
    std::vector<Box>
    childBoxes(const std::vector<uint8_t>& data, size_t start, size_t end)
    {
        std::vector<Box> boxes;
        size_t at = start;
        while (at + 8 <= end) {
            uint64_t size = be32(data, at);
            std::string type(reinterpret_cast<const char*>(data.data() + at + 4), 4);
            size_t header = 8;
            if (size == 1 && at + 16 <= end) {
                size = be64(data, at + 8);
                header = 16;
            } else if (size == 0) {
                size = end - at;
            }
            if (size < header || at + size > end) {
                break;
            }
            boxes.push_back({ type, at + header, static_cast<size_t>(at + size) });
            at += static_cast<size_t>(size);
        }
        return boxes;
    }
    //=============================================================================
    const Box*
    findBox(const std::vector<Box>& boxes, const char* type)
    {
        for (const Box& box : boxes) {
            if (box.type == type) {
                return &box;
            }
        }
        return nullptr;
    }
    //=============================================================================
    bool
    readTrack(const std::vector<uint8_t>& data, const Box& trackBox, Mp4VideoTrack& track)
    {
        const std::vector<Box> trackBoxes = childBoxes(data, trackBox.start, trackBox.end);
        const Box* mdia = findBox(trackBoxes, "mdia");
        const Box* tkhd = findBox(trackBoxes, "tkhd");
        if (mdia == nullptr || tkhd == nullptr) {
            return false;
        }
        const std::vector<Box> mdiaBoxes = childBoxes(data, mdia->start, mdia->end);
        const Box* hdlr = findBox(mdiaBoxes, "hdlr");
        const Box* mdhd = findBox(mdiaBoxes, "mdhd");
        const Box* minf = findBox(mdiaBoxes, "minf");
        if (hdlr == nullptr || mdhd == nullptr || minf == nullptr || hdlr->start + 12 > hdlr->end
            || std::string(reinterpret_cast<const char*>(data.data() + hdlr->start + 8), 4)
                != "vide") {
            return false;
        }
        const size_t sizeAt = tkhd->start + (data[tkhd->start] == 1 ? 88 : 76);
        if (sizeAt + 8 > tkhd->end) {
            return false;
        }
        track.width = static_cast<int>(be32(data, sizeAt) >> 16);
        track.height = static_cast<int>(be32(data, sizeAt + 4) >> 16);
        if (data[mdhd->start] == 1) {
            track.timescale = be32(data, mdhd->start + 20);
            track.duration = be64(data, mdhd->start + 24);
        } else {
            track.timescale = be32(data, mdhd->start + 12);
            track.duration = be32(data, mdhd->start + 16);
        }
        const std::vector<Box> minfBoxes = childBoxes(data, minf->start, minf->end);
        const Box* stbl = findBox(minfBoxes, "stbl");
        if (stbl == nullptr) {
            return false;
        }
        const std::vector<Box> boxes = childBoxes(data, stbl->start, stbl->end);
        const Box* stsd = findBox(boxes, "stsd");
        const Box* stts = findBox(boxes, "stts");
        const Box* stsz = findBox(boxes, "stsz");
        const Box* stsc = findBox(boxes, "stsc");
        const Box* stco = findBox(boxes, "stco");
        const Box* co64 = findBox(boxes, "co64");
        if (stsd == nullptr || stts == nullptr || stsz == nullptr || stsc == nullptr
            || (stco == nullptr && co64 == nullptr)) {
            return false;
        }
        // sample entry: 78 bytes of visual fields, then its boxes
        const std::vector<Box> entries = childBoxes(data, stsd->start + 8, stsd->end);
        if (entries.empty()) {
            return false;
        }
        track.codec = entries[0].type;
        if (entries[0].start + 78 <= entries[0].end) {
            const std::vector<Box> entryBoxes
                = childBoxes(data, entries[0].start + 78, entries[0].end);
            if (const Box* avcC = findBox(entryBoxes, "avcC")) {
                track.avcConfiguration.assign(data.begin() + avcC->start, data.begin() + avcC->end);
            }
        }
        // sizes
        const uint32_t fixedSize = be32(data, stsz->start + 4);
        const uint32_t count = be32(data, stsz->start + 8);
        if (fixedSize == 0 && stsz->start + 12 + size_t(count) * 4 > stsz->end) {
            return false;
        }
        track.sizes.resize(count);
        for (uint32_t k = 0; k < count; k++) {
            track.sizes[k] = fixedSize != 0 ? fixedSize : be32(data, stsz->start + 12 + k * 4);
        }
        // decoding times
        std::map<uint32_t, uint32_t> deltas;
        track.decodingTimes.reserve(count);
        int64_t time = 0;
        const uint32_t timeEntries = be32(data, stts->start + 4);
        for (uint32_t e = 0; e < timeEntries && stts->start + 16 + e * 8 <= stts->end; e++) {
            const uint32_t samples = be32(data, stts->start + 8 + e * 8);
            const uint32_t delta = be32(data, stts->start + 12 + e * 8);
            deltas[delta] += samples;
            for (uint32_t s = 0; s < samples && track.decodingTimes.size() < count; s++) {
                track.decodingTimes.push_back(time);
                time += delta;
            }
        }
        track.decodingTimes.resize(count, time);
        for (const auto& [delta, samples] : deltas) {
            if (track.sampleDelta == 0 || samples > deltas[track.sampleDelta]) {
                track.sampleDelta = delta;
            }
        }
        // composition offsets
        track.compositionOffsets.assign(count, 0);
        if (const Box* ctts = findBox(boxes, "ctts")) {
            const uint32_t entriesCount = be32(data, ctts->start + 4);
            size_t sample = 0;
            for (uint32_t e = 0; e < entriesCount && ctts->start + 16 + e * 8 <= ctts->end; e++) {
                const uint32_t samples = be32(data, ctts->start + 8 + e * 8);
                const auto offset = static_cast<int32_t>(be32(data, ctts->start + 12 + e * 8));
                for (uint32_t s = 0; s < samples && sample < count; s++) {
                    track.compositionOffsets[sample++] = offset;
                }
            }
        }
        // key frames: all of them without a sync sample box
        const Box* stss = findBox(boxes, "stss");
        track.keyFrames.assign(count, stss == nullptr);
        if (stss != nullptr) {
            const uint32_t entriesCount = be32(data, stss->start + 4);
            for (uint32_t e = 0; e < entriesCount && stss->start + 12 + e * 4 <= stss->end; e++) {
                const uint32_t sample = be32(data, stss->start + 8 + e * 4);
                if (sample >= 1 && sample <= count) {
                    track.keyFrames[sample - 1] = true;
                }
            }
        }
        // offsets: chunks, then the samples of each chunk one after the other
        std::vector<uint64_t> chunks;
        const Box* chunkBox = stco != nullptr ? stco : co64;
        const uint32_t chunkCount = be32(data, chunkBox->start + 4);
        const size_t width = stco != nullptr ? 4 : 8;
        for (uint32_t c = 0;
            c < chunkCount && chunkBox->start + 8 + (c + 1) * width <= chunkBox->end; c++) {
            const size_t at = chunkBox->start + 8 + c * width;
            chunks.push_back(width == 4 ? be32(data, at) : be64(data, at));
        }
        const uint32_t mapEntries = be32(data, stsc->start + 4);
        track.offsets.resize(count);
        size_t sample = 0;
        for (uint32_t e = 0; e < mapEntries && stsc->start + 8 + (e + 1) * 12 <= stsc->end; e++) {
            const uint32_t firstChunk = be32(data, stsc->start + 8 + e * 12);
            const uint32_t perChunk = be32(data, stsc->start + 12 + e * 12);
            const uint32_t lastChunk = e + 1 < mapEntries
                ? be32(data, stsc->start + 8 + (e + 1) * 12) - 1
                : static_cast<uint32_t>(chunks.size());
            for (uint32_t c = firstChunk; c <= lastChunk && c >= 1 && c <= chunks.size(); c++) {
                uint64_t offset = chunks[c - 1];
                for (uint32_t s = 0; s < perChunk && sample < count; s++) {
                    track.offsets[sample] = offset;
                    offset += track.sizes[sample++];
                }
            }
        }
        return sample == count && count > 0 && track.timescale > 0;
    }
} // namespace
//=============================================================================
int64_t
Mp4VideoTrack::presentationTime(size_t sample) const
{
    int64_t earliest = 0;
    for (size_t k = 0; k < decodingTimes.size(); k++) {
        const int64_t time = decodingTimes[k] + compositionOffsets[k];
        earliest = k == 0 ? time : std::min(earliest, time);
    }
    return decodingTimes[sample] + compositionOffsets[sample] - earliest;
}
//=============================================================================
namespace {
    // a box under construction: its size is set when it ends
    class BoxWriter
    {
    public:
        std::vector<uint8_t> bytes;
        void
        u8(uint32_t value)
        {
            bytes.push_back(static_cast<uint8_t>(value));
        }
        void
        u16(uint32_t value)
        {
            u8(value >> 8);
            u8(value);
        }
        void
        u32(uint32_t value)
        {
            u16(value >> 16);
            u16(value);
        }
        void
        u64(uint64_t value)
        {
            u32(static_cast<uint32_t>(value >> 32));
            u32(static_cast<uint32_t>(value));
        }
        void
        text(const char* value, size_t count)
        {
            bytes.insert(bytes.end(), value, value + count);
        }
        void
        zeros(size_t count)
        {
            bytes.insert(bytes.end(), count, 0);
        }
        void
        begin(const char* type)
        {
            starts.push_back(bytes.size());
            u32(0);
            text(type, 4);
        }
        // a full box: version and flags after the type
        void
        beginFull(const char* type, uint32_t versionAndFlags)
        {
            begin(type);
            u32(versionAndFlags);
        }
        void
        end()
        {
            const size_t start = starts.back();
            starts.pop_back();
            const auto size = static_cast<uint32_t>(bytes.size() - start);
            for (int k = 0; k < 4; k++) {
                bytes[start + k] = static_cast<uint8_t>(size >> (24 - 8 * k));
            }
        }
        void
        matrix()
        {
            const uint32_t values[9] = { 0x00010000, 0, 0, 0, 0x00010000, 0, 0, 0, 0x40000000 };
            for (uint32_t value : values) {
                u32(value);
            }
        }

    private:
        std::vector<size_t> starts;
    };
} // namespace
//=============================================================================
bool
Mp4VideoMuxer::open(const std::wstring& filename, std::string& error)
{
    file.open(std::filesystem::path(filename), std::ios::binary | std::ios::trunc);
    if (!file) {
        error = "cannot create the file";
        return false;
    }
    BoxWriter header;
    header.begin("ftyp");
    header.text("isom", 4);
    header.u32(0x200);
    header.text("isomiso2avc1mp41", 16);
    header.end();
    // media data of any size: a 64-bit size, set at the end
    header.u32(1);
    header.text("mdat", 4);
    header.u64(0);
    file.write(reinterpret_cast<const char*>(header.bytes.data()),
        static_cast<std::streamsize>(header.bytes.size()));
    dataStart = header.bytes.size() - 16;
    position = header.bytes.size();
    return static_cast<bool>(file);
}
//=============================================================================
bool
Mp4VideoMuxer::addSample(const std::vector<uint8_t>& sample, bool keyFrame, std::string& error)
{
    file.write(
        reinterpret_cast<const char*>(sample.data()), static_cast<std::streamsize>(sample.size()));
    if (!file) {
        error = "cannot write the file";
        return false;
    }
    offsets.push_back(position);
    sizes.push_back(static_cast<uint32_t>(sample.size()));
    if (keyFrame) {
        keyFrames.push_back(static_cast<uint32_t>(sizes.size()));
    }
    position += sample.size();
    return true;
}
//=============================================================================
bool
Mp4VideoMuxer::finish(int width, int height, uint32_t timescale, uint32_t sampleDelta,
    uint64_t duration, const std::vector<uint8_t>& avcConfiguration, std::string& error)
{
    const auto count = static_cast<uint32_t>(sizes.size());
    const uint64_t mediaDuration = duration;
    // the movie keeps the timescale of the track; 64-bit times past 32 bits
    const bool longDuration = mediaDuration > 0xFFFFFFFFULL;
    const uint32_t version = longDuration ? 0x01000000 : 0;
    BoxWriter movie;
    auto times = [&](bool withTimescale) {
        movie.zeros(longDuration ? 16 : 8);
        if (withTimescale) {
            movie.u32(timescale);
        }
    };
    auto writeDuration = [&]() {
        if (longDuration) {
            movie.u64(mediaDuration);
        } else {
            movie.u32(static_cast<uint32_t>(mediaDuration));
        }
    };
    movie.begin("moov");
    movie.beginFull("mvhd", version);
    times(true);
    writeDuration();
    movie.u32(0x00010000);
    movie.u16(0x0100);
    movie.zeros(10);
    movie.matrix();
    movie.zeros(24);
    movie.u32(2);
    movie.end();
    movie.begin("trak");
    movie.beginFull("tkhd", version | 3);
    times(false);
    movie.u32(1);
    movie.zeros(4);
    writeDuration();
    movie.zeros(16);
    movie.matrix();
    movie.u32(static_cast<uint32_t>(width) << 16);
    movie.u32(static_cast<uint32_t>(height) << 16);
    movie.end();
    movie.begin("mdia");
    movie.beginFull("mdhd", version);
    times(true);
    writeDuration();
    movie.u16(0x55C4);
    movie.u16(0);
    movie.end();
    movie.beginFull("hdlr", 0);
    movie.u32(0);
    movie.text("vide", 4);
    movie.zeros(12);
    movie.text("VideoHandler", 13);
    movie.end();
    movie.begin("minf");
    movie.beginFull("vmhd", 1);
    movie.zeros(8);
    movie.end();
    movie.begin("dinf");
    movie.beginFull("dref", 0);
    movie.u32(1);
    movie.beginFull("url ", 1);
    movie.end();
    movie.end();
    movie.end();
    movie.begin("stbl");
    movie.beginFull("stsd", 0);
    movie.u32(1);
    movie.begin("avc1");
    movie.zeros(6);
    movie.u16(1);
    movie.zeros(16);
    movie.u16(static_cast<uint32_t>(width));
    movie.u16(static_cast<uint32_t>(height));
    movie.u32(0x00480000);
    movie.u32(0x00480000);
    movie.u32(0);
    movie.u16(1);
    movie.zeros(32);
    movie.u16(0x0018);
    movie.u16(0xFFFF);
    movie.begin("avcC");
    movie.bytes.insert(movie.bytes.end(), avcConfiguration.begin(), avcConfiguration.end());
    movie.end();
    movie.end();
    movie.end();
    movie.beginFull("stts", 0);
    movie.u32(count > 0 ? 1 : 0);
    if (count > 0) {
        movie.u32(count);
        movie.u32(sampleDelta);
    }
    movie.end();
    movie.beginFull("stss", 0);
    movie.u32(static_cast<uint32_t>(keyFrames.size()));
    for (uint32_t sample : keyFrames) {
        movie.u32(sample);
    }
    movie.end();
    movie.beginFull("stsz", 0);
    movie.u32(0);
    movie.u32(count);
    for (uint32_t size : sizes) {
        movie.u32(size);
    }
    movie.end();
    // one sample per chunk
    movie.beginFull("stsc", 0);
    movie.u32(1);
    movie.u32(1);
    movie.u32(1);
    movie.u32(1);
    movie.end();
    const bool wide = position > 0xFFFFFFFFULL;
    movie.beginFull(wide ? "co64" : "stco", 0);
    movie.u32(count);
    for (uint64_t offset : offsets) {
        if (wide) {
            movie.u64(offset);
        } else {
            movie.u32(static_cast<uint32_t>(offset));
        }
    }
    movie.end();
    movie.end();
    movie.end();
    movie.end();
    movie.end();
    movie.end();
    file.write(reinterpret_cast<const char*>(movie.bytes.data()),
        static_cast<std::streamsize>(movie.bytes.size()));
    // the size of the media data
    BoxWriter size;
    size.u64(position - dataStart);
    file.seekp(static_cast<std::streamoff>(dataStart + 8));
    file.write(reinterpret_cast<const char*>(size.bytes.data()), 8);
    file.close();
    if (file.fail()) {
        error = "cannot write the file";
        return false;
    }
    return true;
}
//=============================================================================
std::vector<uint8_t>
avcConfigurationRecord(const std::vector<uint8_t>& sps, const std::vector<uint8_t>& pps)
{
    BoxWriter record;
    record.u8(1);
    record.u8(sps.size() > 1 ? sps[1] : 66);
    record.u8(sps.size() > 2 ? sps[2] : 0);
    record.u8(sps.size() > 3 ? sps[3] : 30);
    // 4-byte NAL unit lengths, one SPS, one PPS
    record.u8(0xFF);
    record.u8(0xE1);
    record.u16(static_cast<uint32_t>(sps.size()));
    record.bytes.insert(record.bytes.end(), sps.begin(), sps.end());
    record.u8(1);
    record.u16(static_cast<uint32_t>(pps.size()));
    record.bytes.insert(record.bytes.end(), pps.begin(), pps.end());
    return record.bytes;
}
//=============================================================================
bool
avcParameterSets(const std::vector<uint8_t>& record, std::vector<std::vector<uint8_t>>& units)
{
    units.clear();
    if (record.size() < 7) {
        return false;
    }
    size_t at = 5;
    for (int kind = 0; kind < 2; kind++) {
        if (at >= record.size()) {
            return false;
        }
        const int count = kind == 0 ? (record[at] & 0x1F) : record[at];
        at++;
        for (int k = 0; k < count; k++) {
            if (at + 2 > record.size()) {
                return false;
            }
            const size_t length = (size_t(record[at]) << 8) | record[at + 1];
            at += 2;
            if (at + length > record.size()) {
                return false;
            }
            units.emplace_back(record.begin() + at, record.begin() + at + length);
            at += length;
        }
    }
    return !units.empty();
}
//=============================================================================
double
mp4FrameRate(const Mp4VideoTrack& track)
{
    if (track.sampleDelta == 0) {
        return 0;
    }
    const double rate = double(track.timescale) / track.sampleDelta;
    const double ntsc = std::round(rate * 1.001) * 1000 / 1001;
    if (std::fabs(rate - std::round(rate)) > 1e-6 && std::fabs(rate - ntsc) < 1e-3) {
        return ntsc;
    }
    return rate;
}
//=============================================================================
bool
isMp4File(const std::wstring& filename)
{
    std::ifstream file(std::filesystem::path(filename), std::ios::binary);
    char header[8] = {};
    return file.read(header, 8) && std::string(header + 4, 4) == "ftyp";
}
//=============================================================================
bool
readMp4VideoTrack(const std::wstring& filename, Mp4VideoTrack& track, std::string& error)
{
    std::ifstream file(std::filesystem::path(filename), std::ios::binary);
    if (!file) {
        error = "cannot open the file";
        return false;
    }
    file.seekg(0, std::ios::end);
    const auto fileSize = static_cast<uint64_t>(file.tellg());
    // top-level boxes, read one header at a time: mdat can be large
    uint64_t at = 0;
    std::vector<uint8_t> movie;
    while (at + 8 <= fileSize) {
        std::vector<uint8_t> header(16, 0);
        file.seekg(static_cast<std::streamoff>(at));
        file.read(reinterpret_cast<char*>(header.data()),
            static_cast<std::streamsize>(std::min<uint64_t>(16, fileSize - at)));
        uint64_t size = be32(header, 0);
        const std::string type(reinterpret_cast<const char*>(header.data() + 4), 4);
        size_t headerSize = 8;
        if (size == 1) {
            size = be64(header, 8);
            headerSize = 16;
        } else if (size == 0) {
            size = fileSize - at;
        }
        if (size < headerSize || at + size > fileSize) {
            break;
        }
        if (type == "moov") {
            movie.resize(static_cast<size_t>(size - headerSize));
            file.seekg(static_cast<std::streamoff>(at + headerSize));
            file.read(
                reinterpret_cast<char*>(movie.data()), static_cast<std::streamsize>(movie.size()));
            break;
        }
        at += size;
    }
    if (movie.empty()) {
        error = "no movie box";
        return false;
    }
    for (const Box& box : childBoxes(movie, 0, movie.size())) {
        if (box.type == "trak") {
            Mp4VideoTrack candidate;
            if (readTrack(movie, box, candidate)) {
                track = std::move(candidate);
                return true;
            }
        }
    }
    error = "no video track";
    return false;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
