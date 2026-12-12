//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif
#endif
#include <algorithm>
#include <cmath>
#include <filesystem>
#include <fstream>
#include <cstdlib>
#include <cstring>
#include "Mp4VideoBackend.hpp"
#include "Mp4Container.hpp"
#include "VideoYuv.hpp"
#include "DynamicLibrary.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    // the parts of the openh264 interface (codec_api.h, BSD licence) used here, with the
    // same layout
    struct EncoderParameters
    {
        int usageType;
        int width;
        int height;
        int targetBitrate;
        int rateControlMode;
        float maxFrameRate;
    };
    struct SourcePicture
    {
        int colorFormat;
        int stride[4];
        unsigned char* data[4];
        int width;
        int height;
        long long timeStamp;
    };
    struct LayerInfo
    {
        unsigned char temporalId;
        unsigned char spatialId;
        unsigned char qualityId;
        int frameType;
        unsigned char layerType;
        int subSequenceId;
        int nalCount;
        int* nalLengths;
        unsigned char* buffer;
    };
    struct FrameInfo
    {
        int layerCount;
        LayerInfo layers[128];
        int frameType;
        int frameSize;
        long long timeStamp;
    };
    struct DecodingParameters
    {
        char* reconstructedFile;
        unsigned int cpuLoad;
        unsigned char targetLayer;
        int errorConcealment;
        bool parseOnly;
        unsigned int propertySize;
        int bitstreamType;
    };
    struct BufferInfo
    {
        int bufferStatus;
        unsigned long long inputTimeStamp;
        unsigned long long outputTimeStamp;
        int width;
        int height;
        int format;
        int stride[2];
        unsigned char* planes[3];
    };
    struct Version
    {
        unsigned int major;
        unsigned int minor;
        unsigned int revision;
        unsigned int reserved;
    };
    static_assert(sizeof(void*) != 8 || sizeof(SourcePicture) == 72, "openh264 layout");
    static_assert(sizeof(void*) != 8 || sizeof(LayerInfo) == 40, "openh264 layout");
    static_assert(sizeof(void*) != 8 || sizeof(FrameInfo) == 5144, "openh264 layout");
    static_assert(sizeof(void*) != 8 || sizeof(DecodingParameters) == 32, "openh264 layout");
    static_assert(sizeof(void*) != 8 || sizeof(BufferInfo) == 72, "openh264 layout");
    //=============================================================================
    class Encoder
    {
    public:
        virtual int
        Initialize(const EncoderParameters* parameters)
            = 0;
        virtual int
        InitializeExt(const void* parameters)
            = 0;
        virtual int
        GetDefaultParams(void* parameters)
            = 0;
        virtual int
        Uninitialize()
            = 0;
        virtual int
        EncodeFrame(const SourcePicture* picture, FrameInfo* info)
            = 0;
        virtual int
        EncodeParameterSets(FrameInfo* info)
            = 0;
        virtual int
        ForceIntraFrame(bool idr, int layer)
            = 0;
        virtual int
        SetOption(int option, void* value)
            = 0;
        virtual int
        GetOption(int option, void* value)
            = 0;
        virtual ~Encoder() = default;
    };
    //=============================================================================
    class Decoder
    {
    public:
        virtual long
        Initialize(const DecodingParameters* parameters)
            = 0;
        virtual long
        Uninitialize()
            = 0;
        virtual int
        DecodeFrame(const unsigned char* source, const int length, unsigned char** planes,
            int* stride, int& width, int& height)
            = 0;
        virtual int
        DecodeFrameNoDelay(
            const unsigned char* source, const int length, unsigned char** planes, BufferInfo* info)
            = 0;
        virtual int
        DecodeFrame2(
            const unsigned char* source, const int length, unsigned char** planes, BufferInfo* info)
            = 0;
        virtual int
        FlushFrame(unsigned char** planes, BufferInfo* info)
            = 0;
        virtual int
        DecodeParser(const unsigned char* source, const int length, void* info)
            = 0;
        virtual int
        DecodeFrameEx(const unsigned char* source, const int length, unsigned char* target,
            int stride, int& targetLength, int& width, int& height, int& format)
            = 0;
        virtual long
        SetOption(int option, void* value)
            = 0;
        virtual long
        GetOption(int option, void* value)
            = 0;
        virtual ~Decoder() = default;
    };
    //=============================================================================
    constexpr int USAGE_CAMERA_VIDEO_REAL_TIME = 0;
    constexpr int RATE_CONTROL_BITRATE = 1;
    constexpr int FORMAT_I420 = 23;
    constexpr int ENCODER_OPTION_IDR_INTERVAL = 1;
    constexpr int ENCODER_OPTION_RC_FRAME_SKIP = 9;
    constexpr int ENCODER_OPTION_SPS_PPS_ID_STRATEGY = 22;
    constexpr int ENCODER_OPTION_TRACE_LEVEL = 25;
    constexpr int SPS_PPS_CONSTANT_ID = 0;
    constexpr int DECODER_OPTION_TRACE_LEVEL = 9;
    constexpr int FRAME_TYPE_IDR = 1;
    constexpr int FRAME_TYPE_I = 2;
    constexpr int FRAME_TYPE_SKIP = 4;
    //=============================================================================
    struct OpenH264Library
    {
        int (*createEncoder)(Encoder**) = nullptr;
        void (*destroyEncoder)(Encoder*) = nullptr;
        long (*createDecoder)(Decoder**) = nullptr;
        void (*destroyDecoder)(Decoder*) = nullptr;
        bool loaded = false;
    };
    //=============================================================================
    std::wstring
    environmentLibrary()
    {
#ifdef _MSC_VER
        wchar_t* value = nullptr;
        size_t length = 0;
        if (_wdupenv_s(&value, &length, L"NELSON_VIDEO_OPENH264") != 0 || value == nullptr) {
            return L"";
        }
        std::wstring path(value);
        free(value);
        return path;
#else
        const char* value = std::getenv("NELSON_VIDEO_OPENH264");
        return value == nullptr ? L"" : utf8_to_wstring(value);
#endif
    }
    //=============================================================================
    const OpenH264Library&
    openH264()
    {
        static const OpenH264Library library = [] {
            OpenH264Library functions;
            // a library given by the environment, else the names of the system packages
            std::vector<std::wstring> names;
            const std::wstring given = environmentLibrary();
            if (!given.empty()) {
                names.push_back(given);
            }
#ifdef __APPLE__
            names.insert(names.end(),
                { L"libopenh264.dylib", L"libopenh264.7.dylib", L"libopenh264.6.dylib",
                    L"/opt/homebrew/lib/libopenh264.dylib", L"/usr/local/lib/libopenh264.dylib" });
#elif !defined(_WIN32)
            names.insert(names.end(),
                { L"libopenh264.so.7", L"libopenh264.so.8", L"libopenh264.so.6",
                    L"libopenh264.so" });
#endif
            for (const std::wstring& name : names) {
                library_handle handle = load_dynamic_libraryW(name);
                if (handle == nullptr) {
                    continue;
                }
                auto version = reinterpret_cast<Version (*)()>(
                    reinterpret_cast<void*>(get_function(handle, "WelsGetCodecVersion")));
                functions.createEncoder = reinterpret_cast<int (*)(Encoder**)>(
                    reinterpret_cast<void*>(get_function(handle, "WelsCreateSVCEncoder")));
                functions.destroyEncoder = reinterpret_cast<void (*)(Encoder*)>(
                    reinterpret_cast<void*>(get_function(handle, "WelsDestroySVCEncoder")));
                functions.createDecoder = reinterpret_cast<long (*)(Decoder**)>(
                    reinterpret_cast<void*>(get_function(handle, "WelsCreateDecoder")));
                functions.destroyDecoder = reinterpret_cast<void (*)(Decoder*)>(
                    reinterpret_cast<void*>(get_function(handle, "WelsDestroyDecoder")));
                // the interface above is the one of version 2 and later
                if (version != nullptr && version().major >= 2 && functions.createEncoder
                    && functions.destroyEncoder && functions.createDecoder
                    && functions.destroyDecoder) {
                    functions.loaded = true;
                    break;
                }
                close_dynamic_library(handle);
            }
            return functions;
        }();
        return library;
    }
    //=============================================================================
    // NAL units with start codes to the units without them
    template <typename Visit>
    void
    forEachNalUnit(const uint8_t* data, size_t length, Visit visit)
    {
        size_t at = 0;
        auto startCode = [&](size_t k) {
            return k + 3 <= length && data[k] == 0 && data[k + 1] == 0
                && (data[k + 2] == 1 || (k + 4 <= length && data[k + 2] == 0 && data[k + 3] == 1));
        };
        while (at < length && !startCode(at)) {
            at++;
        }
        while (at < length) {
            at += data[at + 2] == 1 ? 3 : 4;
            size_t end = at;
            while (end < length && !startCode(end)) {
                end++;
            }
            if (end > at) {
                visit(data + at, end - at);
            }
            at = end;
        }
    }
    //=============================================================================
    class OpenH264Mp4Writer final : public VideoFileWriter
    {
    public:
        OpenH264Mp4Writer(const std::wstring& filename, double frameRate, int quality)
            : filename(filename), frameRate(frameRate), quality(quality)
        {
        }
        ~OpenH264Mp4Writer() override
        {
            std::string error;
            close(error);
        }
        bool
        writeFrame(
            const uint8_t* pixels, int frameWidth, int frameHeight, std::string& error) override
        {
            std::vector<uint8_t> planes(static_cast<size_t>(frameWidth) * frameHeight * 3);
            for (size_t k = 0; k < planes.size() / 3; k++) {
                const size_t row = k / frameWidth;
                const size_t column = k % frameWidth;
                for (size_t channel = 0; channel < 3; channel++) {
                    planes[row + column * frameHeight + channel * (planes.size() / 3)]
                        = pixels[3 * k + channel];
                }
            }
            return writePlanarFrame(planes.data(), frameWidth, frameHeight, 3, error);
        }
        bool
        writePlanarFrame(const uint8_t* planes, int frameWidth, int frameHeight, int channels,
            std::string& error) override
        {
            if (encoder == nullptr && !begin(frameWidth, frameHeight, error)) {
                return false;
            }
            if (frameWidth != width || frameHeight != height) {
                error = "frame size changed";
                return false;
            }
            uint8_t* luma = yuv.data();
            uint8_t* blue = luma + size_t(width) * height;
            uint8_t* red = blue + size_t(width / 2) * (height / 2);
            planarRgbToYuv420(
                planes, width, height, luma, width, blue, red, width / 2, 1, defaultBt709(height));
            SourcePicture picture = {};
            picture.colorFormat = FORMAT_I420;
            picture.stride[0] = width;
            picture.stride[1] = width / 2;
            picture.stride[2] = width / 2;
            picture.data[0] = luma;
            picture.data[1] = blue;
            picture.data[2] = red;
            picture.width = width;
            picture.height = height;
            picture.timeStamp = std::llround(double(frames) * 1000.0 / frameRate);
            FrameInfo info = {};
            if (encoder->EncodeFrame(&picture, &info) != 0 || info.frameType == FRAME_TYPE_SKIP) {
                error = "the encoder dropped a frame";
                return false;
            }
            // NAL units with lengths; parameter sets go to the avcC record
            std::vector<uint8_t> sample;
            for (int layer = 0; layer < info.layerCount; layer++) {
                const LayerInfo& part = info.layers[layer];
                size_t bytes = 0;
                for (int nal = 0; nal < part.nalCount; nal++) {
                    bytes += static_cast<size_t>(part.nalLengths[nal]);
                }
                forEachNalUnit(part.buffer, bytes, [&](const uint8_t* unit, size_t length) {
                    // the first parameter sets go to the avcC record, others stay in the stream
                    const int type = unit[0] & 0x1F;
                    std::vector<uint8_t>& stored = type == 7 ? sps : pps;
                    if ((type == 7 || type == 8) && stored.empty()) {
                        stored.assign(unit, unit + length);
                    } else if ((type != 7 && type != 8)
                        || !std::equal(unit, unit + length, stored.begin(), stored.end())) {
                        for (int shift = 24; shift >= 0; shift -= 8) {
                            sample.push_back(static_cast<uint8_t>(length >> shift));
                        }
                        sample.insert(sample.end(), unit, unit + length);
                    }
                });
            }
            const bool key = info.frameType == FRAME_TYPE_IDR || info.frameType == FRAME_TYPE_I;
            if (!muxer.addSample(sample, key, error)) {
                return false;
            }
            frames++;
            return true;
        }
        bool
        close(std::string& error) override
        {
            if (encoder == nullptr) {
                return true;
            }
            encoder->Uninitialize();
            openH264().destroyEncoder(encoder);
            encoder = nullptr;
            // frames of a whole number of 100 ns units, as with the Windows codec
            const auto timescale = static_cast<uint32_t>(std::llround(frameRate * 1000));
            const uint64_t frameDuration = 10000000ULL * 1000 / timescale;
            const uint64_t duration = frames * frameDuration * timescale / 10000000ULL;
            return muxer.finish(
                width, height, timescale, 1000, duration, avcConfigurationRecord(sps, pps), error);
        }

    private:
        std::wstring filename;
        double frameRate;
        int quality;
        int width = 0;
        int height = 0;
        uint64_t frames = 0;
        Encoder* encoder = nullptr;
        Mp4VideoMuxer muxer;
        std::vector<uint8_t> yuv;
        std::vector<uint8_t> sps;
        std::vector<uint8_t> pps;

        bool
        begin(int frameWidth, int frameHeight, std::string& error)
        {
            width = frameWidth;
            height = frameHeight;
            if (!muxer.open(filename, error)) {
                return false;
            }
            if (openH264().createEncoder(&encoder) != 0 || encoder == nullptr) {
                encoder = nullptr;
                error = "cannot create the H.264 encoder";
                return false;
            }
            int quiet = 0;
            encoder->SetOption(ENCODER_OPTION_TRACE_LEVEL, &quiet);
            EncoderParameters parameters = {};
            parameters.usageType = USAGE_CAMERA_VIDEO_REAL_TIME;
            parameters.width = width;
            parameters.height = height;
            parameters.targetBitrate = static_cast<int>(
                std::clamp(mpeg4BitRate(width, height, frameRate, quality), 100000.0, 2.0e9));
            parameters.rateControlMode = RATE_CONTROL_BITRATE;
            parameters.maxFrameRate = static_cast<float>(std::min(frameRate, 60.0));
            if (encoder->Initialize(&parameters) != 0) {
                openH264().destroyEncoder(encoder);
                encoder = nullptr;
                error = "cannot initialize the H.264 encoder";
                return false;
            }
            // the same parameter sets at each key frame, every frame kept, a key frame every two
            // seconds for seeking
            int constantId = SPS_PPS_CONSTANT_ID;
            encoder->SetOption(ENCODER_OPTION_SPS_PPS_ID_STRATEGY, &constantId);
            bool skip = false;
            encoder->SetOption(ENCODER_OPTION_RC_FRAME_SKIP, &skip);
            int keyInterval = std::max(1, static_cast<int>(std::lround(frameRate * 2)));
            encoder->SetOption(ENCODER_OPTION_IDR_INTERVAL, &keyInterval);
            yuv.resize(size_t(width) * height * 3 / 2);
            return true;
        }
    };
    //=============================================================================
    class OpenH264Mp4Reader final : public VideoFileReader
    {
    public:
        ~OpenH264Mp4Reader() override { release(); }
        bool
        open(const std::wstring& filename, std::string& error)
        {
            if (!readMp4VideoTrack(filename, track, error)) {
                return false;
            }
            std::vector<std::vector<uint8_t>> units;
            if ((track.codec != "avc1" && track.codec != "avc3")
                || !avcParameterSets(track.avcConfiguration, units)) {
                error = "the video is not H.264";
                return false;
            }
            for (const auto& unit : units) {
                parameterSets.insert(parameterSets.end(), { 0, 0, 0, 1 });
                parameterSets.insert(parameterSets.end(), unit.begin(), unit.end());
            }
            lengthSize = (track.avcConfiguration[4] & 3) + 1;
            details.width = track.width;
            details.height = track.height;
            details.frameRate = mp4FrameRate(track);
            details.duration = double(track.duration) / track.timescale;
            details.bitsPerPixel = 24;
            // samples in presentation order
            order.resize(track.sizes.size());
            for (size_t k = 0; k < order.size(); k++) {
                order[k] = k;
            }
            std::stable_sort(order.begin(), order.end(), [&](size_t a, size_t b) {
                return track.presentationTime(a) < track.presentationTime(b);
            });
            rank.resize(order.size());
            for (size_t k = 0; k < order.size(); k++) {
                rank[order[k]] = k;
            }
            path = std::filesystem::path(filename);
            return restart(0, error);
        }
        const VideoStreamInfo&
        info() const override
        {
            return details;
        }
        size_t
        frameCount() const override
        {
            return order.size();
        }
        bool
        readFrame(
            size_t index, std::vector<uint8_t>& pixels, int& channels, std::string& error) override
        {
            channels = 3;
            std::vector<uint8_t> planes(size_t(details.width) * details.height * 3);
            if (!readPlanarFrame(index, planes.data(), error)) {
                return false;
            }
            pixels.resize(planes.size());
            const size_t plane = planes.size() / 3;
            for (size_t k = 0; k < plane; k++) {
                const size_t row = k / details.width;
                const size_t column = k % details.width;
                for (size_t channel = 0; channel < 3; channel++) {
                    pixels[3 * k + channel]
                        = planes[row + column * details.height + channel * plane];
                }
            }
            return true;
        }
        bool
        readPlanarFrame(size_t index, uint8_t* planes, std::string& error) override
        {
            if (index != decodedIndex) {
                // the next frame out, else from the last key frame before it in decoding order
                const size_t next = decodedIndex != SIZE_MAX
                    ? decodedIndex + 1
                    : (nextSample < rank.size() ? rank[nextSample] : SIZE_MAX);
                if (next == SIZE_MAX || index < next || index > next + 60) {
                    size_t sample = order[index];
                    while (sample > 0 && !track.keyFrames[sample]) {
                        sample--;
                    }
                    if (!restart(sample, error)) {
                        return false;
                    }
                }
                while (decodedIndex == SIZE_MAX || decodedIndex < index) {
                    if (!decodeNext(error)) {
                        return false;
                    }
                }
            }
            std::copy(decoded.begin(), decoded.end(), planes);
            return true;
        }

    private:
        Mp4VideoTrack track;
        VideoStreamInfo details;
        // opened per sample, so that the file can be moved or deleted while the reader exists
        std::filesystem::path path;
        std::vector<uint8_t> parameterSets;
        size_t lengthSize = 4;
        std::vector<size_t> order;
        std::vector<size_t> rank;
        Decoder* decoder = nullptr;
        size_t nextSample = 0;
        bool flushed = false;
        size_t decodedIndex = SIZE_MAX;
        std::vector<uint8_t> decoded;

        void
        release()
        {
            if (decoder != nullptr) {
                decoder->Uninitialize();
                openH264().destroyDecoder(decoder);
                decoder = nullptr;
            }
        }
        // a new decoder fed with the parameter sets, at a key frame
        bool
        restart(size_t sample, std::string& error)
        {
            release();
            if (openH264().createDecoder(&decoder) != 0 || decoder == nullptr) {
                decoder = nullptr;
                error = "cannot create the H.264 decoder";
                return false;
            }
            int quiet = 0;
            decoder->SetOption(DECODER_OPTION_TRACE_LEVEL, &quiet);
            DecodingParameters parameters = {};
            parameters.propertySize = 8;
            if (decoder->Initialize(&parameters) != 0) {
                error = "cannot initialize the H.264 decoder";
                return false;
            }
            unsigned char* planes[3] = {};
            BufferInfo info = {};
            decoder->DecodeFrameNoDelay(
                parameterSets.data(), static_cast<int>(parameterSets.size()), planes, &info);
            nextSample = sample;
            flushed = false;
            decodedIndex = SIZE_MAX;
            return true;
        }
        // feeds samples until a frame comes out
        bool
        decodeNext(std::string& error)
        {
            while (true) {
                unsigned char* planes[3] = {};
                BufferInfo info = {};
                if (nextSample < track.sizes.size()) {
                    std::vector<uint8_t> annexB;
                    if (!readSample(nextSample, annexB, error)) {
                        return false;
                    }
                    info.inputTimeStamp = rank[nextSample];
                    nextSample++;
                    decoder->DecodeFrameNoDelay(
                        annexB.data(), static_cast<int>(annexB.size()), planes, &info);
                } else if (!flushed) {
                    decoder->FlushFrame(planes, &info);
                    flushed = info.bufferStatus != 1;
                } else {
                    error = "end of the stream";
                    return false;
                }
                if (info.bufferStatus == 1) {
                    store(info);
                    return true;
                }
            }
        }
        bool
        readSample(size_t sample, std::vector<uint8_t>& annexB, std::string& error)
        {
            std::vector<uint8_t> data(track.sizes[sample]);
            std::ifstream file(path, std::ios::binary);
            file.seekg(static_cast<std::streamoff>(track.offsets[sample]));
            if (!file.read(reinterpret_cast<char*>(data.data()),
                    static_cast<std::streamsize>(data.size()))) {
                error = "cannot read a sample";
                return false;
            }
            // lengths to start codes
            size_t at = 0;
            while (at + lengthSize <= data.size()) {
                size_t length = 0;
                for (size_t k = 0; k < lengthSize; k++) {
                    length = (length << 8) | data[at + k];
                }
                at += lengthSize;
                if (at + length > data.size()) {
                    break;
                }
                annexB.insert(annexB.end(), { 0, 0, 0, 1 });
                annexB.insert(annexB.end(), data.begin() + at, data.begin() + at + length);
                at += length;
            }
            return true;
        }
        void
        store(const BufferInfo& info)
        {
            decodedIndex = static_cast<size_t>(info.outputTimeStamp);
            const int columns = std::min(info.width, details.width);
            const int rows = std::min(info.height, details.height);
            decoded.assign(size_t(details.width) * details.height * 3, 0);
            if (columns == details.width && rows == details.height) {
                yuv420ToPlanarRgb(info.planes[0], info.stride[0], info.planes[1], info.planes[2],
                    info.stride[1], 1, columns, rows, defaultBt709(info.height), false,
                    decoded.data());
                return;
            }
            std::vector<uint8_t> part(size_t(columns) * rows * 3);
            yuv420ToPlanarRgb(info.planes[0], info.stride[0], info.planes[1], info.planes[2],
                info.stride[1], 1, columns, rows, defaultBt709(info.height), false, part.data());
            for (int channel = 0; channel < 3; channel++) {
                for (int column = 0; column < columns; column++) {
                    std::copy_n(part.data() + (size_t(channel) * columns + column) * rows, rows,
                        decoded.data()
                            + (size_t(channel) * details.width + column) * details.height);
                }
            }
        }
    };
} // namespace
//=============================================================================
bool
isOpenH264Available()
{
    return openH264().loaded;
}
//=============================================================================
bool
isOpenH264Requested()
{
    return !environmentLibrary().empty();
}
//=============================================================================
std::unique_ptr<VideoFileWriter>
createOpenH264Mp4Writer(
    const std::wstring& filename, double frameRate, int quality, std::string& error)
{
    return std::make_unique<OpenH264Mp4Writer>(filename, frameRate, quality);
}
//=============================================================================
std::unique_ptr<VideoFileReader>
openOpenH264Mp4Reader(const std::wstring& filename, std::string& error)
{
    auto reader = std::make_unique<OpenH264Mp4Reader>();
    if (!reader->open(filename, error)) {
        return nullptr;
    }
    return reader;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
