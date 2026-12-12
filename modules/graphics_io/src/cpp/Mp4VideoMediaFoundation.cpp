//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "Mp4VideoBackend.hpp"
#ifdef _WIN32
#include <algorithm>
#include <cmath>
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#include <mfapi.h>
#include <mfidl.h>
#include <mferror.h>
#include <mfreadwrite.h>
#include <codecapi.h>
#include <wrl/client.h>
#define FMT_HEADER_ONLY
#include <fmt/format.h>
#include "Mp4Container.hpp"
#include "VideoFramePixels.hpp"
#include "VideoYuv.hpp"
#ifdef _MSC_VER
#pragma comment(lib, "mfuuid.lib")
#endif
//=============================================================================
using Microsoft::WRL::ComPtr;
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    // loaded at run time: Windows editions without the media features have no mfplat.dll
    struct MediaFoundationLibrary
    {
        HRESULT(STDAPICALLTYPE* startup)(ULONG, DWORD) = nullptr;
        HRESULT(STDAPICALLTYPE* shutdown)() = nullptr;
        HRESULT(STDAPICALLTYPE* createMediaType)(IMFMediaType**) = nullptr;
        HRESULT(STDAPICALLTYPE* createAttributes)(IMFAttributes**, UINT32) = nullptr;
        HRESULT(STDAPICALLTYPE* createSample)(IMFSample**) = nullptr;
        HRESULT(STDAPICALLTYPE* createMemoryBuffer)(DWORD, IMFMediaBuffer**) = nullptr;
        HRESULT(STDAPICALLTYPE* enumTransforms)(GUID, UINT32, const MFT_REGISTER_TYPE_INFO*,
            const MFT_REGISTER_TYPE_INFO*, IMFActivate***, UINT32*)
            = nullptr;
        HRESULT(STDAPICALLTYPE* createSinkWriter)(
            LPCWSTR, IMFByteStream*, IMFAttributes*, IMFSinkWriter**)
            = nullptr;
        HRESULT(STDAPICALLTYPE* createSourceReader)(LPCWSTR, IMFAttributes*, IMFSourceReader**)
            = nullptr;
        bool loaded = false;
    };
    //=============================================================================
    template <typename Function>
    bool
    loadFunction(HMODULE module, const char* name, Function& function)
    {
        function
            = reinterpret_cast<Function>(reinterpret_cast<void*>(GetProcAddress(module, name)));
        return function != nullptr;
    }
    //=============================================================================
    const MediaFoundationLibrary&
    mediaFoundation()
    {
        static const MediaFoundationLibrary library = [] {
            MediaFoundationLibrary functions;
            HMODULE platform = LoadLibraryExW(L"mfplat.dll", nullptr, LOAD_LIBRARY_SEARCH_SYSTEM32);
            HMODULE readWrite
                = LoadLibraryExW(L"mfreadwrite.dll", nullptr, LOAD_LIBRARY_SEARCH_SYSTEM32);
            if (platform == nullptr || readWrite == nullptr) {
                return functions;
            }
            functions.loaded = loadFunction(platform, "MFStartup", functions.startup)
                && loadFunction(platform, "MFShutdown", functions.shutdown)
                && loadFunction(platform, "MFCreateMediaType", functions.createMediaType)
                && loadFunction(platform, "MFCreateAttributes", functions.createAttributes)
                && loadFunction(platform, "MFCreateSample", functions.createSample)
                && loadFunction(platform, "MFCreateMemoryBuffer", functions.createMemoryBuffer)
                && loadFunction(platform, "MFTEnumEx", functions.enumTransforms)
                && loadFunction(readWrite, "MFCreateSinkWriterFromURL", functions.createSinkWriter)
                && loadFunction(
                    readWrite, "MFCreateSourceReaderFromURL", functions.createSourceReader);
            return functions;
        }();
        return library;
    }
    //=============================================================================
    // COM and Media Foundation for the life of a writer or a reader
    class MediaFoundationSession
    {
    public:
        MediaFoundationSession()
        {
            const HRESULT hr = CoInitializeEx(nullptr, COINIT_MULTITHREADED);
            comInitialized = SUCCEEDED(hr);
            started = SUCCEEDED(mediaFoundation().startup(MF_VERSION, MFSTARTUP_LITE));
        }
        ~MediaFoundationSession()
        {
            if (started) {
                mediaFoundation().shutdown();
            }
            if (comInitialized) {
                CoUninitialize();
            }
        }
        MediaFoundationSession(const MediaFoundationSession&) = delete;
        MediaFoundationSession&
        operator=(const MediaFoundationSession&)
            = delete;
        bool
        ok() const
        {
            return started;
        }

    private:
        bool comInitialized = false;
        bool started = false;
    };
    //=============================================================================
    std::string
    failure(const char* step, HRESULT hr)
    {
        return fmt::format("{} failed (0x{:08X})", step, static_cast<uint32_t>(hr));
    }
    //=============================================================================
    // in thousandths: the track timescale is 1000 times the frame rate
    void
    frameRateRatio(double frameRate, UINT32& numerator, UINT32& denominator)
    {
        numerator = static_cast<UINT32>(std::llround(frameRate * 1000));
        denominator = 1000;
    }
    //=============================================================================
    // YUV of limited range, BT.709 for HD sizes, else BT.601, as the stream says
    void
    setColorDescription(IMFMediaType* type, int height)
    {
        type->SetUINT32(MF_MT_YUV_MATRIX,
            defaultBt709(height) ? MFVideoTransferMatrix_BT709 : MFVideoTransferMatrix_BT601);
        type->SetUINT32(MF_MT_VIDEO_NOMINAL_RANGE, MFNominalRange_16_235);
    }
    //=============================================================================
    class MediaFoundationMp4Writer final : public VideoFileWriter
    {
    public:
        MediaFoundationMp4Writer(const std::wstring& filename, double frameRate, int quality)
            : filename(filename), frameRate(frameRate), quality(quality)
        {
        }
        ~MediaFoundationMp4Writer() override
        {
            std::string error;
            close(error);
        }
        bool
        writeFrame(
            const uint8_t* pixels, int frameWidth, int frameHeight, std::string& error) override
        {
            std::vector<uint8_t> planes(static_cast<size_t>(frameWidth) * frameHeight * 3);
            rowsToPlanes(pixels, frameHeight, frameWidth, 3, planes.data());
            return writePlanarFrame(planes.data(), frameWidth, frameHeight, 3, error);
        }
        bool
        writePlanarFrame(const uint8_t* planes, int frameWidth, int frameHeight, int channels,
            std::string& error) override
        {
            return encode(frameWidth, frameHeight, error, [&](uint8_t* luma, uint8_t* chroma) {
                planarRgbToYuv420(planes, frameWidth, frameHeight, luma, frameWidth, chroma,
                    chroma + 1, frameWidth, 2, defaultBt709(frameHeight));
            });
        }
        bool
        close(std::string& error) override
        {
            if (!writer) {
                return true;
            }
            const HRESULT hr = writer->Finalize();
            writer.Reset();
            session.reset();
            if (FAILED(hr)) {
                error = failure("Finalize", hr);
                return false;
            }
            return true;
        }

    private:
        std::wstring filename;
        double frameRate;
        int quality;
        int width = 0;
        int height = 0;
        uint64_t frames = 0;
        std::unique_ptr<MediaFoundationSession> session;
        ComPtr<IMFSinkWriter> writer;
        DWORD stream = 0;
        // whole 100 ns units, as the container stores them
        LONGLONG frameDuration = 0;

        // one NV12 frame, filled by fill(luma, chroma)
        template <typename Fill>
        bool
        encode(int frameWidth, int frameHeight, std::string& error, Fill fill)
        {
            if (!writer && !begin(frameWidth, frameHeight, error)) {
                return false;
            }
            if (frameWidth != width || frameHeight != height) {
                error = "frame size changed";
                return false;
            }
            const DWORD bytes = static_cast<DWORD>(width) * height * 3 / 2;
            ComPtr<IMFMediaBuffer> buffer;
            HRESULT hr = mediaFoundation().createMemoryBuffer(bytes, &buffer);
            BYTE* target = nullptr;
            if (SUCCEEDED(hr)) {
                hr = buffer->Lock(&target, nullptr, nullptr);
            }
            if (FAILED(hr)) {
                error = failure("buffer", hr);
                return false;
            }
            fill(target, target + static_cast<size_t>(width) * height);
            buffer->Unlock();
            buffer->SetCurrentLength(bytes);
            ComPtr<IMFSample> sample;
            hr = mediaFoundation().createSample(&sample);
            if (SUCCEEDED(hr)) {
                hr = sample->AddBuffer(buffer.Get());
            }
            if (SUCCEEDED(hr)) {
                hr = sample->SetSampleTime(static_cast<LONGLONG>(frames) * frameDuration);
            }
            if (SUCCEEDED(hr)) {
                hr = sample->SetSampleDuration(frameDuration);
            }
            if (SUCCEEDED(hr)) {
                hr = writer->WriteSample(stream, sample.Get());
            }
            if (FAILED(hr)) {
                error = failure("WriteSample", hr);
                return false;
            }
            frames++;
            return true;
        }

        bool
        begin(int frameWidth, int frameHeight, std::string& error)
        {
            const MediaFoundationLibrary& library = mediaFoundation();
            session = std::make_unique<MediaFoundationSession>();
            if (!session->ok()) {
                error = "Media Foundation cannot start";
                return false;
            }
            width = frameWidth;
            height = frameHeight;
            UINT32 numerator = 0;
            UINT32 denominator = 0;
            frameRateRatio(frameRate, numerator, denominator);
            frameDuration = static_cast<LONGLONG>(10000000ULL * denominator / numerator);
            ComPtr<IMFAttributes> attributes;
            HRESULT hr = library.createAttributes(&attributes, 1);
            if (SUCCEEDED(hr)) {
                attributes->SetUINT32(MF_SINK_WRITER_DISABLE_THROTTLING, TRUE);
                hr = library.createSinkWriter(filename.c_str(), nullptr, attributes.Get(), &writer);
            }
            if (FAILED(hr)) {
                error = failure("MFCreateSinkWriterFromURL", hr);
                return false;
            }
            ComPtr<IMFMediaType> output;
            hr = library.createMediaType(&output);
            if (SUCCEEDED(hr)) {
                output->SetGUID(MF_MT_MAJOR_TYPE, MFMediaType_Video);
                output->SetGUID(MF_MT_SUBTYPE, MFVideoFormat_H264);
                output->SetUINT32(MF_MT_AVG_BITRATE,
                    static_cast<UINT32>(
                        std::min(4.0e9, mpeg4BitRate(width, height, frameRate, quality))));
                output->SetUINT32(MF_MT_INTERLACE_MODE, MFVideoInterlace_Progressive);
                output->SetUINT32(MF_MT_MPEG2_PROFILE, eAVEncH264VProfile_Main);
                setColorDescription(output.Get(), height);
                MFSetAttributeSize(output.Get(), MF_MT_FRAME_SIZE, width, height);
                MFSetAttributeRatio(output.Get(), MF_MT_FRAME_RATE, numerator, denominator);
                MFSetAttributeRatio(output.Get(), MF_MT_PIXEL_ASPECT_RATIO, 1, 1);
                hr = writer->AddStream(output.Get(), &stream);
            }
            if (FAILED(hr)) {
                error = failure("AddStream", hr);
                return false;
            }
            ComPtr<IMFMediaType> input;
            hr = library.createMediaType(&input);
            if (SUCCEEDED(hr)) {
                input->SetGUID(MF_MT_MAJOR_TYPE, MFMediaType_Video);
                input->SetGUID(MF_MT_SUBTYPE, MFVideoFormat_NV12);
                input->SetUINT32(MF_MT_INTERLACE_MODE, MFVideoInterlace_Progressive);
                input->SetUINT32(MF_MT_DEFAULT_STRIDE, static_cast<UINT32>(width));
                setColorDescription(input.Get(), height);
                MFSetAttributeSize(input.Get(), MF_MT_FRAME_SIZE, width, height);
                MFSetAttributeRatio(input.Get(), MF_MT_FRAME_RATE, numerator, denominator);
                MFSetAttributeRatio(input.Get(), MF_MT_PIXEL_ASPECT_RATIO, 1, 1);
                hr = writer->SetInputMediaType(stream, input.Get(), nullptr);
            }
            if (SUCCEEDED(hr)) {
                hr = writer->BeginWriting();
            }
            if (FAILED(hr)) {
                error = failure("SetInputMediaType", hr);
                writer.Reset();
                return false;
            }
            return true;
        }
    };
    //=============================================================================
    class MediaFoundationMp4Reader final : public VideoFileReader
    {
    public:
        bool
        open(const std::wstring& filename, std::string& error)
        {
            if (!readMp4VideoTrack(filename, track, error)) {
                return false;
            }
            if (track.codec != "avc1" && track.codec != "avc3") {
                error = "the video is not H.264";
                return false;
            }
            details.width = track.width;
            details.height = track.height;
            details.frameRate = mp4FrameRate(track);
            details.duration = double(track.duration) / track.timescale;
            details.bitsPerPixel = 24;
            presentation.resize(track.sizes.size());
            for (size_t k = 0; k < presentation.size(); k++) {
                presentation[k] = track.presentationTime(k) * 10000000 / track.timescale;
            }
            std::sort(presentation.begin(), presentation.end());
            const MediaFoundationLibrary& library = mediaFoundation();
            session = std::make_unique<MediaFoundationSession>();
            if (!session->ok()) {
                error = "Media Foundation cannot start";
                return false;
            }
            ComPtr<IMFAttributes> attributes;
            HRESULT hr = library.createAttributes(&attributes, 1);
            if (SUCCEEDED(hr)) {
                hr = library.createSourceReader(filename.c_str(), attributes.Get(), &reader);
            }
            if (SUCCEEDED(hr)) {
                reader->SetStreamSelection(static_cast<DWORD>(MF_SOURCE_READER_ALL_STREAMS), FALSE);
                hr = reader->SetStreamSelection(
                    static_cast<DWORD>(MF_SOURCE_READER_FIRST_VIDEO_STREAM), TRUE);
            }
            ComPtr<IMFMediaType> output;
            if (SUCCEEDED(hr)) {
                hr = library.createMediaType(&output);
            }
            if (SUCCEEDED(hr)) {
                output->SetGUID(MF_MT_MAJOR_TYPE, MFMediaType_Video);
                output->SetGUID(MF_MT_SUBTYPE, MFVideoFormat_NV12);
                hr = reader->SetCurrentMediaType(
                    static_cast<DWORD>(MF_SOURCE_READER_FIRST_VIDEO_STREAM), nullptr, output.Get());
            }
            if (SUCCEEDED(hr)) {
                hr = updateFrameLayout();
            }
            if (FAILED(hr)) {
                error = failure("source reader", hr);
                return false;
            }
            // the time of the first frame gives the index of the frames after a seek
            size_t first = 0;
            return readSample(first, error);
        }
        const VideoStreamInfo&
        info() const override
        {
            return details;
        }
        size_t
        frameCount() const override
        {
            return presentation.size();
        }
        bool
        readFrame(
            size_t index, std::vector<uint8_t>& pixels, int& channels, std::string& error) override
        {
            channels = 3;
            std::vector<uint8_t> planes(static_cast<size_t>(details.width) * details.height * 3);
            if (!readPlanarFrame(index, planes.data(), error)) {
                return false;
            }
            pixels.resize(planes.size());
            planesToRows(planes.data(), details.height, details.width, 3, pixels.data());
            return true;
        }
        bool
        readPlanarFrame(size_t index, uint8_t* planes, std::string& error) override
        {
            if (!decode(index, error)) {
                return false;
            }
            convert([&](const uint8_t* luma, const uint8_t* chroma, ptrdiff_t pitch, int columns,
                        int rows) {
                if (columns == details.width && rows == details.height) {
                    yuv420ToPlanarRgb(luma, pitch, chroma, chroma + 1, pitch, 2, columns, rows,
                        bt709, fullRange, planes);
                    return;
                }
                // a decoded frame smaller than the track: black around it
                std::vector<uint8_t> part(static_cast<size_t>(columns) * rows * 3);
                yuv420ToPlanarRgb(luma, pitch, chroma, chroma + 1, pitch, 2, columns, rows, bt709,
                    fullRange, part.data());
                std::fill_n(planes, static_cast<size_t>(details.width) * details.height * 3, 0);
                for (int channel = 0; channel < 3; channel++) {
                    for (int column = 0; column < columns; column++) {
                        std::copy_n(part.data() + (size_t(channel) * columns + column) * rows, rows,
                            planes + (size_t(channel) * details.width + column) * details.height);
                    }
                }
            });
            return true;
        }

    private:
        // decodes up to frame index: decodedSample holds it
        bool
        decode(size_t index, std::string& error)
        {
            if (index == decodedIndex && decodedSample) {
                return true;
            }
            // backwards or far ahead: seek to the key frame before it
            if (index < nextIndex || index > nextIndex + 60) {
                PROPVARIANT position;
                PropVariantInit(&position);
                position.vt = VT_I8;
                position.hVal.QuadPart = firstTime + presentation[index];
                const HRESULT hr = reader->SetCurrentPosition(GUID_NULL, position);
                PropVariantClear(&position);
                if (FAILED(hr)) {
                    error = failure("SetCurrentPosition", hr);
                    return false;
                }
                nextIndex = 0;
                seeking = true;
            }
            while (true) {
                size_t sampleIndex = 0;
                if (!readSample(sampleIndex, error)) {
                    return false;
                }
                if (sampleIndex >= index) {
                    return true;
                }
            }
        }
        //=============================================================================
        template <typename Convert>
        void
        convert(Convert apply)
        {
            ComPtr<IMFMediaBuffer> buffer;
            if (FAILED(decodedSample->ConvertToContiguousBuffer(&buffer))) {
                return;
            }
            BYTE* source = nullptr;
            LONG pitch = decodedStride;
            ComPtr<IMF2DBuffer> buffer2d;
            const bool twoDimensional
                = SUCCEEDED(buffer.As(&buffer2d)) && SUCCEEDED(buffer2d->Lock2D(&source, &pitch));
            if (!twoDimensional) {
                DWORD length = 0;
                if (FAILED(buffer->Lock(&source, nullptr, &length))) {
                    return;
                }
            }
            // the chroma plane follows the decoded rows of the luma plane
            const int rows = std::min<int>(details.height, static_cast<int>(decodedHeight));
            const int columns = std::min<int>(details.width, static_cast<int>(decodedWidth));
            apply(source, source + static_cast<ptrdiff_t>(pitch) * decodedHeight, pitch, columns,
                rows);
            if (twoDimensional) {
                buffer2d->Unlock2D();
            } else {
                buffer->Unlock();
            }
        }

        Mp4VideoTrack track;
        VideoStreamInfo details;
        // presentation times from the first frame, in 100 ns units
        std::vector<int64_t> presentation;
        std::unique_ptr<MediaFoundationSession> session;
        ComPtr<IMFSourceReader> reader;
        UINT32 decodedWidth = 0;
        UINT32 decodedHeight = 0;
        LONG decodedStride = 0;
        bool bt709 = false;
        bool fullRange = false;
        size_t nextIndex = 0;
        bool seeking = false;
        LONGLONG firstTime = 0;
        bool firstTimeKnown = false;
        size_t decodedIndex = SIZE_MAX;
        ComPtr<IMFSample> decodedSample;

        HRESULT
        updateFrameLayout()
        {
            ComPtr<IMFMediaType> current;
            HRESULT hr = reader->GetCurrentMediaType(
                static_cast<DWORD>(MF_SOURCE_READER_FIRST_VIDEO_STREAM), &current);
            if (SUCCEEDED(hr)) {
                hr = MFGetAttributeSize(
                    current.Get(), MF_MT_FRAME_SIZE, &decodedWidth, &decodedHeight);
            }
            if (SUCCEEDED(hr)) {
                UINT32 stride = 0;
                decodedStride = SUCCEEDED(current->GetUINT32(MF_MT_DEFAULT_STRIDE, &stride))
                    ? static_cast<LONG>(stride)
                    : static_cast<LONG>(decodedWidth);
                // without a color description: BT.709 for HD sizes, else BT.601
                UINT32 matrix = 0;
                if (FAILED(current->GetUINT32(MF_MT_YUV_MATRIX, &matrix))
                    || (matrix != MFVideoTransferMatrix_BT709
                        && matrix != MFVideoTransferMatrix_BT601)) {
                    matrix = defaultBt709(static_cast<int>(decodedHeight))
                        ? MFVideoTransferMatrix_BT709
                        : MFVideoTransferMatrix_BT601;
                }
                UINT32 range = 0;
                fullRange = SUCCEEDED(current->GetUINT32(MF_MT_VIDEO_NOMINAL_RANGE, &range))
                    && range == MFNominalRange_0_255;
                bt709 = matrix == MFVideoTransferMatrix_BT709;
            }
            return hr;
        }
        //=============================================================================
        size_t
        frameAt(LONGLONG time) const
        {
            const auto found = std::lower_bound(presentation.begin(), presentation.end(), time);
            if (found == presentation.end()) {
                return presentation.size() - 1;
            }
            size_t index = static_cast<size_t>(found - presentation.begin());
            if (index > 0 && time - presentation[index - 1] < *found - time) {
                index--;
            }
            return index;
        }
        //=============================================================================
        bool
        readSample(size_t& sampleIndex, std::string& error)
        {
            ComPtr<IMFSample> sample;
            DWORD flags = 0;
            LONGLONG time = 0;
            while (!sample) {
                const HRESULT hr
                    = reader->ReadSample(static_cast<DWORD>(MF_SOURCE_READER_FIRST_VIDEO_STREAM), 0,
                        nullptr, &flags, &time, &sample);
                if (FAILED(hr)) {
                    error = failure("ReadSample", hr);
                    return false;
                }
                if ((flags & MF_SOURCE_READERF_CURRENTMEDIATYPECHANGED) != 0) {
                    updateFrameLayout();
                }
                if ((flags & MF_SOURCE_READERF_ENDOFSTREAM) != 0) {
                    error = "end of the stream";
                    return false;
                }
            }
            if (!firstTimeKnown) {
                firstTime = time;
                firstTimeKnown = true;
            }
            sampleIndex = seeking ? frameAt(time - firstTime) : nextIndex;
            seeking = false;
            nextIndex = sampleIndex + 1;
            decodedSample = sample;
            decodedIndex = sampleIndex;
            return true;
        }
    };
} // namespace
//=============================================================================
bool
isMediaFoundationH264Available(bool encoder)
{
    static int available[2] = { -1, -1 };
    int& known = available[encoder ? 1 : 0];
    if (known >= 0) {
        return known == 1;
    }
    const MediaFoundationLibrary& library = mediaFoundation();
    known = 0;
    if (!library.loaded) {
        return false;
    }
    MediaFoundationSession session;
    if (!session.ok()) {
        return false;
    }
    MFT_REGISTER_TYPE_INFO h264 = { MFMediaType_Video, MFVideoFormat_H264 };
    IMFActivate** activates = nullptr;
    UINT32 count = 0;
    const HRESULT hr
        = library.enumTransforms(encoder ? MFT_CATEGORY_VIDEO_ENCODER : MFT_CATEGORY_VIDEO_DECODER,
            MFT_ENUM_FLAG_SYNCMFT | MFT_ENUM_FLAG_ASYNCMFT | MFT_ENUM_FLAG_SORTANDFILTER,
            encoder ? nullptr : &h264, encoder ? &h264 : nullptr, &activates, &count);
    if (SUCCEEDED(hr)) {
        for (UINT32 k = 0; k < count; k++) {
            activates[k]->Release();
        }
        CoTaskMemFree(activates);
        known = count > 0 ? 1 : 0;
    }
    return known == 1;
}
//=============================================================================
std::unique_ptr<VideoFileWriter>
createMediaFoundationMp4Writer(
    const std::wstring& filename, double frameRate, int quality, std::string& error)
{
    return std::make_unique<MediaFoundationMp4Writer>(filename, frameRate, quality);
}
//=============================================================================
std::unique_ptr<VideoFileReader>
openMediaFoundationMp4Reader(const std::wstring& filename, std::string& error)
{
    auto reader = std::make_unique<MediaFoundationMp4Reader>();
    if (!reader->open(filename, error)) {
        return nullptr;
    }
    return reader;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
#else
//=============================================================================
namespace Nelson {
//=============================================================================
bool
isMediaFoundationH264Available(bool encoder)
{
    return false;
}
//=============================================================================
std::unique_ptr<VideoFileWriter>
createMediaFoundationMp4Writer(
    const std::wstring& filename, double frameRate, int quality, std::string& error)
{
    error = "no H.264 encoder";
    return nullptr;
}
//=============================================================================
std::unique_ptr<VideoFileReader>
openMediaFoundationMp4Reader(const std::wstring& filename, std::string& error)
{
    error = "no H.264 decoder";
    return nullptr;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
#endif
//=============================================================================
