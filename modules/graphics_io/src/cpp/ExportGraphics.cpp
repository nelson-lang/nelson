//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "ExportGraphics.hpp"
#include "RasterCodec.hpp"
#include "RasterAtomicFile.hpp"
#include "RenderWeb.hpp"
#include "WebFigureCapture.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "GOFiguresManager.hpp"
#include "GOColorProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "FileSystemWrapper.hpp"
#include "characters_encoding.hpp"
#include <algorithm>
#include <cmath>
#include <filesystem>
#include <iomanip>
#include <sstream>
#include <unordered_map>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    ExportGraphicsDialogProvider dialogProvider = nullptr;
    //=============================================================================
    const std::unordered_map<std::wstring, IMAGE_FORMAT>&
    exportFormats()
    {
        static const std::unordered_map<std::wstring, IMAGE_FORMAT> formats = {
            { L"png", PNG_EXPORT },
            { L"jpg", JPG_EXPORT },
            { L"jpeg", JPG_EXPORT },
            { L"jfif", JPG_EXPORT },
            { L"gif", GIF_EXPORT },
            { L"tif", TIF_EXPORT },
            { L"tiff", TIF_EXPORT },
            { L"pdf", PDF_EXPORT },
            { L"svg", SVG_EXPORT },
            { L"webp", WEBP_EXPORT },
            { L"bmp", BMP_EXPORT },
            { L"dib", BMP_EXPORT },
            { L"tga", TGA_EXPORT },
            { L"pbm", PBM_EXPORT },
            { L"pgm", PGM_EXPORT },
            { L"ppm", PPM_EXPORT },
            { L"pnm", PNM_EXPORT },
            { L"pcx", PCX_EXPORT },
            { L"eps", EPS_EXPORT },
            { L"epsc", EPS_EXPORT },
            { L"emf", EMF_EXPORT },
            { L"meta", EMF_EXPORT },
        };
        return formats;
    }
    //=============================================================================
    // A vector file of a display list in internal pixels, exportScale of them per figure
    // pixel.
    bool
    writeVectorPage(const std::vector<WebDrawPrimitive>& primitives, int pageWidth, int pageHeight,
        const std::wstring& filename, IMAGE_FORMAT format, double exportScale,
        const ExportGraphicsRegion& region)
    {
        switch (format) {
        case PDF_EXPORT:
            return webPrimitivesToPdfFile(primitives, pageWidth, pageHeight, filename);
        case EPS_EXPORT: {
            EpsColorMode colorMode = EpsColorMode::Rgb;
            if (region.colorMode == L"gray") {
                colorMode = EpsColorMode::Gray;
            } else if (region.colorMode == L"bw") {
                colorMode = EpsColorMode::BlackAndWhite;
            }
            return webPrimitivesToEpsFile(
                primitives, pageWidth, pageHeight, filename, exportScale, colorMode);
        }
        case EMF_EXPORT:
            return webPrimitivesToEmfFile(primitives, pageWidth, pageHeight, filename, exportScale);
        default:
            // Inverse of exportScale: internal pixels back to the logical size.
            return webPrimitivesToSvgFile(
                primitives, pageWidth, pageHeight, filename, 1.0 / exportScale);
        }
    }
    //=============================================================================
    // Axis lines and ticks of a flat axes painted before its GPU data (Layer 'bottom'):
    // they lie under the scene.
    bool
    beforeFlatScene(
        const std::unordered_map<int64_t, int>& flatStart, const WebDrawPrimitive& primitive)
    {
        const auto start = flatStart.find(primitive.tag.axes);
        return start != flatStart.end() && primitive.tag.part <= AxesPartTicksZ
            && primitive.tag.scene <= start->second;
    }
    //=============================================================================
    // The flat primitives of a frame around the picture of its GPU scene, stacked as the
    // page stacks them: what is painted before the data of an axes the GPU draws, the
    // scene, the texts, then what is painted after (ticks, labels, legends).
    std::vector<WebDrawPrimitive>
    primitivesAroundScene(
        const RenderWeb& recorder, double exportScale, const WebDrawPrimitive& scene)
    {
        const std::vector<WebAxesCamera>& cameras = recorder.axesCameras();
        const size_t meshCount = recorder.webglMeshes().size();
        const size_t gridCount = recorder.surfaceGrids().size();
        // Axes whose data the GPU draws; those with depth have their lines in the scene,
        // the flat ones follow the order of drawing.
        std::unordered_map<int64_t, bool> gpuAxesFlat;
        std::unordered_map<int64_t, int> flatStart;
        std::unordered_map<int64_t, bool> linesInScene;
        for (size_t k = 0; k < cameras.size(); ++k) {
            const WebAxesCamera& camera = cameras[k];
            const size_t meshEnd = k + 1 < cameras.size() ? cameras[k + 1].meshMark : meshCount;
            const size_t gridEnd = k + 1 < cameras.size() ? cameras[k + 1].gridMark : gridCount;
            if (meshEnd <= camera.meshMark && gridEnd <= camera.gridMark) {
                continue;
            }
            const int64_t handle = camera.state.handle;
            gpuAxesFlat[handle] = camera.state.flat;
            if (camera.state.flat) {
                flatStart[handle] = static_cast<int>(camera.meshMark + camera.gridMark);
            } else if (camera.hasDecorations) {
                linesInScene[handle] = true;
            }
        }
        std::vector<WebDrawPrimitive> under;
        std::vector<WebDrawPrimitive> texts;
        std::vector<WebDrawPrimitive> over;
        std::unordered_map<int64_t, bool> dataPainted;
        bool covered = false;
        for (const WebDrawPrimitive& primitive : recorder.primitives()) {
            const bool clip = primitive.kind.rfind("clip", 0) == 0;
            if (clip) {
                under.push_back(primitive);
                texts.push_back(primitive);
                over.push_back(primitive);
                continue;
            }
            const int64_t axes = primitive.tag.axes;
            const int part = primitive.tag.part;
            bool above = covered;
            if (gpuAxesFlat.count(axes) != 0) {
                if (part == AxesPartChildren) {
                    covered = true;
                    dataPainted[axes] = true;
                    const auto start = flatStart.find(axes);
                    above = start != flatStart.end() && primitive.tag.scene > start->second;
                } else if (part == AxesPartBackground) {
                    above = false;
                } else if (linesInScene.count(axes) != 0
                    && (part == AxesPartGrid || part == AxesPartLines)
                    && primitive.kind == "segments") {
                    continue;
                } else if (dataPainted.count(axes) != 0 || part >= AxesPartLabelX
                    || (part >= AxesPartLines && !beforeFlatScene(flatStart, primitive))) {
                    covered = true;
                    above = true;
                } else {
                    above = false;
                }
            }
            if (above) {
                over.push_back(primitive);
            } else if (primitive.kind == "text") {
                texts.push_back(primitive);
            } else {
                under.push_back(primitive);
            }
        }
        std::vector<WebDrawPrimitive> stacked = scalePrimitivesToSurface(under, exportScale);
        stacked.push_back(scene);
        for (const std::vector<WebDrawPrimitive>* layer : { &texts, &over }) {
            const std::vector<WebDrawPrimitive> scaled
                = scalePrimitivesToSurface(*layer, exportScale);
            stacked.insert(stacked.end(), scaled.begin(), scaled.end());
        }
        return stacked;
    }
    //=============================================================================
    // Writes row-major RGBA pixels, alpha dropped, in a raster format.
    bool
    rasterFileFromRgba(const std::vector<unsigned char>& rgba, int width, int height,
        const std::wstring& filename, const std::wstring& format)
    {
        const size_t count = static_cast<size_t>(width) * static_cast<size_t>(height);
        if (rgba.size() < count * 4) {
            return false;
        }
        RasterImage image;
        image.width = width;
        image.height = height;
        image.format = RasterPixelFormat::RGB8;
        image.pixels.resize(count * 3);
        for (size_t k = 0; k < count; ++k) {
            image.pixels[3 * k] = rgba[4 * k];
            image.pixels[3 * k + 1] = rgba[4 * k + 1];
            image.pixels[3 * k + 2] = rgba[4 * k + 2];
        }
        std::string error;
        return writeRasterImageAtomic(filename, wstring_to_utf8(format), image, 75, error);
    }
    //=============================================================================
    // Counts filled faces. An image or a colorbar ramp is not counted: those export as
    // one inline <image> or a few rects.
    size_t
    filledPolygonCount(const std::vector<WebDrawPrimitive>& primitives)
    {
        size_t count = 0;
        for (const WebDrawPrimitive& primitive : primitives) {
            if (primitive.kind == "polygon") {
                ++count;
            } else if (primitive.kind == "points" && !primitive.pointColors.empty()) {
                // One filled vector shape per marker.
                count += primitive.pointRadii.size();
            }
        }
        return count;
    }
    //=============================================================================
    // A box of pixels: left, top, width, height.
    struct PixelBox
    {
        int x = 0;
        int y = 0;
        int width = 0;
        int height = 0;
    };
    //=============================================================================
    // What part of a picture of the figure is kept: the searched area, cut to the pixels
    // that differ from the background when tight, grown by the padding. It may reach past
    // the picture: the background fills it.
    PixelBox
    exportCrop(const std::vector<unsigned char>& rgba, int width, int height,
        const ExportGraphicsRegion& region, double scale, const unsigned char background[3])
    {
        PixelBox area { 0, 0, width, height };
        if (region.width > 0 && region.height > 0) {
            const int left = std::max(0, static_cast<int>(std::floor(region.x * scale + 1e-9)));
            const int top = std::max(0, static_cast<int>(std::floor(region.y * scale + 1e-9)));
            const int right = std::min(
                width, static_cast<int>(std::ceil((region.x + region.width) * scale - 1e-9)));
            const int bottom = std::min(
                height, static_cast<int>(std::ceil((region.y + region.height) * scale - 1e-9)));
            if (right > left && bottom > top) {
                area = { left, top, right - left, bottom - top };
            }
        }
        PixelBox box = area;
        if (region.tight && rgba.size() >= static_cast<size_t>(width) * height * 4) {
            int left = area.x + area.width;
            int right = area.x - 1;
            int top = area.y + area.height;
            int bottom = area.y - 1;
            for (int row = area.y; row < area.y + area.height; ++row) {
                const unsigned char* line = rgba.data() + static_cast<size_t>(row) * width * 4;
                for (int column = area.x; column < area.x + area.width; ++column) {
                    const unsigned char* pixel = line + static_cast<size_t>(column) * 4;
                    if (pixel[0] != background[0] || pixel[1] != background[1]
                        || pixel[2] != background[2]) {
                        left = std::min(left, column);
                        right = std::max(right, column);
                        top = std::min(top, row);
                        bottom = std::max(bottom, row);
                    }
                }
            }
            if (right >= left) {
                box = { left, top, right - left + 1, bottom - top + 1 };
            }
        }
        // the padding is in pixels of the written picture, whatever the resolution
        const int padding = static_cast<int>(std::round(region.padding));
        box.x -= padding;
        box.y -= padding;
        box.width += 2 * padding;
        box.height += 2 * padding;
        return box;
    }
    //=============================================================================
    bool
    isWholePicture(const PixelBox& box, int width, int height)
    {
        return box.x == 0 && box.y == 0 && box.width == width && box.height == height;
    }
    //=============================================================================
    // The pixels of a box of a picture; the background fills what lies outside it.
    std::vector<unsigned char>
    cropPixels(const std::vector<unsigned char>& rgba, int width, int height, const PixelBox& box,
        const unsigned char background[3])
    {
        std::vector<unsigned char> out(static_cast<size_t>(box.width) * box.height * 4);
        for (int row = 0; row < box.height; ++row) {
            const int sourceRow = box.y + row;
            for (int column = 0; column < box.width; ++column) {
                const int sourceColumn = box.x + column;
                unsigned char* target
                    = out.data() + (static_cast<size_t>(row) * box.width + column) * 4;
                if (sourceRow >= 0 && sourceRow < height && sourceColumn >= 0
                    && sourceColumn < width) {
                    const unsigned char* source
                        = rgba.data() + (static_cast<size_t>(sourceRow) * width + sourceColumn) * 4;
                    std::copy(source, source + 4, target);
                } else {
                    target[0] = background[0];
                    target[1] = background[1];
                    target[2] = background[2];
                    target[3] = 255;
                }
            }
        }
        return out;
    }
    //=============================================================================
    // Moves primitives drawn in surface pixels by (dx, dy).
    void
    translatePrimitives(std::vector<WebDrawPrimitive>& primitives, double dx, double dy)
    {
        for (WebDrawPrimitive& primitive : primitives) {
            primitive.x += dx;
            primitive.y += dy;
            primitive.x1 += dx;
            primitive.y1 += dy;
            primitive.x2 += dx;
            primitive.y2 += dy;
            primitive.anchorX += dx;
            primitive.anchorY += dy;
            for (std::pair<double, double>& point : primitive.points) {
                point.first += dx;
                point.second += dy;
            }
            for (size_t k = 0; k + 1 < primitive.pointCenters.size(); k += 2) {
                primitive.pointCenters[k] += static_cast<float>(dx);
                primitive.pointCenters[k + 1] += static_cast<float>(dy);
            }
            for (size_t k = 0; k + 3 < primitive.rectXYWH.size(); k += 4) {
                primitive.rectXYWH[k] += static_cast<float>(dx);
                primitive.rectXYWH[k + 1] += static_cast<float>(dy);
            }
        }
    }
    //=============================================================================
    // Above this many filled faces (dense contour) a vector <polygon> per face bloats
    // the SVG, so the figure is exported as one picture when a page can draw it.
    constexpr size_t maxVectorFilledPolygons = 2000;
    //=============================================================================
    template <class Writer>
    bool
    atomicVectorExport(const std::wstring& filename, Writer writer)
    {
        const std::filesystem::path target(filename);
        const std::filesystem::path temporary = rasterTemporaryPath(target);
        std::error_code ec;
        std::filesystem::remove(temporary, ec);
        if (!writer(temporary.wstring())) {
            std::filesystem::remove(temporary, ec);
            return false;
        }
        std::string error;
        return replaceFileAtomically(temporary, target, error);
    }
    //=============================================================================
} // namespace
//=============================================================================
void
setExportGraphicsDialogProvider(ExportGraphicsDialogProvider provider)
{
    dialogProvider = provider;
}
//=============================================================================
bool
isSupportedImageFormatExtension(const std::wstring& extension)
{
    std::wstring normalized = extension;
    if (!normalized.empty() && normalized.front() == L'.') {
        normalized.erase(normalized.begin());
    }
    std::transform(normalized.begin(), normalized.end(), normalized.begin(), ::towlower);
    return exportFormats().find(normalized) != exportFormats().end();
}
//=============================================================================
std::wstring
getExportImageFormatAsString(IMAGE_FORMAT format)
{
    switch (format) {
    case PNG_EXPORT:
        return L"png";
    case JPG_EXPORT:
        return L"jpg";
    case GIF_EXPORT:
        return L"gif";
    case TIF_EXPORT:
        return L"tiff";
    case PDF_EXPORT:
        return L"pdf";
    case SVG_EXPORT:
        return L"svg";
    case WEBP_EXPORT:
        return L"webp";
    case BMP_EXPORT:
        return L"bmp";
    case TGA_EXPORT:
        return L"tga";
    case PBM_EXPORT:
        return L"pbm";
    case PGM_EXPORT:
        return L"pgm";
    case PPM_EXPORT:
        return L"ppm";
    case PNM_EXPORT:
        return L"pnm";
    case PCX_EXPORT:
        return L"pcx";
    case EPS_EXPORT:
        return L"eps";
    case EMF_EXPORT:
        return L"emf";
    default:
        return {};
    }
}
//=============================================================================
IMAGE_FORMAT
getExportImageFormatFromString(const std::wstring& extension)
{
    std::wstring normalized = extension;
    if (!normalized.empty() && normalized.front() == L'.') {
        normalized.erase(normalized.begin());
    }
    std::transform(normalized.begin(), normalized.end(), normalized.begin(), ::towlower);
    auto found = exportFormats().find(normalized);
    return found == exportFormats().end() ? ERROR_EXPORT : found->second;
}
//=============================================================================
bool
ExportGraphics(GOFigureHost* host, const std::wstring& filename, IMAGE_FORMAT format)
{
    return ExportGraphicsAtScale(host, filename, format, 150.0 / 96.0);
}
//=============================================================================
// A print at 1200 dpi is 12.5 times the layout; the image stays under a hundred megapixels.
static const double maxExportScale = 16.0;
static const double maxExportPixels = 1e8;
//=============================================================================
bool
ExportGraphicsAtScale(
    GOFigureHost* host, const std::wstring& filename, IMAGE_FORMAT format, double exportScale)
{
    return ExportGraphicsRegionAtScale(host, filename, format, exportScale, {});
}
//=============================================================================
bool
ExportGraphicsRegionAtScale(GOFigureHost* host, const std::wstring& filename, IMAGE_FORMAT format,
    double exportScale, const ExportGraphicsRegion& region)
{
    GOFigure* figure = host ? host->hostFigure() : nullptr;
    if (!figure) {
        return false;
    }
    if (!std::isfinite(exportScale) || exportScale <= 0 || exportScale > maxExportScale) {
        return false;
    }
    const GOFigureHardcopyScope hardcopy(figure);
    const int layoutWidth = figure->getLayoutWidth();
    const int layoutHeight = figure->getLayoutHeight();
    // A size a whole number of pixels stays that number despite float noise in the product.
    const int width = static_cast<int>(std::ceil(layoutWidth * exportScale - 1e-9));
    const int height = static_cast<int>(std::ceil(layoutHeight * exportScale - 1e-9));
    if (width <= 0 || height <= 0
        || static_cast<double>(width) * static_cast<double>(height) > maxExportPixels) {
        return false;
    }
    const int previousWidth = figure->getWidth();
    const int previousHeight = figure->getHeight();
    const double previousScale = figure->getRenderScale();
    // Record at the logical size (scale 1.0) so layout and text metrics stay
    // device-independent. The export DPI is applied later by scaling the primitives.
    figure->setRenderingSize(layoutWidth, layoutHeight, 1.0);
    // With InvertHardcopy on (the default), the background is whitened only when
    // the figure Color is still the default one. An explicitly set Color is kept.
    // The Color is swapped around the paint pass only and restored after it.
    GOColorProperty* figureColor
        = static_cast<GOColorProperty*>(figure->findProperty(GO_COLOR_PROPERTY_NAME_STR, false));
    const bool invertHardcopy
        = figure->stringCheck(GO_INVERT_HARDCOPY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    const bool figureColorIsUserSet = figure->hasChanged(GO_COLOR_PROPERTY_NAME_STR);
    std::vector<double> previousColor;
    // A background given to the export replaces the figure color in any case.
    const bool givenBackground = region.background.size() == 3;
    const bool overrideBackground
        = figureColor && (givenBackground || (invertHardcopy && !figureColorIsUserSet));
    if (overrideBackground) {
        previousColor = figureColor->data();
        figureColor->data(
            givenBackground ? region.background : std::vector<double> { 1.0, 1.0, 1.0 });
    }
    unsigned char background[3] = { 255, 255, 255 };
    if (figureColor && figureColor->data().size() == 3) {
        for (int k = 0; k < 3; ++k) {
            background[k] = static_cast<unsigned char>(
                std::round(std::clamp(figureColor->data()[k], 0.0, 1.0) * 255.0));
        }
    }
    const bool cropped = region.width > 0 || region.tight || region.padding != 0;
    // Restores what the paint pass changed.
    auto restoreFigure = [&]() {
        if (overrideBackground) {
            figureColor->data(previousColor);
        }
        figure->setRenderingSize(previousWidth, previousHeight, previousScale);
    };
    const bool vectorFormat = format == SVG_EXPORT || format == PDF_EXPORT || format == EPS_EXPORT
        || format == EMF_EXPORT;
    if (!vectorFormat) {
        // A raster format is the picture the export page draws.
        const std::wstring rasterFormat = getExportImageFormatAsString(format);
        if (rasterFormat.empty()) {
            restoreFigure();
            return false;
        }
        std::vector<unsigned char> pagePixels;
        const bool pageDrawn = captureWebFigure(
            host, layoutWidth, layoutHeight, exportScale, width, height, pagePixels);
        restoreFigure();
        if (!pageDrawn) {
            figurePictureUnavailable();
        }
        if (cropped) {
            const PixelBox box
                = exportCrop(pagePixels, width, height, region, exportScale, background);
            if (!isWholePicture(box, width, height) && box.width > 0 && box.height > 0) {
                return rasterFileFromRgba(cropPixels(pagePixels, width, height, box, background),
                    box.width, box.height, filename, rasterFormat);
            }
        }
        return rasterFileFromRgba(pagePixels, width, height, filename, rasterFormat);
    }
    // The part kept, found on a picture at the layout size.
    PixelBox kept { 0, 0, layoutWidth, layoutHeight };
    if (cropped) {
        std::vector<unsigned char> layoutPixels;
        if (region.tight
            && !captureWebFigure(
                host, layoutWidth, layoutHeight, 1.0, layoutWidth, layoutHeight, layoutPixels)) {
            restoreFigure();
            figurePictureUnavailable();
        }
        kept = exportCrop(layoutPixels, layoutWidth, layoutHeight, region, 1.0, background);
    }
    const double pageScale = region.figurePage ? 1.0 : exportScale;
    const int pageWidth = static_cast<int>(std::ceil(kept.width * pageScale - 1e-9));
    const int pageHeight = static_cast<int>(std::ceil(kept.height * pageScale - 1e-9));
    const double shiftX = -kept.x * pageScale;
    const double shiftY = -kept.y * pageScale;
    if (pageWidth <= 0 || pageHeight <= 0) {
        restoreFigure();
        return false;
    }
    // A vector format records the figure. What the GPU draws and the controls have no
    // vector form: the export page draws their picture.
    RenderWeb recorder(0, 0, layoutWidth, layoutHeight);
    recorder.setFlatPatchesAsPolygons(true);
    figure->paintMe(recorder);
    recorder.flush3d();
    const bool gpuScene = !recorder.webglMeshes().empty() || !recorder.surfaceGrids().empty();
    // A figure that shows controls is one picture, and so is a PDF page with a scene.
    // A flat figure without controls stays vector.
    const bool controlsShown = isUiFigure(figure) || !recorder.controls().empty();
    const bool pictureRequired = gpuScene || controlsShown || region.picture;
    // A flat figure with too many filled faces is one picture when a page can draw it.
    const bool denseFigure = !pictureRequired && format == SVG_EXPORT
        && filledPolygonCount(recorder.primitives()) > maxVectorFilledPolygons;
    // a page format holds the picture of the whole figure, not the scene alone
    const bool pageFormat = format == PDF_EXPORT || format == EPS_EXPORT || format == EMF_EXPORT;
    const bool onePicture = controlsShown || denseFigure || region.picture || pageFormat;
    std::string picture;
    const bool pictureDrawn = (pictureRequired || denseFigure)
        && captureWebFigurePng(
            host, layoutWidth, layoutHeight, exportScale, width, height, picture, !onePicture);
    restoreFigure();
    if (pictureDrawn) {
        WebDrawPrimitive image;
        image.kind = "image";
        image.x = 0;
        image.y = 0;
        image.w = width * pageScale / exportScale;
        image.h = height * pageScale / exportScale;
        image.image = "data:image/png;base64," + picture;
        std::vector<WebDrawPrimitive> page = (pageFormat || onePicture)
            ? std::vector<WebDrawPrimitive> { image }
            : primitivesAroundScene(recorder, pageScale, image);
        translatePrimitives(page, shiftX, shiftY);
        return atomicVectorExport(filename, [&](const std::wstring& temporary) {
            return writeVectorPage(
                page, pageWidth, pageHeight, temporary, format, pageScale, region);
        });
    }
    if (pictureRequired) {
        figurePictureUnavailable();
    }
    std::vector<WebDrawPrimitive> primitives
        = scalePrimitivesToSurface(recorder.primitives(), pageScale);
    translatePrimitives(primitives, shiftX, shiftY);
    return atomicVectorExport(filename, [&](const std::wstring& temporary) {
        return writeVectorPage(
            primitives, pageWidth, pageHeight, temporary, format, pageScale, region);
    });
}
//=============================================================================
bool
ExportGraphicsGUI(GOFigureHost* host)
{
    return dialogProvider != nullptr && dialogProvider(host);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
extern "C" NLSGRAPHICS_IO_IMPEXP bool
ExportGraphicsGUI(void* host)
{
    return Nelson::ExportGraphicsGUI(static_cast<Nelson::GOFigureHost*>(host));
}
//=============================================================================
extern "C" NLSGRAPHICS_IO_IMPEXP bool
nlsWebGuiSaveFigure(int64_t handle, const char* path)
{
    if (!path) {
        return false;
    }
    Nelson::GOFigureHost* host = Nelson::getFigure(static_cast<Nelson::int64>(handle));
    if (!host) {
        return false;
    }
    std::wstring filename = Nelson::utf8_to_wstring(path);
    Nelson::FileSystemWrapper::Path output(filename);
    if (output.has_parent_path() && !output.parent_path().is_directory()) {
        return false;
    }
    Nelson::IMAGE_FORMAT format = Nelson::PNG_EXPORT;
    if (output.has_extension()) {
        format = Nelson::getExportImageFormatFromString(output.extension().wstring());
        if (format == Nelson::ERROR_EXPORT) {
            return false;
        }
    } else {
        filename += L".png";
    }
    return Nelson::ExportGraphics(host, filename, format);
}
//=============================================================================
