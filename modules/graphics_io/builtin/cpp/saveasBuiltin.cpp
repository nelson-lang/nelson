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
#include <cwctype>
#include "saveasBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "ExportGraphics.hpp"
#include "GOHelpers.hpp"
#include "GOFiguresManager.hpp"
#include "FileSystemWrapper.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// Write a figure to a self-contained interactive HTML file through the figure
// plumbing macro. The page inlines the client-only replayer and the figure
// scene, so it opens offline with no engine and no server.
static ArrayOfVector
saveAsHtml(Evaluator* eval, const ArrayOf& figure, const std::wstring& filename)
{
    FunctionDefPtr fn = nullptr;
    if (!eval->lookupFunction("nelson.graphics.internal.saveFigureHtml", fn) || !fn) {
        Error(L"Nelson:saveas:htmlUnavailable",
            L"HTML figure export is unavailable (replayer plumbing not found).");
    }
    ArrayOfVector inputs;
    inputs << figure;
    inputs << ArrayOf::characterArray(filename);
    fn->evaluateFunction(eval, inputs, 0);
    return {};
}
//=============================================================================
ArrayOfVector
GraphicsIoGateway::saveasBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 2, 3);
    nargoutcheck(nLhs, 0, 0);

    GOFigureHost* f = nullptr;
    if (argIn[0].isGraphicsObject()) {
        int64 handle = argIn[0].asGraphicsObjectScalar();
        f = findGOWindows(handle);
    } else {
        int64 fignum = argIn[0].asInt64Scalar();
        if ((fignum <= 0) || (fignum > MAX_FIGS)) {
            Error("Nelson:saveas:invalidFigure",
                "figure number is out of range - it must be between 1 and 2147483647.");
        }
        f = getHandleWindow(fignum);
    }
    if (!f) {
        Error(L"Nelson:saveas:invalidHandle", L"Invalid handle.");
    }
    std::wstring filename = argIn[1].asWideString();
    FileSystemWrapper::Path p(filename);
    // a bare file name is written in the current folder
    if (!p.parent_path().empty() && !p.parent_path().is_directory()) {
        Error(L"Nelson:saveas:cannotWriteFile", L"Parent directory does not exist: %s",
            p.parent_path().generic_wstring());
    }
    // The effective format is the third argument when given, else the extension.
    // An html/htm target is written as a self-contained interactive page rather
    // than a raster or vector image.
    std::wstring formatToken;
    if (argIn.size() == 3) {
        formatToken = argIn[2].asWideString();
    } else if (p.has_extension()) {
        formatToken = p.extension().wstring();
        formatToken.erase(0, 1);
    }
    std::transform(formatToken.begin(), formatToken.end(), formatToken.begin(),
        [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
    if (formatToken == L"html" || formatToken == L"htm") {
        std::wstring currentExt;
        if (p.has_extension()) {
            currentExt = p.extension().wstring();
            currentExt.erase(0, 1);
            std::transform(currentExt.begin(), currentExt.end(), currentExt.begin(),
                [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
        }
        if (currentExt != L"html" && currentExt != L"htm") {
            filename = filename + L".html";
        }
        return saveAsHtml(eval, argIn[0], filename);
    }
    IMAGE_FORMAT formatForced;
    if (p.has_extension()) {
        std::wstring pathExtension = p.extension().wstring();
        pathExtension.erase(0, 1);
        if (argIn.size() == 3) {
            std::wstring param3 = argIn[2].asWideString();
            if (!isSupportedImageFormatExtension(param3)) {
                Error(L"Nelson:saveas:badFormat", L"Unsupported format:%s", param3);
            }
            formatForced = getExportImageFormatFromString(param3);
        } else {
            if (!isSupportedImageFormatExtension(pathExtension)) {
                Error(L"Nelson:saveas:badFormat", L"Unsupported format:%s", pathExtension);
            }
            formatForced = getExportImageFormatFromString(pathExtension);
        }
    } else {
        if (argIn.size() == 3) {
            std::wstring param3 = argIn[2].asWideString();
            if (!isSupportedImageFormatExtension(param3)) {
                Error(L"Nelson:saveas:badFormat", L"Unsupported format:%s", param3);
            }
            formatForced = getExportImageFormatFromString(param3);
        } else {
            formatForced = IMAGE_FORMAT::PNG_EXPORT;
        }
        filename = filename + L"." + getExportImageFormatAsString(formatForced);
        p = filename;
    }
    bool saved = false;
    if (formatForced == EPS_EXPORT) {
        // an EPS file is cut to what is drawn; 'eps' is black and white, 'epsc' in color
        ExportGraphicsRegion region;
        region.tight = true;
        region.colorMode = formatToken == L"epsc" ? L"rgb" : L"bw";
        saved = ExportGraphicsRegionAtScale(f, filename, formatForced, 150.0 / 96.0, region);
    } else {
        saved = ExportGraphics(f, filename, formatForced);
    }
    if (!saved) {
        Error(L"Nelson:saveas:saveFailed", L"Impossible to save image.");
    }
    if (!p.is_regular_file()) {
        Error(L"Nelson:saveas:filename", L"Impossible to save image.");
    }
    return retval;
}
//=============================================================================
// nelson.graphics.internal.webExportGraphics(fig, filename, scale [, format [, name, value, ...]]):
// the names are Region ([x y width height] in layout pixels from the top-left corner), Tight,
// Padding (layout pixels), Background ([r g b]), Picture, ColorMode of an EPS file ('rgb',
// 'gray' or 'bw') and FigurePage (the page of a vector file in figure pixels, the scale being
// the resolution of its picture).
ArrayOfVector
GraphicsIoGateway::webExportGraphicsBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3);
    nargoutcheck(nLhs, 0, 0);
    if (argIn.size() > 4 && (argIn.size() - 4) % 2 != 0) {
        Error(L"Nelson:graphics:wrongNumberOfInputs", L"Wrong number of input arguments.");
    }
    const auto handle = argIn[0].asGraphicsObjectScalar();
    auto* figure = findGOWindows(handle);
    const auto filename = argIn[1].asWideString();
    const FileSystemWrapper::Path path(filename);
    // The format is the fourth argument when given and not empty, else the extension.
    std::wstring formatName = path.extension().wstring();
    if (argIn.size() >= 4 && !argIn[3].isEmpty()) {
        formatName = argIn[3].asWideString();
    }
    const auto format = getExportImageFormatFromString(formatName);
    if (!figure || !path.parent_path().is_directory() || format == ERROR_EXPORT) {
        Error(L"Nelson:graphics:invalidExport", L"Valid figure and export format expected.");
    }
    ExportGraphicsRegion region;
    for (size_t k = 4; k + 1 < argIn.size(); k += 2) {
        const std::wstring name = argIn[k].asWideString();
        const ArrayOf& value = argIn[k + 1];
        if (name == L"Region") {
            std::vector<double> box;
            ArrayOf asDouble(value);
            asDouble.promoteType(NLS_DOUBLE);
            if (asDouble.elementCount() != 4) {
                Error(L"Nelson:graphics:invalidExport", L"Region must be [x y width height].");
            }
            const double* values = static_cast<const double*>(asDouble.dataPointer());
            region.x = values[0];
            region.y = values[1];
            region.width = values[2];
            region.height = values[3];
        } else if (name == L"Tight") {
            region.tight = value.asLogicalScalar();
        } else if (name == L"Padding") {
            region.padding = value.asDoubleScalar();
        } else if (name == L"Background") {
            ArrayOf asDouble(value);
            asDouble.promoteType(NLS_DOUBLE);
            if (asDouble.elementCount() != 3) {
                Error(L"Nelson:graphics:invalidExport", L"Background must be [r g b].");
            }
            const double* values = static_cast<const double*>(asDouble.dataPointer());
            region.background.assign(values, values + 3);
        } else if (name == L"Picture") {
            region.picture = value.asLogicalScalar();
        } else if (name == L"FigurePage") {
            region.figurePage = value.asLogicalScalar();
        } else if (name == L"ColorMode") {
            region.colorMode = value.asWideString();
            if (region.colorMode != L"rgb" && region.colorMode != L"gray"
                && region.colorMode != L"bw") {
                Error(
                    L"Nelson:graphics:invalidExport", L"ColorMode must be 'rgb', 'gray' or 'bw'.");
            }
        } else {
            Error(L"Nelson:graphics:invalidExport", L"Unknown export option: %s", name);
        }
    }
    if (!ExportGraphicsRegionAtScale(figure, filename, format, argIn[2].asDoubleScalar(), region)) {
        Error(L"Nelson:graphics:exportFailed", L"Cannot export figure.");
    }
    return {};
}
//=============================================================================
