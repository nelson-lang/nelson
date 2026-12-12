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
#include <string>
#include <vector>
#include "nlsGraphics_io_exports.h"
#include "GOFigureHost.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
enum IMAGE_FORMAT
{
    PNG_EXPORT = 0,
    JPG_EXPORT,
    GIF_EXPORT,
    TIF_EXPORT,
    PDF_EXPORT,
    PS_EXPORT,
    EPS_EXPORT,
    SVG_EXPORT,
    WEBP_EXPORT,
    BMP_EXPORT,
    TGA_EXPORT,
    PBM_EXPORT,
    PGM_EXPORT,
    PPM_EXPORT,
    PNM_EXPORT,
    PCX_EXPORT,
    EMF_EXPORT,
    ERROR_EXPORT
};
//=============================================================================
using ExportGraphicsDialogProvider = bool (*)(GOFigureHost*);
NLSGRAPHICS_IO_IMPEXP void
setExportGraphicsDialogProvider(ExportGraphicsDialogProvider provider);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP bool
isSupportedImageFormatExtension(const std::wstring& extension);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP IMAGE_FORMAT
getExportImageFormatFromString(const std::wstring& extension);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP std::wstring
getExportImageFormatAsString(IMAGE_FORMAT exportFormat);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP bool
ExportGraphics(GOFigureHost* f, const std::wstring& filename, IMAGE_FORMAT exportFormat);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP bool
ExportGraphicsAtScale(
    GOFigureHost* f, const std::wstring& filename, IMAGE_FORMAT exportFormat, double exportScale);
//=============================================================================
// Part of a figure to export, in layout pixels from its top-left corner.
struct ExportGraphicsRegion
{
    // Searched area; a width of zero keeps the whole figure.
    double x = 0;
    double y = 0;
    double width = 0;
    double height = 0;
    // Cuts to what is drawn in the area, then adds the padding around it, in pixels of the
    // written picture.
    bool tight = false;
    double padding = 0;
    // Painted instead of the figure color; empty keeps it.
    std::vector<double> background;
    // A vector format holds one picture of the figure.
    bool picture = false;
    // Colors of an EPS file: 'rgb', 'gray' or 'bw' (black lines and texts, gray fills).
    std::wstring colorMode = L"rgb";
    // The page of a vector format measures the figure in its own pixels whatever the scale:
    // the scale is then the resolution of the picture it holds.
    bool figurePage = false;
};
//=============================================================================
NLSGRAPHICS_IO_IMPEXP bool
ExportGraphicsRegionAtScale(GOFigureHost* f, const std::wstring& filename,
    IMAGE_FORMAT exportFormat, double exportScale, const ExportGraphicsRegion& region);
//=============================================================================
NLSGRAPHICS_IO_IMPEXP bool
ExportGraphicsGUI(GOFigureHost* f);
//=============================================================================
} // namespace Nelson
//=============================================================================
extern "C"
{
    NLSGRAPHICS_IO_IMPEXP bool
    ExportGraphicsGUI(void* f);
};
//=============================================================================
