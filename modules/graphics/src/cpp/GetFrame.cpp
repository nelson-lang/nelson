//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include "GetFrame.hpp"
#include "GOFigureHost.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GraphicsEnvironment.hpp"
#include "UnitsConversionHelpers.hpp"
#include "WebFigureCapture.hpp"
#include <algorithm>
#include <cmath>
//=============================================================================
namespace Nelson {
//=============================================================================
static ArrayOf
rgbaToArrayOf(const std::vector<unsigned char>& rgba, int width, int height);
static bool
pageGetFrame(GOFigureHost* f, ArrayOf& result);
//=============================================================================
static bool
figurePositionPixelSize(GOFigure* fig, int& width, int& height)
{
    if (fig == nullptr) {
        return false;
    }
    std::vector<double> position = fig->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (position.size() < 4) {
        return false;
    }
    int screenWidth = 0;
    int screenHeight = 0;
    GraphicsEnvironment::currentScreenResolution(screenWidth, screenHeight);
    std::vector<double> pixels = convertUnitsVector(
        fig->findStringProperty(GO_UNITS_PROPERTY_NAME_STR), GO_PROPERTY_VALUE_PIXELS_STR,
        position[0], position[1], position[2], position[3], screenWidth, screenHeight);
    if (pixels.size() < 4 || pixels[2] <= 0 || pixels[3] <= 0) {
        return false;
    }
    width = static_cast<int>(std::lround(pixels[2]));
    height = static_cast<int>(std::lround(pixels[3]));
    return width > 0 && height > 0;
}
//=============================================================================
ArrayOf
GetFrame(GOFigureHost* f, bool rawOpenGL)
{

    if (!f) {
        return ArrayOf();
    }
    if (GOFigure* fig = f->hostFigure(); fig != nullptr) {
        fig->updateState();
    }
    if (f->isHeadlessHost()) {
        ArrayOf result;
        // A host with pages draws the frame as the screen shows it.
        if (pageGetFrame(f, result)) {
            return result;
        }
        // No other renderer stands in for the page.
        figurePictureUnavailable();
    }
    std::vector<unsigned char> rgba;
    int width = 0;
    int height = 0;
    if (!f->grabHostFrameRGBA(rawOpenGL, rgba, width, height)) {
        return ArrayOf();
    }
    return rgbaToArrayOf(rgba, width, height);
}
//=============================================================================
ArrayOf
rgbaToArrayOf(const std::vector<unsigned char>& rgba, int width, int height)
{
    std::vector<indexType> dimsAsVector;
    dimsAsVector.reserve(3);
    dimsAsVector.push_back(height);
    dimsAsVector.push_back(width);
    dimsAsVector.push_back(3);
    Dimensions dimsA(dimsAsVector);
    uint8* ptrA = (uint8*)ArrayOf::allocateArrayOf(NLS_UINT8, dimsA.elementCount());
    ArrayOf A = ArrayOf(NLS_UINT8, dimsA, ptrA);

    int nbElements = height * width;
    OMP_PARALLEL_FOR_LOOP(nbElements)
    for (int index = 0; index < nbElements; index++) {
        int row = index % height;
        int col = index / height;
        const unsigned char* px = rgba.data() + ((size_t)row * width + col) * 4;
        ptrA[index] = px[0];
        ptrA[index + height * width] = px[1];
        ptrA[index + 2 * height * width] = px[2];
    }
    return A;
}
//=============================================================================
// Captures the frame through the export page, which draws it with the code of the screen.
static bool
pageGetFrame(GOFigureHost* f, ArrayOf& result)
{
    GOFigure* fig = f->hostFigure();
    int layoutWidth = 0;
    int layoutHeight = 0;
    if (fig == nullptr || !figurePositionPixelSize(fig, layoutWidth, layoutHeight)) {
        return false;
    }
    double ratio = 1.0;
    if (figureFrameAtDeviceResolution(fig)) {
        ratio
            = std::max(1.0, fig->findScalarDoubleProperty(GO_DEVICE_PIXEL_RATIO_PROPERTY_NAME_STR));
    }
    const int width = static_cast<int>(std::lround(layoutWidth * ratio));
    const int height = static_cast<int>(std::lround(layoutHeight * ratio));
    std::vector<unsigned char> rgba;
    if (!captureWebFigure(f, layoutWidth, layoutHeight, ratio, width, height, rgba)) {
        return false;
    }
    result = rgbaToArrayOf(rgba, width, height);
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
