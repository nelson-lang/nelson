//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "VideoFile.hpp"
#include "VideoFramePixels.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
bool
VideoFileWriter::writePlanarFrame(
    const uint8_t* planes, int width, int height, int channels, std::string& error)
{
    rows.resize(static_cast<size_t>(width) * height * channels);
    planesToRows(planes, height, width, channels, rows.data());
    return writeFrame(rows.data(), width, height, error);
}
//=============================================================================
bool
VideoFileReader::readPlanarFrame(size_t index, uint8_t* planes, std::string& error)
{
    int channels = 0;
    if (!readFrame(index, rows, channels, error)) {
        return false;
    }
    rowsToPlanes(rows.data(), info().height, info().width, channels, planes);
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
