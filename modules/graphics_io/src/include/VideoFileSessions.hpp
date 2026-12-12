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
#include <memory>
#include "VideoFile.hpp"
#include "nlsGraphics_io_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// The video files open in Nelson, by identifier: 0 is never used.
class NLSGRAPHICS_IO_IMPEXP VideoFileSessions
{
public:
    static uint64_t
    addWriter(std::unique_ptr<VideoFileWriter> writer);
    static VideoFileWriter*
    writer(uint64_t id);
    static bool
    closeWriter(uint64_t id, std::string& error);
    static uint64_t
    addReader(std::unique_ptr<VideoFileReader> reader);
    static VideoFileReader*
    reader(uint64_t id);
    static void
    closeReader(uint64_t id);
};
//=============================================================================
} // namespace Nelson
//=============================================================================
