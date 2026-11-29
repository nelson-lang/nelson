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
#include <array>
#include <cstddef>
#include <cstdint>
#include <string>
//=============================================================================
namespace Nelson {
//=============================================================================
std::string
webFigureBase64Encode(const void* data, size_t byteCount);
//=============================================================================
// Raw buffers of one binary figure frame, each stored at a 4-byte aligned offset.
class WebFigureFramePayload
{
public:
    // Appends a buffer and returns its {offset, byte length} inside the payload.
    std::array<uint64_t, 2>
    add(const void* data, size_t byteCount);
    // Builds the frame: magic, header length, JSON header padded to 4 bytes, payload.
    std::string
    assemble(const std::string& headerJson) const;

private:
    std::string m_bytes;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
