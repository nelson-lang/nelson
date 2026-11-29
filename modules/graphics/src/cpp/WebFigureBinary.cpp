//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "WebFigureBinary.hpp"
#include <cstdint>
#include <cstring>
//=============================================================================
namespace Nelson {
//=============================================================================
std::string
webFigureBase64Encode(const void* data, size_t byteCount)
{
    static constexpr char alphabet[]
        = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    const auto* bytes = static_cast<const uint8_t*>(data);
    std::string encoded;
    encoded.reserve(((byteCount + 2) / 3) * 4);
    size_t index = 0;
    while (index + 2 < byteCount) {
        const uint32_t value = (static_cast<uint32_t>(bytes[index]) << 16)
            | (static_cast<uint32_t>(bytes[index + 1]) << 8)
            | static_cast<uint32_t>(bytes[index + 2]);
        encoded.push_back(alphabet[(value >> 18) & 0x3F]);
        encoded.push_back(alphabet[(value >> 12) & 0x3F]);
        encoded.push_back(alphabet[(value >> 6) & 0x3F]);
        encoded.push_back(alphabet[value & 0x3F]);
        index += 3;
    }
    if (index < byteCount) {
        uint32_t value = static_cast<uint32_t>(bytes[index]) << 16;
        const bool hasSecondByte = (index + 1 < byteCount);
        if (hasSecondByte) {
            value |= static_cast<uint32_t>(bytes[index + 1]) << 8;
        }
        encoded.push_back(alphabet[(value >> 18) & 0x3F]);
        encoded.push_back(alphabet[(value >> 12) & 0x3F]);
        encoded.push_back(hasSecondByte ? alphabet[(value >> 6) & 0x3F] : '=');
        encoded.push_back('=');
    }
    return encoded;
}
//=============================================================================
std::array<uint64_t, 2>
WebFigureFramePayload::add(const void* data, size_t byteCount)
{
    m_bytes.resize((m_bytes.size() + 3) & ~static_cast<size_t>(3), '\0');
    const uint64_t offset = m_bytes.size();
    if (data != nullptr && byteCount > 0) {
        m_bytes.append(static_cast<const char*>(data), byteCount);
    }
    return { offset, static_cast<uint64_t>(byteCount) };
}
//=============================================================================
std::string
WebFigureFramePayload::assemble(const std::string& headerJson) const
{
    const size_t headerLength = (headerJson.size() + 3) & ~static_cast<size_t>(3);
    const uint32_t storedLength = static_cast<uint32_t>(headerLength);
    std::string frame;
    frame.reserve(8 + headerLength + m_bytes.size());
    frame.append("NFB1", 4);
    frame.append(reinterpret_cast<const char*>(&storedLength), sizeof(storedLength));
    frame.append(headerJson);
    frame.append(headerLength - headerJson.size(), ' ');
    frame.append(m_bytes);
    return frame;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
