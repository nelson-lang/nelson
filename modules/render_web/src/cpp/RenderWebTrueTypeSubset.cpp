//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "RenderWebTrueTypeSubset.hpp"
#include <algorithm>
#include <cctype>
#include <cstdint>
#include <cstring>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    struct TableRecord
    {
        uint32_t offset = 0;
        uint32_t length = 0;
    };
    //=============================================================================
    uint16_t
    readU16(const std::vector<unsigned char>& bytes, size_t at)
    {
        return at + 2 <= bytes.size() ? static_cast<uint16_t>((bytes[at] << 8) | bytes[at + 1]) : 0;
    }
    //=============================================================================
    int16_t
    readS16(const std::vector<unsigned char>& bytes, size_t at)
    {
        return static_cast<int16_t>(readU16(bytes, at));
    }
    //=============================================================================
    uint32_t
    readU32(const std::vector<unsigned char>& bytes, size_t at)
    {
        return (static_cast<uint32_t>(readU16(bytes, at)) << 16) | readU16(bytes, at + 2);
    }
    //=============================================================================
    void
    writeU16(std::vector<unsigned char>& bytes, uint16_t value)
    {
        bytes.push_back(static_cast<unsigned char>(value >> 8));
        bytes.push_back(static_cast<unsigned char>(value & 0xFF));
    }
    //=============================================================================
    void
    writeU32(std::vector<unsigned char>& bytes, uint32_t value)
    {
        writeU16(bytes, static_cast<uint16_t>(value >> 16));
        writeU16(bytes, static_cast<uint16_t>(value & 0xFFFF));
    }
    //=============================================================================
    void
    putU32(std::vector<unsigned char>& bytes, size_t at, uint32_t value)
    {
        bytes[at] = static_cast<unsigned char>(value >> 24);
        bytes[at + 1] = static_cast<unsigned char>((value >> 16) & 0xFF);
        bytes[at + 2] = static_cast<unsigned char>((value >> 8) & 0xFF);
        bytes[at + 3] = static_cast<unsigned char>(value & 0xFF);
    }
    //=============================================================================
    uint32_t
    tableChecksum(const std::vector<unsigned char>& data)
    {
        uint32_t sum = 0;
        for (size_t at = 0; at < data.size(); at += 4) {
            uint32_t word = 0;
            for (size_t k = 0; k < 4; ++k) {
                word = (word << 8) | (at + k < data.size() ? data[at + k] : 0);
            }
            sum += word;
        }
        return sum;
    }
    //=============================================================================
    std::vector<unsigned char>
    tableBytes(const std::vector<unsigned char>& bytes, const TableRecord& table)
    {
        if (static_cast<size_t>(table.offset) + table.length > bytes.size()) {
            return {};
        }
        return std::vector<unsigned char>(
            bytes.begin() + table.offset, bytes.begin() + table.offset + table.length);
    }
    //=============================================================================
    // The PostScript name of the face (name 6), letters, digits and hyphens only.
    std::string
    postScriptName(const std::vector<unsigned char>& name)
    {
        const size_t count = readU16(name, 2);
        const size_t strings = readU16(name, 4);
        std::string found;
        for (size_t k = 0; k < count && found.empty(); ++k) {
            const size_t record = 6 + k * 12;
            const uint16_t platform = readU16(name, record);
            const uint16_t nameId = readU16(name, record + 6);
            const size_t length = readU16(name, record + 8);
            const size_t start = strings + readU16(name, record + 10);
            if (nameId != 6 || start + length > name.size()) {
                continue;
            }
            // two bytes per character on Windows and in Unicode, one on Macintosh
            const size_t step = platform == 1 ? 1 : 2;
            for (size_t at = start + step - 1; at < start + length; at += step) {
                const char character = static_cast<char>(name[at]);
                if (std::isalnum(static_cast<unsigned char>(character)) || character == '-') {
                    found += character;
                }
            }
        }
        return found;
    }
    //=============================================================================
    // The glyphs a composite glyph is made of.
    void
    componentGlyphs(const std::vector<unsigned char>& glyph, std::vector<int>& components)
    {
        size_t at = 10;
        uint16_t flags = 0;
        do {
            if (at + 4 > glyph.size()) {
                return;
            }
            flags = readU16(glyph, at);
            components.push_back(readU16(glyph, at + 2));
            at += 4 + ((flags & 0x0001) ? 4 : 2);
            if (flags & 0x0008) {
                at += 2;
            } else if (flags & 0x0040) {
                at += 4;
            } else if (flags & 0x0080) {
                at += 8;
            }
        } while (flags & 0x0020);
    }
    //=============================================================================
} // namespace
//=============================================================================
bool
subsetTrueType(const std::vector<unsigned char>& bytes, int faceOffset, const std::set<int>& glyphs,
    TrueTypeSubset& subset)
{
    const size_t face = static_cast<size_t>(std::max(0, faceOffset));
    const size_t tableCount = readU16(bytes, face + 4);
    std::map<std::string, TableRecord> tables;
    for (size_t k = 0; k < tableCount; ++k) {
        const size_t record = face + 12 + k * 16;
        if (record + 16 > bytes.size()) {
            return false;
        }
        const std::string tag(reinterpret_cast<const char*>(bytes.data() + record), 4);
        tables[tag] = { readU32(bytes, record + 8), readU32(bytes, record + 12) };
    }
    for (const char* required : { "head", "hhea", "maxp", "hmtx", "loca", "glyf" }) {
        if (tables.find(required) == tables.end()) {
            return false;
        }
    }
    // a face its licence keeps out of documents, or lets in as bitmaps only, is not embedded
    auto license = tables.find("OS/2");
    if (license != tables.end()) {
        const uint16_t fsType = readU16(bytes, license->second.offset + 8);
        if ((fsType & 0x000F) == 0x0002 || (fsType & 0x0200) != 0) {
            return false;
        }
    }
    std::vector<unsigned char> head = tableBytes(bytes, tables["head"]);
    const std::vector<unsigned char> hhea = tableBytes(bytes, tables["hhea"]);
    const std::vector<unsigned char> maxp = tableBytes(bytes, tables["maxp"]);
    const std::vector<unsigned char> hmtx = tableBytes(bytes, tables["hmtx"]);
    const std::vector<unsigned char> loca = tableBytes(bytes, tables["loca"]);
    const std::vector<unsigned char> glyf = tableBytes(bytes, tables["glyf"]);
    if (head.size() < 54 || hhea.size() < 36 || maxp.size() < 6) {
        return false;
    }
    const size_t glyphCount = readU16(maxp, 4);
    const bool longOffsets = readS16(head, 50) != 0;
    auto glyphRange = [&](size_t glyph, size_t& start, size_t& end) {
        if (glyph >= glyphCount) {
            start = end = 0;
            return;
        }
        start = longOffsets ? readU32(loca, glyph * 4) : readU16(loca, glyph * 2) * 2u;
        end = longOffsets ? readU32(loca, glyph * 4 + 4) : readU16(loca, glyph * 2 + 2) * 2u;
        if (end < start || end > glyf.size()) {
            start = end = 0;
        }
    };
    // the glyphs kept: those given, .notdef and the parts of the composite ones
    std::set<int> kept = { 0 };
    std::vector<int> pending(glyphs.begin(), glyphs.end());
    while (!pending.empty()) {
        const int glyph = pending.back();
        pending.pop_back();
        if (glyph < 0 || static_cast<size_t>(glyph) >= glyphCount || !kept.insert(glyph).second) {
            continue;
        }
        size_t start = 0;
        size_t end = 0;
        glyphRange(glyph, start, end);
        if (end - start >= 10 && readS16(glyf, start) < 0) {
            componentGlyphs(
                std::vector<unsigned char>(glyf.begin() + start, glyf.begin() + end), pending);
        }
    }
    std::vector<unsigned char> newGlyf;
    std::vector<unsigned char> newLoca;
    for (size_t glyph = 0; glyph < glyphCount; ++glyph) {
        writeU32(newLoca, static_cast<uint32_t>(newGlyf.size()));
        size_t start = 0;
        size_t end = 0;
        if (kept.count(static_cast<int>(glyph)) != 0) {
            glyphRange(glyph, start, end);
            newGlyf.insert(newGlyf.end(), glyf.begin() + start, glyf.begin() + end);
            while (newGlyf.size() % 4 != 0) {
                newGlyf.push_back(0);
            }
        }
    }
    writeU32(newLoca, static_cast<uint32_t>(newGlyf.size()));
    // the metrics of the glyphs left out are zero, which compresses to nothing
    const size_t metricCount = std::max<size_t>(1, readU16(hhea, 34));
    std::vector<unsigned char> newHmtx(hmtx.size(), 0);
    for (int glyph : kept) {
        const size_t at = static_cast<size_t>(glyph) < metricCount
            ? static_cast<size_t>(glyph) * 4
            : metricCount * 4 + (static_cast<size_t>(glyph) - metricCount) * 2;
        const size_t length = static_cast<size_t>(glyph) < metricCount ? 4 : 2;
        for (size_t k = at; k < at + length && k < hmtx.size(); ++k) {
            newHmtx[k] = hmtx[k];
        }
    }
    // the advance of the last full metric serves the glyphs after it
    for (size_t k = (metricCount - 1) * 4; k < metricCount * 4 - 2 && k < hmtx.size(); ++k) {
        newHmtx[k] = hmtx[k];
    }
    // long offsets in the new loca, the file checksum set below
    head[50] = 0;
    head[51] = 1;
    putU32(head, 8, 0);
    std::map<std::string, std::vector<unsigned char>> written
        = { { "head", head }, { "hhea", hhea }, { "maxp", maxp }, { "hmtx", newHmtx },
              { "loca", newLoca }, { "glyf", newGlyf } };
    // the hinting programs are left out: a document is drawn at any scale
    std::vector<unsigned char>& file = subset.file;
    file.clear();
    const auto count = static_cast<uint16_t>(written.size());
    uint16_t power = 1;
    uint16_t log2 = 0;
    while (power * 2 <= count) {
        power *= 2;
        ++log2;
    }
    writeU32(file, 0x00010000);
    writeU16(file, count);
    writeU16(file, static_cast<uint16_t>(power * 16));
    writeU16(file, log2);
    writeU16(file, static_cast<uint16_t>(count * 16 - power * 16));
    size_t offset = 12 + written.size() * 16;
    size_t headOffset = 0;
    for (const auto& [tag, data] : written) {
        file.insert(file.end(), tag.begin(), tag.end());
        writeU32(file, tableChecksum(data));
        writeU32(file, static_cast<uint32_t>(offset));
        writeU32(file, static_cast<uint32_t>(data.size()));
        if (tag == "head") {
            headOffset = offset;
        }
        offset += (data.size() + 3) / 4 * 4;
    }
    for (const auto& [tag, data] : written) {
        file.insert(file.end(), data.begin(), data.end());
        while (file.size() % 4 != 0) {
            file.push_back(0);
        }
    }
    putU32(file, headOffset + 8, 0xB1B0AFBAu - tableChecksum(file));
    // what the font descriptor of the PDF file gives
    subset.unitsPerEm = std::max<int>(16, readU16(head, 18));
    for (int k = 0; k < 4; ++k) {
        subset.box[k] = readS16(head, 36 + 2 * k);
    }
    subset.ascent = readS16(hhea, 4);
    subset.descent = readS16(hhea, 6);
    subset.capHeight = subset.ascent;
    auto os2 = tables.find("OS/2");
    if (os2 != tables.end()) {
        const std::vector<unsigned char> table = tableBytes(bytes, os2->second);
        if (readU16(table, 0) >= 2 && table.size() >= 90) {
            subset.capHeight = readS16(table, 88);
        }
    }
    auto post = tables.find("post");
    if (post != tables.end()) {
        const std::vector<unsigned char> table = tableBytes(bytes, post->second);
        subset.italicAngle = static_cast<int32_t>(readU32(table, 4)) / 65536.;
        subset.fixedPitch = readU32(table, 12) != 0;
    }
    auto name = tables.find("name");
    if (name != tables.end()) {
        subset.postScriptName = postScriptName(tableBytes(bytes, name->second));
    }
    subset.advances.clear();
    for (int glyph : kept) {
        const size_t metric = std::min(static_cast<size_t>(glyph), metricCount - 1);
        subset.advances[glyph] = readU16(hmtx, metric * 4);
    }
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
