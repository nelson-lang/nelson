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
#include <map>
#include <set>
#include <string>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
// A TrueType face cut down to some glyphs, for a PDF file: the other glyphs are empty, so the
// glyph numbers stay those of the whole face.
struct TrueTypeSubset
{
    std::vector<unsigned char> file;
    std::string postScriptName;
    int unitsPerEm = 1000;
    // [xMin yMin xMax yMax] of all the glyphs, in font units
    int box[4] = { 0, 0, 0, 0 };
    int ascent = 0;
    int descent = 0;
    int capHeight = 0;
    double italicAngle = 0.;
    bool fixedPitch = false;
    // advance width of each kept glyph, in font units
    std::map<int, int> advances;
};
//=============================================================================
// The face that starts at faceOffset in the bytes of a font file, with the glyphs given
// (and the parts of composite ones). False when the bytes are not a TrueType face with
// outlines, or when its licence does not let it into documents.
bool
subsetTrueType(const std::vector<unsigned char>& bytes, int faceOffset, const std::set<int>& glyphs,
    TrueTypeSubset& subset);
//=============================================================================
} // namespace Nelson
//=============================================================================
