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
#include "GraphicsObject.hpp"
#include "nlsGraphics_exports.h"
#include "ArrayOf.hpp"
#include "RenderInterface.hpp"
#include "ContourPoint.hpp"
#include <cstddef>
#include <vector>
#include <string>
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOContour : public GraphicsObject
{
public:
    GOContour();
    //=============================================================================
    virtual ~GOContour();
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_CONTOUR_STR;
    }
    //=============================================================================
    void
    updateState() override;
    //=============================================================================
    void
    paintMe(RenderInterface& gc) override;
    //=============================================================================
    std::vector<double>
    getLimits() override;
    //=============================================================================
protected:
    // Extent of the lines it traced, for an object framed by what it draws.
    std::vector<double>
    linesLimits();
    // The traced lines, one set per level.
    const contourLineCollection&
    tracedContourLines() const
    {
        return contourLines;
    }
    //=============================================================================
private:
    contourLineCollection contourLines;
    std::vector<double> zValues;
    // Fingerprint of the inputs the lines above were generated from. updateState()
    // skips re-tracing when nothing that shapes the contour changed. getLimits()
    // calls updateState() repeatedly during axis layout.
    std::size_t contourInputsHash = 0;
    bool contourInputsHashValid = false;
    // The arrays and levels the lines were traced from. Holding the arrays keeps
    // their storage alive, so the same storage means the same values.
    ArrayOf m_tracedZ;
    ArrayOf m_tracedX;
    ArrayOf m_tracedY;
    std::vector<double> m_tracedLevels;
    // The ZData the automatic LevelStep was computed from.
    ArrayOf m_levelStepZ;
    // Faces of the filled bands, kept while what shapes or colours them is unchanged.
    FaceList m_fillFaces;
    uint64_t m_fillSignature = 0;
    uint64_t m_fillToken = 0;
    //=============================================================================
    virtual void
    constructProperties();
    //=============================================================================
    virtual void
    setupDefaults();
    //=============================================================================
    void
    selectColorForRendering(RenderInterface& gc, double zval, double edgeAlpha);
    //=============================================================================
    ArrayOf
    generateDataArray(const std::wstring& name, bool isXcoord);
    //=============================================================================
    void
    rebuildContourMatrix();
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
