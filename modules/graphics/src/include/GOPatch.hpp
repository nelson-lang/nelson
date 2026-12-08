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
#include <list>
#include <vector>
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
#include "RenderInterface.hpp"
#include "GOAxisDataMap.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOPatch : public GraphicsObject
{
    //=============================================================================
private:
    FaceList m_faces;
    // Faces drawn in place of m_faces when indexed colors interpolate across a face: the
    // faces split into pieces that each span a small part of the colormap.
    FaceList m_interpFaces;
    // Outlines of the split faces, stroked after their fills.
    FaceList m_interpOutlines;
    uint64_t m_geometryToken { 0 };
    // Axes mapping the cached faces were built with.
    GOAxisDataMap m_dataMap;
    // Colormap, CLim and color scale the cached indexed colors were mapped with.
    std::vector<double> m_colorMapping;
    std::vector<double>
    currentColorMapping();
    void
    splitInterpFaces();
    void
    rebuildFaces(const GOAxisDataMap& dataMap);
    virtual void
    buildPolygons(FaceList& faces);
    void
    paintMarkers(RenderInterface& gc, double lineWidth);
    bool
    synchronizeDataProperties();
    //=============================================================================
    std::vector<double> limits;
    mutable bool limitsDirty = true;
    //=============================================================================
public:
    GOPatch();
    //=============================================================================
    ~GOPatch() override;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_PATCH_STR;
    }
    //=============================================================================
    virtual void
    constructProperties();
    //=============================================================================
    virtual void
    setupDefaults();
    //=============================================================================
    void
    paintMe(RenderInterface& gc) override;
    //=============================================================================
    void
    updateState() override;
    //=============================================================================
    std::vector<double>
    getLimits() override;
    std::vector<double>
    getLimitsInRange(const std::vector<double>& box, const std::array<bool, 3>& logScale) override;
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
