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
#include "nlsGraphics_exports.h"
#include "GORestrictedStringColorProperty.hpp"
#include "GORestrictedStringScalarProperty.hpp"
#include "GOImage.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOSurface : public GOImage
{
    void
    autoXMode();
    void
    autoYMode();
    void
    autoCMode();
    std::vector<std::vector<coloredPoint>>
    buildQuadsNoTexMap(GORestrictedStringColorProperty* cp, GORestrictedStringScalarProperty* ap);
    std::vector<std::vector<coloredPoint>>
    buildTexturedQuads();
    void
    sampleTexel(double u, double v, double& r, double& g, double& b) const;
    RGBAImageView
    textureView() const;
    ArrayOf
    getCoordinateMatrix(const std::wstring& propertyName, bool isXCoord);
    // Hands the vertex grid to a backend that builds the faces itself; false to use quads.
    bool
    paintAsGrid(
        RenderInterface& gc, meshStyle meshstyle, const std::wstring& lineStyle, bool textured);
    // Markers drawn at the grid vertices (Marker, MarkerSize, Marker*Color).
    void
    paintMarkers(RenderInterface& gc);
    void
    constructProperties() override;
    void
    setupDefaults() override;

private:
    std::vector<double> limits;
    std::vector<std::vector<coloredPoint>> m_surfaceQuads;
    std::vector<std::vector<coloredPoint>> m_edgeQuads;
    mutable bool limitsDirty = true;
    bool m_quadsDirty = true;
    uint64_t m_geometryToken { 0 };
    // Whether the cached quads were tessellated with vertex normals for a
    // visible light: a flip in light presence forces a rebuild, the mere
    // existence of a light does not.
    bool m_quadsBuiltWithLights = false;
    // CLim actually used to rasterize the color texture. The axis auto-CLim is
    // pushed with setTwoVectorDefault, which does not raise the property changed
    // flag, so a surface that shares an axis with a later child (meshc/surfc add
    // a contour that widens CLim) would otherwise keep a color image built with
    // the narrower CLim. Remembering it lets updateState rebuild on a mismatch.
    double m_lastClimLo { 0.0 };
    double m_lastClimHi { 0.0 };
    bool m_lastClimValid { false };
    // The color texture is rasterized at the first paint after a change, not at
    // creation: a surface never drawn does not pay for it.
    bool m_imageDirty { false };
    void
    ensureImage();
    // Revisions of the grid arrays, bumped when the matching data changes (0 = not set yet).
    uint64_t m_xRevision { 0 };
    uint64_t m_yRevision { 0 };
    uint64_t m_zRevision { 0 };
    uint64_t m_colorRevision { 0 };
    // Color data on a 'log' color scale, and the revisions it was built from and sent as.
    std::vector<double> m_logColor;
    uint64_t m_logColorSource { 0 };
    uint64_t m_logColorRevision { 0 };
    // Signature of the axis coordinate map (reversed or log axes) the cached geometry used.
    uint64_t m_coordinateMapSignature { 0 };
    size_t m_gridRows { 0 };
    size_t m_gridCols { 0 };

public:
    GOSurface();
    ~GOSurface() override;
    virtual std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_SURFACE_STR;
    }
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;
    std::vector<double>
    getLimits() override;
    // A face and an edge alpha given as numbers leave the transparency data unused.
    bool
    usesUnitAlpha() override;
    // Grid data replaced without a changed flag: the cached geometry is built again.
    void
    invalidateGeometry();
};
//=============================================================================
} // namespace Nelson
//=============================================================================
