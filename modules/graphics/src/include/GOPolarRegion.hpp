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
#include <vector>
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
#include "RenderInterface.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Shaded sector of a polar axes (thetaregion / radiusregion / polarregion): the
// points whose angle is in ThetaSpan and whose radius is in RadiusSpan. An infinite
// span reaches the limits of the polar axes.
class NLSGRAPHICS_IMPEXP GOPolarRegion : public GraphicsObject
{
public:
    GOPolarRegion();
    //=============================================================================
    ~GOPolarRegion() override;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_POLAR_REGION_STR;
    }
    //=============================================================================
    void
    constructProperties();
    //=============================================================================
    void
    setupDefaults();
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
};
//=============================================================================
} // namespace Nelson
//=============================================================================
