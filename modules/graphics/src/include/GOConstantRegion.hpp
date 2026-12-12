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
// Shaded band (xregion / yregion): it spans the whole axes along one data direction,
// between the two values of Value on the InterceptAxis.
class NLSGRAPHICS_IMPEXP GOConstantRegion : public GraphicsObject
{
public:
    GOConstantRegion();
    //=============================================================================
    ~GOConstantRegion() override;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_CONSTANT_REGION_STR;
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
