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
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Graph plot primitive: nodes, edges, arrows and labels of a graph or digraph,
// drawn natively in one object (no child handle per node or edge).
// Node coordinates are XData/YData/ZData; the edges are the hidden EdgeEndNodes
// (numedges-by-2, 1-based) and, for curved or routed edges, the hidden
// EdgeCoordinates cell (one k-by-2 or k-by-3 polyline per edge).
//=============================================================================
class NLSGRAPHICS_IMPEXP GOGraphPlot : public GraphicsObject
{
public:
    GOGraphPlot();
    ~GOGraphPlot() override;
    std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_GRAPHPLOT_STR;
    }
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;
    std::vector<double>
    getLimits() override;
    bool
    preservesAutoDataLimits() override;

private:
    void
    constructProperties();
    void
    setupDefaults();
    std::vector<double> limits;
    bool limitsDirty = true;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
