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
#include "GOSurface.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
// Grid of density x density values over range: varying along the columns (alongColumns)
// or along the rows, like meshgrid.
ArrayOf
functionSurfaceGrid(indexType density, const std::vector<double>& range, bool alongColumns);
// Values of a function handle of two arguments on two grids (empty when it fails).
ArrayOf
sampleFunctionSurface(const ArrayOf& functionValue, const ArrayOf& first, const ArrayOf& second);
// Copy of double values rounded to single precision, kept as double: the stored
// vertices of a function surface (sampling itself runs in double).
ArrayOf
singlePrecisionValues(const ArrayOf& values);
// Contour lines of ZData drawn on the lowest Z of a function surface (ShowContours).
void
paintFunctionSurfaceContours(GraphicsObject* object, RenderInterface& gc);
//=============================================================================
class NLSGRAPHICS_IMPEXP GOFunctionSurface : public GOSurface
{
public:
    GOFunctionSurface();
    ~GOFunctionSurface() override;
    std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_FUNCTION_SURFACE_STR;
    }
    void
    updateState() override;
    void
    paintMe(RenderInterface& gc) override;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
