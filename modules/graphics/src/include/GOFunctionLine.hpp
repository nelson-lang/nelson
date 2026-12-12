//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include "GOLineSeries.hpp"
#include "ArrayOf.hpp"
#include <vector>
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class NLSGRAPHICS_IMPEXP GOFunctionLine : public GOLineSeries
{
public:
    GOFunctionLine();
    ~GOFunctionLine() override;
    std::wstring
    getType() override;
    std::string
    getClassName() override
    {
        return GO_CLASS_NAME_FUNCTION_LINE_STR;
    }
    void
    updateState() override;
};
//=============================================================================
// Samples the curve of fplot (one function, or two for a parametric curve) over range.
NLSGRAPHICS_IMPEXP bool
sampleFunctionLineData(const ArrayOfVector& functions, const std::vector<double>& range,
    double meshDensity, ArrayOf& xData, ArrayOf& yData);
//=============================================================================
// The curve of fplot lies in the plane z = 0: its ZData is zeros, one per XData value.
NLSGRAPHICS_IMPEXP void
setFunctionLineZeroZData(GraphicsObject* object);
//=============================================================================
} // namespace Nelson
//=============================================================================
