//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "dragrectBuiltin.hpp"
#include "FigureRectangleTracking.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// finalRects = dragrect(rects, stepSize): the rectangles move with the pointer while the
// mouse button stays down.
ArrayOfVector
dragrectBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    const FigureRectangles initial = rectanglesArgument(argIn[0], L"dragrect");
    double step = 0.;
    if (argIn.size() > 1) {
        const ArrayOf& value = argIn[1];
        if (!value.isNumeric() || value.isComplex() || !value.isScalar()) {
            Error(L"Nelson:dragrect:invalidStepSize", L"Step size must be a real scalar.");
        }
        ArrayOf values(value);
        values.promoteType(NLS_DOUBLE);
        step = values.asDoubleScalar();
    }
    const auto snapped
        = [step](double offset) { return step > 0 ? std::round(offset / step) * step : offset; };
    FigureRectangles result = trackFigureRectangles(
        eval, currentOrNewFigure(), initial, [&](double dx, double dy) -> FigureRectangles {
            FigureRectangles moved = initial;
            for (auto& rect : moved) {
                rect[0] += snapped(dx);
                rect[1] += snapped(dy);
            }
            return moved;
        });
    ArrayOfVector retval;
    retval << rectanglesToArray(result);
    return retval;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
