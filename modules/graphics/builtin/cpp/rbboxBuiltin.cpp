//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include "rbboxBuiltin.hpp"
#include "FigureRectangleTracking.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOFigure.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static std::vector<double>
realValues(const ArrayOf& value, size_t count);
static double
snapped(double offset, double step);
//=============================================================================
// finalRect = rbbox(initialRect, fixedPoint, stepSize): a box from the fixed corner to
// the corner that follows the pointer, while the mouse button stays down.
ArrayOfVector
rbboxBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 3);
    nargoutcheck(nLhs, 0, 1);
    const int64 figureId = currentOrNewFigure();
    GOFigure* figure = findGOFigure(figureId);
    if (figure == nullptr) {
        Error(L"Nelson:rbbox:noCurrentFigure", L"Cannot get current figure.");
    }
    std::vector<double> rect;
    if (argIn.empty()) {
        // a box of size zero at the current point of the figure
        std::vector<double> point
            = figure->findVectorDoubleProperty(GO_CURRENT_POINT_PROPERTY_NAME_STR);
        point.resize(2, 0.);
        rect = { point[0], point[1], 0., 0. };
    } else {
        FigureRectangles rectangles = rectanglesArgument(argIn[0], L"rbbox");
        if (rectangles.size() != 1) {
            Error(L"Nelson:rbbox:incorrectNumcols",
                L"Rectangles must be an array of [x y width height] rows.");
        }
        rect = rectangles[0];
    }
    std::vector<double> fixed = { rect[0], rect[1] };
    if (argIn.size() > 1) {
        fixed = realValues(argIn[1], 2);
        if (fixed.empty()) {
            Error(L"Nelson:rbbox:invalidFixedPoint",
                L"Fixed point must be a real vector of 2 values.");
        }
    }
    double step = 0.;
    if (argIn.size() > 2) {
        std::vector<double> values = realValues(argIn[2], 1);
        if (values.empty()) {
            Error(L"Nelson:rbbox:invalidStepSize", L"Step size must be a real scalar.");
        }
        step = values[0];
    }
    // the corner opposite the fixed one follows the pointer
    const double movingX = fixed[0] == rect[0] ? rect[0] + rect[2] : rect[0];
    const double movingY = fixed[1] == rect[1] ? rect[1] + rect[3] : rect[1];
    FigureRectangles result = trackFigureRectangles(
        eval, figureId, { rect }, [&](double dx, double dy) -> FigureRectangles {
            const double x = movingX + snapped(dx, step);
            const double y = movingY + snapped(dy, step);
            return { { std::min(fixed[0], x), std::min(fixed[1], y), std::fabs(x - fixed[0]),
                std::fabs(y - fixed[1]) } };
        });
    ArrayOfVector retval;
    retval << rectanglesToArray(result);
    return retval;
}
//=============================================================================
// The count values of a real numeric array, or nothing when it is not one.
std::vector<double>
realValues(const ArrayOf& value, size_t count)
{
    if (!value.isNumeric() || value.isComplex() || value.isSparse()
        || value.elementCount() != count) {
        return {};
    }
    ArrayOf values(value);
    values.promoteType(NLS_DOUBLE);
    const double* data = static_cast<const double*>(values.dataPointer());
    return std::vector<double>(data, data + count);
}
//=============================================================================
double
snapped(double offset, double step)
{
    return step > 0 ? std::round(offset / step) * step : offset;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
