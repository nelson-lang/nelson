//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "data_to_figure_pixelsBuiltin.hpp"
#include "FigureDataProjection.hpp"
#include "GOAxis.hpp"
#include "GOHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static std::vector<double>
doubleValues(const ArrayOf& value);
//=============================================================================
// [px, py] = nelson.graphics.internal.dataToFigurePixels(ax, x, y, z): the figure pixels, from the
// bottom left, of data points of an axes as the figure window draws them (NaN outside the view).
ArrayOfVector
data_to_figure_pixelsBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 4);
    nargoutcheck(nLhs, 0, 2);
    auto* axis = dynamic_cast<GOAxis*>(argIn[0].isGraphicsObject()
            ? findGraphicsObject(argIn[0].asGraphicsObjectScalar(), false)
            : nullptr);
    if (axis == nullptr) {
        Error(L"Nelson:graphics:axesExpected", L"Axes expected.");
    }
    const std::vector<double> xs = doubleValues(argIn[1]);
    const std::vector<double> ys = doubleValues(argIn[2]);
    const std::vector<double> zs
        = argIn.size() > 3 ? doubleValues(argIn[3]) : std::vector<double>(xs.size(), 0.0);
    if (xs.size() != ys.size() || zs.size() != xs.size()) {
        Error(
            L"Nelson:graphics:coordinatesSizeMismatch", L"Coordinates of the same size expected.");
    }
    std::vector<double> px, py;
    if (!dataPointsToFigurePixels(axis, xs, ys, zs, px, py)) {
        px.assign(xs.size(), std::nan(""));
        py.assign(xs.size(), std::nan(""));
    }
    const Dimensions dims = argIn[1].dimensions();
    double* outX = static_cast<double*>(
        ArrayOf::allocateArrayOf(NLS_DOUBLE, xs.size(), stringVector(), false));
    double* outY = static_cast<double*>(
        ArrayOf::allocateArrayOf(NLS_DOUBLE, xs.size(), stringVector(), false));
    std::copy(px.begin(), px.end(), outX);
    std::copy(py.begin(), py.end(), outY);
    ArrayOfVector retval;
    retval << ArrayOf(NLS_DOUBLE, dims, outX);
    retval << ArrayOf(NLS_DOUBLE, dims, outY);
    return retval;
}
//=============================================================================
static std::vector<double>
doubleValues(const ArrayOf& value)
{
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    const auto* data = static_cast<const double*>(asDouble.dataPointer());
    return std::vector<double>(data, data + asDouble.elementCount());
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
