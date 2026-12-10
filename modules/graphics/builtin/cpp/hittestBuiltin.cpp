//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "hittestBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOFigure.hpp"
#include "GOFigureMouseEvents.hpp"
#include "GOHelpers.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// h = hittest(fig): the object of fig under the last pointer position the figure saw,
// with the picking rules of a click (HitTest, PickableParts, Visible, Clipping). The
// figure itself when nothing is under the pointer.
ArrayOfVector
hittestBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    GOFigure* figure = nullptr;
    int64 handle = -1;
    if (argIn[0].isGraphicsObject() && argIn[0].isScalar()) {
        handle = argIn[0].asGraphicsObjectScalar();
        if (handle >= 0 && handle < HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(handle)) {
            figure = findGOFigure(handle);
        }
    }
    if (figure == nullptr) {
        Error(L"Nelson:graphics:expectedFigure", L"Figure object expected.");
    }
    const GOFigurePointerState& pointer = figure->pointerState();
    double x = pointer.x;
    double y = pointer.y;
    // hittest(fig, [x y]): a point in pixels from the bottom-left corner of the figure
    if (argIn.size() == 2) {
        const ArrayOf& point = argIn[1];
        if (!point.isNumeric() || point.isComplex() || point.isSparse()
            || point.elementCount() != 2) {
            Error(L"Nelson:hittest:invalidPoint", L"Point must be a real vector [x y].");
        }
        ArrayOf values(point);
        values.promoteType(NLS_DOUBLE);
        const auto* xy = static_cast<const double*>(values.dataPointer());
        x = xy[0];
        y = xy[1];
    }
    const int64 picked = pickObjectAtPixel(figure, x, y);
    ArrayOfVector retval;
    retval << graphicsObjectHandle(picked >= 0 ? picked : handle);
    return retval;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
