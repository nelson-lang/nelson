//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "scrollable_extentBuiltin.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOHelpers.hpp"
#include "GOFigure.hpp"
#include "GOFigureHost.hpp"
#include "GOFiguresManager.hpp"
#include "GOUIWebChildren.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
scrollable_extentBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    // range = nelson.graphics.internal.scrollableExtent(container): [first x, first y, last x, last
    // y] that the ScrollableViewportLocation of a container with Scrollable 'on' can take, [] for
    // anything else.
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    std::vector<double> extent;
    if (argIn[0].isGraphicsObject() && argIn[0].isScalar()) {
        int64 handle = argIn[0].asGraphicsObjectScalar();
        GraphicsObject* container = nullptr;
        if (handle >= HANDLE_OFFSET_OBJECT) {
            container = findGraphicsObject(handle, false);
        } else if (GOFigureHost* window = getFigure(handle)) {
            container = window->hostFigure();
        }
        if (container != nullptr && !uiScrollableExtent(container, extent)) {
            extent.clear();
        }
    }
    ArrayOfVector retval;
    if (extent.size() != 4) {
        retval << ArrayOf::empty();
        return retval;
    }
    double* values = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, extent.size()));
    std::copy(extent.begin(), extent.end(), values);
    retval << ArrayOf(NLS_DOUBLE, Dimensions(1, extent.size()), values);
    return retval;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
