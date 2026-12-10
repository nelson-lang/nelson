//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "gcoBuiltin.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOFigure.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// h = gco(), h = gco(fig): the CurrentObject of the current figure or of fig. An empty
// graphics array when there is no figure, when the argument is not a figure, or when the
// current object is deleted or hidden.
ArrayOfVector
gcoBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 1);
    nargoutcheck(nLhs, 0, 1);
    ArrayOfVector retval;
    GOFigure* fig = nullptr;
    if (argIn.empty()) {
        int64 currentFigure = getCurrentFigure();
        fig = currentFigure == -1 ? nullptr : findGOFigure(currentFigure);
    } else if (argIn[0].isGraphicsObject() && argIn[0].isScalar()) {
        const int64 handle = argIn[0].asGraphicsObjectScalar();
        if (handle >= 0 && handle < HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(handle)) {
            fig = findGOFigure(handle);
        }
    }
    int64 currentObject
        = fig == nullptr ? -1 : fig->findGoProperty(GO_CURRENT_OBJECT_PROPERTY_NAME_STR);
    if (fig == nullptr || currentObject == 0 || currentObject == -1
        || isDeletedGraphicsObject(currentObject) || !isVisibleGraphicsHandle(currentObject)) {
        retval << GOGObjectsProperty().get();
        return retval;
    }
    retval << graphicsObjectHandle(currentObject);
    return retval;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
