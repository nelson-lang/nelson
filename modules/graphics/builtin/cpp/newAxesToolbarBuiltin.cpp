//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "newAxesToolbarBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOAxis.hpp"
#include "GOHelpers.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// tb = nelson.graphics.internal.newAxesToolbar(ax): a new toolbar for the axes ax, in place of
// its current one, which is deleted.
ArrayOfVector
newAxesToolbarBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    const int64 axisHandle = argIn[0].asGraphicsObjectScalar();
    auto* axis = dynamic_cast<GOAxis*>(findGraphicsObject(axisHandle, false));
    if (axis == nullptr) {
        Error(L"Nelson:graphics:axesToolbarTarget", L"Target must be an axes.");
    }
    return { graphicsObjectHandle(axis->replaceToolbar(axisHandle)) };
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
