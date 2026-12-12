//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "series_cycleBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOAxis.hpp"
#include "GOHelpers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
series_cycleBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    // index = nelson.graphics.internal.seriesCycle(ax): reserves the next series index of ax,
    // moving its ColorOrderIndex and LineStyleOrderIndex on as LineStyleCyclingMethod says.
    // nelson.graphics.internal.seriesCycle(ax, colorIndex): restarts the cycle at colorIndex.
    // Anything but an axes has no cycle: nothing happens and the index is 0.
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    GOAxis* axis = nullptr;
    if (argIn[0].isGraphicsObject() && argIn[0].isScalar()) {
        int64 handle = argIn[0].asGraphicsObjectScalar();
        if (handle >= HANDLE_OFFSET_OBJECT) {
            axis = dynamic_cast<GOAxis*>(findGraphicsObject(handle, false));
        }
    }
    if (argIn.size() == 2) {
        if (axis != nullptr) {
            axis->resetSeriesCycle(argIn[1].asDoubleScalar());
        }
        return {};
    }
    return { ArrayOf::doubleScalar(axis != nullptr ? axis->claimSeriesIndex() : 0.) };
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
