//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "__chart_relayout__Builtin.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyValues.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "SizeChangedDispatcher.hpp"
#include "graphics_object_setBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// Draws again, for their new size, the charts queued when their figure was resized.
ArrayOfVector
__chart_relayout__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 0);
    for (int64 handle : takeChartRelayouts()) {
        if (isDeletedGraphicsObject(handle)) {
            continue;
        }
        GraphicsObject* chart = findGraphicsObject(handle, false);
        if (chart == nullptr) {
            continue;
        }
        if (chart->isType(GO_PROPERTY_VALUE_PARALLEL_PLOT_STR)) {
            ArrayOfVector layoutOnly;
            layoutOnly << ArrayOf::logicalScalar(true);
            refreshChartByPrivateFunction(chart, "parallelplotRefresh", layoutOnly);
        } else if (chart->isType(GO_PROPERTY_VALUE_SCATTER_HISTOGRAM_STR)) {
            refreshChartByPrivateFunction(chart, "scatterhistogramRefresh", {});
        } else if (chart->isType(GO_PROPERTY_VALUE_STACKED_LINE_CHART_STR)) {
            ArrayOfVector layoutOnly;
            layoutOnly << ArrayOf::logicalScalar(true);
            refreshChartByPrivateFunction(chart, "stackedplotRefresh", layoutOnly);
        }
    }
    return {};
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
