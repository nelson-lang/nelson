//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "__heatmapchart__Builtin.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOConstructorHelpers.hpp"
#include "GOHeatmapChart.hpp"
#include "GOStringProperty.hpp"
#include "StringHelpers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
__heatmapchart__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    auto* chart = new GOHeatmapChart;
    go_handle handle
        = GOCommonConstructorHelper(chart, argIn, { GO_COLOR_DISPLAY_DATA_PROPERTY_NAME_STR });
    // The constructor gives ColorLimits with the mode it was chosen in: keep that mode
    // (giving the limits alone would make them manual).
    for (size_t k = 0; k + 1 < argIn.size(); k += 2) {
        if (argIn[k].isRowVectorCharacterArray()
            && StringHelpers::iequals(
                argIn[k].asWideString(), std::wstring(GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR))) {
            auto* mode = static_cast<GOStringProperty*>(
                chart->findProperty(GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR));
            mode->data(argIn[k + 1].asWideString());
            chart->clearChanged(GO_COLOR_LIMITS_MODE_PROPERTY_NAME_STR);
        }
    }
    retval << graphicsObjectHandle(handle);
    return retval;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
