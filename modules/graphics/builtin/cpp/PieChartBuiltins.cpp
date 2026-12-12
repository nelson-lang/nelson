//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "donutchartBuiltin.hpp"
#include "piechartBuiltin.hpp"
#include "GOPieChart.hpp"
#include "StandaloneChartHelpers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
piechartBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    return createStandaloneChart(new GOPieChart, argIn);
}
//=============================================================================
ArrayOfVector
donutchartBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    return createStandaloneChart(new GODonutChart, argIn);
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
