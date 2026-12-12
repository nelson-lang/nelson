//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "bubblecloudBuiltin.hpp"
#include "GOBubbleCloud.hpp"
#include "StandaloneChartHelpers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
bubblecloudBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    return createStandaloneChart(new GOBubbleCloud, argIn);
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
