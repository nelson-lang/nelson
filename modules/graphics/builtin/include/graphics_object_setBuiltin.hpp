//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include "ArrayOf.hpp"
#include "GraphicsObject.hpp"
#include <string>
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
graphics_object_setBuiltin(int nLhs, const ArrayOfVector& argIn);
// Draws a chart again by its private .m function, called with the chart then extraInputs;
// the sets done by that function do not draw it again.
void
refreshChartByPrivateFunction(
    GraphicsObject* chartObject, const std::string& functionName, const ArrayOfVector& extraInputs);
//=============================================================================
}; // namespace Nelson
//=============================================================================
