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
#include "GraphicsObject.hpp"
#include "ArrayOf.hpp"
#include "Types.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
go_handle
GOCommonConstructorHelper(GraphicsObject* fp, const ArrayOfVector& arg);
//=============================================================================
// Builds the object like GOCommonConstructorHelper, then locks properties that only the
// internal constructor may give (computed data of the function plots, for instance).
go_handle
GOCommonConstructorHelper(
    GraphicsObject* fp, const ArrayOfVector& arg, const std::vector<std::wstring>& lockedAfter);
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
