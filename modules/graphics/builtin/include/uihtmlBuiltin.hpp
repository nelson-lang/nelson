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
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
ArrayOfVector
uihtmlBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
#ifdef __EMSCRIPTEN__
ArrayOfVector
webUiHtmlPullBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
#endif
ArrayOfVector
sendeventtohtmlsourceBuiltin(int nLhs, const ArrayOfVector& argIn);
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
