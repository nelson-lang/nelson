//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "videoReaderCloseBuiltin.hpp"
#include "VideoFileSessions.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// nelson.graphics.internal.videoReaderClose(id)
ArrayOfVector
Nelson::GraphicsIoGateway::videoReaderCloseBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 0);
    VideoFileSessions::closeReader(static_cast<uint64_t>(argIn[0].asDoubleScalar()));
    return {};
}
//=============================================================================
