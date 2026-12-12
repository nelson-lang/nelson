//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "videoWriterCloseBuiltin.hpp"
#include "VideoFileSessions.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// nelson.graphics.internal.videoWriterClose(id): writes the headers and the indexes.
ArrayOfVector
Nelson::GraphicsIoGateway::videoWriterCloseBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 0);
    std::string error;
    if (!VideoFileSessions::closeWriter(static_cast<uint64_t>(argIn[0].asDoubleScalar()), error)) {
        Error(L"Nelson:VideoWriter:cannotClose", L"Cannot finish the video file: %s",
            utf8_to_wstring(error));
    }
    return {};
}
//=============================================================================
