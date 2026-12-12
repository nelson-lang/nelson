//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "videoCodecAvailableBuiltin.hpp"
#include "Mp4Video.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// tf = nelson.graphics.internal.videoCodecAvailable(kind): true when the system has an H.264
// 'encoder' or 'decoder' for MPEG-4 files.
ArrayOfVector
Nelson::GraphicsIoGateway::videoCodecAvailableBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    const std::string kind = argIn[0].asUtf8String();
    if (kind != "encoder" && kind != "decoder") {
        Error(L"Nelson:VideoWriter:invalidCodecKind",
            L"The codec kind must be 'encoder' or 'decoder'.");
    }
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(
        kind == "encoder" ? isMpeg4EncoderAvailable() : isMpeg4DecoderAvailable());
    return retval;
}
//=============================================================================
