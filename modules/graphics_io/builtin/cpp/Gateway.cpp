//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "NelsonGateway.hpp"
#include "OverloadName.hpp"
#include "saveasBuiltin.hpp"
#include "copygraphicsBuiltin.hpp"
#include "imreadBuiltin.hpp"
#include "imwriteBuiltin.hpp"
#include "imformatsBuiltin.hpp"
#include "videoWriterOpenBuiltin.hpp"
#include "videoWriterWriteBuiltin.hpp"
#include "videoWriterCloseBuiltin.hpp"
#include "videoReaderOpenBuiltin.hpp"
#include "videoReaderReadBuiltin.hpp"
#include "videoReaderCloseBuiltin.hpp"
#include "videoCodecAvailableBuiltin.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
const std::wstring gatewayName = L"graphics_io";
//=============================================================================
static const nlsGateway gateway[] = {
    { "nelson.graphics.internal.webExportGraphics",
        (ptrBuiltin)Nelson::GraphicsIoGateway::webExportGraphicsBuiltin, 0, -1, CPP_BUILTIN },
    { "saveas", (ptrBuiltin)Nelson::GraphicsIoGateway::saveasBuiltin, 0, 2,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "copygraphics", (ptrBuiltin)Nelson::GraphicsIoGateway::copygraphicsBuiltin, 0, 1,
        CPP_BUILTIN },
    { "imread", (ptrBuiltin)Nelson::GraphicsIoGateway::imreadBuiltin, -1, 1, CPP_BUILTIN },
    { "imwrite", (ptrBuiltin)Nelson::GraphicsIoGateway::imwriteBuiltin, 0, -2, CPP_BUILTIN },
    { "imformats", (ptrBuiltin)Nelson::GraphicsIoGateway::imformatsBuiltin, -1, -1,
        CPP_BUILTIN_WITH_EVALUATOR },
    { "nelson.graphics.internal.videoWriterOpen",
        (ptrBuiltin)Nelson::GraphicsIoGateway::videoWriterOpenBuiltin, 1, -1, CPP_BUILTIN },
    { "nelson.graphics.internal.videoWriterWrite",
        (ptrBuiltin)Nelson::GraphicsIoGateway::videoWriterWriteBuiltin, 0, 3, CPP_BUILTIN },
    { "nelson.graphics.internal.videoWriterClose",
        (ptrBuiltin)Nelson::GraphicsIoGateway::videoWriterCloseBuiltin, 0, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.videoReaderOpen",
        (ptrBuiltin)Nelson::GraphicsIoGateway::videoReaderOpenBuiltin, 1, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.videoReaderRead",
        (ptrBuiltin)Nelson::GraphicsIoGateway::videoReaderReadBuiltin, 1, 3, CPP_BUILTIN },
    { "nelson.graphics.internal.videoReaderClose",
        (ptrBuiltin)Nelson::GraphicsIoGateway::videoReaderCloseBuiltin, 0, 1, CPP_BUILTIN },
    { "nelson.graphics.internal.videoCodecAvailable",
        (ptrBuiltin)Nelson::GraphicsIoGateway::videoCodecAvailableBuiltin, 1, 1, CPP_BUILTIN },
};
//=============================================================================
static bool
initializeGraphicsIoModule(Nelson::Evaluator* eval)
{
    return true;
}
//=============================================================================
static bool
finishGraphicsIoModule(Nelson::Evaluator* eval)
{
    return true;
}
//=============================================================================
NLS_GATEWAY_FUNC_EXTENDED_LAZY(gateway, (void*)initializeGraphicsIoModule)
//=============================================================================
NLS_GATEWAY_REMOVE_EXTENDED(gateway, (void*)finishGraphicsIoModule)
//=============================================================================
