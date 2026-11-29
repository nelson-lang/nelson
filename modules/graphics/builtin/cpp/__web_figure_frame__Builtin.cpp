//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "__web_figure_frame__Builtin.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "WebFigureBridgeExports.hpp"
#include <cstring>
#include <string>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static void
appendFrameChunk(void* ctx, const char* data, int length);
//=============================================================================
// Hidden engine primitive: returns the binary frame of a figure as a uint8 row vector.
ArrayOfVector
__web_figure_frame__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);

    if (!argIn[0].isScalar() || (!argIn[0].isGraphicsObject() && !argIn[0].isNumeric())) {
        Error(L"Nelson:graphics:expectedFigure:figureExpected", L"Figure object expected.");
    }
    const nelson_handle graphicsHandle = argIn[0].isGraphicsObject()
        ? static_cast<const nelson_handle*>(argIn[0].dataPointer())[0]
        : static_cast<nelson_handle>(argIn[0].asDoubleScalar());
    if (isDeletedGraphicsObject(graphicsHandle)) {
        Error(L"Nelson:graphics:invalidGraphicsObject", L"Valid graphics object expected.");
    }
    if (graphicsHandle == HANDLE_ROOT_OBJECT || graphicsHandle >= HANDLE_OFFSET_OBJECT) {
        Error(L"Nelson:graphics:expectedFigure:figureExpected", L"Figure object expected.");
    }
    // The optional logical asks for a compact frame, as drawnow streams them to a live page.
    bool compact = false;
    if (argIn.size() == 2) {
        if (!argIn[1].isLogical()) {
            Error(L"Nelson:graphics:webDisplayListExpectedLogical", L"Logical scalar expected.");
        }
        compact = argIn[1].asLogicalScalar();
    }
    const int flags = NLS_WEB_FRAME_BINARY | NLS_WEB_FRAME_PRIVATE_STATE
        | (compact ? NLS_WEB_FRAME_COMPACT | NLS_WEB_FRAME_STREAM | NLS_WEB_FRAME_LIVE : 0);
    std::string frame;
    if (!nlsWebGuiRenderFigureFrame(
            static_cast<int64_t>(graphicsHandle), flags, appendFrameChunk, &frame)) {
        Error(L"Nelson:graphics:webDisplayListRenderFailed", L"Cannot render web display list.");
    }
    Dimensions dims(1, frame.size());
    uint8* bytes = static_cast<uint8*>(ArrayOf::allocateArrayOf(NLS_UINT8, frame.size()));
    if (!frame.empty()) {
        std::memcpy(bytes, frame.data(), frame.size());
    }
    ArrayOfVector retval;
    retval << ArrayOf(NLS_UINT8, dims, bytes);
    return retval;
}
//=============================================================================
static void
appendFrameChunk(void* ctx, const char* data, int length)
{
    if (ctx == nullptr || data == nullptr || length <= 0) {
        return;
    }
    static_cast<std::string*>(ctx)->append(data, static_cast<size_t>(length));
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
