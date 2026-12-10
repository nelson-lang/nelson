//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
// SPDX-License-Identifier: LGPL-3.0-or-later
//=============================================================================
#include "__web_context_menu__Builtin.hpp"
#include "WebFigureBridgeExports.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "characters_encoding.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include <string>
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// json = __web_context_menu__(object): the items of the context menu of a graphics
// object, as the page draws them.
ArrayOfVector
__web_context_menu__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    std::string json;
    const auto sink = [](void* context, const char* text, int length) {
        static_cast<std::string*>(context)->append(text, static_cast<size_t>(length));
    };
    if (!nlsWebGuiContextMenu(argIn[0].asGraphicsObjectScalar(), sink, &json)) {
        Error(L"Nelson:graphics:expectedGraphicsObjects", L"Graphics objects expected.");
    }
    return { ArrayOf::characterArray(utf8_to_wstring(json)) };
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
