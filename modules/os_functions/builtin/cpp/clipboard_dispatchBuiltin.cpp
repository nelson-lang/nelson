//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "clipboard_dispatchBuiltin.hpp"
#include "ClipboardText.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static void
raiseClipboardError(const std::wstring& errorId);
//=============================================================================
ArrayOfVector
Nelson::OsFunctionsGateway::clipboard_dispatchBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    const std::wstring action = argIn[0].asWideString();
    std::wstring errorId;
    if (action == L"copy" && argIn.size() == 2) {
        if (!setClipboardText(argIn[1].asWideString(), errorId)) {
            raiseClipboardError(errorId);
        }
        return retval;
    }
    if (action == L"paste" && argIn.size() == 1) {
        std::wstring text;
        if (!getClipboardText(text, errorId)) {
            raiseClipboardError(errorId);
        }
        retval << ArrayOf::characterArray(text);
        return retval;
    }
    Error(L"Nelson:clipboard:invalidAction",
        L"Wrong value for #1 argument: 'copy' or 'paste' expected.");
    return retval;
}
//=============================================================================
void
raiseClipboardError(const std::wstring& errorId)
{
    if (errorId == L"Nelson:clipboard:unavailable") {
        Error(errorId, L"The clipboard is not available.");
    }
    if (errorId == L"Nelson:clipboard:noClipboardTool") {
        Error(errorId, L"No clipboard tool found: install wl-clipboard, xclip or xsel.");
    }
    if (errorId == L"Nelson:clipboard:pasteFailed") {
        Error(errorId, L"The clipboard could not be read.");
    }
    Error(L"Nelson:clipboard:copyFailed", L"The text could not be copied to the clipboard.");
}
//=============================================================================
