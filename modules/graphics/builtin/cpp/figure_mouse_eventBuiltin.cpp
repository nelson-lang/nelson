//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "figure_mouse_eventBuiltin.hpp"
#include "GOFigure.hpp"
#include "GOFigureHost.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "WebFigureBridgeExports.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "characters_encoding.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
// nelson.graphics.internal.figureMouseEvent(f, action, [x y] [, target] [, gesture]): test hook
// replaying a pointer event on figure f. action is 'press', 'motion', 'release' or 'scroll'; [x y]
// are pixels from the bottom-left corner of the drawing area. target is 'native' (default) or 'web'
// (the web client entry point). gesture is a SelectionType ('normal' by default, 'extend', 'alt' or
// 'open') or a struct with the optional fields Button (1 left, 2 middle, 3 right), Modifiers (cell
// of 'shift', 'control', 'alt', 'command'), ClickCount, VerticalScrollCount and
// HorizontalScrollCount (wheel notches, positive down and right). Returns true when the event was
// delivered.
//=============================================================================
namespace {
struct PointerGesture
{
    int button = 0;
    bool shiftDown = false;
    bool ctrlDown = false;
    bool doubleClick = false;
    double verticalScrollCount = 0.0;
    double horizontalScrollCount = 0.0;
};
} // namespace
//=============================================================================
static double
gestureNumber(const ArrayOf& gesture, const std::string& name, double defaultValue)
{
    if (!gesture.isField(name)) {
        return defaultValue;
    }
    ArrayOf value = gesture.field(name);
    if (!value.isNumeric() || !value.isScalar()) {
        Error(L"Nelson:graphics:invalidPointerGestureField",
            L"Pointer gesture field %s must be a number.", utf8_to_wstring(name));
    }
    return value.asDoubleScalar();
}
//=============================================================================
static PointerGesture
parsePointerGesture(const ArrayOf& gesture)
{
    PointerGesture result;
    if (gesture.isRowVectorCharacterArray() || gesture.isScalarStringArray()) {
        // 'extend' = shift-left, 'alt' = right button, 'open' = left double click
        const std::wstring selectionType = gesture.asWideString();
        if (selectionType == L"extend") {
            result.shiftDown = true;
        } else if (selectionType == L"alt") {
            result.button = 2;
        } else if (selectionType == L"open") {
            result.doubleClick = true;
        }
        return result;
    }
    if (!gesture.isStruct() || !gesture.isScalar()) {
        Error(L"Nelson:graphics:invalidPointerGesture",
            L"Pointer gesture must be a SelectionType or a scalar struct.");
    }
    double button = gestureNumber(gesture, "Button", 1);
    if (button != 1 && button != 2 && button != 3) {
        Error(L"Nelson:graphics:invalidPointerButton", L"Button must be 1, 2 or 3.");
    }
    // the buttons held, as the page counts them: 1 left, 2 right, 4 middle; left and right
    // held together are the middle button
    if (gesture.isField("Buttons")) {
        const double buttons = gestureNumber(gesture, "Buttons", 1);
        if (buttons < 0 || buttons > 7 || buttons != std::floor(buttons)) {
            Error(L"Nelson:graphics:invalidPointerButtons",
                L"Buttons must be an integer from 0 to 7.");
        }
        const int held = static_cast<int>(buttons);
        if ((held & 4) != 0 || (held & 3) == 3) {
            button = 2;
        } else if ((held & 2) != 0) {
            button = 3;
        }
    }
    // a finger has one button; a pen and a mouse have the three
    if (gesture.isField("PointerType")) {
        const ArrayOf pointerType = gesture.field("PointerType");
        const std::wstring type
            = pointerType.isRowVectorCharacterArray() || pointerType.isScalarStringArray()
            ? pointerType.asWideString()
            : std::wstring();
        if (type != L"mouse" && type != L"touch" && type != L"pen") {
            Error(L"Nelson:graphics:invalidPointerType",
                L"PointerType must be 'mouse', 'touch' or 'pen'.");
        }
        if (type == L"touch" && button != 1) {
            Error(L"Nelson:graphics:invalidTouchButton", L"A touch has button 1 only.");
        }
    }
    // the page numbering: 0 left, 1 middle, 2 right
    result.button = static_cast<int>(button) - 1;
    result.doubleClick = gestureNumber(gesture, "ClickCount", 1) >= 2;
    result.verticalScrollCount = gestureNumber(gesture, "VerticalScrollCount", 0);
    result.horizontalScrollCount = gestureNumber(gesture, "HorizontalScrollCount", 0);
    if (gesture.isField("Modifiers")) {
        for (const std::wstring& modifier : gesture.field("Modifiers").asWideStringVector(false)) {
            if (modifier == L"shift") {
                result.shiftDown = true;
            } else if (modifier == L"control" || modifier == L"command") {
                result.ctrlDown = true;
            } else if (modifier != L"alt") {
                Error(L"Nelson:graphics:invalidPointerModifier",
                    L"Modifiers must be 'shift', 'control', 'alt' or 'command'.");
            }
        }
    }
    return result;
}
//=============================================================================
ArrayOfVector
Nelson::GraphicsGateway::figure_mouse_eventBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 5);
    nargoutcheck(nLhs, 0, 2);
    if (!argIn[0].isScalar() || (!argIn[0].isGraphicsObject() && !argIn[0].isNumeric())) {
        Error(L"Nelson:graphics:expectedGraphicsObject:expectedGraphicsObjectOrWebHandle",
            L"Expected graphics object or web graphics handle.");
    }
    const nelson_handle handle = argIn[0].isGraphicsObject()
        ? static_cast<const nelson_handle*>(argIn[0].dataPointer())[0]
        : static_cast<nelson_handle>(argIn[0].asDoubleScalar());
    if (isDeletedGraphicsObject(handle) || handle == HANDLE_ROOT_OBJECT
        || handle >= HANDLE_OFFSET_OBJECT) {
        Error(L"Nelson:graphics:expectedFigure:figureExpected", L"Figure object expected.");
    }
    std::wstring action = argIn[1].asWideString();
    if (action != L"press" && action != L"motion" && action != L"release" && action != L"scroll"
        && action != L"enter" && action != L"leave" && action != L"cancel") {
        Error(L"Nelson:graphics:invalidMouseAction",
            L"Action must be 'press', 'motion', 'release', 'scroll', 'enter', 'leave' or "
            L"'cancel'.");
    }
    ArrayOf position = argIn[2];
    position.promoteType(NLS_DOUBLE);
    if (position.elementCount() != 2) {
        Error(L"Nelson:graphics:expectedPoint", L"[x y] expected.");
    }
    const double* xy = static_cast<const double*>(position.dataPointer());
    bool viaWeb = argIn.size() > 3 && argIn[3].asWideString() == L"web";
    const PointerGesture gesture
        = argIn.size() > 4 ? parsePointerGesture(argIn[4]) : PointerGesture();
    const int button = gesture.button;
    const bool shiftDown = gesture.shiftDown;
    const bool ctrlDown = gesture.ctrlDown;
    const bool doubleClick = gesture.doubleClick;
    if (action == L"scroll") {
        // the wheel reaches the figure the same way from both entry points
        bool delivered = nlsWebGuiFigureScrollEvent(static_cast<int64_t>(handle), xy[0], xy[1],
            gesture.verticalScrollCount, gesture.horizontalScrollCount);
        ArrayOfVector retval;
        retval << ArrayOf::logicalScalar(delivered);
        if (nLhs > 1) {
            retval << ArrayOf::logicalScalar(false);
        }
        return retval;
    }
    bool delivered = false;
    bool listensToMotion = false;
    if (viaWeb) {
        // The mouse callbacks are queued, not run here: they execute at the
        // next drawnow()/pause(), never inside the statement of a running
        // script that drained this command (see nelson.graphics.internal.webFlushCallbacks).
        delivered = nlsWebGuiFigureMouseEvent(static_cast<int64_t>(handle),
            wstring_to_utf8(action).c_str(), xy[0], xy[1], &listensToMotion, button, shiftDown,
            ctrlDown, doubleClick);
    } else {
        GOFigureHost* host = getFigure(handle);
        delivered = host != nullptr
            && host->injectHostMouseEvent(
                action, xy[0], xy[1], button, shiftDown, ctrlDown, doubleClick);
    }
    ArrayOfVector retval;
    retval << ArrayOf::logicalScalar(delivered);
    if (nLhs > 1) {
        retval << ArrayOf::logicalScalar(listensToMotion);
    }
    return retval;
}
//=============================================================================
