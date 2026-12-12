//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "figure_pointer_stateBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "GOGObjectsProperty.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static ArrayOf
handleOrEmpty(int64 handle);
//=============================================================================
// s = nelson.graphics.internal.figurePointerState(fig): the pointer state the engine keeps for a
// figure. Position, PreviousPosition and PressPosition are [x y] pixels from the bottom-left
// corner; Button is 0 (none), 1 (left), 2 (middle) or 3 (right); Modifiers is a cell of
// 'shift' and 'control'; WheelCount is [vertical horizontal] notches of the last wheel
// event; HitObject and HitAxes are the objects under the last press; CaptureObject owns
// the drag until the release; RotatingAxes is the axes a default left drag rotates;
// Inside is true while the pointer is over the figure.
ArrayOfVector
figure_pointer_stateBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    GOFigure* figure = nullptr;
    if (argIn[0].isGraphicsObject() && argIn[0].isScalar()) {
        const int64 handle = argIn[0].asGraphicsObjectScalar();
        if (handle >= 0 && handle < HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(handle)) {
            figure = findGOFigure(handle);
        }
    }
    if (figure == nullptr) {
        Error(L"Nelson:graphics:expectedFigure", L"Figure object expected.");
    }
    const GOFigurePointerState& pointer = figure->pointerState();
    wstringVector modifiers;
    if (pointer.shift) {
        modifiers.push_back(L"shift");
    }
    if (pointer.control) {
        modifiers.push_back(L"control");
    }
    ArrayOf* cells = (ArrayOf*)ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, modifiers.size());
    for (size_t k = 0; k < modifiers.size(); ++k) {
        cells[k] = ArrayOf::characterArray(modifiers[k]);
    }
    wstringVector names = { L"Position", L"PreviousPosition", L"PressPosition", L"Button",
        L"Modifiers", L"ClickCount", L"WheelCount", L"HitObject", L"HitAxes", L"CaptureObject",
        L"RotatingAxes", L"Inside" };
    ArrayOfVector values;
    values << ArrayOf::doubleRowVector(std::vector<double> { pointer.x, pointer.y });
    values << ArrayOf::doubleRowVector(
        std::vector<double> { pointer.previousX, pointer.previousY });
    values << ArrayOf::doubleRowVector(std::vector<double> { pointer.pressX, pointer.pressY });
    values << ArrayOf::doubleScalar(pointer.button);
    values << ArrayOf(NLS_CELL_ARRAY, Dimensions(1, modifiers.size()), cells);
    values << ArrayOf::doubleScalar(pointer.clickCount);
    values << ArrayOf::doubleRowVector(
        std::vector<double> { pointer.wheelVertical, pointer.wheelHorizontal });
    values << handleOrEmpty(pointer.hitObject);
    values << handleOrEmpty(pointer.hitAxes);
    values << handleOrEmpty(pointer.captureObject);
    values << handleOrEmpty(pointer.rotateAxes);
    values << ArrayOf::logicalScalar(pointer.inside);
    ArrayOfVector retval;
    retval << ArrayOf::structScalar(names, values);
    return retval;
}
//=============================================================================
ArrayOf
handleOrEmpty(int64 handle)
{
    GOGObjectsProperty property;
    if (handle >= 0 && !isDeletedGraphicsObject(handle)) {
        property.append(handle);
    }
    return property.get();
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
