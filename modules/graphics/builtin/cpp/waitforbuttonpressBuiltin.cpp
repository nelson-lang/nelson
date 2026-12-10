//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "waitforbuttonpressBuiltin.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOFigure.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GraphicsWaitEvents.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// k = waitforbuttonpress: waits for a mouse press (k = 0) or a key press (k = 1) in the
// current figure. Closing the figure ends the wait with an error.
ArrayOfVector
waitforbuttonpressBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    ArrayOfVector retval;
    nargincheck(argIn, 0, 0);
    nargoutcheck(nLhs, 0, 1);
    int64 figureId = getCurrentFigure();
    if (figureId == -1) {
        std::vector<int64> figures = getFigureGraphicsObjects();
        figureId = figures.empty() ? createNewFigure() : figures.back();
    }
    GOFigure* figure = findGOFigure(figureId);
    if (figure == nullptr) {
        Error(L"Nelson:waitforbuttonpress:noCurrentFigure", L"Cannot get current figure.");
    }
    // the page sends every press to the engine and runs none of its gestures meanwhile
    figure->pressWait() = GOFigurePressWait::WAITING;
    figure->repaint();
    // the figure is looked up again at each turn: a callback may close it
    while (figure != nullptr && figure->pressWait() == GOFigurePressWait::WAITING
        && !graphicsWaitInterrupted(eval)) {
        processGraphicsWaitEvents(eval);
        figure = findGOFigure(figureId);
    }
    if (figure == nullptr) {
        Error(L"Nelson:UI:CancelWaitForKeyOrButtonPress",
            L"waitforbuttonpress exit because figure has been deleted.");
    }
    const GOFigurePressWait press = figure->pressWait();
    figure->pressWait() = GOFigurePressWait::NONE;
    figure->repaint();
    if (press == GOFigurePressWait::MOUSE || press == GOFigurePressWait::KEY) {
        retval << ArrayOf::doubleScalar(press == GOFigurePressWait::MOUSE ? 0. : 1.);
    }
    return retval;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
