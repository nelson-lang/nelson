//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "FigureRectangleTracking.hpp"
#include "GraphicsWaitEvents.hpp"
#include "GOFigure.hpp"
#include "GOFiguresManager.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "UnitsConversionHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static std::pair<double, double>
pointerInFigureUnits(GOFigure* figure);
static void
showRectangles(GOFigure* figure, const FigureRectangles& rectangles);
//=============================================================================
namespace {
    // Ends the input on the figure when the tracking stops, an error included.
    class BlockingInputScope
    {
        int64 _figureId;

    public:
        explicit BlockingInputScope(int64 figureId) : _figureId(figureId)
        {
            GOFigure* figure = findGOFigure(_figureId);
            if (figure != nullptr) {
                figure->blockingInput()++;
            }
        }
        BlockingInputScope(const BlockingInputScope&) = delete;
        BlockingInputScope&
        operator=(const BlockingInputScope&)
            = delete;
        ~BlockingInputScope()
        {
            GOFigure* figure = findGOFigure(_figureId);
            if (figure == nullptr) {
                return;
            }
            if (figure->blockingInput() > 0) {
                figure->blockingInput()--;
            }
            showRectangles(figure, {});
        }
    };
} // namespace
//=============================================================================
FigureRectangles
trackFigureRectangles(Evaluator* eval, int64 figureId, const FigureRectangles& initial,
    const RectanglesAtOffset& rectanglesAt)
{
    GOFigure* figure = findGOFigure(figureId);
    if (figure == nullptr || figure->pointerState().button == 0) {
        return initial;
    }
    const auto [startX, startY] = pointerInFigureUnits(figure);
    FigureRectangles current = initial;
    BlockingInputScope scope(figureId);
    showRectangles(figure, current);
    // the figure is looked up again at each turn: a callback may close it
    while (!graphicsWaitInterrupted(eval)) {
        processGraphicsWaitEvents(eval);
        figure = findGOFigure(figureId);
        if (figure == nullptr) {
            break;
        }
        const auto [x, y] = pointerInFigureUnits(figure);
        FigureRectangles next = rectanglesAt(x - startX, y - startY);
        if (next != current) {
            current = next;
            showRectangles(figure, current);
        }
        if (figure->pointerState().button == 0) {
            break;
        }
    }
    return current;
}
//=============================================================================
int64
currentOrNewFigure()
{
    int64 figureId = getCurrentFigure();
    if (figureId == -1) {
        std::vector<int64> figures = getFigureGraphicsObjects();
        figureId = figures.empty() ? createNewFigure() : figures.back();
    }
    return figureId;
}
//=============================================================================
FigureRectangles
rectanglesArgument(const ArrayOf& value, const std::wstring& functionName)
{
    if (!value.isNumeric() || value.isComplex() || value.isSparse() || value.nDims() != 2
        || value.columns() != 4 || value.rows() < 1) {
        Error(L"Nelson:" + functionName + L":incorrectNumcols",
            L"Rectangles must be an array of [x y width height] rows.");
    }
    ArrayOf values(value);
    values.promoteType(NLS_DOUBLE);
    const double* data = static_cast<const double*>(values.dataPointer());
    const indexType rows = values.rows();
    FigureRectangles rectangles(rows, std::vector<double>(4, 0.));
    for (indexType r = 0; r < rows; ++r) {
        for (indexType c = 0; c < 4; ++c) {
            rectangles[r][c] = data[r + c * rows];
        }
    }
    return rectangles;
}
//=============================================================================
ArrayOf
rectanglesToArray(const FigureRectangles& rectangles)
{
    const indexType rows = rectangles.size();
    double* data = static_cast<double*>(
        ArrayOf::allocateArrayOf(NLS_DOUBLE, rows * 4, stringVector(), false));
    for (indexType r = 0; r < rows; ++r) {
        for (indexType c = 0; c < 4; ++c) {
            data[r + c * rows] = rectangles[r][c];
        }
    }
    return ArrayOf(NLS_DOUBLE, Dimensions(rows, 4), data);
}
//=============================================================================
std::pair<double, double>
pointerInFigureUnits(GOFigure* figure)
{
    const GOFigurePointerState& pointer = figure->pointerState();
    const double width = figure->getLayoutWidth();
    const double height = figure->getLayoutHeight();
    if (width <= 0 || height <= 0) {
        return { pointer.x, pointer.y };
    }
    return convertFromPixels(figure->findStringProperty(GO_UNITS_PROPERTY_NAME_STR), pointer.x,
        pointer.y, width, height);
}
//=============================================================================
void
showRectangles(GOFigure* figure, const FigureRectangles& rectangles)
{
    figure->inputRectangles() = rectangles;
    figure->repaint();
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
