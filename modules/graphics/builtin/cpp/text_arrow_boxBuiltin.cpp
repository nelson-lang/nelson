//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "text_arrow_boxBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOAnnotation.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// box = nelson.graphics.internal.textArrowBox(h): the box of the text of a text arrow, its margin
// included, in fractions of its figure from the bottom left corner; empty without text.
ArrayOfVector
text_arrow_boxBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    auto* annotation
        = dynamic_cast<GOAnnotation*>(findGraphicsObject(argIn[0].asGraphicsObjectScalar(), false));
    if (!annotation || annotation->getKind() != GOAnnotationKind::TextArrow) {
        Error(L"Nelson:graphics:expectedTextArrow", L"A text arrow expected.");
    }
    GOFigure* figure = annotation->getParentFigure();
    const double width = figure ? figure->getLayoutWidth() : 560.0;
    const double height = figure ? figure->getLayoutHeight() : 420.0;
    const std::vector<double> box = annotation->textArrowBox(width, height);
    if (box.empty() || width <= 0 || height <= 0) {
        return { ArrayOf::empty() };
    }
    double* values = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, 4));
    values[0] = box[0] / width;
    values[1] = box[1] / height;
    values[2] = box[2] / width;
    values[3] = box[3] / height;
    return { ArrayOf(NLS_DOUBLE, Dimensions(1, 4), values) };
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
