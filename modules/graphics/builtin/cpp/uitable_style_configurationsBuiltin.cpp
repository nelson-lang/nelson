//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "uitable_style_configurationsBuiltin.hpp"
#include "GOHelpers.hpp"
#include "GOUITable.h"
#include "GOFigure.hpp"
#include "GOPropertyNames.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// nelson.graphics.internal.uitableStyleConfigurations(t, configurations): stores the table built by
// addStyle / removeStyle in the read-only StyleConfigurations property and redraws.
ArrayOfVector
uitable_style_configurationsBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 0);
    if (!argIn[0].isGraphicsObject() || !argIn[0].isScalar()) {
        Error(L"Nelson:addStyle:uitableExpected", L"A uitable handle is expected.");
    }
    GOUITable* table
        = dynamic_cast<GOUITable*>(findGraphicsObject(argIn[0].asGraphicsObjectScalar(), false));
    if (!table) {
        Error(L"Nelson:addStyle:uitableExpected", L"A uitable handle is expected.");
    }
    if (!argIn[1].isTable()) {
        Error(L"Nelson:graphics:invalidStyleConfigurations",
            L"StyleConfigurations must be a table of styles.");
    }
    table->findProperty(GO_STYLE_CONFIGURATIONS_PROPERTY_NAME_STR)->set(argIn[1]);
    table->updateState();
    GOFigure* figure = table->getParentFigure();
    if (figure) {
        figure->setRenderingStateInvalid(true);
        if (!figure->isDrawLater()) {
            figure->repaint();
        }
    }
    return {};
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
