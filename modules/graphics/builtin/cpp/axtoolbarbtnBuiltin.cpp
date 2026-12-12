//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "axtoolbarbtnBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOAxesToolbar.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOToolbarButton.hpp"
#include "GOToolbarDropdown.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// btn = nelson.graphics.internal.axtoolbarbtn(tb, isState): a new button of the axes toolbar tb,
// or of its export dropdown, first of its children as the newest one is.
// dd = nelson.graphics.internal.axtoolbarbtn(tb, 'dropdown'): a new export dropdown of tb.
ArrayOfVector
axtoolbarbtnBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 1);
    const int64 toolbarHandle = argIn[0].asGraphicsObjectScalar();
    GraphicsObject* toolbar = findGraphicsObject(toolbarHandle, false);
    const bool dropdown = argIn[1].isRowVectorCharacterArray();
    if (dynamic_cast<GOAxesToolbar*>(toolbar) == nullptr
        && (dropdown || dynamic_cast<GOToolbarDropdown*>(toolbar) == nullptr)) {
        Error(L"Nelson:graphics:axesToolbarParent", L"Parent must be an axes toolbar.");
    }
    GraphicsObject* button = dropdown
        ? static_cast<GraphicsObject*>(new GOToolbarDropdown)
        : static_cast<GraphicsObject*>(new GOToolbarButton(argIn[1].asLogicalScalar()));
    const int64 handle = assignGraphicsObject(button);
    static_cast<GOGObjectsProperty*>(button->findProperty(GO_PARENT_PROPERTY_NAME_STR))
        ->data({ toolbarHandle });
    auto* children
        = static_cast<GOGObjectsProperty*>(toolbar->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    std::vector<int64> values(children->data());
    values.insert(values.begin(), handle);
    children->data(values);
    return { graphicsObjectHandle(handle) };
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
