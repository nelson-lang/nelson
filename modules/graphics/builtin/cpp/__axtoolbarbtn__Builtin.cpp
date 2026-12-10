//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "__axtoolbarbtn__Builtin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOAxesToolbar.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOToolbarButton.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
// btn = __axtoolbarbtn__(tb, isState): a new button of the axes toolbar tb, first of
// its children as the newest one is.
ArrayOfVector
__axtoolbarbtn__Builtin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 2);
    nargoutcheck(nLhs, 0, 1);
    const int64 toolbarHandle = argIn[0].asGraphicsObjectScalar();
    auto* toolbar = dynamic_cast<GOAxesToolbar*>(findGraphicsObject(toolbarHandle, false));
    if (toolbar == nullptr) {
        Error(L"Nelson:graphics:axesToolbarParent", L"Parent must be an axes toolbar.");
    }
    auto* button = new GOToolbarButton(argIn[1].asLogicalScalar());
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
