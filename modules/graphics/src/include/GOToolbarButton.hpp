//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include "GraphicsObject.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
class GOAxesToolbar;
//=============================================================================
// A button of an axes toolbar: a push button runs ButtonPushedFcn, a state button
// flips Value and runs ValueChangedFcn. A button axtoolbar makes for a mode keeps the
// name of that mode: the figure window runs the mode itself while no callback is set.
class NLSGRAPHICS_IMPEXP GOToolbarButton : public GraphicsObject
{
public:
    explicit GOToolbarButton(bool isStateButton);
    ~GOToolbarButton() override = default;
    std::wstring
    getType() override;
    std::string
    getClassName() override;
    void
    paintMe(RenderInterface& gc) override;
    bool
    isStateButton() const
    {
        return stateButton;
    }
    // A click in the figure window.
    void
    onUserClick();
    // A click on a button whose mode the figure window runs: only SelectionChangedFcn.
    void
    onUserSelect();

private:
    bool stateButton;
    GOAxesToolbar*
    axesToolbar();
    ArrayOf
    toolbarAxes();
    void
    constructProperties();
    void
    setupDefaults();
};
//=============================================================================
} // namespace Nelson
//=============================================================================
