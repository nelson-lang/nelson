//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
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
//=============================================================================
// uitoolbar: a row of push and toggle tools at the top of a figure.
class NLSGRAPHICS_IMPEXP GOUIToolbar : public GraphicsObject
{
public:
    //=============================================================================
    GOUIToolbar();
    ~GOUIToolbar() override = default;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override;
    //=============================================================================
    void
    paintMe(RenderInterface& gc) override;
    //=============================================================================
private:
    //=============================================================================
    void
    constructProperties();
    void
    setupDefaults();
    //=============================================================================
};
//=============================================================================
// uipushtool and uitoggletool, the buttons of a uitoolbar.
class NLSGRAPHICS_IMPEXP GOUIToolButton : public GraphicsObject
{
public:
    //=============================================================================
    explicit GOUIToolButton(bool isToggleTool);
    ~GOUIToolButton() override = default;
    //=============================================================================
    std::wstring
    getType() override;
    //=============================================================================
    std::string
    getClassName() override;
    //=============================================================================
    void
    paintMe(RenderInterface& gc) override;
    //=============================================================================
    void
    updateState() override;
    //=============================================================================
    bool
    isToggleTool() const;
    //=============================================================================
    // A click in the figure toolbar: a toggle tool flips State, runs OnCallback or
    // OffCallback, then ClickedCallback.
    void
    onUserClick();
    //=============================================================================
    // Shows a state set elsewhere (the mode of the figure) without running a callback.
    void
    showState(bool on);
    //=============================================================================
private:
    //=============================================================================
    bool toggleTool;
    bool lastState = false;
    //=============================================================================
    void
    constructProperties();
    void
    setupDefaults();
    void
    runStateCallback(bool on);
    //=============================================================================
};
//=============================================================================
} // namespace Nelson
//=============================================================================
