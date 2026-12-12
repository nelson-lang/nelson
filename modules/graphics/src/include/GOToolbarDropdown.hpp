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
//=============================================================================
// The export button of an axes toolbar: a dropdown whose push buttons save or copy the
// axes. Its Type is empty, as in the reference; the engine knows it as toolbardropdown.
class NLSGRAPHICS_IMPEXP GOToolbarDropdown : public GraphicsObject
{
public:
    GOToolbarDropdown();
    ~GOToolbarDropdown() override = default;
    std::wstring
    getType() override;
    std::string
    getClassName() override;
    void
    paintMe(RenderInterface& gc) override;

private:
    void
    constructProperties();
    void
    setupDefaults();
};
//=============================================================================
} // namespace Nelson
//=============================================================================
