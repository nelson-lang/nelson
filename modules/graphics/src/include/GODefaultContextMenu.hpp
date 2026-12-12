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
#include <string>
#include "nlsGraphics_exports.h"
#include "GOGObjectsProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class GraphicsObject;
//=============================================================================
// The ContextMenu of a legend, a colorbar or a data tip: the default menu is built
// at the first read, unless a value was set before. The menu of a legend or a
// colorbar has no parent; data tips share one menu held by their figure.
class NLSGRAPHICS_IMPEXP GODefaultContextMenuProperty : public GOGObjectsProperty
{
    GraphicsObject* owner;
    std::wstring kind;
    bool given = false;
    int64 built = -1;

public:
    GODefaultContextMenuProperty(GraphicsObject* go, const std::wstring& menuKind)
        : owner(go), kind(menuKind)
    {
    }
    ArrayOf
    get() override;
    void set(ArrayOf) override;
    // the menu built for this object alone, -1 without one
    int64
    ownedMenu();
};
//=============================================================================
} // namespace Nelson
//=============================================================================
