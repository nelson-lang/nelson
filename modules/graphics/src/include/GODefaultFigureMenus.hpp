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
#include "nlsGraphics_exports.h"
#include "Types.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class GraphicsObject;
//=============================================================================
// The menus of a figure with MenuBar 'figure' (File, Edit, View, Insert, Tools)
// are uimenu children of the figure with HandleVisibility 'off': findall finds
// them, the window draws them before the menus of the user.
NLSGRAPHICS_IMPEXP void
syncDefaultFigureMenus(GraphicsObject* figure);
NLSGRAPHICS_IMPEXP bool
isDefaultFigureMenu(int64 handle);
//=============================================================================
} // namespace Nelson
//=============================================================================
