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
#include <vector>
#include "GraphicsObject.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
// Colors of UI components that follow the light or dark theme of their figure.
// A color keeps following the theme until the user sets it, at creation or later.
//=============================================================================
namespace Nelson {
//=============================================================================
// Colors drawn by the renderers around the components (tab bar, table headers).
struct ThemeChromeColors
{
    bool dark = false;
    std::vector<double> surface; // panels, buttons, table headers
    std::vector<double> input; // edit fields, lists, table cells
    std::vector<double> foreground; // text
    std::vector<double> tabBar; // tab bar and unselected tabs
    std::vector<double> tabBorder; // tab outlines and tab page frame
    std::vector<double> rowNumber; // numbers of a table row header
};
//=============================================================================
NLSGRAPHICS_IMPEXP ThemeChromeColors
themeChromeColors(bool dark);
//=============================================================================
// True when the figure holding the object has the dark theme.
NLSGRAPHICS_IMPEXP bool
isDarkThemed(GraphicsObject* object);
//=============================================================================
NLSGRAPHICS_IMPEXP ThemeChromeColors
themeChromeColorsOf(GraphicsObject* object);
//=============================================================================
// At creation, before the first updateState: colors given by the caller are the
// user's, the others take the theme of the figure.
NLSGRAPHICS_IMPEXP void
applyThemeColorsAtCreation(GraphicsObject* object);
//=============================================================================
// Sets the theme colors the user did not choose. Returns true when one changed.
NLSGRAPHICS_IMPEXP bool
applyThemeColors(GraphicsObject* object, bool dark);
//=============================================================================
// A color set by the user no longer follows the theme.
NLSGRAPHICS_IMPEXP void
markThemeColorSetByUser(GraphicsObject* object, const std::wstring& propertyName);
//=============================================================================
NLSGRAPHICS_IMPEXP void
forgetThemeColors(GraphicsObject* object);
//=============================================================================
// Containers whose children follow the theme too.
NLSGRAPHICS_IMPEXP bool
isThemeContainer(GraphicsObject* object);
//=============================================================================
} // namespace Nelson
//=============================================================================
