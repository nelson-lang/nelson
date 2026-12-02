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
#include <functional>
#include <string>
#include "ArrayOf.hpp"
#include "GraphicsObject.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
// Default values (Default<Type><Property>) held by a figure or a UI container. An object
// created inside takes the value of its nearest holder, then the one of the root.
//=============================================================================
namespace Nelson {
//=============================================================================
// Splits Default<Type><Property> into the object type and the property name.
NLSGRAPHICS_IMPEXP bool
splitGraphicsDefaultPropertyName(
    const std::wstring& name, std::wstring& objectType, std::wstring& propertyName);
//=============================================================================
// Default<Type><Property> for an object type, empty when the type takes no default.
NLSGRAPHICS_IMPEXP std::wstring
graphicsDefaultPropertyName(const std::wstring& objectType, const std::wstring& propertyName);
//=============================================================================
// A default set by the user on the root, without refreshing the root.
NLSGRAPHICS_IMPEXP bool
findRootUserDefaultProperty(const std::wstring& name, ArrayOf& value);
//=============================================================================
NLSGRAPHICS_IMPEXP bool
canHoldDefaultProperties(GraphicsObject* holder);
//=============================================================================
// False while no figure or container holds a default: creation skips the lookup.
NLSGRAPHICS_IMPEXP bool
hasHeldDefaultProperties();
//=============================================================================
// Stores a default on the holder, 'remove' deletes it.
NLSGRAPHICS_IMPEXP void
setHeldDefaultProperty(GraphicsObject* holder, const std::wstring& name, const ArrayOf& value);
//=============================================================================
// The default seen from the holder: its own one, else those of its ancestors and the root.
NLSGRAPHICS_IMPEXP bool
getHeldDefaultProperty(GraphicsObject* holder, const std::wstring& name, ArrayOf& value);
//=============================================================================
// Sets on a new or reset object the defaults held by the parent and its ancestors.
// skipProperty, when given, leaves some properties as they are.
NLSGRAPHICS_IMPEXP void
applyHeldDefaultProperties(GraphicsObject* go, GraphicsObject* parent,
    const std::function<bool(const std::wstring&)>& skipProperty = nullptr);
//=============================================================================
// True when the property of the object comes from a default set by the user, on one of its
// ancestors or on the root: the theme of the figure leaves it.
NLSGRAPHICS_IMPEXP bool
hasUserDefaultFor(GraphicsObject* go, const std::wstring& propertyName);
//=============================================================================
// That default value, from the nearest holder or else the root.
NLSGRAPHICS_IMPEXP bool
findUserDefaultFor(GraphicsObject* go, const std::wstring& propertyName, ArrayOf& value);
//=============================================================================
NLSGRAPHICS_IMPEXP void
forgetHeldDefaultProperties(GraphicsObject* holder);
//=============================================================================
NLSGRAPHICS_IMPEXP GraphicsObject*
graphicsObjectParent(GraphicsObject* go);
//=============================================================================
} // namespace Nelson
//=============================================================================
