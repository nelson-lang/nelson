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
#include <string>
#include "Types.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class GraphicsObject;
//=============================================================================
// Registers, as hidden properties, the properties the reference keeps hidden for the
// type of the object (modes, selection state, colorbar ruler names...). isprop sees
// them, properties and get(h) do not list them. Names the object already has are kept;
// added receives the names registered.
NLSGRAPHICS_IMPEXP void
registerReferenceHiddenProperties(GraphicsObject* go, wstringVector& added);
//=============================================================================
// True when the table above adds this name to this type.
NLSGRAPHICS_IMPEXP bool
isReferenceHiddenExtraProperty(const std::wstring& type, const std::wstring& name);
//=============================================================================
// True when the value is computed from other properties (aliases, colorbar side,
// orientation and colormap): a copy of the object does not copy it.
NLSGRAPHICS_IMPEXP bool
isReferenceHiddenDerivedProperty(const std::wstring& type, const std::wstring& name);
//=============================================================================
// Property a hidden alias stands for (a colorbar YLim is its Limits); the name itself
// for any other name. set and get go through the property the alias stands for.
NLSGRAPHICS_IMPEXP std::wstring
referenceHiddenAliasTarget(const std::wstring& type, const std::wstring& name);
//=============================================================================
// After set(h, name, value): a hidden <name>Mode added by the table turns 'manual'.
NLSGRAPHICS_IMPEXP void
markReferenceHiddenModeManual(GraphicsObject* go, const std::wstring& name);
//=============================================================================
} // namespace Nelson
//=============================================================================
