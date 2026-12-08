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
#include "ArrayOf.hpp"
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class GraphicsObject;
//=============================================================================
// Checks a value given to set() against the rules of the property (type, size,
// sign, allowed words...) that its stored property class does not apply itself.
// Raises an error when the value is refused.
NLSGRAPHICS_IMPEXP void
checkPropertyValueRules(GraphicsObject* go, const std::wstring& name, const ArrayOf& value);
//=============================================================================
} // namespace Nelson
//=============================================================================
