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
#include <nlohmann/json.hpp>
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson {
class GOFigure;
class GraphicsObject;
void
appendWebFigureAxesMetadata(GOFigure* figure, int width, int height, nlohmann::json& result);
// A field of the InteractionOptions value of an axes (an on/off value as its name),
// empty when it has none.
ArrayOf
axesInteractionOption(GraphicsObject* axis, const char* name);
//=============================================================================
} // namespace Nelson
//=============================================================================
