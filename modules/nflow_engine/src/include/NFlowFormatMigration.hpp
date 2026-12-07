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
#include "nlsNflow_engine_exports.h"
#include <nlohmann/json.hpp>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// Migrates a diagram of an older format generation to the current one, in
// place. A diagram whose "format" is "nflow-2" or absent gives the Frequency of
// a sine block in Hz: it becomes rad/s (a number is multiplied by 2*pi, an
// expression f becomes "2*pi*(f)"); a signalGenerator block without Units gets
// Units "Hertz" (nflow-3 defaults to "rad/sec"). This applies at every
// subsystem level, and the format becomes "nflow-3". Any other diagram is left unchanged. Returns
// true when the diagram was migrated.
NLSNFLOW_ENGINE_IMPEXP bool
migrateLegacyDiagram(nlohmann::json& diagram);
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
