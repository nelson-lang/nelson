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
#include "GORestrictedStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class GONextPlotModeProperty : public GORestrictedStringProperty
{
public:
    explicit GONextPlotModeProperty(bool forFigure = false);
    ~GONextPlotModeProperty() override = default;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
