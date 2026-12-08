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
#include "GORestrictedStringProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Tick direction of axes, rulers and colorbars: in, out, both or none.
class GOTickDirectionProperty : public GORestrictedStringProperty
{
public:
    GOTickDirectionProperty();
    ~GOTickDirectionProperty() override = default;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
