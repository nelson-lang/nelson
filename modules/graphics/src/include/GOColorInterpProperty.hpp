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
#include "GORestrictedStringColorProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
class GOColorInterpProperty : public GORestrictedStringColorProperty
{
public:
    explicit GOColorInterpProperty(bool withAuto = false);
    ~GOColorInterpProperty() override = default;
};
//=============================================================================
} // namespace Nelson
//=============================================================================
