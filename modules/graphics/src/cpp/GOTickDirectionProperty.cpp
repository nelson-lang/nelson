//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOTickDirectionProperty.hpp"
#include "GOPropertyValues.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static const wchar_t* TICK_DIRECTION_DICT[5] = { GO_PROPERTY_VALUE_IN_STR,
    GO_PROPERTY_VALUE_OUT_STR, GO_PROPERTY_VALUE_BOTH_STR, GO_PROPERTY_VALUE_NONE_STR, 0 };
//=============================================================================
GOTickDirectionProperty::GOTickDirectionProperty() : GORestrictedStringProperty(TICK_DIRECTION_DICT)
{
}
//=============================================================================
} // namespace Nelson
//=============================================================================
