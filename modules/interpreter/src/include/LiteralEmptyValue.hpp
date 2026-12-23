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
#include <cstdint>
#include "ArrayOf.hpp"
#include "nlsInterpreter_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
enum class EmptyValueOrigin : uint8_t
{
    Unknown,
    Literal,
    Computed
};
//=============================================================================
// An assignment statement on an object marks its 0x0 double value before the overloaded
// subsasgn is called. The copies of the value keep the mark.
void
replaceByMarkedEmptyValue(const ArrayOf& base, ArrayOf& value, uint8_t instructionFlags);
//=============================================================================
inline void
markEmptyValue(const ArrayOf& base, ArrayOf& value, uint8_t instructionFlags)
{
    if (value.isEmpty(true) && (base.isClassType() || base.isHandle())) {
        replaceByMarkedEmptyValue(base, value, instructionFlags);
    }
}
//=============================================================================
NLSINTERPRETER_IMPEXP EmptyValueOrigin
emptyValueOrigin(const ArrayOf& value);
//=============================================================================
} // namespace Nelson
//=============================================================================
