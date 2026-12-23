//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "LiteralEmptyValue.hpp"
#include "Bytecode.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static ArrayOf
createMarkedEmpty();
static const ArrayOf&
literalEmpty();
static const ArrayOf&
computedEmpty();
//=============================================================================
void
replaceByMarkedEmptyValue(const ArrayOf& base, ArrayOf& value, uint8_t instructionFlags)
{
    // '' written in the statement also deletes elements of an MException array and of a gpuArray
    if (value.dataClass() == NLS_CHAR && (instructionFlags & INST_FLAG_LITERAL_EMPTY) != 0
        && (base.isClassType() ? base.classType() == "MException"
                               : base.isHandle() && base.handleCategory() == "gpuArray")) {
        value = literalEmpty();
        return;
    }
    if (value.dataClass() != NLS_DOUBLE || value.isSparse()) {
        return;
    }
    value = (instructionFlags & INST_FLAG_LITERAL_EMPTY) != 0 ? literalEmpty() : computedEmpty();
}
//=============================================================================
EmptyValueOrigin
emptyValueOrigin(const ArrayOf& value)
{
    if (!value.isEmpty(true) || value.dataClass() != NLS_DOUBLE || value.isSparse()) {
        return EmptyValueOrigin::Unknown;
    }
    const void* data = value.dataPointer();
    if (data == literalEmpty().dataPointer()) {
        return EmptyValueOrigin::Literal;
    }
    return data == computedEmpty().dataPointer() ? EmptyValueOrigin::Computed
                                                 : EmptyValueOrigin::Unknown;
}
//=============================================================================
static ArrayOf
createMarkedEmpty()
{
    // one allocated element gives this empty array its own address, shared by its copies
    void* data = ArrayOf::allocateArrayOf(NLS_DOUBLE, 1, stringVector(), true);
    return ArrayOf(NLS_DOUBLE, Dimensions(0, 0), data);
}
//=============================================================================
static const ArrayOf&
literalEmpty()
{
    static const ArrayOf marked = createMarkedEmpty();
    return marked;
}
//=============================================================================
static const ArrayOf&
computedEmpty()
{
    static const ArrayOf marked = createMarkedEmpty();
    return marked;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
