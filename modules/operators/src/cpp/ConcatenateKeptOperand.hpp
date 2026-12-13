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
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// The operand kept next to an empty one still takes the numeric, logical or
// char class that every operand decides together ([int8([]), 1] is int8).
inline ArrayOf
concatenateKeptOperand(const ArrayOf& value, NelsonType commonType)
{
    ArrayOf kept(value);
    switch (commonType) {
    case NLS_LOGICAL:
    case NLS_UINT8:
    case NLS_INT8:
    case NLS_UINT16:
    case NLS_INT16:
    case NLS_UINT32:
    case NLS_INT32:
    case NLS_UINT64:
    case NLS_INT64:
    case NLS_SINGLE:
    case NLS_DOUBLE:
    case NLS_SCOMPLEX:
    case NLS_DCOMPLEX:
    case NLS_CHAR: {
        kept.promoteType(commonType);
    } break;
    default: {
    } break;
    }
    return kept;
}
//=============================================================================
// When every operand of a sparse concatenation is empty, dense empties of the
// same sizes give the result shape (the dense rule); false otherwise.
inline bool
sparseEmptyPlaceholders(
    const ArrayOfVector& operands, NelsonType sparseType, ArrayOfVector& placeholders)
{
    for (const auto& arg : operands) {
        if (!arg.isEmpty()) {
            return false;
        }
    }
    for (const auto& arg : operands) {
        placeholders.push_back(
            ArrayOf(sparseType, arg.dimensions(), ArrayOf::allocateArrayOf(sparseType, 0), false));
    }
    return true;
}
//=============================================================================
// A graphics concatenation takes the class its nonempty operands share (Graphics
// when they differ); with no element, the class of its first graphics operand.
// The cost grows with the operand count, never with the element count.
inline void
settleGraphicsConcatenationClass(ArrayOf& result, const ArrayOfVector& operands)
{
    if (!result.isGraphicsObject()) {
        return;
    }
    const bool noElement = result.isEmpty();
    std::string commonClassName;
    for (const auto& arg : operands) {
        if (!arg.isGraphicsObject() || (arg.isEmpty() && !noElement)) {
            continue;
        }
        std::string className = arg.graphicsObjectClassName();
        if (noElement) {
            result.setGraphicsObjectClassName(className);
            return;
        }
        if (commonClassName.empty()) {
            commonClassName = std::move(className);
        } else if (commonClassName != className) {
            commonClassName = NLS_GRAPHICS_OBJECT_CLASS_STR;
            break;
        }
    }
    if (!commonClassName.empty()) {
        result.setGraphicsObjectClassName(commonClassName);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
