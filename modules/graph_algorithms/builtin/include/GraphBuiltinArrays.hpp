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
#include <cmath>
#include <limits>
#include <vector>
#include "ArrayOf.hpp"
#include "GraphCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithmsGateway {
//=============================================================================
/** 1-by-n (row) or n-by-1 double array of 0-based indices + 1; invalidIndex -> 0. */
inline ArrayOf
indexArray(const std::vector<GraphAlgorithms::index_t>& values, bool row)
{
    const indexType n = static_cast<indexType>(values.size());
    ArrayOf out = row ? ArrayOf::doubleMatrix2d(1, n) : ArrayOf::doubleMatrix2d(n, 1);
    auto* data = static_cast<double*>(out.readWriteDataPointer());
    for (indexType k = 0; k < n; ++k) {
        data[k]
            = values[k] == GraphAlgorithms::invalidIndex ? 0.0 : static_cast<double>(values[k]) + 1;
    }
    return out;
}
//=============================================================================
inline ArrayOf
doubleArray(const std::vector<double>& values, bool row)
{
    const indexType n = static_cast<indexType>(values.size());
    ArrayOf out = row ? ArrayOf::doubleMatrix2d(1, n) : ArrayOf::doubleMatrix2d(n, 1);
    auto* data = static_cast<double*>(out.readWriteDataPointer());
    for (indexType k = 0; k < n; ++k) {
        data[k] = values[k];
    }
    return out;
}
//=============================================================================
/** Column cell array of rows of 1-based indices. */
inline ArrayOf
cellOfRows(const std::vector<std::vector<GraphAlgorithms::index_t>>& rows)
{
    Dimensions dims(static_cast<indexType>(rows.size()), 1);
    if (rows.empty()) {
        return ArrayOf::emptyCell(Dimensions(0, 1));
    }
    auto* elements = static_cast<ArrayOf*>(
        ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, rows.size(), stringVector(), false));
    for (size_t k = 0; k < rows.size(); ++k) {
        elements[k] = indexArray(rows[k], true);
    }
    return ArrayOf(NLS_CELL_ARRAY, dims, elements);
}
//=============================================================================
/** Nonnegative integer limit; Inf gives the largest index. */
inline GraphAlgorithms::index_t
toLimit(const ArrayOf& value)
{
    double v = value.asDoubleScalar();
    if (std::isinf(v) && v > 0) {
        return std::numeric_limits<GraphAlgorithms::index_t>::max();
    }
    if (!(v >= 0)) {
        return 0;
    }
    return static_cast<GraphAlgorithms::index_t>(v);
}
//=============================================================================
} // namespace Nelson::GraphAlgorithmsGateway
//=============================================================================
