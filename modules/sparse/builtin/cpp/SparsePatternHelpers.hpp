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
#include "Error.hpp"
#include "ErrorID.hpp"
#include "OverloadRequired.hpp"
#include <Eigen/Sparse>
#include <algorithm>
#include <string>
#include <vector>
//=============================================================================
// Helpers shared by the fill-reducing ordering builtins (amd, colamd): they
// only need the pattern of the structural nonzeros of a sparse or full matrix.
//=============================================================================
namespace Nelson::SparsePatternHelpers {
//=============================================================================
// Compressed column pattern: the row indices of column j are
// rowIndex[columnStart[j]] ... rowIndex[columnStart[j + 1] - 1], in increasing order.
struct ColumnPattern
{
    signedIndexType rows = 0;
    signedIndexType columns = 0;
    std::vector<signedIndexType> columnStart;
    std::vector<signedIndexType> rowIndex;
};
//=============================================================================
template <class T>
void
appendSparsePattern(const ArrayOf& value, bool skipDiagonal, ColumnPattern& pattern)
{
    using SparseMatrix = Eigen::SparseMatrix<T, 0, signedIndexType>;
    const auto* matrix = static_cast<const SparseMatrix*>(value.sparseDataPointer());
    if (matrix == nullptr) {
        return;
    }
    pattern.rowIndex.reserve(static_cast<size_t>(matrix->nonZeros()));
    bool sorted = true;
    for (signedIndexType col = 0; col < matrix->outerSize(); ++col) {
        signedIndexType previous = -1;
        for (typename SparseMatrix::InnerIterator it(*matrix, col); it; ++it) {
            signedIndexType row = it.row();
            if (it.value() == T(0) || (skipDiagonal && row == col)) {
                continue;
            }
            sorted = sorted && (row > previous);
            previous = row;
            pattern.rowIndex.push_back(row);
        }
        pattern.columnStart[static_cast<size_t>(col) + 1]
            = static_cast<signedIndexType>(pattern.rowIndex.size());
    }
    if (sorted) {
        return;
    }
    // unsorted or duplicated row indices: rebuild every column in increasing order
    std::vector<signedIndexType> rowIndex;
    rowIndex.reserve(pattern.rowIndex.size());
    for (signedIndexType col = 0; col < pattern.columns; ++col) {
        auto first = pattern.rowIndex.begin() + pattern.columnStart[static_cast<size_t>(col)];
        auto last = pattern.rowIndex.begin() + pattern.columnStart[static_cast<size_t>(col) + 1];
        std::sort(first, last);
        last = std::unique(first, last);
        pattern.columnStart[static_cast<size_t>(col)]
            = static_cast<signedIndexType>(rowIndex.size());
        rowIndex.insert(rowIndex.end(), first, last);
    }
    pattern.columnStart[static_cast<size_t>(pattern.columns)]
        = static_cast<signedIndexType>(rowIndex.size());
    pattern.rowIndex.swap(rowIndex);
}
//=============================================================================
template <class T>
void
appendDensePattern(const ArrayOf& value, bool skipDiagonal, ColumnPattern& pattern)
{
    const T* data = static_cast<const T*>(value.dataPointer());
    for (signedIndexType col = 0; col < pattern.columns; ++col) {
        const T* column = data + static_cast<size_t>(col) * static_cast<size_t>(pattern.rows);
        for (signedIndexType row = 0; row < pattern.rows; ++row) {
            if (column[row] == T(0) || (skipDiagonal && row == col)) {
                continue;
            }
            pattern.rowIndex.push_back(row);
        }
        pattern.columnStart[static_cast<size_t>(col) + 1]
            = static_cast<signedIndexType>(pattern.rowIndex.size());
    }
}
//=============================================================================
inline ColumnPattern
columnPattern(const ArrayOf& value, bool skipDiagonal, const std::string& functionName)
{
    ColumnPattern pattern;
    pattern.rows = static_cast<signedIndexType>(value.rows());
    pattern.columns = static_cast<signedIndexType>(value.columns());
    pattern.columnStart.assign(static_cast<size_t>(pattern.columns) + 1, 0);
    if (value.isSparse()) {
        switch (value.dataClass()) {
        case NLS_LOGICAL:
            appendSparsePattern<logical>(value, skipDiagonal, pattern);
            break;
        case NLS_DOUBLE:
            appendSparsePattern<double>(value, skipDiagonal, pattern);
            break;
        case NLS_SINGLE:
            appendSparsePattern<single>(value, skipDiagonal, pattern);
            break;
        case NLS_DCOMPLEX:
            appendSparsePattern<doublecomplex>(value, skipDiagonal, pattern);
            break;
        case NLS_SCOMPLEX:
            appendSparsePattern<singlecomplex>(value, skipDiagonal, pattern);
            break;
        default:
            OverloadRequired(functionName);
        }
    } else {
        switch (value.dataClass()) {
        case NLS_LOGICAL:
            appendDensePattern<logical>(value, skipDiagonal, pattern);
            break;
        case NLS_SINGLE:
            appendDensePattern<single>(value, skipDiagonal, pattern);
            break;
        case NLS_DOUBLE:
            appendDensePattern<double>(value, skipDiagonal, pattern);
            break;
        case NLS_SCOMPLEX:
            appendDensePattern<singlecomplex>(value, skipDiagonal, pattern);
            break;
        case NLS_DCOMPLEX:
            appendDensePattern<doublecomplex>(value, skipDiagonal, pattern);
            break;
        default:
            OverloadRequired(functionName);
        }
    }
    return pattern;
}
//=============================================================================
inline void
checkOrderingInput(const ArrayOf& value)
{
    if (!value.is2D()) {
        Error(L"Nelson:validators:mustBeMatrix", L"%s must be a 2-D matrix.", L"Value");
    }
    if (!value.isNumeric() && !value.isLogical()) {
        Error(L"Nelson:types:numericOrLogical2DExpected",
            L"A numeric or logical 2-D matrix expected.");
    }
    switch (value.dataClass()) {
    case NLS_LOGICAL:
    case NLS_SINGLE:
    case NLS_DOUBLE:
    case NLS_SCOMPLEX:
    case NLS_DCOMPLEX:
        break;
    default:
        Error(L"Nelson:types:floatingPointOrLogical2DExpected",
            L"A floating-point or logical 2-D matrix expected.");
    }
}
//=============================================================================
// 0-based order to a 1-based row vector of doubles
inline ArrayOf
permutationToArray(const std::vector<signedIndexType>& permutation)
{
    double* data = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, permutation.size()));
    for (size_t k = 0; k < permutation.size(); ++k) {
        data[k] = static_cast<double>(permutation[k] + 1);
    }
    return ArrayOf(NLS_DOUBLE, Dimensions(1, permutation.size()), data, false);
}
//=============================================================================
} // namespace Nelson::SparsePatternHelpers
//=============================================================================
