//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "SparsityPattern.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "OverloadRequired.hpp"
#include <Eigen/Sparse>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    template <class T>
    void
    appendSparsePattern(
        const ArrayOf& value, std::vector<std::vector<signedIndexType>>& rowsToColumns)
    {
        using SparseMatrix = Eigen::SparseMatrix<T, 0, signedIndexType>;
        const auto* matrix = static_cast<const SparseMatrix*>(value.sparseDataPointer());
        for (signedIndexType col = 0; col < matrix->outerSize(); ++col) {
            for (typename SparseMatrix::InnerIterator it(*matrix, col); it; ++it) {
                if (it.value() == T(0)) {
                    continue;
                }
                rowsToColumns[static_cast<size_t>(it.row())].push_back(it.col());
            }
        }
    }
    //=============================================================================
    template <class T>
    void
    appendDensePattern(
        const ArrayOf& value, std::vector<std::vector<signedIndexType>>& rowsToColumns)
    {
        const T* data = static_cast<const T*>(value.dataPointer());
        for (indexType col = 0; col < value.columns(); ++col) {
            for (indexType row = 0; row < value.rows(); ++row) {
                if (data[row + col * value.rows()] != T(0)) {
                    rowsToColumns[static_cast<size_t>(row)].push_back(
                        static_cast<signedIndexType>(col));
                }
            }
        }
    }
    //=============================================================================
    std::vector<std::vector<signedIndexType>>
    densePattern(const ArrayOf& value, const std::string& functionName)
    {
        std::vector<std::vector<signedIndexType>> rowsToColumns(static_cast<size_t>(value.rows()));
        switch (value.dataClass()) {
        case NLS_LOGICAL:
            appendDensePattern<logical>(value, rowsToColumns);
            break;
        case NLS_SINGLE:
            appendDensePattern<single>(value, rowsToColumns);
            break;
        case NLS_DOUBLE:
            appendDensePattern<double>(value, rowsToColumns);
            break;
        case NLS_SCOMPLEX:
            appendDensePattern<singlecomplex>(value, rowsToColumns);
            break;
        case NLS_DCOMPLEX:
            appendDensePattern<doublecomplex>(value, rowsToColumns);
            break;
        default:
            OverloadRequired(functionName);
        }
        return rowsToColumns;
    }
    //=============================================================================
    std::vector<std::vector<signedIndexType>>
    sparsePattern(const ArrayOf& value, const std::string& functionName)
    {
        std::vector<std::vector<signedIndexType>> rowsToColumns(static_cast<size_t>(value.rows()));
        switch (value.dataClass()) {
        case NLS_LOGICAL:
            appendSparsePattern<logical>(value, rowsToColumns);
            break;
        case NLS_DOUBLE:
            appendSparsePattern<double>(value, rowsToColumns);
            break;
        case NLS_SINGLE:
            appendSparsePattern<single>(value, rowsToColumns);
            break;
        case NLS_DCOMPLEX:
            appendSparsePattern<doublecomplex>(value, rowsToColumns);
            break;
        case NLS_SCOMPLEX:
            appendSparsePattern<singlecomplex>(value, rowsToColumns);
            break;
        default:
            OverloadRequired(functionName);
        }
        return rowsToColumns;
    }
    //=============================================================================
    bool
    isFloatingPointOrLogicalClass(const ArrayOf& value)
    {
        switch (value.dataClass()) {
        case NLS_LOGICAL:
        case NLS_SINGLE:
        case NLS_DOUBLE:
        case NLS_SCOMPLEX:
        case NLS_DCOMPLEX:
            return true;
        default:
            return false;
        }
    }
    //=============================================================================
} // namespace
//=============================================================================
std::vector<std::vector<signedIndexType>>
sparsityPattern(const ArrayOf& value, const std::string& functionName)
{
    if (!value.is2D()) {
        Error(L"Nelson:validators:mustBeMatrix", L"%s must be a 2-D matrix.", L"Value");
    }
    if (!value.isNumeric() && !value.isLogical()) {
        Error(L"Nelson:types:numericOrLogical2DExpected",
            L"A numeric or logical 2-D matrix expected.");
    }
    if (!isFloatingPointOrLogicalClass(value)) {
        Error(L"Nelson:types:floatingPointOrLogical2DExpected",
            L"A floating-point or logical 2-D matrix expected.");
    }
    return value.isSparse() ? sparsePattern(value, functionName)
                            : densePattern(value, functionName);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
