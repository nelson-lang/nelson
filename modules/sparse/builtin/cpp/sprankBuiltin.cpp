//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "sprankBuiltin.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "SparsityPattern.hpp"
#include <vector>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace {
//=============================================================================
bool
findAugmentingPath(signedIndexType row,
    const std::vector<std::vector<signedIndexType>>& rowsToColumns,
    std::vector<signedIndexType>& columnMatch, std::vector<signedIndexType>& seenColumns,
    signedIndexType stamp)
{
    for (signedIndexType col : rowsToColumns[static_cast<size_t>(row)]) {
        if (seenColumns[static_cast<size_t>(col)] == stamp) {
            continue;
        }
        seenColumns[static_cast<size_t>(col)] = stamp;
        signedIndexType matchedRow = columnMatch[static_cast<size_t>(col)];
        if (matchedRow < 0
            || findAugmentingPath(matchedRow, rowsToColumns, columnMatch, seenColumns, stamp)) {
            columnMatch[static_cast<size_t>(col)] = row;
            return true;
        }
    }
    return false;
}
//=============================================================================
indexType
structuralRank(const ArrayOf& value)
{
    std::vector<std::vector<signedIndexType>> rowsToColumns = sparsityPattern(value, "sprank");
    std::vector<signedIndexType> columnMatch(static_cast<size_t>(value.columns()), -1);
    std::vector<signedIndexType> seenColumns(static_cast<size_t>(value.columns()), 0);
    indexType rank = 0;
    signedIndexType stamp = 1;
    for (indexType row = 0; row < value.rows(); ++row) {
        if (findAugmentingPath(static_cast<signedIndexType>(row), rowsToColumns, columnMatch,
                seenColumns, stamp++)) {
            ++rank;
        }
    }
    return rank;
}
//=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
Nelson::SparseGateway::sprankBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 1);
    return ArrayOf::doubleScalar(static_cast<double>(structuralRank(argIn[0])));
}
//=============================================================================
