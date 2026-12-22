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
#include <algorithm>
#include "nlsBuildConfig.h"
#include <Eigen/Sparse>
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
template <class T>
inline ArrayOf
removeStoredZeros(const ArrayOf& A)
{
    using SparseMatrixType = Eigen::SparseMatrix<T, 0, signedIndexType>;
    const auto* spMat = (const SparseMatrixType*)A.sparseDataPointer();
    if (spMat == nullptr) {
        return A;
    }
    const T* values = spMat->valuePtr();
    const T* valuesEnd = values + spMat->nonZeros();
    if (std::find(values, valuesEnd, T(0)) == valuesEnd) {
        return A;
    }
    auto* pruned = new SparseMatrixType(*spMat);
    pruned->prune([](Eigen::Index, Eigen::Index, const T& value) { return value != T(0); });
    return ArrayOf(A.dataClass(), A.dimensions(), (void*)pruned, true);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
