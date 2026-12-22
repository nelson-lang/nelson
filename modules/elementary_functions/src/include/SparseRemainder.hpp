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
#include <cmath>
#include "nlsBuildConfig.h"
#include <Eigen/Sparse>
#include "ArrayOf.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// rem and mod with a sparse operand: the result is sparse when the dividend is sparse.
template <class Function>
inline ArrayOf
sparseRemainder(ArrayOf A, ArrayOf B, Function function)
{
    using SparseMatrixType = Eigen::SparseMatrix<double, 0, signedIndexType>;
    const bool isSparseResult = A.isSparse();
    if (B.isSparse()) {
        B.makeDense();
    }
    if (isSparseResult && A.dataClass() == NLS_DOUBLE && B.dataClass() == NLS_DOUBLE && B.isScalar()
        && A.sparseDataPointer() != nullptr) {
        const double divisor = B.asDoubleScalar();
        if (divisor != 0 && !std::isnan(divisor)) {
            // zeros stay zeros: only the stored values are computed
            auto* result = new SparseMatrixType(*(const SparseMatrixType*)A.sparseDataPointer());
            result->makeCompressed();
            const indexType count = static_cast<indexType>(result->nonZeros());
            ArrayOf values(NLS_DOUBLE, Dimensions(count, 1),
                ArrayOf::allocateArrayOf(NLS_DOUBLE, count, stringVector(), false));
            std::copy_n(result->valuePtr(), count, (double*)values.readWriteDataPointer());
            if (count > 0) {
                values = function(values, B);
                std::copy_n((const double*)values.dataPointer(), count, result->valuePtr());
            }
            result->prune([](Eigen::Index, Eigen::Index, double value) { return value != 0; });
            return ArrayOf(NLS_DOUBLE, A.dimensions(), (void*)result, true);
        }
    }
    if (isSparseResult) {
        A.makeDense();
    }
    ArrayOf result = function(A, B);
    if (isSparseResult) {
        result.makeSparse();
    }
    return result;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
