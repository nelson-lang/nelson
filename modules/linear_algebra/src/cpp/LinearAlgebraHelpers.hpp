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
#include "NelsonComplexStorage.hpp"
#include <cmath>
#include <complex>
//=============================================================================
namespace Nelson {
//=============================================================================
template <class Matrix>
bool
isExactlyDiagonal(const Matrix& matrix)
{
    using Index = typename Matrix::Index;
    const typename Matrix::Scalar zero {};
    for (Index column = 0; column < matrix.cols(); ++column) {
        for (Index row = 0; row < matrix.rows(); ++row) {
            if (row != column && matrix.coeff(row, column) != zero) {
                return false;
            }
        }
    }
    return true;
}
//=============================================================================
template <class T>
inline bool
isAllFinite(const ArrayOf& A)
{
    indexType elementCount = A.elementCount();
    if (A.isComplex()) {
        auto* data = TypeTraits::asComplex<T>((const T*)A.dataPointer());
        for (indexType k = 0; k < elementCount; ++k) {
            if (!std::isfinite(data[k].real()) || !std::isfinite(data[k].imag())) {
                return false;
            }
        }
        return true;
    }
    auto* data = reinterpret_cast<const T*>(A.dataPointer());
    for (indexType k = 0; k < elementCount; ++k) {
        if (!std::isfinite(data[k])) {
            return false;
        }
    }
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
