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
#include <complex>
#include <vector>
#include "ArrayOf.hpp"
#include "LapackPrototypes.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
template <typename T> struct SchurScalar
{
    using Real = T;
    static constexpr bool isComplex = false;
};
//=============================================================================
template <typename T> struct SchurScalar<std::complex<T>>
{
    using Real = T;
    static constexpr bool isComplex = true;
};
//=============================================================================
template <typename T>
T*
schurData(ArrayOf& value)
{
    return reinterpret_cast<T*>(const_cast<void*>(value.dataPointer()));
}
//=============================================================================
inline double
schurConjugate(double value)
{
    return value;
}
inline single
schurConjugate(single value)
{
    return value;
}
template <typename T>
std::complex<T>
schurConjugate(const std::complex<T>& value)
{
    return std::conj(value);
}
//=============================================================================
template <typename T>
void
conjugateTransposeInPlace(T* data, size_t n)
{
    for (size_t j = 0; j < n; ++j) {
        data[j + j * n] = schurConjugate(data[j + j * n]);
        for (size_t i = j + 1; i < n; ++i) {
            T value = schurConjugate(data[i + j * n]);
            data[i + j * n] = schurConjugate(data[j + i * n]);
            data[j + i * n] = value;
        }
    }
}
//=============================================================================
inline bool
isFullFloatingPoint(const ArrayOf& value)
{
    NelsonType type = value.dataClass();
    return !value.isSparse()
        && (type == NLS_DOUBLE || type == NLS_SINGLE || type == NLS_DCOMPLEX
            || type == NLS_SCOMPLEX);
}
//=============================================================================
inline NelsonType
commonFloatingPointType(const std::vector<const ArrayOf*>& values, bool asComplex = false)
{
    bool isSingle = false;
    bool isComplex = asComplex;
    for (const ArrayOf* value : values) {
        NelsonType type = value->dataClass();
        isSingle = isSingle || type == NLS_SINGLE || type == NLS_SCOMPLEX;
        isComplex = isComplex || type == NLS_DCOMPLEX || type == NLS_SCOMPLEX;
    }
    if (isSingle) {
        return isComplex ? NLS_SCOMPLEX : NLS_SINGLE;
    }
    return isComplex ? NLS_DCOMPLEX : NLS_DOUBLE;
}
//=============================================================================
inline void
dropZeroImaginaryPart(ArrayOf& value)
{
    if (value.isComplex() && value.allReal()) {
        value.promoteType(value.dataClass() == NLS_SCOMPLEX ? NLS_SINGLE : NLS_DOUBLE);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
