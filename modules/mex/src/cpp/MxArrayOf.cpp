//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define EIGEN_NO_DEBUG
//=============================================================================
#include <Eigen/Sparse>
#include <algorithm>
#include <type_traits>
#include "nlsBuildConfig.h"
#include "NelsonComplexStorage.hpp"
#include "NelsonTypeTraits.hpp"
#include "NelsonTypeVisitor.hpp"
#include "omp_for_loop.hpp"
#include "MxArrayOf.hpp"
#include "MxNumericTypes.h"
#include "MxHelpers.hpp"
#include "MxStructStorage.hpp"
#include "NelsonException.hpp"
#include "SparseConstructors.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static mwSize*
GetDimensions(const ArrayOf& array, mwSize& numdims)
{
    numdims = (mwSize)array.nDims();
    auto* dim_vec = (mwSize*)malloc(numdims * sizeof(mwSize));
    if (dim_vec != nullptr) {
        for (mwSize i = 0; i < numdims; i++) {
            dim_vec[i] = array.dimensions()[i];
        }
    }
    return dim_vec;
}
//=============================================================================
template <class T, class S>
void
ArrayOfRealToMexReal(T* src, S* dst, size_t count)
{
    OMP_PARALLEL_FOR_LOOP(count)
    for (ompIndexType i = 0; i < (ompIndexType)count; i++) {
        dst[i] = (S)src[i];
    }
}
//=============================================================================
template <class T, class S>
void
MexRealToArrayOfReal(T* src, S* dst, size_t count)
{
    OMP_PARALLEL_FOR_LOOP(count)
    for (ompIndexType i = 0; i < (ompIndexType)count; i++) {
        dst[i] = (S)src[i];
    }
}
//=============================================================================
template <class T, class S>
void
MexComplexToArrayOfInterleavedComplex(T* src, S* dst, size_t count)
{
    OMP_PARALLEL_FOR_LOOP(count)
    for (ompIndexType i = 0; i < (ompIndexType)count * 2; i++) {
        dst[i] = (S)src[i];
    }
}
//=============================================================================
template <class T, class S>
void
MexComplexToArrayOfSeparatedComplex(T* src_real, T* src_imag, S* dst, size_t count)
{
    OMP_PARALLEL_FOR_LOOP(count)
    for (ompIndexType i = 0; i < (ompIndexType)count; i++) {
        dst[2 * i] = (S)src_real[i];
        dst[2 * i + 1] = (S)src_imag[i];
    }
}
//=============================================================================
template <class mxType, class nlsType>
mxArray*
ArrayOfComplexToMexArray(const ArrayOf& array, mxClassID classID, bool interleavedComplex)
{
    mwSize num_dim;
    mwSize* dim_vec = GetDimensions(array, num_dim);
    mxArray* ret = interleavedComplex
        ? mxCreateNumericArrayInterleavedComplex(num_dim, dim_vec, classID, mxCOMPLEX)
        : mxCreateNumericArraySeparatedComplex(num_dim, dim_vec, classID, mxCOMPLEX);
    free(dim_vec);
    dim_vec = nullptr;
    if (ret) {
        auto* sp = (nlsType*)array.dataPointer();
        auto* dp_r = (mxType*)ret->realdata;
        auto* dp_i = (mxType*)ret->imagdata;
        size_t N = mxGetNumberOfElements(ret);
        if (interleavedComplex) {
            MexComplexToArrayOfInterleavedComplex<nlsType, mxType>(sp, dp_r, N);
            return ret;
        }
        OMP_PARALLEL_FOR_LOOP(N)
        for (ompIndexType i = 0; i < (ompIndexType)N; i++) {
            dp_r[i] = (mxType)sp[2 * i];
            dp_i[i] = (mxType)sp[2 * i + 1];
        }
    }
    return ret;
}
//=============================================================================
template <class mxType, class nlsType>
mxArray*
ArrayOfRealToMexArray(const ArrayOf& array, mxClassID classID)
{
    mwSize num_dim;
    mwSize* dim_vec = GetDimensions(array, num_dim);
    mxArray* ret = mxCreateNumericArray(num_dim, dim_vec, classID, mxREAL);
    free(dim_vec);
    dim_vec = nullptr;
    if (ret) {
        auto* sp = (nlsType*)array.dataPointer();
        auto* dp = (mxType*)ret->realdata;
        size_t N = mxGetNumberOfElements(ret);
        OMP_PARALLEL_FOR_LOOP(N)
        for (ompIndexType i = 0; i < (ompIndexType)N; i++) {
            dp[i] = (mxType)sp[i];
        }
    }
    return ret;
}
//=============================================================================
// mxClassID for each Nelson integer class, so the eight integer cases share one
// templated conversion instead of a hand-written case each.
template <class T>
constexpr mxClassID
mxClassIdOfInteger()
{
    if constexpr (std::is_same_v<T, int8>) {
        return mxINT8_CLASS;
    } else if constexpr (std::is_same_v<T, uint8>) {
        return mxUINT8_CLASS;
    } else if constexpr (std::is_same_v<T, int16>) {
        return mxINT16_CLASS;
    } else if constexpr (std::is_same_v<T, uint16>) {
        return mxUINT16_CLASS;
    } else if constexpr (std::is_same_v<T, int32>) {
        return mxINT32_CLASS;
    } else if constexpr (std::is_same_v<T, uint32>) {
        return mxUINT32_CLASS;
    } else if constexpr (std::is_same_v<T, int64>) {
        return mxINT64_CLASS;
    } else {
        static_assert(std::is_same_v<T, uint64>, "unsupported integer type");
        return mxUINT64_CLASS;
    }
}
//=============================================================================
static bool
isIntegerMxClass(mxClassID classID)
{
    return classID == mxINT8_CLASS || classID == mxUINT8_CLASS || classID == mxINT16_CLASS
        || classID == mxUINT16_CLASS || classID == mxINT32_CLASS || classID == mxUINT32_CLASS
        || classID == mxINT64_CLASS || classID == mxUINT64_CLASS;
}
//=============================================================================
// Dispatch over the eight integer mxClassID values, calling f(T{}) with the
// matching Nelson integer type. Caller guards with isIntegerMxClass.
template <class F>
static void
visitMxInteger(mxClassID classID, F&& f)
{
    switch (classID) {
    case mxINT8_CLASS:
        f(int8 {});
        break;
    case mxUINT8_CLASS:
        f(uint8 {});
        break;
    case mxINT16_CLASS:
        f(int16 {});
        break;
    case mxUINT16_CLASS:
        f(uint16 {});
        break;
    case mxINT32_CLASS:
        f(int32 {});
        break;
    case mxUINT32_CLASS:
        f(uint32 {});
        break;
    case mxINT64_CLASS:
        f(int64 {});
        break;
    case mxUINT64_CLASS:
        f(uint64 {});
        break;
    default:
        break;
    }
}
//=============================================================================
template <typename T>
static mxArray*
SparseMatrixToMxArray(const ArrayOf& nlsArrayOf, mxClassID classID, bool interleavedComplex)
{
    mxArray* res = mxNewArray();
    if (res == nullptr) {
        return nullptr;
    }
    constexpr bool isComplex = std::is_same_v<T, doublecomplex>;
    res->classID = classID;
    res->interleavedcomplex = interleavedComplex;
    res->iscomplex = isComplex;
    res->issparse = true;
    res->ptr = nullptr;
    res->realdata = nullptr;
    res->imagdata = nullptr;
    Dimensions dims = nlsArrayOf.dimensions();
    res->number_of_dims = dims.length();
    res->dims = (mwSize*)mxCalloc(res->number_of_dims, sizeof(mwSize));
    for (mwIndex k = 0; k < res->number_of_dims; ++k) {
        res->dims[k] = dims.at(k);
    }
    auto* spMat
        = (Eigen::SparseMatrix<T, 0, Nelson::signedIndexType>*)nlsArrayOf.sparseDataPointer();
    mwSize nnz = spMat ? (mwSize)spMat->nonZeros() : 0;
    // A MEX function may write up to nzmax elements, and nzmax is at least 1.
    res->nzmax = std::max<mwSize>({ (mwSize)nlsArrayOf.nzmax(), nnz, 1 });
    res->nIr = res->nzmax;
    // Jc holds one entry per column, then the number of nonzero elements.
    res->nJc = res->dims[1] + 1;
    res->Ir = (mwIndex*)mxCalloc(res->nIr, sizeof(mwIndex));
    res->Jc = (mwIndex*)mxCalloc(res->nJc, sizeof(mwIndex));
    if (isComplex && !interleavedComplex) {
        res->realdata = mxCalloc(res->nIr, sizeof(mxDouble));
        res->imagdata = mxCalloc(res->nIr, sizeof(mxDouble));
    } else {
        res->realdata = mxCalloc(res->nIr, sizeof(T));
    }
    if (spMat == nullptr) {
        return res;
    }
    mwIndex n = 0;
    for (Eigen::Index k = 0; k < spMat->outerSize(); ++k) {
        res->Jc[k] = n;
        for (typename Eigen::SparseMatrix<T, 0, Nelson::signedIndexType>::InnerIterator it(
                 *spMat, k);
            it; ++it) {
            res->Ir[n] = (mwIndex)it.row();
            if constexpr (isComplex) {
                if (!interleavedComplex) {
                    ((mxDouble*)res->realdata)[n] = it.value().real();
                    ((mxDouble*)res->imagdata)[n] = it.value().imag();
                } else {
                    ((T*)res->realdata)[n] = it.value();
                }
            } else {
                ((T*)res->realdata)[n] = it.value();
            }
            ++n;
        }
    }
    res->Jc[res->nJc - 1] = n;
    return res;
}
//=============================================================================
static mxArray*
ArrayOfSparseToMxArray(const ArrayOf& nlsArrayOf, bool interleavedComplex)
{
    switch (nlsArrayOf.dataClass()) {
    case NLS_LOGICAL:
        return SparseMatrixToMxArray<Nelson::logical>(
            nlsArrayOf, mxLOGICAL_CLASS, interleavedComplex);
    case NLS_DCOMPLEX:
        return SparseMatrixToMxArray<doublecomplex>(nlsArrayOf, mxDOUBLE_CLASS, interleavedComplex);
    case NLS_DOUBLE:
        return SparseMatrixToMxArray<double>(nlsArrayOf, mxDOUBLE_CLASS, interleavedComplex);
    default:
        return nullptr;
    }
}
//=============================================================================
#if (defined(_LP64) || defined(_WIN64))
#define SPARSE_INDEX_TYPE uint64
#define SPARSE_INDEX_CLASS NLS_UINT64
#else
#define SPARSE_INDEX_TYPE uint32
#define SPARSE_INDEX_CLASS NLS_UINT32
#endif
//=============================================================================
// True if Jc is increasing and the row indices of each column are valid and strictly increasing.
static bool
hasSortedSparseIndices(const mxArray* pm, mwSize nnz)
{
    mwSize rows = pm->dims[0];
    mwSize cols = pm->dims[1];
    if (pm->Jc[0] != 0 || pm->Jc[cols] != nnz) {
        return false;
    }
    for (mwSize c = 0; c < cols; ++c) {
        if (pm->Jc[c] > pm->Jc[c + 1] || pm->Jc[c + 1] > nnz) {
            return false;
        }
        for (mwIndex k = pm->Jc[c]; k < pm->Jc[c + 1]; ++k) {
            if (pm->Ir[k] >= rows || (k > pm->Jc[c] && pm->Ir[k] <= pm->Ir[k - 1])) {
                return false;
            }
        }
    }
    return true;
}
//=============================================================================
template <typename T, typename ValueAt>
static ArrayOf
MxArraySparseToSparseArrayOf(const mxArray* pm, NelsonType valueClass, ValueAt valueAt)
{
    mwSize rows = pm->dims[0];
    mwSize cols = pm->dims[1];
    mwSize nnz = (pm->Jc && pm->Ir) ? std::min<mwSize>(pm->Jc[cols], pm->nIr) : 0;
    if (nnz > 0 && hasSortedSparseIndices(pm, nnz)) {
        // Keep the stored zeros: a MEX function may reserve elements to fill them later.
        auto* spMat = new Eigen::SparseMatrix<T, 0, Nelson::signedIndexType>(rows, cols);
        spMat->resizeNonZeros((Eigen::Index)nnz);
        for (mwSize c = 0; c <= cols; ++c) {
            spMat->outerIndexPtr()[c] = (Nelson::signedIndexType)pm->Jc[c];
        }
        for (mwIndex k = 0; k < nnz; ++k) {
            spMat->innerIndexPtr()[k] = (Nelson::signedIndexType)pm->Ir[k];
            spMat->valuePtr()[k] = valueAt(k);
        }
        ArrayOf res = ArrayOf(valueClass, Dimensions(rows, cols), (void*)spMat, true);
        res.setSparseNzmax(std::max<mwSize>(pm->nzmax, nnz));
        return res;
    }
    auto* ptrI = (SPARSE_INDEX_TYPE*)ArrayOf::allocateArrayOf(SPARSE_INDEX_CLASS, nnz);
    auto* ptrJ = (SPARSE_INDEX_TYPE*)ArrayOf::allocateArrayOf(SPARSE_INDEX_CLASS, nnz);
    auto* ptrV = (T*)ArrayOf::allocateArrayOf(valueClass, nnz);
    if (nnz > 0) {
        for (mwSize c = 0; c < cols; ++c) {
            for (mwIndex k = pm->Jc[c]; k < pm->Jc[c + 1] && k < nnz; ++k) {
                ptrI[k] = (SPARSE_INDEX_TYPE)(pm->Ir[k] + 1);
                ptrJ[k] = (SPARSE_INDEX_TYPE)(c + 1);
                ptrV[k] = valueAt(k);
            }
        }
    }
    Dimensions dims(1, nnz);
    ArrayOf I = ArrayOf(SPARSE_INDEX_CLASS, dims, ptrI);
    ArrayOf J = ArrayOf(SPARSE_INDEX_CLASS, dims, ptrJ);
    ArrayOf V = ArrayOf(valueClass, dims, ptrV);
    return SparseConstructor(I, J, V, rows, cols, std::max<mwSize>(pm->nzmax, nnz));
}
//=============================================================================
static ArrayOf
MxArraySparseToArrayOf(const mxArray* pm)
{
    if (pm->classID == mxLOGICAL_CLASS) {
        const auto* data = (const logical*)pm->realdata;
        return MxArraySparseToSparseArrayOf<logical>(
            pm, NLS_LOGICAL, [data](mwIndex k) { return data[k]; });
    }
    if (pm->classID != mxDOUBLE_CLASS) {
        return {};
    }
    if (!pm->iscomplex) {
        const auto* data = (const double*)pm->realdata;
        return MxArraySparseToSparseArrayOf<double>(
            pm, NLS_DOUBLE, [data](mwIndex k) { return data[k]; });
    }
    if (pm->interleavedcomplex) {
        const auto* data = (const doublecomplex*)pm->realdata;
        return MxArraySparseToSparseArrayOf<doublecomplex>(
            pm, NLS_DCOMPLEX, [data](mwIndex k) { return data[k]; });
    }
    const auto* re = (const double*)pm->realdata;
    const auto* im = (const double*)pm->imagdata;
    return MxArraySparseToSparseArrayOf<doublecomplex>(
        pm, NLS_DCOMPLEX, [re, im](mwIndex k) { return doublecomplex(re[k], im ? im[k] : 0.); });
}
//=============================================================================
mxArray*
ArrayOfToMxArray(const ArrayOf& nlsArrayOf, bool interleavedComplex)
{
    mxArray* res = nullptr;
    if (TypeTraits::isInteger(nlsArrayOf.dataClass())) {
        return TypeTraits::visitInteger(nlsArrayOf.dataClass(), [&](auto tag) -> mxArray* {
            using T = decltype(tag);
            return ArrayOfRealToMexArray<T, T>(nlsArrayOf, mxClassIdOfInteger<T>());
        });
    }
    switch (nlsArrayOf.dataClass()) {
    case NLS_STRING_ARRAY:
    case NLS_HANDLE:
    case NLS_GO_HANDLE:
    case NLS_CLASS_ARRAY: {
        res = mxWrapArrayOf(nlsArrayOf, mxOBJECT_CLASS, interleavedComplex);
    } break;
    case NLS_CLASSDEF_ARRAY: {
        res = mxWrapArrayOf(nlsArrayOf, mxOPAQUE_CLASS, interleavedComplex);
    } break;
    case NLS_FUNCTION_HANDLE: {
        res = mxWrapArrayOf(nlsArrayOf, mxFUNCTION_CLASS, interleavedComplex);
    } break;
    case NLS_STRUCT_ARRAY: {
        res = mxWrapArrayOf(nlsArrayOf, mxSTRUCT_CLASS, interleavedComplex);
    } break;
    case NLS_CELL_ARRAY: {
        mwSize num_dim;
        mwSize* dim_vec = GetDimensions(nlsArrayOf, num_dim);
        res = mxCreateCellArray(num_dim, dim_vec);
        free(dim_vec);
        if (res != nullptr) {
            auto* sp = (ArrayOf*)nlsArrayOf.dataPointer();
            auto** dp = (mxArray**)res->realdata;
            size_t N = mxGetNumberOfElements(res);
            // Not parallel: every mxArray allocation is registered in a shared table.
            for (size_t i = 0; i < N; i++) {
                dp[i] = ArrayOfToMxArray(sp[i], interleavedComplex);
            }
        }
    } break;
    case NLS_LOGICAL: {
        if (nlsArrayOf.isSparse()) {
            res = ArrayOfSparseToMxArray(nlsArrayOf, interleavedComplex);
        } else {
            res = ArrayOfRealToMexArray<mxLogical, logical>(nlsArrayOf, mxLOGICAL_CLASS);
        }
    } break;
    case NLS_SINGLE: {
        res = ArrayOfRealToMexArray<mxSingle, single>(nlsArrayOf, mxSINGLE_CLASS);
    } break;
    case NLS_DOUBLE: {
        if (nlsArrayOf.isSparse()) {
            res = ArrayOfSparseToMxArray(nlsArrayOf, interleavedComplex);
        } else {
            res = ArrayOfRealToMexArray<mxDouble, double>(nlsArrayOf, mxDOUBLE_CLASS);
        }
    } break;
    case NLS_SCOMPLEX: {
        res = ArrayOfComplexToMexArray<mxSingle, single>(
            nlsArrayOf, mxSINGLE_CLASS, interleavedComplex);
    } break;
    case NLS_DCOMPLEX: {
        if (nlsArrayOf.isSparse()) {
            res = ArrayOfSparseToMxArray(nlsArrayOf, interleavedComplex);
        } else {
            res = ArrayOfComplexToMexArray<mxDouble, double>(
                nlsArrayOf, mxDOUBLE_CLASS, interleavedComplex);
        }
    } break;
    case NLS_CHAR: {
        res = ArrayOfRealToMexArray<mxChar, charType>(nlsArrayOf, mxCHAR_CLASS);
    } break;
    default: {
        Error("Nelson:MEX:typeNotManaged", "C MEX type not managed.");
    } break;
    }
    return res;
}
//=============================================================================
ArrayOf
MxArrayToArrayOf(const mxArray* pm)
{
    ArrayOf res;
    if (pm == nullptr || (pm->dims == nullptr && pm->number_of_dims == 0)) {
        Dimensions dims(1, 0);
        return ArrayOf::empty(dims);
    }
    NelsonType destClass = NLS_UNKNOWN;
    Dimensions dim;
    void* cp = nullptr;
    for (mwSize i = 0; i < pm->number_of_dims; i++) {
        dim[i] = pm->dims[i];
    }
    size_t N = mxGetNumberOfElements(pm);
    if (isIntegerMxClass(pm->classID)) {
        visitMxInteger(pm->classID, [&](auto tag) {
            using T = decltype(tag);
            destClass = TypeTraits::nelsonTypeOf<T>;
            if (pm->iscomplex) {
                Error("Nelson:MEX:typeNotManaged", "C MEX type not managed.");
            }
            cp = ArrayOf::allocateArrayOf(destClass, N);
            MexRealToArrayOfReal<T, T>((T*)pm->realdata, (T*)cp, N);
        });
        return ArrayOf(destClass, dim, cp);
    }
    switch (pm->classID) {
    case mxCELL_CLASS: {
        destClass = NLS_CELL_ARRAY;
        auto** dp = (mxArray**)pm->realdata;
        cp = ArrayOf::allocateArrayOf(destClass, N);
        auto* elements = (ArrayOf*)cp;
        OMP_PARALLEL_FOR_LOOP(N)
        for (ompIndexType i = 0; i < (ompIndexType)N; i++) {
            elements[i] = MxArrayToArrayOf(dp[i]);
        }
    } break;
    case mxSTRUCT_CLASS:
    case mxOBJECT_CLASS: {
        return mxStructToArrayOf(pm);
    } break;
    case mxLOGICAL_CLASS: {
        destClass = NLS_LOGICAL;
        if (pm->iscomplex) {
            Error("Nelson:MEX:typeNotManaged", "C MEX type not managed.");
        }
        if (pm->issparse) {
            return MxArraySparseToArrayOf(pm);
        }
        cp = ArrayOf::allocateArrayOf(destClass, N);
        MexRealToArrayOfReal<mxLogical, logical>((mxLogical*)pm->realdata, (logical*)cp, N);

    } break;
    case mxCHAR_CLASS: {
        destClass = NLS_CHAR;
        if (pm->iscomplex) {
            Error("Nelson:MEX:typeNotManaged", "C MEX type not managed.");
        }
        cp = ArrayOf::allocateArrayOf(destClass, N);
        MexRealToArrayOfReal<mxChar, charType>((mxChar*)pm->realdata, (charType*)cp, N);
    } break;
    case mxDOUBLE_CLASS: {
        if (pm->issparse) {
            return MxArraySparseToArrayOf(pm);
        }
        if (pm->iscomplex) {
            destClass = NLS_DCOMPLEX;
            cp = ArrayOf::allocateArrayOf(destClass, N);
            if (pm->interleavedcomplex) {
                MexComplexToArrayOfInterleavedComplex<mxDouble, double>(
                    (mxDouble*)pm->realdata, (double*)cp, N);
            } else {
                MexComplexToArrayOfSeparatedComplex<mxDouble, double>(
                    (mxDouble*)pm->realdata, (mxDouble*)pm->imagdata, (double*)cp, N);
            }
        } else {
            destClass = NLS_DOUBLE;
            cp = ArrayOf::allocateArrayOf(destClass, N);
            MexRealToArrayOfReal<mxDouble, double>((mxDouble*)pm->realdata, (double*)cp, N);
        }

    } break;
    case mxSINGLE_CLASS: {
        if (pm->iscomplex) {
            destClass = NLS_SCOMPLEX;
            cp = ArrayOf::allocateArrayOf(destClass, N);
            if (pm->interleavedcomplex) {
                MexComplexToArrayOfInterleavedComplex<mxSingle, single>(
                    (mxSingle*)pm->realdata, (single*)cp, N);
            } else {
                MexComplexToArrayOfSeparatedComplex<mxSingle, single>(
                    (mxSingle*)pm->realdata, (mxSingle*)pm->imagdata, (single*)cp, N);
            }
        } else {
            destClass = NLS_SINGLE;
            cp = ArrayOf::allocateArrayOf(destClass, N);
            MexRealToArrayOfReal<mxSingle, single>((mxSingle*)pm->realdata, (single*)cp, N);
        }
    } break;
    case mxFUNCTION_CLASS:
    case mxOPAQUE_CLASS: {
        auto* ptr = (ArrayOf*)pm->ptr;
        res = ArrayOf(*ptr);
        res.ensureSingleOwner();
        return res;
    } break;
    default: {
        Error("Nelson:MEX:typeNotManaged", "C MEX type not managed.");
    } break;
    }
    return ArrayOf(destClass, dim, cp);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
