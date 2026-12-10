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
#include <cstdint>
#include <memory>
#include <string>
#include "ArrayOf.hpp"
#include "GpuArrayObject.hpp"
#include "nlsGpu_engine_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
/**
 * A sparse matrix on the device, stored by compressed rows:
 *  - rowStart: rows + 1 uint32, the entries of row r are rowStart[r] .. rowStart[r + 1] - 1;
 *  - column: the column of each entry, increasing inside a row;
 *  - values: the value of each entry (f32, interleaved pairs when complex, 0/1 when logical).
 * The buffers hold `capacity` entries; the entries in use are rowStart[rows], which only the
 * device knows after an operation that drops zeros (count is then -1).
 * The rows of the transpose are built at the first need and kept.
 */
struct NLSGPU_ENGINE_IMPEXP GpuSparseData
{
    std::shared_ptr<GpuArrayObject> rowStart;
    std::shared_ptr<GpuArrayObject> column;
    std::shared_ptr<GpuArrayObject> values;
    indexType rows = 0;
    indexType columns = 0;
    uint32_t capacity = 0;
    int64_t count = -1;
    // rows of the transpose, values not conjugated
    std::shared_ptr<GpuSparseData> transposed;
    // set on a transpose: the matrix it was built from
    std::weak_ptr<GpuSparseData> transposeOf;
};
//=============================================================================
// host sparse (double, complex or logical) to the device; double values are stored as single
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuUploadSparse(const ArrayOf& hostSparse);
// the host sparse matrix of a sparse gpuArray (double or logical, as on the host)
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuGatherSparse(GpuArrayObject* sparse);
// a dense gpuArray (2-D, real, complex or logical) to a sparse gpuArray
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuDenseToSparse(GpuArrayObject* dense);
// a sparse gpuArray to a dense one
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseToDense(GpuArrayObject* sparse);
// number of entries in use (reads it back when only the device knows it)
NLSGPU_ENGINE_IMPEXP uint32_t
GpuSparseCount(GpuArrayObject* sparse);
// S.' (conjugate = false) or S' (conjugate = true)
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseTranspose(GpuArrayObject* sparse, bool conjugate);
// S * X, X dense (gpuArray) with as many rows as S has columns
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseTimesDense(GpuArrayObject* sparse, GpuArrayObject* dense);
// the values of S seen as a dense column of `capacity` elements, sharing its buffer
NLSGPU_ENGINE_IMPEXP GpuArrayObject*
GpuSparseValuesView(GpuArrayObject* sparse);
// a sparse gpuArray with the pattern of S and new values (a dense column of `capacity` elements);
// prune drops the entries that became zero
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseWithValues(GpuArrayObject* sparse, GpuArrayObject* values, bool prune);
// sums along rows (dim = 2) or columns (dim = 1) as a dense gpuArray; absolute values when
// absolute is true
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseSum(GpuArrayObject* sparse, int dim, bool absolute);
// squares of the absolute values as a dense column of `capacity` elements (zero past the count)
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseSquaredValues(GpuArrayObject* sparse);
// diagonal k as a dense column gpuArray
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseDiagonal(GpuArrayObject* sparse, int64_t k);
// nonzeros(S): the values in column order, as a dense column gpuArray
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseNonzeros(GpuArrayObject* sparse);
// find(S) with 1, 2 or 3 outputs (indices as single, values with the class of S)
NLSGPU_ENGINE_IMPEXP ArrayOfVector
GpuSparseFind(GpuArrayObject* sparse, int nLhs);
// alpha * A + beta * B, both sparse with the same size
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseAdd(GpuArrayObject* a, GpuArrayObject* b, double alpha, double beta);
// element-wise A .* B (mode 1), max(A, B) (mode 2) or min(A, B) (mode 3), both sparse
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseCombine(GpuArrayObject* a, GpuArrayObject* b, int mode);
// A * B, both sparse; false when the intermediate products do not fit on the device
NLSGPU_ENGINE_IMPEXP bool
GpuSparseTimesSparse(GpuArrayObject* a, GpuArrayObject* b, ArrayOf& result);
// kron(A, B), both sparse; false when the result does not fit on the device
NLSGPU_ENGINE_IMPEXP bool
GpuSparseKron(GpuArrayObject* a, GpuArrayObject* b, ArrayOf& result);
// [A; B] (vertical) or [A, B]
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseConcat(GpuArrayObject* a, GpuArrayObject* b, bool vertical);
// the entries with lo <= column - row <= hi (tril, triu)
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseBand(GpuArrayObject* sparse, int64_t lo, int64_t hi);
// lower and upper bandwidths
NLSGPU_ENGINE_IMPEXP void
GpuSparseBandwidth(GpuArrayObject* sparse, uint64_t& lower, uint64_t& upper);
// largest (or smallest) element along dim 1 or 2, zeros counted, NaN ignored: a dense vector
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseExtremes(GpuArrayObject* sparse, int dim, bool largest);
// S(r1 + 1 : r2, c1 + 1 : c2)
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseBlock(GpuArrayObject* sparse, indexType r1, indexType r2, indexType c1, indexType c2);
// sparse(i, j, v, m, n): i, j (1-based, single) and v dense gpuArrays, repeated entries summed
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseFromTriplets(
    GpuArrayObject* i, GpuArrayObject* j, GpuArrayObject* v, indexType m, indexType n);
// reshape(S, m, n)
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseReshape(GpuArrayObject* sparse, indexType m, indexType n);
// spones(S)
NLSGPU_ENGINE_IMPEXP ArrayOf
GpuSparseOnes(GpuArrayObject* sparse);
//=============================================================================
} // namespace Nelson
//=============================================================================
