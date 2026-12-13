//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <complex>
#include <vector>
#include "ParlettRecurrence.hpp"
#include "LapackPrototypes.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static void
gemm(lapack_int m, lapack_int n, lapack_int k, singlecomplex alpha, const singlecomplex* a,
    const singlecomplex* b, singlecomplex beta, singlecomplex* c, lapack_int ld)
{
    char noTranspose = 'N';
    BLAS_cgemm(&noTranspose, &noTranspose, &m, &n, &k, &alpha, a, &ld, b, &ld, &beta, c, &ld);
}
//=============================================================================
static void
gemm(lapack_int m, lapack_int n, lapack_int k, doublecomplex alpha, const doublecomplex* a,
    const doublecomplex* b, doublecomplex beta, doublecomplex* c, lapack_int ld)
{
    char noTranspose = 'N';
    BLAS_zgemm(&noTranspose, &noTranspose, &m, &n, &k, &alpha, a, &ld, b, &ld, &beta, c, &ld);
}
//=============================================================================
// Solves a * x - x * b = c for x, a and b upper triangular, c overwritten.
//=============================================================================
static void
triangularSylvester(lapack_int m, lapack_int n, const singlecomplex* a, const singlecomplex* b,
    singlecomplex* c, lapack_int ld, single& scale)
{
    char noTranspose = 'N';
    lapack_int sign = -1;
    lapack_int info = 0;
    LAPACK_ctrsyl(&noTranspose, &noTranspose, &sign, &m, &n, const_cast<singlecomplex*>(a), &ld,
        const_cast<singlecomplex*>(b), &ld, c, &ld, &scale, &info);
}
//=============================================================================
static void
triangularSylvester(lapack_int m, lapack_int n, const doublecomplex* a, const doublecomplex* b,
    doublecomplex* c, lapack_int ld, double& scale)
{
    char noTranspose = 'N';
    lapack_int sign = -1;
    lapack_int info = 0;
    LAPACK_ztrsyl(&noTranspose, &noTranspose, &sign, &m, &n, const_cast<doublecomplex*>(a), &ld,
        const_cast<doublecomplex*>(b), &ld, c, &ld, &scale, &info);
}
//=============================================================================
// With i and j two diagonal blocks, i before j, the block F(i, j) solves
//   T(i, i) * X - X * T(j, j) = F(i, [i mid]) * T([i mid], j) - T(i, [mid j]) * F([mid j], j)
// where mid stands for the blocks between i and j. The blocks are computed
// column by column, from the diagonal upwards, so that every block read on
// the right-hand side is already known.
//=============================================================================
template <typename C, typename R>
static void
parlettRecurrence(lapack_int n, const C* t, C* f, const std::vector<lapack_int>& first,
    const std::vector<lapack_int>& last)
{
    const size_t ld = static_cast<size_t>(n);
    const C one(1, 0);
    const C minusOne(-1, 0);
    const C zero(0, 0);
    for (size_t col = 1; col < first.size(); ++col) {
        lapack_int c0 = first[col];
        lapack_int c1 = last[col];
        lapack_int nj = c1 - c0 + 1;
        for (size_t row = col; row-- > 0;) {
            lapack_int r0 = first[row];
            lapack_int r1 = last[row];
            lapack_int m = r1 - r0 + 1;
            C* block = f + r0 + c0 * ld;
            if (m == 1 && nj == 1) {
                C sum(0, 0);
                for (lapack_int k = r0; k < c0; ++k) {
                    sum += f[r0 + k * ld] * t[k + c0 * ld];
                }
                for (lapack_int k = r0 + 1; k <= c0; ++k) {
                    sum -= t[r0 + k * ld] * f[k + c0 * ld];
                }
                *block = sum / (t[r0 + r0 * ld] - t[c0 + c0 * ld]);
                continue;
            }
            gemm(m, nj, c0 - r0, one, f + r0 + r0 * ld, t + r0 + c0 * ld, zero, block, n);
            gemm(m, nj, c1 - r1, minusOne, t + r0 + (r1 + 1) * ld, f + (r1 + 1) + c0 * ld, one,
                block, n);
            R scale = 1;
            triangularSylvester(m, nj, t + r0 + r0 * ld, t + c0 + c0 * ld, block, n, scale);
            if (scale != R(1) && scale != R(0)) {
                for (lapack_int j = 0; j < nj; ++j) {
                    for (lapack_int i = 0; i < m; ++i) {
                        block[i + j * ld] /= scale;
                    }
                }
            }
        }
    }
}
//=============================================================================
ArrayOf
ParlettRecurrence(const ArrayOf& T, const ArrayOf& F, const ArrayOf& blockSizes)
{
    bool isFloat = (T.isDoubleType() || T.isSingleType()) && (F.isDoubleType() || F.isSingleType());
    if (!isFloat || T.isSparse() || F.isSparse() || !T.is2D() || !T.isSquare() || !F.is2D()
        || F.rows() != T.rows() || F.columns() != T.columns()) {
        Error(
            "Nelson:linear_algebra:sameSizeExpected", "Square matrices of the same size expected.");
    }
    lapack_int n = static_cast<lapack_int>(T.rows());
    ArrayOf sizes(blockSizes);
    if (!sizes.isNumeric() || sizes.isSparse() || sizes.isComplex()) {
        Error("Nelson:linear_algebra:invalidBlockSizes",
            "Block sizes must be positive integers whose sum is the order of the matrix.");
    }
    sizes.promoteType(NLS_DOUBLE);
    const double* ptrSizes = static_cast<const double*>(sizes.dataPointer());
    std::vector<lapack_int> first;
    std::vector<lapack_int> last;
    lapack_int position = 0;
    indexType count = sizes.elementCount();
    for (indexType k = 0; k < count; ++k) {
        double value = ptrSizes[k];
        if (!(value >= 1) || value != static_cast<double>(static_cast<lapack_int>(value))
            || value > static_cast<double>(n - position)) {
            Error("Nelson:linear_algebra:invalidBlockSizes",
                "Block sizes must be positive integers whose sum is the order of the matrix.");
        }
        first.push_back(position);
        position += static_cast<lapack_int>(value);
        last.push_back(position - 1);
    }
    if (position != n) {
        Error("Nelson:linear_algebra:invalidBlockSizes",
            "Block sizes must be positive integers whose sum is the order of the matrix.");
    }
    bool isSingle = (T.dataClass() == NLS_SINGLE || T.dataClass() == NLS_SCOMPLEX
        || F.dataClass() == NLS_SINGLE || F.dataClass() == NLS_SCOMPLEX);
    NelsonType complexClass = isSingle ? NLS_SCOMPLEX : NLS_DCOMPLEX;
    ArrayOf TT(T);
    TT.promoteType(complexClass);
    ArrayOf FF(F);
    FF.promoteType(complexClass);
    FF.ensureSingleOwner();
    if (n == 0) {
        return FF;
    }
    if (isSingle) {
        parlettRecurrence<singlecomplex, single>(n,
            static_cast<const singlecomplex*>(TT.dataPointer()),
            static_cast<singlecomplex*>(FF.readWriteDataPointer()), first, last);
    } else {
        parlettRecurrence<doublecomplex, double>(n,
            static_cast<const doublecomplex*>(TT.dataPointer()),
            static_cast<doublecomplex*>(FF.readWriteDataPointer()), first, last);
    }
    return FF;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
