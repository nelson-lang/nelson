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
// Overloads of the LAPACK routines used by the generalized Schur decomposition,
// the reordering of Schur forms and the Sylvester equation: one name per
// routine, the element type selects the precision.
//=============================================================================
#include <algorithm>
#include <complex>
#include "LapackPrototypes.hpp"
#include "Types.hpp"
//=============================================================================
namespace Nelson::SchurLapack {
//=============================================================================
inline lapack_int
leadingDimension(lapack_int n)
{
    return std::max<lapack_int>(1, n);
}
//=============================================================================
// xGGES, both Schur vector sets computed, no sorting.
//=============================================================================
inline void
gges(lapack_int n, single* a, single* b, single* alphar, single* alphai, single* beta, single* vsl,
    single* vsr, single* work, lapack_int lwork, lapack_int* bwork, lapack_int& info)
{
    char job = 'V';
    char sort = 'N';
    lapack_int ld = leadingDimension(n);
    lapack_int sdim = 0;
    LAPACK_sgges(&job, &job, &sort, nullptr, &n, a, &ld, b, &ld, &sdim, alphar, alphai, beta, vsl,
        &ld, vsr, &ld, work, &lwork, bwork, &info);
}
//=============================================================================
inline void
gges(lapack_int n, double* a, double* b, double* alphar, double* alphai, double* beta, double* vsl,
    double* vsr, double* work, lapack_int lwork, lapack_int* bwork, lapack_int& info)
{
    char job = 'V';
    char sort = 'N';
    lapack_int ld = leadingDimension(n);
    lapack_int sdim = 0;
    LAPACK_dgges(&job, &job, &sort, nullptr, &n, a, &ld, b, &ld, &sdim, alphar, alphai, beta, vsl,
        &ld, vsr, &ld, work, &lwork, bwork, &info);
}
//=============================================================================
inline void
gges(lapack_int n, singlecomplex* a, singlecomplex* b, singlecomplex* alpha, singlecomplex* beta,
    singlecomplex* vsl, singlecomplex* vsr, singlecomplex* work, lapack_int lwork, single* rwork,
    lapack_int* bwork, lapack_int& info)
{
    char job = 'V';
    char sort = 'N';
    lapack_int ld = leadingDimension(n);
    lapack_int sdim = 0;
    LAPACK_cgges(&job, &job, &sort, nullptr, &n, a, &ld, b, &ld, &sdim, alpha, beta, vsl, &ld, vsr,
        &ld, work, &lwork, rwork, bwork, &info);
}
//=============================================================================
inline void
gges(lapack_int n, doublecomplex* a, doublecomplex* b, doublecomplex* alpha, doublecomplex* beta,
    doublecomplex* vsl, doublecomplex* vsr, doublecomplex* work, lapack_int lwork, double* rwork,
    lapack_int* bwork, lapack_int& info)
{
    char job = 'V';
    char sort = 'N';
    lapack_int ld = leadingDimension(n);
    lapack_int sdim = 0;
    LAPACK_zgges(&job, &job, &sort, nullptr, &n, a, &ld, b, &ld, &sdim, alpha, beta, vsl, &ld, vsr,
        &ld, work, &lwork, rwork, bwork, &info);
}
//=============================================================================
// xTGEVC, all left and right eigenvectors, back-transformed by the matrices
// given in vl and vr.
//=============================================================================
inline void
tgevc(lapack_int n, single* s, single* p, single* vl, single* vr, single* work, lapack_int& info)
{
    char side = 'B';
    char howmny = 'B';
    lapack_int ld = leadingDimension(n);
    lapack_int select = 0;
    lapack_int mm = n;
    lapack_int m = 0;
    LAPACK_stgevc(
        &side, &howmny, &select, &n, s, &ld, p, &ld, vl, &ld, vr, &ld, &mm, &m, work, &info);
}
//=============================================================================
inline void
tgevc(lapack_int n, double* s, double* p, double* vl, double* vr, double* work, lapack_int& info)
{
    char side = 'B';
    char howmny = 'B';
    lapack_int ld = leadingDimension(n);
    lapack_int select = 0;
    lapack_int mm = n;
    lapack_int m = 0;
    LAPACK_dtgevc(
        &side, &howmny, &select, &n, s, &ld, p, &ld, vl, &ld, vr, &ld, &mm, &m, work, &info);
}
//=============================================================================
inline void
tgevc(lapack_int n, singlecomplex* s, singlecomplex* p, singlecomplex* vl, singlecomplex* vr,
    singlecomplex* work, single* rwork, lapack_int& info)
{
    char side = 'B';
    char howmny = 'B';
    lapack_int ld = leadingDimension(n);
    lapack_int select = 0;
    lapack_int mm = n;
    lapack_int m = 0;
    LAPACK_ctgevc(
        &side, &howmny, &select, &n, s, &ld, p, &ld, vl, &ld, vr, &ld, &mm, &m, work, rwork, &info);
}
//=============================================================================
inline void
tgevc(lapack_int n, doublecomplex* s, doublecomplex* p, doublecomplex* vl, doublecomplex* vr,
    doublecomplex* work, double* rwork, lapack_int& info)
{
    char side = 'B';
    char howmny = 'B';
    lapack_int ld = leadingDimension(n);
    lapack_int select = 0;
    lapack_int mm = n;
    lapack_int m = 0;
    LAPACK_ztgevc(
        &side, &howmny, &select, &n, s, &ld, p, &ld, vl, &ld, vr, &ld, &mm, &m, work, rwork, &info);
}
//=============================================================================
// xTRSEN, reordering only, Schur vectors updated.
//=============================================================================
inline void
trsen(lapack_int n, lapack_int* select, single* t, single* q, single* wr, single* wi, single* work,
    lapack_int lwork, lapack_int& info)
{
    char job = 'N';
    char compq = 'V';
    lapack_int ld = leadingDimension(n);
    lapack_int m = 0;
    single s = 0;
    single sep = 0;
    lapack_int iwork = 0;
    lapack_int liwork = 1;
    LAPACK_strsen(&job, &compq, select, &n, t, &ld, q, &ld, wr, wi, &m, &s, &sep, work, &lwork,
        &iwork, &liwork, &info);
}
//=============================================================================
inline void
trsen(lapack_int n, lapack_int* select, double* t, double* q, double* wr, double* wi, double* work,
    lapack_int lwork, lapack_int& info)
{
    char job = 'N';
    char compq = 'V';
    lapack_int ld = leadingDimension(n);
    lapack_int m = 0;
    double s = 0;
    double sep = 0;
    lapack_int iwork = 0;
    lapack_int liwork = 1;
    LAPACK_dtrsen(&job, &compq, select, &n, t, &ld, q, &ld, wr, wi, &m, &s, &sep, work, &lwork,
        &iwork, &liwork, &info);
}
//=============================================================================
inline void
trsen(lapack_int n, lapack_int* select, singlecomplex* t, singlecomplex* q, singlecomplex* w,
    singlecomplex* work, lapack_int lwork, lapack_int& info)
{
    char job = 'N';
    char compq = 'V';
    lapack_int ld = leadingDimension(n);
    lapack_int m = 0;
    single s = 0;
    single sep = 0;
    LAPACK_ctrsen(&job, &compq, select, &n, t, &ld, q, &ld, w, &m, &s, &sep, work, &lwork, &info);
}
//=============================================================================
inline void
trsen(lapack_int n, lapack_int* select, doublecomplex* t, doublecomplex* q, doublecomplex* w,
    doublecomplex* work, lapack_int lwork, lapack_int& info)
{
    char job = 'N';
    char compq = 'V';
    lapack_int ld = leadingDimension(n);
    lapack_int m = 0;
    double s = 0;
    double sep = 0;
    LAPACK_ztrsen(&job, &compq, select, &n, t, &ld, q, &ld, w, &m, &s, &sep, work, &lwork, &info);
}
//=============================================================================
// xTGSEN, reordering only; q and z are updated when wantVectors is true.
//=============================================================================
inline void
tgsen(lapack_int n, bool wantVectors, lapack_int* select, single* a, single* b, single* alphar,
    single* alphai, single* beta, single* q, single* z, single* work, lapack_int lwork,
    lapack_int& info)
{
    lapack_int ijob = 0;
    lapack_int want = wantVectors ? 1 : 0;
    lapack_int ld = leadingDimension(n);
    lapack_int ldv = wantVectors ? ld : 1;
    lapack_int m = 0;
    single pl = 0;
    single pr = 0;
    single dif[2] = { 0, 0 };
    lapack_int iwork = 0;
    lapack_int liwork = 1;
    LAPACK_stgsen(&ijob, &want, &want, select, &n, a, &ld, b, &ld, alphar, alphai, beta, q, &ldv, z,
        &ldv, &m, &pl, &pr, dif, work, &lwork, &iwork, &liwork, &info);
}
//=============================================================================
inline void
tgsen(lapack_int n, bool wantVectors, lapack_int* select, double* a, double* b, double* alphar,
    double* alphai, double* beta, double* q, double* z, double* work, lapack_int lwork,
    lapack_int& info)
{
    lapack_int ijob = 0;
    lapack_int want = wantVectors ? 1 : 0;
    lapack_int ld = leadingDimension(n);
    lapack_int ldv = wantVectors ? ld : 1;
    lapack_int m = 0;
    double pl = 0;
    double pr = 0;
    double dif[2] = { 0, 0 };
    lapack_int iwork = 0;
    lapack_int liwork = 1;
    LAPACK_dtgsen(&ijob, &want, &want, select, &n, a, &ld, b, &ld, alphar, alphai, beta, q, &ldv, z,
        &ldv, &m, &pl, &pr, dif, work, &lwork, &iwork, &liwork, &info);
}
//=============================================================================
inline void
tgsen(lapack_int n, bool wantVectors, lapack_int* select, singlecomplex* a, singlecomplex* b,
    singlecomplex* alpha, singlecomplex* beta, singlecomplex* q, singlecomplex* z,
    singlecomplex* work, lapack_int lwork, lapack_int& info)
{
    lapack_int ijob = 0;
    lapack_int want = wantVectors ? 1 : 0;
    lapack_int ld = leadingDimension(n);
    lapack_int ldv = wantVectors ? ld : 1;
    lapack_int m = 0;
    single pl = 0;
    single pr = 0;
    single dif[2] = { 0, 0 };
    lapack_int iwork = 0;
    lapack_int liwork = 1;
    LAPACK_ctgsen(&ijob, &want, &want, select, &n, a, &ld, b, &ld, alpha, beta, q, &ldv, z, &ldv,
        &m, &pl, &pr, dif, work, &lwork, &iwork, &liwork, &info);
}
//=============================================================================
inline void
tgsen(lapack_int n, bool wantVectors, lapack_int* select, doublecomplex* a, doublecomplex* b,
    doublecomplex* alpha, doublecomplex* beta, doublecomplex* q, doublecomplex* z,
    doublecomplex* work, lapack_int lwork, lapack_int& info)
{
    lapack_int ijob = 0;
    lapack_int want = wantVectors ? 1 : 0;
    lapack_int ld = leadingDimension(n);
    lapack_int ldv = wantVectors ? ld : 1;
    lapack_int m = 0;
    double pl = 0;
    double pr = 0;
    double dif[2] = { 0, 0 };
    lapack_int iwork = 0;
    lapack_int liwork = 1;
    LAPACK_ztgsen(&ijob, &want, &want, select, &n, a, &ld, b, &ld, alpha, beta, q, &ldv, z, &ldv,
        &m, &pl, &pr, dif, work, &lwork, &iwork, &liwork, &info);
}
//=============================================================================
// xTRSYL, A*X + X*B = scale*C with A and B in Schur form; C is overwritten by X.
//=============================================================================
inline void
trsyl(lapack_int m, lapack_int n, single* a, single* b, single* c, single& scale, lapack_int& info)
{
    char trans = 'N';
    lapack_int isgn = 1;
    lapack_int lda = leadingDimension(m);
    lapack_int ldb = leadingDimension(n);
    LAPACK_strsyl(&trans, &trans, &isgn, &m, &n, a, &lda, b, &ldb, c, &lda, &scale, &info);
}
//=============================================================================
inline void
trsyl(lapack_int m, lapack_int n, double* a, double* b, double* c, double& scale, lapack_int& info)
{
    char trans = 'N';
    lapack_int isgn = 1;
    lapack_int lda = leadingDimension(m);
    lapack_int ldb = leadingDimension(n);
    LAPACK_dtrsyl(&trans, &trans, &isgn, &m, &n, a, &lda, b, &ldb, c, &lda, &scale, &info);
}
//=============================================================================
inline void
trsyl(lapack_int m, lapack_int n, singlecomplex* a, singlecomplex* b, singlecomplex* c,
    single& scale, lapack_int& info)
{
    char trans = 'N';
    lapack_int isgn = 1;
    lapack_int lda = leadingDimension(m);
    lapack_int ldb = leadingDimension(n);
    LAPACK_ctrsyl(&trans, &trans, &isgn, &m, &n, a, &lda, b, &ldb, c, &lda, &scale, &info);
}
//=============================================================================
inline void
trsyl(lapack_int m, lapack_int n, doublecomplex* a, doublecomplex* b, doublecomplex* c,
    double& scale, lapack_int& info)
{
    char trans = 'N';
    lapack_int isgn = 1;
    lapack_int lda = leadingDimension(m);
    lapack_int ldb = leadingDimension(n);
    LAPACK_ztrsyl(&trans, &trans, &isgn, &m, &n, a, &lda, b, &ldb, c, &lda, &scale, &info);
}
//=============================================================================
} // namespace Nelson::SchurLapack
//=============================================================================
