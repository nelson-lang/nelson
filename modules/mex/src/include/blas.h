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
// Fortran BLAS interface for MEX functions: link with the -lmwblas option.
// cdotc, cdotu, zdotc and zdotu are left out: their return convention depends on the compiler.
//=============================================================================
#include <stddef.h>
//=============================================================================
#if !defined(FORTRAN_WRAPPER)
/* the names with a final underscore exist on all platforms */
#define FORTRAN_WRAPPER(x) x##_
#endif
//=============================================================================
#define sswap FORTRAN_WRAPPER(sswap)
#define scopy FORTRAN_WRAPPER(scopy)
#define saxpy FORTRAN_WRAPPER(saxpy)
#define sscal FORTRAN_WRAPPER(sscal)
#define sdot FORTRAN_WRAPPER(sdot)
#define snrm2 FORTRAN_WRAPPER(snrm2)
#define sasum FORTRAN_WRAPPER(sasum)
#define srot FORTRAN_WRAPPER(srot)
#define srotg FORTRAN_WRAPPER(srotg)
#define srotm FORTRAN_WRAPPER(srotm)
#define srotmg FORTRAN_WRAPPER(srotmg)
#define isamax FORTRAN_WRAPPER(isamax)
#define sgemv FORTRAN_WRAPPER(sgemv)
#define sgbmv FORTRAN_WRAPPER(sgbmv)
#define strmv FORTRAN_WRAPPER(strmv)
#define strsv FORTRAN_WRAPPER(strsv)
#define stbmv FORTRAN_WRAPPER(stbmv)
#define stbsv FORTRAN_WRAPPER(stbsv)
#define stpmv FORTRAN_WRAPPER(stpmv)
#define stpsv FORTRAN_WRAPPER(stpsv)
#define ssymv FORTRAN_WRAPPER(ssymv)
#define ssbmv FORTRAN_WRAPPER(ssbmv)
#define sspmv FORTRAN_WRAPPER(sspmv)
#define sger FORTRAN_WRAPPER(sger)
#define ssyr FORTRAN_WRAPPER(ssyr)
#define sspr FORTRAN_WRAPPER(sspr)
#define ssyr2 FORTRAN_WRAPPER(ssyr2)
#define sspr2 FORTRAN_WRAPPER(sspr2)
#define sgemm FORTRAN_WRAPPER(sgemm)
#define ssymm FORTRAN_WRAPPER(ssymm)
#define ssyrk FORTRAN_WRAPPER(ssyrk)
#define ssyr2k FORTRAN_WRAPPER(ssyr2k)
#define strmm FORTRAN_WRAPPER(strmm)
#define strsm FORTRAN_WRAPPER(strsm)
#define dswap FORTRAN_WRAPPER(dswap)
#define dcopy FORTRAN_WRAPPER(dcopy)
#define daxpy FORTRAN_WRAPPER(daxpy)
#define dscal FORTRAN_WRAPPER(dscal)
#define ddot FORTRAN_WRAPPER(ddot)
#define dnrm2 FORTRAN_WRAPPER(dnrm2)
#define dasum FORTRAN_WRAPPER(dasum)
#define drot FORTRAN_WRAPPER(drot)
#define drotg FORTRAN_WRAPPER(drotg)
#define drotm FORTRAN_WRAPPER(drotm)
#define drotmg FORTRAN_WRAPPER(drotmg)
#define idamax FORTRAN_WRAPPER(idamax)
#define dgemv FORTRAN_WRAPPER(dgemv)
#define dgbmv FORTRAN_WRAPPER(dgbmv)
#define dtrmv FORTRAN_WRAPPER(dtrmv)
#define dtrsv FORTRAN_WRAPPER(dtrsv)
#define dtbmv FORTRAN_WRAPPER(dtbmv)
#define dtbsv FORTRAN_WRAPPER(dtbsv)
#define dtpmv FORTRAN_WRAPPER(dtpmv)
#define dtpsv FORTRAN_WRAPPER(dtpsv)
#define dsymv FORTRAN_WRAPPER(dsymv)
#define dsbmv FORTRAN_WRAPPER(dsbmv)
#define dspmv FORTRAN_WRAPPER(dspmv)
#define dger FORTRAN_WRAPPER(dger)
#define dsyr FORTRAN_WRAPPER(dsyr)
#define dspr FORTRAN_WRAPPER(dspr)
#define dsyr2 FORTRAN_WRAPPER(dsyr2)
#define dspr2 FORTRAN_WRAPPER(dspr2)
#define dgemm FORTRAN_WRAPPER(dgemm)
#define dsymm FORTRAN_WRAPPER(dsymm)
#define dsyrk FORTRAN_WRAPPER(dsyrk)
#define dsyr2k FORTRAN_WRAPPER(dsyr2k)
#define dtrmm FORTRAN_WRAPPER(dtrmm)
#define dtrsm FORTRAN_WRAPPER(dtrsm)
#define cswap FORTRAN_WRAPPER(cswap)
#define ccopy FORTRAN_WRAPPER(ccopy)
#define caxpy FORTRAN_WRAPPER(caxpy)
#define cscal FORTRAN_WRAPPER(cscal)
#define csscal FORTRAN_WRAPPER(csscal)
#define scnrm2 FORTRAN_WRAPPER(scnrm2)
#define scasum FORTRAN_WRAPPER(scasum)
#define icamax FORTRAN_WRAPPER(icamax)
#define cgemv FORTRAN_WRAPPER(cgemv)
#define cgbmv FORTRAN_WRAPPER(cgbmv)
#define ctrmv FORTRAN_WRAPPER(ctrmv)
#define ctrsv FORTRAN_WRAPPER(ctrsv)
#define ctbmv FORTRAN_WRAPPER(ctbmv)
#define ctbsv FORTRAN_WRAPPER(ctbsv)
#define ctpmv FORTRAN_WRAPPER(ctpmv)
#define ctpsv FORTRAN_WRAPPER(ctpsv)
#define chemv FORTRAN_WRAPPER(chemv)
#define chbmv FORTRAN_WRAPPER(chbmv)
#define chpmv FORTRAN_WRAPPER(chpmv)
#define cgeru FORTRAN_WRAPPER(cgeru)
#define cgerc FORTRAN_WRAPPER(cgerc)
#define cher FORTRAN_WRAPPER(cher)
#define chpr FORTRAN_WRAPPER(chpr)
#define cher2 FORTRAN_WRAPPER(cher2)
#define chpr2 FORTRAN_WRAPPER(chpr2)
#define cgemm FORTRAN_WRAPPER(cgemm)
#define csymm FORTRAN_WRAPPER(csymm)
#define chemm FORTRAN_WRAPPER(chemm)
#define csyrk FORTRAN_WRAPPER(csyrk)
#define cherk FORTRAN_WRAPPER(cherk)
#define csyr2k FORTRAN_WRAPPER(csyr2k)
#define cher2k FORTRAN_WRAPPER(cher2k)
#define ctrmm FORTRAN_WRAPPER(ctrmm)
#define ctrsm FORTRAN_WRAPPER(ctrsm)
#define zswap FORTRAN_WRAPPER(zswap)
#define zcopy FORTRAN_WRAPPER(zcopy)
#define zaxpy FORTRAN_WRAPPER(zaxpy)
#define zscal FORTRAN_WRAPPER(zscal)
#define zdscal FORTRAN_WRAPPER(zdscal)
#define dznrm2 FORTRAN_WRAPPER(dznrm2)
#define dzasum FORTRAN_WRAPPER(dzasum)
#define izamax FORTRAN_WRAPPER(izamax)
#define zgemv FORTRAN_WRAPPER(zgemv)
#define zgbmv FORTRAN_WRAPPER(zgbmv)
#define ztrmv FORTRAN_WRAPPER(ztrmv)
#define ztrsv FORTRAN_WRAPPER(ztrsv)
#define ztbmv FORTRAN_WRAPPER(ztbmv)
#define ztbsv FORTRAN_WRAPPER(ztbsv)
#define ztpmv FORTRAN_WRAPPER(ztpmv)
#define ztpsv FORTRAN_WRAPPER(ztpsv)
#define zhemv FORTRAN_WRAPPER(zhemv)
#define zhbmv FORTRAN_WRAPPER(zhbmv)
#define zhpmv FORTRAN_WRAPPER(zhpmv)
#define zgeru FORTRAN_WRAPPER(zgeru)
#define zgerc FORTRAN_WRAPPER(zgerc)
#define zher FORTRAN_WRAPPER(zher)
#define zhpr FORTRAN_WRAPPER(zhpr)
#define zher2 FORTRAN_WRAPPER(zher2)
#define zhpr2 FORTRAN_WRAPPER(zhpr2)
#define zgemm FORTRAN_WRAPPER(zgemm)
#define zsymm FORTRAN_WRAPPER(zsymm)
#define zhemm FORTRAN_WRAPPER(zhemm)
#define zsyrk FORTRAN_WRAPPER(zsyrk)
#define zherk FORTRAN_WRAPPER(zherk)
#define zsyr2k FORTRAN_WRAPPER(zsyr2k)
#define zher2k FORTRAN_WRAPPER(zher2k)
#define ztrmm FORTRAN_WRAPPER(ztrmm)
#define ztrsm FORTRAN_WRAPPER(ztrsm)
//=============================================================================
#ifdef __cplusplus
extern "C"
{
#endif
    void
    sswap(const ptrdiff_t*, float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    scopy(const ptrdiff_t*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    saxpy(const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    sscal(const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    float
    sdot(const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, const ptrdiff_t*);
    float
    snrm2(const ptrdiff_t*, const float*, const ptrdiff_t*);
    float
    sasum(const ptrdiff_t*, const float*, const ptrdiff_t*);
    void
    srot(const ptrdiff_t*, float*, const ptrdiff_t*, float*, const ptrdiff_t*, const float*,
        const float*);
    void
    srotg(float*, float*, float*, float*);
    void
    srotm(const ptrdiff_t*, float*, const ptrdiff_t*, float*, const ptrdiff_t*, const float*);
    void
    srotmg(float*, float*, float*, const float*, float*);
    int
    isamax(const ptrdiff_t*, const float*, const ptrdiff_t*);
    void
    sgemv(const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    sgbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, const float*, const ptrdiff_t*, const float*,
        float*, const ptrdiff_t*);
    void
    strmv(const char*, const char*, const char*, const ptrdiff_t*, const float*, const ptrdiff_t*,
        float*, const ptrdiff_t*);
    void
    strsv(const char*, const char*, const char*, const ptrdiff_t*, const float*, const ptrdiff_t*,
        float*, const ptrdiff_t*);
    void
    stbmv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    stbsv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    stpmv(const char*, const char*, const char*, const ptrdiff_t*, const float*, float*,
        const ptrdiff_t*);
    void
    stpsv(const char*, const char*, const char*, const ptrdiff_t*, const float*, float*,
        const ptrdiff_t*);
    void
    ssymv(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    ssbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    sspmv(const char*, const ptrdiff_t*, const float*, const float*, const float*, const ptrdiff_t*,
        const float*, float*, const ptrdiff_t*);
    void
    sger(const ptrdiff_t*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*,
        const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    ssyr(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, float*,
        const ptrdiff_t*);
    void
    sspr(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, float*);
    void
    ssyr2(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    sspr2(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*);
    void
    sgemm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, const float*, const ptrdiff_t*, const float*,
        float*, const ptrdiff_t*);
    void
    ssymm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    ssyrk(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    ssyr2k(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    strmm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    strsm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    dswap(const ptrdiff_t*, double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    dcopy(const ptrdiff_t*, const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    daxpy(const ptrdiff_t*, const double*, const double*, const ptrdiff_t*, double*,
        const ptrdiff_t*);
    void
    dscal(const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    double
    ddot(const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, const ptrdiff_t*);
    double
    dnrm2(const ptrdiff_t*, const double*, const ptrdiff_t*);
    double
    dasum(const ptrdiff_t*, const double*, const ptrdiff_t*);
    void
    drot(const ptrdiff_t*, double*, const ptrdiff_t*, double*, const ptrdiff_t*, const double*,
        const double*);
    void
    drotg(double*, double*, double*, double*);
    void
    drotm(const ptrdiff_t*, double*, const ptrdiff_t*, double*, const ptrdiff_t*, const double*);
    void
    drotmg(double*, double*, double*, const double*, double*);
    int
    idamax(const ptrdiff_t*, const double*, const ptrdiff_t*);
    void
    dgemv(const char*, const ptrdiff_t*, const ptrdiff_t*, const double*, const double*,
        const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    dgbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        const double*, double*, const ptrdiff_t*);
    void
    dtrmv(const char*, const char*, const char*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        double*, const ptrdiff_t*);
    void
    dtrsv(const char*, const char*, const char*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        double*, const ptrdiff_t*);
    void
    dtbmv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    dtbsv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    dtpmv(const char*, const char*, const char*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    dtpsv(const char*, const char*, const char*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    dsymv(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    dsbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const double*, const double*,
        const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    dspmv(const char*, const ptrdiff_t*, const double*, const double*, const double*,
        const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    dger(const ptrdiff_t*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    dsyr(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*, double*,
        const ptrdiff_t*);
    void
    dspr(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*, double*);
    void
    dsyr2(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    dspr2(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, double*);
    void
    dgemm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        const double*, double*, const ptrdiff_t*);
    void
    dsymm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    dsyrk(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    dsyr2k(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    dtrmm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    dtrsm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    cswap(const ptrdiff_t*, float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    ccopy(const ptrdiff_t*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    caxpy(const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    cscal(const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    csscal(const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    float
    scnrm2(const ptrdiff_t*, const float*, const ptrdiff_t*);
    float
    scasum(const ptrdiff_t*, const float*, const ptrdiff_t*);
    int
    icamax(const ptrdiff_t*, const float*, const ptrdiff_t*);
    void
    cgemv(const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    cgbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, const float*, const ptrdiff_t*, const float*,
        float*, const ptrdiff_t*);
    void
    ctrmv(const char*, const char*, const char*, const ptrdiff_t*, const float*, const ptrdiff_t*,
        float*, const ptrdiff_t*);
    void
    ctrsv(const char*, const char*, const char*, const ptrdiff_t*, const float*, const ptrdiff_t*,
        float*, const ptrdiff_t*);
    void
    ctbmv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    ctbsv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    ctpmv(const char*, const char*, const char*, const ptrdiff_t*, const float*, float*,
        const ptrdiff_t*);
    void
    ctpsv(const char*, const char*, const char*, const ptrdiff_t*, const float*, float*,
        const ptrdiff_t*);
    void
    chemv(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    chbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    chpmv(const char*, const ptrdiff_t*, const float*, const float*, const float*, const ptrdiff_t*,
        const float*, float*, const ptrdiff_t*);
    void
    cgeru(const ptrdiff_t*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*,
        const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    cgerc(const ptrdiff_t*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*,
        const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    cher(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, float*,
        const ptrdiff_t*);
    void
    chpr(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, float*);
    void
    cher2(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    chpr2(const char*, const ptrdiff_t*, const float*, const float*, const ptrdiff_t*, const float*,
        const ptrdiff_t*, float*);
    void
    cgemm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, const float*, const ptrdiff_t*, const float*,
        float*, const ptrdiff_t*);
    void
    csymm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    chemm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    csyrk(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    cherk(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    csyr2k(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    cher2k(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const float*, const float*,
        const ptrdiff_t*, const float*, const ptrdiff_t*, const float*, float*, const ptrdiff_t*);
    void
    ctrmm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    ctrsm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const float*, const float*, const ptrdiff_t*, float*, const ptrdiff_t*);
    void
    zswap(const ptrdiff_t*, double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    zcopy(const ptrdiff_t*, const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    zaxpy(const ptrdiff_t*, const double*, const double*, const ptrdiff_t*, double*,
        const ptrdiff_t*);
    void
    zscal(const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    zdscal(const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    double
    dznrm2(const ptrdiff_t*, const double*, const ptrdiff_t*);
    double
    dzasum(const ptrdiff_t*, const double*, const ptrdiff_t*);
    int
    izamax(const ptrdiff_t*, const double*, const ptrdiff_t*);
    void
    zgemv(const char*, const ptrdiff_t*, const ptrdiff_t*, const double*, const double*,
        const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    zgbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        const double*, double*, const ptrdiff_t*);
    void
    ztrmv(const char*, const char*, const char*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        double*, const ptrdiff_t*);
    void
    ztrsv(const char*, const char*, const char*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        double*, const ptrdiff_t*);
    void
    ztbmv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    ztbsv(const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    ztpmv(const char*, const char*, const char*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    ztpsv(const char*, const char*, const char*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    zhemv(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    zhbmv(const char*, const ptrdiff_t*, const ptrdiff_t*, const double*, const double*,
        const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    zhpmv(const char*, const ptrdiff_t*, const double*, const double*, const double*,
        const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    zgeru(const ptrdiff_t*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    zgerc(const ptrdiff_t*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    zher(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*, double*,
        const ptrdiff_t*);
    void
    zhpr(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*, double*);
    void
    zher2(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    zhpr2(const char*, const ptrdiff_t*, const double*, const double*, const ptrdiff_t*,
        const double*, const ptrdiff_t*, double*);
    void
    zgemm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, const double*, const ptrdiff_t*,
        const double*, double*, const ptrdiff_t*);
    void
    zsymm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    zhemm(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    zsyrk(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    zherk(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, double*, const ptrdiff_t*);
    void
    zsyr2k(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    zher2k(const char*, const char*, const ptrdiff_t*, const ptrdiff_t*, const double*,
        const double*, const ptrdiff_t*, const double*, const ptrdiff_t*, const double*, double*,
        const ptrdiff_t*);
    void
    ztrmm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
    void
    ztrsm(const char*, const char*, const char*, const char*, const ptrdiff_t*, const ptrdiff_t*,
        const double*, const double*, const ptrdiff_t*, double*, const ptrdiff_t*);
#ifdef __cplusplus
}
#endif
//=============================================================================
