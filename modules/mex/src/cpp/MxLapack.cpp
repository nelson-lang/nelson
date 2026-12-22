//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The LAPACK library uses 32-bit integers: each function converts its integer arguments. The
// converters below live until the end of the call and copy the results back when destroyed.
//=============================================================================
#include <algorithm>
#include <climits>
#include <cstddef>
#include <cstdlib>
#include <vector>
#include "lapack.h"
#include "mex.h"
//=============================================================================
#undef cbbcsd_
#undef cbdsqr_
#undef cgbbrd_
#undef cgbcon_
#undef cgbequ_
#undef cgbequb_
#undef cgbrfs_
#undef cgbsv_
#undef cgbsvx_
#undef cgbtrf_
#undef cgbtrs_
#undef cgebak_
#undef cgebal_
#undef cgebrd_
#undef cgecon_
#undef cgeequ_
#undef cgeequb_
#undef cgees_
#undef cgeesx_
#undef cgeev_
#undef cgeevx_
#undef cgehrd_
#undef cgelq2_
#undef cgelqf_
#undef cgels_
#undef cgelsd_
#undef cgelss_
#undef cgelsy_
#undef cgemqrt_
#undef cgeqlf_
#undef cgeqp3_
#undef cgeqr2_
#undef cgeqrf_
#undef cgeqrfp_
#undef cgeqrt_
#undef cgeqrt2_
#undef cgeqrt3_
#undef cgerfs_
#undef cgerqf_
#undef cgesdd_
#undef cgesv_
#undef cgesvd_
#undef cgesvx_
#undef cgetf2_
#undef cgetrf_
#undef cgetri_
#undef cgetrs_
#undef cggbak_
#undef cggbal_
#undef cgges_
#undef cggesx_
#undef cggev_
#undef cggevx_
#undef cggglm_
#undef cgghrd_
#undef cgglse_
#undef cggqrf_
#undef cggrqf_
#undef cgtcon_
#undef cgtrfs_
#undef cgtsv_
#undef cgtsvx_
#undef cgttrf_
#undef cgttrs_
#undef chbev_
#undef chbevd_
#undef chbevx_
#undef chbgst_
#undef chbgv_
#undef chbgvd_
#undef chbgvx_
#undef chbtrd_
#undef checon_
#undef cheequb_
#undef cheev_
#undef cheevd_
#undef cheevr_
#undef cheevx_
#undef chegst_
#undef chegv_
#undef chegvd_
#undef chegvx_
#undef cherfs_
#undef chesv_
#undef chesvx_
#undef cheswapr_
#undef chetrd_
#undef chetrf_
#undef chetri_
#undef chetri2_
#undef chetri2x_
#undef chetrs_
#undef chetrs2_
#undef chfrk_
#undef chgeqz_
#undef chpcon_
#undef chpev_
#undef chpevd_
#undef chpevx_
#undef chpgst_
#undef chpgv_
#undef chpgvd_
#undef chpgvx_
#undef chprfs_
#undef chpsv_
#undef chpsvx_
#undef chptrd_
#undef chptrf_
#undef chptri_
#undef chptrs_
#undef chseqr_
#undef clacgv_
#undef clacpy_
#undef clag2z_
#undef clange_
#undef clanhe_
#undef clansy_
#undef clantr_
#undef clarfb_
#undef clarfg_
#undef clarft_
#undef clarfx_
#undef claset_
#undef claswp_
#undef clauum_
#undef cpbcon_
#undef cpbequ_
#undef cpbrfs_
#undef cpbstf_
#undef cpbsv_
#undef cpbsvx_
#undef cpbtrf_
#undef cpbtrs_
#undef cpftrf_
#undef cpftri_
#undef cpftrs_
#undef cpocon_
#undef cpoequ_
#undef cpoequb_
#undef cporfs_
#undef cposv_
#undef cposvx_
#undef cpotrf_
#undef cpotri_
#undef cpotrs_
#undef cppcon_
#undef cppequ_
#undef cpprfs_
#undef cppsv_
#undef cppsvx_
#undef cpptrf_
#undef cpptri_
#undef cpptrs_
#undef cpstrf_
#undef cptcon_
#undef cpteqr_
#undef cptrfs_
#undef cptsv_
#undef cptsvx_
#undef cpttrf_
#undef cpttrs_
#undef cspcon_
#undef csprfs_
#undef cspsv_
#undef cspsvx_
#undef csptrf_
#undef csptri_
#undef csptrs_
#undef cstedc_
#undef csteqr_
#undef csycon_
#undef csyequb_
#undef csyr_
#undef csyrfs_
#undef csysv_
#undef csysvx_
#undef csyswapr_
#undef csytrf_
#undef csytri_
#undef csytri2_
#undef csytri2x_
#undef csytrs_
#undef csytrs2_
#undef ctbcon_
#undef ctbrfs_
#undef ctbtrs_
#undef ctfsm_
#undef ctftri_
#undef ctfttp_
#undef ctfttr_
#undef ctgevc_
#undef ctgexc_
#undef ctgsen_
#undef ctgsja_
#undef ctpcon_
#undef ctpmqrt_
#undef ctpqrt_
#undef ctpqrt2_
#undef ctprfs_
#undef ctptri_
#undef ctptrs_
#undef ctpttf_
#undef ctpttr_
#undef ctrcon_
#undef ctrevc_
#undef ctrexc_
#undef ctrrfs_
#undef ctrsen_
#undef ctrsyl_
#undef ctrtri_
#undef ctrtrs_
#undef ctrttf_
#undef ctrttp_
#undef ctzrzf_
#undef cunbdb_
#undef cungbr_
#undef cunghr_
#undef cunglq_
#undef cungql_
#undef cungqr_
#undef cungrq_
#undef cungtr_
#undef cunmbr_
#undef cunmhr_
#undef cunmlq_
#undef cunmql_
#undef cunmqr_
#undef cunmrq_
#undef cunmrz_
#undef cunmtr_
#undef cupgtr_
#undef cupmtr_
#undef dbbcsd_
#undef dbdsqr_
#undef ddisna_
#undef dgbbrd_
#undef dgbcon_
#undef dgbequ_
#undef dgbequb_
#undef dgbrfs_
#undef dgbsv_
#undef dgbsvx_
#undef dgbtrf_
#undef dgbtrs_
#undef dgebak_
#undef dgebal_
#undef dgebrd_
#undef dgecon_
#undef dgeequ_
#undef dgeequb_
#undef dgees_
#undef dgeesx_
#undef dgeev_
#undef dgeevx_
#undef dgehrd_
#undef dgelq2_
#undef dgelqf_
#undef dgels_
#undef dgelsd_
#undef dgelss_
#undef dgelsy_
#undef dgemqrt_
#undef dgeqlf_
#undef dgeqp3_
#undef dgeqr2_
#undef dgeqrf_
#undef dgeqrfp_
#undef dgeqrt_
#undef dgeqrt2_
#undef dgeqrt3_
#undef dgerfs_
#undef dgerqf_
#undef dgesdd_
#undef dgesv_
#undef dgesvd_
#undef dgesvx_
#undef dgetf2_
#undef dgetrf_
#undef dgetri_
#undef dgetrs_
#undef dggbak_
#undef dggbal_
#undef dgges_
#undef dggesx_
#undef dggev_
#undef dggevx_
#undef dggglm_
#undef dgghrd_
#undef dgglse_
#undef dggqrf_
#undef dggrqf_
#undef dgtcon_
#undef dgtrfs_
#undef dgtsv_
#undef dgtsvx_
#undef dgttrf_
#undef dgttrs_
#undef dhgeqz_
#undef dhseqr_
#undef dlacpy_
#undef dlag2s_
#undef dlamch_
#undef dlange_
#undef dlansy_
#undef dlantr_
#undef dlapy2_
#undef dlapy3_
#undef dlarfb_
#undef dlarfg_
#undef dlarft_
#undef dlarfx_
#undef dlartgp_
#undef dlartgs_
#undef dlaset_
#undef dlasrt_
#undef dlaswp_
#undef dlauum_
#undef dopgtr_
#undef dopmtr_
#undef dorbdb_
#undef dorgbr_
#undef dorghr_
#undef dorglq_
#undef dorgql_
#undef dorgqr_
#undef dorgrq_
#undef dorgtr_
#undef dormbr_
#undef dormhr_
#undef dormlq_
#undef dormql_
#undef dormqr_
#undef dormrq_
#undef dormrz_
#undef dormtr_
#undef dpbcon_
#undef dpbequ_
#undef dpbrfs_
#undef dpbstf_
#undef dpbsv_
#undef dpbsvx_
#undef dpbtrf_
#undef dpbtrs_
#undef dpftrf_
#undef dpftri_
#undef dpftrs_
#undef dpocon_
#undef dpoequ_
#undef dpoequb_
#undef dporfs_
#undef dposv_
#undef dposvx_
#undef dpotrf_
#undef dpotri_
#undef dpotrs_
#undef dppcon_
#undef dppequ_
#undef dpprfs_
#undef dppsv_
#undef dppsvx_
#undef dpptrf_
#undef dpptri_
#undef dpptrs_
#undef dpstrf_
#undef dptcon_
#undef dpteqr_
#undef dptrfs_
#undef dptsv_
#undef dptsvx_
#undef dpttrf_
#undef dpttrs_
#undef dsbev_
#undef dsbevd_
#undef dsbevx_
#undef dsbgst_
#undef dsbgv_
#undef dsbgvd_
#undef dsbgvx_
#undef dsbtrd_
#undef dsfrk_
#undef dsgesv_
#undef dspcon_
#undef dspev_
#undef dspevd_
#undef dspevx_
#undef dspgst_
#undef dspgv_
#undef dspgvd_
#undef dspgvx_
#undef dsposv_
#undef dsprfs_
#undef dspsv_
#undef dspsvx_
#undef dsptrd_
#undef dsptrf_
#undef dsptri_
#undef dsptrs_
#undef dstedc_
#undef dsteqr_
#undef dsterf_
#undef dstev_
#undef dstevd_
#undef dstevr_
#undef dstevx_
#undef dsycon_
#undef dsyequb_
#undef dsyev_
#undef dsyevd_
#undef dsyevr_
#undef dsyevx_
#undef dsygst_
#undef dsygv_
#undef dsygvd_
#undef dsygvx_
#undef dsyrfs_
#undef dsysv_
#undef dsysvx_
#undef dsyswapr_
#undef dsytrd_
#undef dsytrf_
#undef dsytri_
#undef dsytri2_
#undef dsytri2x_
#undef dsytrs_
#undef dsytrs2_
#undef dtbcon_
#undef dtbrfs_
#undef dtbtrs_
#undef dtfsm_
#undef dtftri_
#undef dtfttp_
#undef dtfttr_
#undef dtgevc_
#undef dtgexc_
#undef dtgsen_
#undef dtgsja_
#undef dtpcon_
#undef dtpmqrt_
#undef dtpqrt_
#undef dtpqrt2_
#undef dtprfs_
#undef dtptri_
#undef dtptrs_
#undef dtpttf_
#undef dtpttr_
#undef dtrcon_
#undef dtrevc_
#undef dtrexc_
#undef dtrrfs_
#undef dtrsen_
#undef dtrsyl_
#undef dtrtri_
#undef dtrtrs_
#undef dtrttf_
#undef dtrttp_
#undef dtzrzf_
#undef sbbcsd_
#undef sbdsqr_
#undef sdisna_
#undef sgbbrd_
#undef sgbcon_
#undef sgbequ_
#undef sgbequb_
#undef sgbrfs_
#undef sgbsv_
#undef sgbsvx_
#undef sgbtrf_
#undef sgbtrs_
#undef sgebak_
#undef sgebal_
#undef sgebrd_
#undef sgecon_
#undef sgeequ_
#undef sgeequb_
#undef sgees_
#undef sgeesx_
#undef sgeev_
#undef sgeevx_
#undef sgehrd_
#undef sgelq2_
#undef sgelqf_
#undef sgels_
#undef sgelsd_
#undef sgelss_
#undef sgelsy_
#undef sgemqrt_
#undef sgeqlf_
#undef sgeqp3_
#undef sgeqr2_
#undef sgeqrf_
#undef sgeqrfp_
#undef sgeqrt_
#undef sgeqrt2_
#undef sgeqrt3_
#undef sgerfs_
#undef sgerqf_
#undef sgesdd_
#undef sgesv_
#undef sgesvd_
#undef sgesvx_
#undef sgetf2_
#undef sgetrf_
#undef sgetri_
#undef sgetrs_
#undef sggbak_
#undef sggbal_
#undef sgges_
#undef sggesx_
#undef sggev_
#undef sggevx_
#undef sggglm_
#undef sgghrd_
#undef sgglse_
#undef sggqrf_
#undef sggrqf_
#undef sgtcon_
#undef sgtrfs_
#undef sgtsv_
#undef sgtsvx_
#undef sgttrf_
#undef sgttrs_
#undef shgeqz_
#undef shseqr_
#undef slacpy_
#undef slag2d_
#undef slamch_
#undef slange_
#undef slansy_
#undef slantr_
#undef slapy2_
#undef slapy3_
#undef slarfb_
#undef slarfg_
#undef slarft_
#undef slarfx_
#undef slartgp_
#undef slartgs_
#undef slaset_
#undef slasrt_
#undef slaswp_
#undef slauum_
#undef sopgtr_
#undef sopmtr_
#undef sorbdb_
#undef sorgbr_
#undef sorghr_
#undef sorglq_
#undef sorgql_
#undef sorgqr_
#undef sorgrq_
#undef sorgtr_
#undef sormbr_
#undef sormhr_
#undef sormlq_
#undef sormql_
#undef sormqr_
#undef sormrq_
#undef sormrz_
#undef sormtr_
#undef spbcon_
#undef spbequ_
#undef spbrfs_
#undef spbstf_
#undef spbsv_
#undef spbsvx_
#undef spbtrf_
#undef spbtrs_
#undef spftrf_
#undef spftri_
#undef spftrs_
#undef spocon_
#undef spoequ_
#undef spoequb_
#undef sporfs_
#undef sposv_
#undef sposvx_
#undef spotrf_
#undef spotri_
#undef spotrs_
#undef sppcon_
#undef sppequ_
#undef spprfs_
#undef sppsv_
#undef sppsvx_
#undef spptrf_
#undef spptri_
#undef spptrs_
#undef spstrf_
#undef sptcon_
#undef spteqr_
#undef sptrfs_
#undef sptsv_
#undef sptsvx_
#undef spttrf_
#undef spttrs_
#undef ssbev_
#undef ssbevd_
#undef ssbevx_
#undef ssbgst_
#undef ssbgv_
#undef ssbgvd_
#undef ssbgvx_
#undef ssbtrd_
#undef ssfrk_
#undef sspcon_
#undef sspev_
#undef sspevd_
#undef sspevx_
#undef sspgst_
#undef sspgv_
#undef sspgvd_
#undef sspgvx_
#undef ssprfs_
#undef sspsv_
#undef sspsvx_
#undef ssptrd_
#undef ssptrf_
#undef ssptri_
#undef ssptrs_
#undef sstedc_
#undef ssteqr_
#undef ssterf_
#undef sstev_
#undef sstevd_
#undef sstevr_
#undef sstevx_
#undef ssycon_
#undef ssyequb_
#undef ssyev_
#undef ssyevd_
#undef ssyevr_
#undef ssyevx_
#undef ssygst_
#undef ssygv_
#undef ssygvd_
#undef ssygvx_
#undef ssyrfs_
#undef ssysv_
#undef ssysvx_
#undef ssyswapr_
#undef ssytrd_
#undef ssytrf_
#undef ssytri_
#undef ssytri2_
#undef ssytri2x_
#undef ssytrs_
#undef ssytrs2_
#undef stbcon_
#undef stbrfs_
#undef stbtrs_
#undef stfsm_
#undef stftri_
#undef stfttp_
#undef stfttr_
#undef stgevc_
#undef stgexc_
#undef stgsen_
#undef stgsja_
#undef stpcon_
#undef stpmqrt_
#undef stpqrt2_
#undef stprfs_
#undef stptri_
#undef stptrs_
#undef stpttf_
#undef stpttr_
#undef strcon_
#undef strevc_
#undef strexc_
#undef strrfs_
#undef strsen_
#undef strsyl_
#undef strtri_
#undef strtrs_
#undef strttf_
#undef strttp_
#undef stzrzf_
#undef zbbcsd_
#undef zbdsqr_
#undef zcgesv_
#undef zcposv_
#undef zgbbrd_
#undef zgbcon_
#undef zgbequ_
#undef zgbequb_
#undef zgbrfs_
#undef zgbsv_
#undef zgbsvx_
#undef zgbtrf_
#undef zgbtrs_
#undef zgebak_
#undef zgebal_
#undef zgebrd_
#undef zgecon_
#undef zgeequ_
#undef zgeequb_
#undef zgees_
#undef zgeesx_
#undef zgeev_
#undef zgeevx_
#undef zgehrd_
#undef zgelq2_
#undef zgelqf_
#undef zgels_
#undef zgelsd_
#undef zgelss_
#undef zgelsy_
#undef zgemqrt_
#undef zgeqlf_
#undef zgeqp3_
#undef zgeqr2_
#undef zgeqrf_
#undef zgeqrfp_
#undef zgeqrt_
#undef zgeqrt2_
#undef zgeqrt3_
#undef zgerfs_
#undef zgerqf_
#undef zgesdd_
#undef zgesv_
#undef zgesvd_
#undef zgesvx_
#undef zgetf2_
#undef zgetrf_
#undef zgetri_
#undef zgetrs_
#undef zggbak_
#undef zggbal_
#undef zgges_
#undef zggesx_
#undef zggev_
#undef zggevx_
#undef zggglm_
#undef zgghrd_
#undef zgglse_
#undef zggqrf_
#undef zggrqf_
#undef zgtcon_
#undef zgtrfs_
#undef zgtsv_
#undef zgtsvx_
#undef zgttrf_
#undef zgttrs_
#undef zhbev_
#undef zhbevd_
#undef zhbevx_
#undef zhbgst_
#undef zhbgv_
#undef zhbgvd_
#undef zhbgvx_
#undef zhbtrd_
#undef zhecon_
#undef zheequb_
#undef zheev_
#undef zheevd_
#undef zheevr_
#undef zheevx_
#undef zhegst_
#undef zhegv_
#undef zhegvd_
#undef zhegvx_
#undef zherfs_
#undef zhesv_
#undef zhesvx_
#undef zheswapr_
#undef zhetrd_
#undef zhetrf_
#undef zhetri_
#undef zhetri2_
#undef zhetri2x_
#undef zhetrs_
#undef zhetrs2_
#undef zhfrk_
#undef zhgeqz_
#undef zhpcon_
#undef zhpev_
#undef zhpevd_
#undef zhpevx_
#undef zhpgst_
#undef zhpgv_
#undef zhpgvd_
#undef zhpgvx_
#undef zhprfs_
#undef zhpsv_
#undef zhpsvx_
#undef zhptrd_
#undef zhptrf_
#undef zhptri_
#undef zhptrs_
#undef zhseqr_
#undef zlacgv_
#undef zlacpy_
#undef zlag2c_
#undef zlange_
#undef zlanhe_
#undef zlansy_
#undef zlantr_
#undef zlarfb_
#undef zlarfg_
#undef zlarft_
#undef zlarfx_
#undef zlaset_
#undef zlaswp_
#undef zlauum_
#undef zpbcon_
#undef zpbequ_
#undef zpbrfs_
#undef zpbstf_
#undef zpbsv_
#undef zpbsvx_
#undef zpbtrf_
#undef zpbtrs_
#undef zpftrf_
#undef zpftri_
#undef zpftrs_
#undef zpocon_
#undef zpoequ_
#undef zpoequb_
#undef zporfs_
#undef zposv_
#undef zposvx_
#undef zpotrf_
#undef zpotri_
#undef zpotrs_
#undef zppcon_
#undef zppequ_
#undef zpprfs_
#undef zppsv_
#undef zppsvx_
#undef zpptrf_
#undef zpptri_
#undef zpptrs_
#undef zpstrf_
#undef zptcon_
#undef zpteqr_
#undef zptrfs_
#undef zptsv_
#undef zptsvx_
#undef zpttrf_
#undef zpttrs_
#undef zspcon_
#undef zsprfs_
#undef zspsv_
#undef zspsvx_
#undef zsptrf_
#undef zsptri_
#undef zsptrs_
#undef zstedc_
#undef zsteqr_
#undef zsycon_
#undef zsyequb_
#undef zsyr_
#undef zsyrfs_
#undef zsysv_
#undef zsysvx_
#undef zsyswapr_
#undef zsytrf_
#undef zsytri_
#undef zsytri2_
#undef zsytri2x_
#undef zsytrs_
#undef zsytrs2_
#undef ztbcon_
#undef ztbrfs_
#undef ztbtrs_
#undef ztfsm_
#undef ztftri_
#undef ztfttp_
#undef ztfttr_
#undef ztgevc_
#undef ztgexc_
#undef ztgsen_
#undef ztgsja_
#undef ztpcon_
#undef ztpmqrt_
#undef ztpqrt_
#undef ztpqrt2_
#undef ztprfs_
#undef ztptri_
#undef ztptrs_
#undef ztpttf_
#undef ztpttr_
#undef ztrcon_
#undef ztrevc_
#undef ztrexc_
#undef ztrrfs_
#undef ztrsen_
#undef ztrsyl_
#undef ztrtri_
#undef ztrtrs_
#undef ztrttf_
#undef ztrttp_
#undef ztzrzf_
#undef zunbdb_
#undef zungbr_
#undef zunghr_
#undef zunglq_
#undef zungql_
#undef zungqr_
#undef zungrq_
#undef zungtr_
#undef zunmbr_
#undef zunmhr_
#undef zunmlq_
#undef zunmql_
#undef zunmqr_
#undef zunmrq_
#undef zunmrz_
#undef zunmtr_
#undef zupgtr_
#undef zupmtr_
//=============================================================================
extern "C"
{
    void
    cbbcsd_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        const int*, float*, float*, float*, const int*, float*, const int*, float*, const int*,
        float*, const int*, float*, float*, float*, float*, float*, float*, float*, float*, float*,
        const int*, int*);
    void
    cbdsqr_(const char*, const int*, const int*, const int*, const int*, float*, float*, float*,
        const int*, float*, const int*, float*, const int*, float*, int*);
    void
    cgbbrd_(const char*, const int*, const int*, const int*, const int*, const int*, float*,
        const int*, float*, float*, float*, const int*, float*, const int*, float*, const int*,
        float*, float*, int*);
    void
    cgbcon_(const char*, const int*, const int*, const int*, const float*, const int*, int*, float*,
        float*, float*, float*, int*);
    void
    cgbequ_(const int*, const int*, const int*, const int*, const float*, const int*, float*,
        float*, float*, float*, float*, int*);
    void
    cgbequb_(const int*, const int*, const int*, const int*, const float*, const int*, float*,
        float*, float*, float*, float*, int*);
    void
    cgbrfs_(const char*, const int*, const int*, const int*, const int*, const float*, const int*,
        const float*, const int*, int*, const float*, const int*, float*, const int*, float*,
        float*, float*, float*, int*);
    void
    cgbsv_(const int*, const int*, const int*, const int*, float*, const int*, int*, float*,
        const int*, int*);
    void
    cgbsvx_(const char*, const char*, const int*, const int*, const int*, const int*, float*,
        const int*, float*, const int*, int*, const char*, float*, float*, float*, const int*,
        float*, const int*, float*, float*, float*, float*, float*, int*);
    void
    cgbtrf_(const int*, const int*, const int*, const int*, float*, const int*, int*, int*);
    void
    cgbtrs_(const char*, const int*, const int*, const int*, const int*, float*, const int*, int*,
        float*, const int*, int*);
    void
    cgebak_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        float*, const int*, int*);
    void
    cgebal_(const char*, const int*, float*, const int*, int*, int*, float*, int*);
    void
    cgebrd_(const int*, const int*, float*, const int*, float*, float*, float*, float*, float*,
        const int*, int*);
    void
    cgecon_(
        const char*, const int*, float*, const int*, const float*, float*, float*, float*, int*);
    void
    cgeequ_(const int*, const int*, const float*, const int*, float*, float*, float*, float*,
        float*, int*);
    void
    cgeequb_(const int*, const int*, const float*, const int*, float*, float*, float*, float*,
        float*, int*);
    void
    cgees_(const char*, const char*, int (*)(const float*), const int*, float*, const int*, int*,
        float*, float*, const int*, float*, const int*, float*, int*, int*);
    void
    cgeesx_(const char*, const char*, int (*)(const float*), const char*, const int*, float*,
        const int*, int*, float*, float*, const int*, float*, float*, float*, const int*, float*,
        int*, int*);
    void
    cgeev_(const char*, const char*, const int*, float*, const int*, float*, float*, const int*,
        float*, const int*, float*, const int*, float*, int*);
    void
    cgeevx_(const char*, const char*, const char*, const char*, const int*, float*, const int*,
        float*, float*, const int*, float*, const int*, int*, int*, float*, float*, float*, float*,
        float*, const int*, float*, int*);
    void
    cgehrd_(
        const int*, const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cgelq2_(const int*, const int*, float*, const int*, float*, float*, int*);
    void
    cgelqf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cgels_(const char*, const int*, const int*, const int*, float*, const int*, float*, const int*,
        float*, const int*, int*);
    void
    cgelsd_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, int*, float*, const int*, float*, int*, int*);
    void
    cgelss_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, int*, float*, const int*, float*, int*);
    void
    cgelsy_(const int*, const int*, const int*, float*, const int*, float*, const int*, int*,
        const float*, int*, float*, const int*, float*, int*);
    void
    cgemqrt_(const char*, const char*, const int*, const int*, const int*, const int*, const float*,
        const int*, const float*, const int*, float*, const int*, float*, int*);
    void
    cgeqlf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cgeqp3_(
        const int*, const int*, float*, const int*, int*, float*, float*, const int*, float*, int*);
    void
    cgeqr2_(const int*, const int*, float*, const int*, float*, float*, int*);
    void
    cgeqrf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cgeqrfp_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cgeqrt_(
        const int*, const int*, const int*, float*, const int*, float*, const int*, float*, int*);
    void
    cgeqrt2_(const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    cgeqrt3_(const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    cgerfs_(const char*, const int*, const int*, const float*, const int*, const float*, const int*,
        int*, const float*, const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    cgerqf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cgesdd_(const char*, const int*, const int*, float*, const int*, float*, float*, const int*,
        float*, const int*, float*, const int*, float*, int*, int*);
    void
    cgesv_(const int*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    cgesvd_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        const int*, float*, const int*, float*, const int*, float*, int*);
    void
    cgesvx_(const char*, const char*, const int*, const int*, float*, const int*, float*,
        const int*, int*, const char*, float*, float*, float*, const int*, float*, const int*,
        float*, float*, float*, float*, float*, int*);
    void
    cgetf2_(const int*, const int*, float*, const int*, int*, int*);
    void
    cgetrf_(const int*, const int*, float*, const int*, int*, int*);
    void
    cgetri_(const int*, float*, const int*, int*, float*, const int*, int*);
    void
    cgetrs_(
        const char*, const int*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    cggbak_(const char*, const char*, const int*, const int*, const int*, const float*,
        const float*, const int*, float*, const int*, int*);
    void
    cggbal_(const char*, const int*, float*, const int*, float*, const int*, int*, int*, float*,
        float*, float*, int*);
    void
    cgges_(const char*, const char*, const char*, int (*)(const float*, const float*), const int*,
        float*, const int*, float*, const int*, int*, float*, float*, float*, const int*, float*,
        const int*, float*, const int*, float*, int*, int*);
    void
    cggesx_(const char*, const char*, const char*, int (*)(const float*, const float*), const char*,
        const int*, float*, const int*, float*, const int*, int*, float*, float*, float*,
        const int*, float*, const int*, float*, float*, float*, const int*, float*, int*,
        const int*, int*, int*);
    void
    cggev_(const char*, const char*, const int*, float*, const int*, float*, const int*, float*,
        float*, float*, const int*, float*, const int*, float*, const int*, float*, int*);
    void
    cggevx_(const char*, const char*, const char*, const char*, const int*, float*, const int*,
        float*, const int*, float*, float*, float*, const int*, float*, const int*, int*, int*,
        float*, float*, float*, float*, float*, float*, float*, const int*, float*, int*, int*,
        int*);
    void
    cggglm_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, float*, float*, const int*, int*);
    void
    cgghrd_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, float*, const int*, float*, const int*, int*);
    void
    cgglse_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, float*, float*, const int*, int*);
    void
    cggqrf_(const int*, const int*, const int*, float*, const int*, float*, float*, const int*,
        float*, float*, const int*, int*);
    void
    cggrqf_(const int*, const int*, const int*, float*, const int*, float*, float*, const int*,
        float*, float*, const int*, int*);
    void
    cgtcon_(const char*, const int*, const float*, const float*, const float*, const float*, int*,
        float*, float*, float*, int*);
    void
    cgtrfs_(const char*, const int*, const int*, const float*, const float*, const float*,
        const float*, const float*, const float*, const float*, int*, const float*, const int*,
        float*, const int*, float*, float*, float*, float*, int*);
    void
    cgtsv_(const int*, const int*, float*, float*, float*, float*, const int*, int*);
    void
    cgtsvx_(const char*, const char*, const int*, const int*, const float*, const float*,
        const float*, float*, float*, float*, float*, int*, const float*, const int*, float*,
        const int*, float*, float*, float*, float*, float*, int*);
    void
    cgttrf_(const int*, float*, float*, float*, float*, int*, int*);
    void
    cgttrs_(const char*, const int*, const int*, const float*, const float*, const float*,
        const float*, int*, float*, const int*, int*);
    void
    chbev_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        const int*, float*, float*, int*);
    void
    chbevd_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        const int*, float*, const int*, float*, const int*, int*, const int*, int*);
    void
    chbevx_(const char*, const char*, const char*, const int*, const int*, float*, const int*,
        float*, const int*, float*, float*, const int*, const int*, float*, int*, float*, float*,
        const int*, float*, float*, int*, int*, int*);
    void
    chbgst_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        const float*, const int*, float*, const int*, float*, float*, int*);
    void
    chbgv_(const char*, const char*, const int*, const int*, const int*, float*, const int*, float*,
        const int*, float*, float*, const int*, float*, float*, int*);
    void
    chbgvd_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, float*, float*, const int*, float*, const int*, float*, const int*,
        int*, const int*, int*);
    void
    chbgvx_(const char*, const char*, const char*, const int*, const int*, const int*, float*,
        const int*, float*, const int*, float*, const int*, float*, float*, const int*, const int*,
        float*, int*, float*, float*, const int*, float*, float*, int*, int*, int*);
    void
    chbtrd_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        float*, const int*, float*, int*);
    void
    checon_(const char*, const int*, const float*, const int*, int*, float*, float*, float*, int*);
    void
    cheequb_(
        const char*, const int*, const float*, const int*, float*, float*, float*, float*, int*);
    void
    cheev_(const char*, const char*, const int*, float*, const int*, float*, float*, const int*,
        float*, int*);
    void
    cheevd_(const char*, const char*, const int*, float*, const int*, float*, float*, const int*,
        float*, const int*, int*, const int*, int*);
    void
    cheevr_(const char*, const char*, const char*, const int*, float*, const int*, float*, float*,
        const int*, const int*, float*, int*, float*, float*, const int*, int*, float*, const int*,
        float*, const int*, int*, const int*, int*);
    void
    cheevx_(const char*, const char*, const char*, const int*, float*, const int*, float*, float*,
        const int*, const int*, float*, int*, float*, float*, const int*, float*, const int*,
        float*, int*, int*, int*);
    void
    chegst_(
        const int*, const char*, const int*, float*, const int*, const float*, const int*, int*);
    void
    chegv_(const int*, const char*, const char*, const int*, float*, const int*, float*, const int*,
        float*, float*, const int*, float*, int*);
    void
    chegvd_(const int*, const char*, const char*, const int*, float*, const int*, float*,
        const int*, float*, float*, const int*, float*, const int*, int*, const int*, int*);
    void
    chegvx_(const int*, const char*, const char*, const char*, const int*, float*, const int*,
        float*, const int*, float*, float*, const int*, const int*, float*, int*, float*, float*,
        const int*, float*, const int*, float*, int*, int*, int*);
    void
    cherfs_(const char*, const int*, const int*, const float*, const int*, const float*, const int*,
        int*, const float*, const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    chesv_(const char*, const int*, const int*, float*, const int*, int*, float*, const int*,
        float*, const int*, int*);
    void
    chesvx_(const char*, const char*, const int*, const int*, const float*, const int*, float*,
        const int*, int*, const float*, const int*, float*, const int*, float*, float*, float*,
        float*, const int*, float*, int*);
    void
    cheswapr_(const char*, const int*, float*, const int*, const int*);
    void
    chetrd_(const char*, const int*, float*, const int*, float*, float*, float*, float*, const int*,
        int*);
    void
    chetrf_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    chetri_(const char*, const int*, float*, const int*, int*, float*, int*);
    void
    chetri2_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    chetri2x_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    chetrs_(
        const char*, const int*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    chetrs2_(const char*, const int*, const int*, const float*, const int*, int*, float*,
        const int*, float*, int*);
    void
    chfrk_(const char*, const char*, const char*, const int*, const int*, float*, const float*,
        const int*, float*, float*);
    void
    chgeqz_(const char*, const char*, const char*, const int*, const int*, const int*, float*,
        const int*, float*, const int*, float*, float*, float*, const int*, float*, const int*,
        float*, const int*, float*, int*);
    void
    chpcon_(const char*, const int*, const float*, int*, float*, float*, float*, int*);
    void
    chpev_(const char*, const char*, const int*, float*, float*, float*, const int*, float*, float*,
        int*);
    void
    chpevd_(const char*, const char*, const int*, float*, float*, float*, const int*, float*,
        const int*, float*, const int*, int*, const int*, int*);
    void
    chpevx_(const char*, const char*, const char*, const int*, float*, float*, float*, const int*,
        const int*, float*, int*, float*, float*, const int*, float*, float*, int*, int*, int*);
    void
    chpgst_(const int*, const char*, const int*, float*, const float*, int*);
    void
    chpgv_(const int*, const char*, const char*, const int*, float*, float*, float*, float*,
        const int*, float*, float*, int*);
    void
    chpgvd_(const int*, const char*, const char*, const int*, float*, float*, float*, float*,
        const int*, float*, const int*, float*, const int*, int*, const int*, int*);
    void
    chpgvx_(const int*, const char*, const char*, const char*, const int*, float*, float*, float*,
        float*, const int*, const int*, float*, int*, float*, float*, const int*, float*, float*,
        int*, int*, int*);
    void
    chprfs_(const char*, const int*, const int*, const float*, const float*, int*, const float*,
        const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    chpsv_(const char*, const int*, const int*, float*, int*, float*, const int*, int*);
    void
    chpsvx_(const char*, const char*, const int*, const int*, const float*, float*, int*,
        const float*, const int*, float*, const int*, float*, float*, float*, float*, float*, int*);
    void
    chptrd_(const char*, const int*, float*, float*, float*, float*, int*);
    void
    chptrf_(const char*, const int*, float*, int*, int*);
    void
    chptri_(const char*, const int*, float*, int*, float*, int*);
    void
    chptrs_(const char*, const int*, const int*, const float*, int*, float*, const int*, int*);
    void
    chseqr_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, float*, const int*, float*, const int*, int*);
    void
    clacgv_(const int*, float*, const int*);
    void
    clacpy_(const char*, const int*, const int*, float*, const int*, float*, const int*);
    void
    clag2z_(const int*, const int*, const float*, const int*, double*, const int*, int*);
    float
    clange_(const char*, const int*, const int*, float*, const int*, float*);
    float
    clanhe_(const char*, const char*, const int*, float*, const int*, float*);
    float
    clansy_(const char*, const char*, const int*, float*, const int*, float*);
    float
    clantr_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        float*);
    void
    clarfb_(const char*, const char*, const char*, const char*, const int*, const int*, const int*,
        const float*, const int*, const float*, const int*, float*, const int*, float*, const int*);
    void
    clarfg_(const int*, float*, float*, const int*, float*);
    void
    clarft_(const char*, const char*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*);
    void
    clarfx_(const char*, const int*, const int*, const float*, float*, float*, const int*, float*);
    void
    claset_(const char*, const int*, const int*, float*, float*, float*, const int*);
    void
    claswp_(const int*, float*, const int*, const int*, const int*, int*, const int*);
    void
    clauum_(const char*, const int*, float*, const int*, int*);
    void
    cpbcon_(const char*, const int*, const int*, const float*, const int*, float*, float*, float*,
        float*, int*);
    void
    cpbequ_(const char*, const int*, const int*, const float*, const int*, float*, float*, float*,
        int*);
    void
    cpbrfs_(const char*, const int*, const int*, const int*, const float*, const int*, const float*,
        const int*, const float*, const int*, float*, const int*, float*, float*, float*, float*,
        int*);
    void
    cpbstf_(const char*, const int*, const int*, float*, const int*, int*);
    void
    cpbsv_(const char*, const int*, const int*, const int*, float*, const int*, float*, const int*,
        int*);
    void
    cpbsvx_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, const char*, float*, float*, const int*, float*, const int*, float*,
        float*, float*, float*, float*, int*);
    void
    cpbtrf_(const char*, const int*, const int*, float*, const int*, int*);
    void
    cpbtrs_(const char*, const int*, const int*, const int*, float*, const int*, float*, const int*,
        int*);
    void
    cpftrf_(const char*, const char*, const int*, float*, int*);
    void
    cpftri_(const char*, const char*, const int*, float*, int*);
    void
    cpftrs_(
        const char*, const char*, const int*, const int*, const float*, float*, const int*, int*);
    void
    cpocon_(
        const char*, const int*, float*, const int*, const float*, float*, float*, float*, int*);
    void
    cpoequ_(const int*, const float*, const int*, float*, float*, float*, int*);
    void
    cpoequb_(const int*, const float*, const int*, float*, float*, float*, int*);
    void
    cporfs_(const char*, const int*, const int*, const float*, const int*, const float*, const int*,
        const float*, const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    cposv_(const char*, const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    cposvx_(const char*, const char*, const int*, const int*, float*, const int*, float*,
        const int*, const char*, float*, float*, const int*, float*, const int*, float*, float*,
        float*, float*, float*, int*);
    void
    cpotrf_(const char*, const int*, float*, const int*, int*);
    void
    cpotri_(const char*, const int*, float*, const int*, int*);
    void
    cpotrs_(const char*, const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    cppcon_(const char*, const int*, const float*, float*, float*, float*, float*, int*);
    void
    cppequ_(const char*, const int*, const float*, float*, float*, float*, int*);
    void
    cpprfs_(const char*, const int*, const int*, const float*, const float*, const float*,
        const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    cppsv_(const char*, const int*, const int*, float*, float*, const int*, int*);
    void
    cppsvx_(const char*, const char*, const int*, const int*, float*, float*, const char*, float*,
        float*, const int*, float*, const int*, float*, float*, float*, float*, float*, int*);
    void
    cpptrf_(const char*, const int*, float*, int*);
    void
    cpptri_(const char*, const int*, float*, int*);
    void
    cpptrs_(const char*, const int*, const int*, const float*, float*, const int*, int*);
    void
    cpstrf_(const char*, const int*, float*, const int*, int*, int*, float*, float*, int*);
    void
    cptcon_(const int*, const float*, const float*, float*, float*, float*, int*);
    void
    cpteqr_(const char*, const int*, float*, float*, float*, const int*, float*, int*);
    void
    cptrfs_(const char*, const int*, const int*, const float*, const float*, const float*,
        const float*, const float*, const int*, float*, const int*, float*, float*, float*, float*,
        int*);
    void
    cptsv_(const int*, const int*, float*, float*, float*, const int*, int*);
    void
    cptsvx_(const char*, const int*, const int*, const float*, const float*, float*, float*,
        const float*, const int*, float*, const int*, float*, float*, float*, float*, float*, int*);
    void
    cpttrf_(const int*, float*, float*, int*);
    void
    cpttrs_(
        const char*, const int*, const int*, const float*, const float*, float*, const int*, int*);
    void
    cspcon_(const char*, const int*, const float*, int*, float*, float*, float*, int*);
    void
    csprfs_(const char*, const int*, const int*, const float*, const float*, int*, const float*,
        const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    cspsv_(const char*, const int*, const int*, float*, int*, float*, const int*, int*);
    void
    cspsvx_(const char*, const char*, const int*, const int*, const float*, float*, int*,
        const float*, const int*, float*, const int*, float*, float*, float*, float*, float*, int*);
    void
    csptrf_(const char*, const int*, float*, int*, int*);
    void
    csptri_(const char*, const int*, float*, int*, float*, int*);
    void
    csptrs_(const char*, const int*, const int*, const float*, int*, float*, const int*, int*);
    void
    cstedc_(const char*, const int*, float*, float*, float*, const int*, float*, const int*, float*,
        const int*, int*, const int*, int*);
    void
    csteqr_(const char*, const int*, float*, float*, float*, const int*, float*, int*);
    void
    csycon_(const char*, const int*, const float*, const int*, int*, float*, float*, float*, int*);
    void
    csyequb_(
        const char*, const int*, const float*, const int*, float*, float*, float*, float*, int*);
    void
    csyr_(const char*, const int*, float*, const float*, const int*, float*, const int*);
    void
    csyrfs_(const char*, const int*, const int*, const float*, const int*, const float*, const int*,
        int*, const float*, const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    csysv_(const char*, const int*, const int*, float*, const int*, int*, float*, const int*,
        float*, const int*, int*);
    void
    csysvx_(const char*, const char*, const int*, const int*, const float*, const int*, float*,
        const int*, int*, const float*, const int*, float*, const int*, float*, float*, float*,
        float*, const int*, float*, int*);
    void
    csyswapr_(const char*, const int*, float*, const int*, const int*);
    void
    csytrf_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    csytri_(const char*, const int*, float*, const int*, int*, float*, int*);
    void
    csytri2_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    csytri2x_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    csytrs_(
        const char*, const int*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    csytrs2_(const char*, const int*, const int*, const float*, const int*, int*, float*,
        const int*, float*, int*);
    void
    ctbcon_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        float*, float*, float*, int*);
    void
    ctbrfs_(const char*, const char*, const char*, const int*, const int*, const int*, const float*,
        const int*, const float*, const int*, const float*, const int*, float*, float*, float*,
        float*, int*);
    void
    ctbtrs_(const char*, const char*, const char*, const int*, const int*, const int*, const float*,
        const int*, float*, const int*, int*);
    void
    ctfsm_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        float*, const float*, float*, const int*);
    void
    ctftri_(const char*, const char*, const char*, const int*, float*, int*);
    void
    ctfttp_(const char*, const char*, const int*, const float*, float*, int*);
    void
    ctfttr_(const char*, const char*, const int*, const float*, float*, const int*, int*);
    void
    ctgevc_(const char*, const char*, int*, const int*, const float*, const int*, const float*,
        const int*, float*, const int*, float*, const int*, const int*, int*, float*, float*, int*);
    void
    ctgexc_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        const int*, float*, const int*, int*, int*, int*);
    void
    ctgsen_(const int*, const int*, const int*, int*, const int*, float*, const int*, float*,
        const int*, float*, float*, float*, const int*, float*, const int*, int*, float*, float*,
        float*, float*, const int*, int*, const int*, int*);
    void
    ctgsja_(const char*, const char*, const char*, const int*, const int*, const int*, const int*,
        const int*, float*, const int*, float*, const int*, float*, float*, float*, float*, float*,
        const int*, float*, const int*, float*, const int*, float*, int*, int*);
    void
    ctpcon_(const char*, const char*, const char*, const int*, const float*, float*, float*, float*,
        int*);
    void
    ctpmqrt_(const char*, const char*, const int*, const int*, const int*, const int*, const int*,
        const float*, const int*, const float*, const int*, float*, const int*, float*, const int*,
        float*, int*);
    void
    ctpqrt_(const int*, const int*, const int*, const int*, float*, const int*, float*, float*,
        const int*, const int*, float*, int*);
    void
    ctpqrt2_(
        const int*, const int*, float*, const int*, float*, const int*, float*, const int*, int*);
    void
    ctprfs_(const char*, const char*, const char*, const int*, const int*, const float*,
        const float*, const int*, const float*, const int*, float*, float*, float*, float*, int*);
    void
    ctptri_(const char*, const char*, const int*, float*, int*);
    void
    ctptrs_(const char*, const char*, const char*, const int*, const int*, const float*, float*,
        const int*, int*);
    void
    ctpttf_(const char*, const char*, const int*, const float*, float*, int*);
    void
    ctpttr_(const char*, const int*, const float*, float*, const int*, int*);
    void
    ctrcon_(const char*, const char*, const char*, const int*, const float*, const int*, float*,
        float*, float*, int*);
    void
    ctrevc_(const char*, const char*, int*, const int*, float*, const int*, float*, const int*,
        float*, const int*, const int*, int*, float*, float*, int*);
    void
    ctrexc_(const char*, const int*, float*, const int*, float*, const int*, int*, int*, int*);
    void
    ctrrfs_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        const float*, const int*, const float*, const int*, float*, float*, float*, float*, int*);
    void
    ctrsen_(const char*, const char*, int*, const int*, float*, const int*, float*, const int*,
        float*, int*, float*, float*, float*, const int*, int*);
    void
    ctrsyl_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, const int*, float*, const int*, float*, int*);
    void
    ctrtri_(const char*, const char*, const int*, float*, const int*, int*);
    void
    ctrtrs_(const char*, const char*, const char*, const int*, const int*, float*, const int*,
        float*, const int*, int*);
    void
    ctrttf_(const char*, const char*, const int*, const float*, const int*, float*, int*);
    void
    ctrttp_(const char*, const int*, const float*, const int*, float*, int*);
    void
    ctzrzf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cunbdb_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, float*, const int*, float*, const int*, float*, float*, float*, float*,
        float*, float*, float*, const int*, int*);
    void
    cungbr_(const char*, const int*, const int*, const int*, float*, const int*, const float*,
        float*, const int*, int*);
    void
    cunghr_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    cunglq_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    cungql_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    cungqr_(
        const int*, const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    cungrq_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    cungtr_(const char*, const int*, float*, const int*, const float*, float*, const int*, int*);
    void
    cunmbr_(const char*, const char*, const char*, const int*, const int*, const int*, const float*,
        const int*, const float*, float*, const int*, float*, const int*, int*);
    void
    cunmhr_(const char*, const char*, const int*, const int*, const int*, const int*, const float*,
        const int*, const float*, float*, const int*, float*, const int*, int*);
    void
    cunmlq_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    cunmql_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    cunmqr_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, float*, const int*, float*, const int*, int*);
    void
    cunmrq_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    cunmrz_(const char*, const char*, const int*, const int*, const int*, const int*, const float*,
        const int*, const float*, float*, const int*, float*, const int*, int*);
    void
    cunmtr_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    cupgtr_(const char*, const int*, const float*, const float*, float*, const int*, float*, int*);
    void
    cupmtr_(const char*, const char*, const char*, const int*, const int*, const float*,
        const float*, float*, const int*, float*, int*);
    void
    dbbcsd_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        const int*, double*, double*, double*, const int*, double*, const int*, double*, const int*,
        double*, const int*, double*, double*, double*, double*, double*, double*, double*, double*,
        double*, const int*, int*);
    void
    dbdsqr_(const char*, const int*, const int*, const int*, const int*, double*, double*, double*,
        const int*, double*, const int*, double*, const int*, double*, int*);
    void
    ddisna_(const char*, const int*, const int*, const double*, double*, int*);
    void
    dgbbrd_(const char*, const int*, const int*, const int*, const int*, const int*, double*,
        const int*, double*, double*, double*, const int*, double*, const int*, double*, const int*,
        double*, int*);
    void
    dgbcon_(const char*, const int*, const int*, const int*, const double*, const int*, int*,
        double*, double*, double*, int*, int*);
    void
    dgbequ_(const int*, const int*, const int*, const int*, const double*, const int*, double*,
        double*, double*, double*, double*, int*);
    void
    dgbequb_(const int*, const int*, const int*, const int*, const double*, const int*, double*,
        double*, double*, double*, double*, int*);
    void
    dgbrfs_(const char*, const int*, const int*, const int*, const int*, const double*, const int*,
        const double*, const int*, int*, const double*, const int*, double*, const int*, double*,
        double*, double*, int*, int*);
    void
    dgbsv_(const int*, const int*, const int*, const int*, double*, const int*, int*, double*,
        const int*, int*);
    void
    dgbsvx_(const char*, const char*, const int*, const int*, const int*, const int*, double*,
        const int*, double*, const int*, int*, const char*, double*, double*, double*, const int*,
        double*, const int*, double*, double*, double*, double*, int*, int*);
    void
    dgbtrf_(const int*, const int*, const int*, const int*, double*, const int*, int*, int*);
    void
    dgbtrs_(const char*, const int*, const int*, const int*, const int*, double*, const int*, int*,
        double*, const int*, int*);
    void
    dgebak_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        double*, const int*, int*);
    void
    dgebal_(const char*, const int*, double*, const int*, int*, int*, double*, int*);
    void
    dgebrd_(const int*, const int*, double*, const int*, double*, double*, double*, double*,
        double*, const int*, int*);
    void
    dgecon_(
        const char*, const int*, double*, const int*, const double*, double*, double*, int*, int*);
    void
    dgeequ_(const int*, const int*, const double*, const int*, double*, double*, double*, double*,
        double*, int*);
    void
    dgeequb_(const int*, const int*, const double*, const int*, double*, double*, double*, double*,
        double*, int*);
    void
    dgees_(const char*, const char*, int (*)(const double*, const double*), const int*, double*,
        const int*, int*, double*, double*, double*, const int*, double*, const int*, int*, int*);
    void
    dgeesx_(const char*, const char*, int (*)(const double*, const double*), const char*,
        const int*, double*, const int*, int*, double*, double*, double*, const int*, double*,
        double*, double*, const int*, int*, const int*, int*, int*);
    void
    dgeev_(const char*, const char*, const int*, double*, const int*, double*, double*, double*,
        const int*, double*, const int*, double*, const int*, int*);
    void
    dgeevx_(const char*, const char*, const char*, const char*, const int*, double*, const int*,
        double*, double*, double*, const int*, double*, const int*, int*, int*, double*, double*,
        double*, double*, double*, const int*, int*, int*);
    void
    dgehrd_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        int*);
    void
    dgelq2_(const int*, const int*, double*, const int*, double*, double*, int*);
    void
    dgelqf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    dgels_(const char*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, double*, const int*, int*);
    void
    dgelsd_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, int*, double*, const int*, int*, int*);
    void
    dgelss_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, int*, double*, const int*, int*);
    void
    dgelsy_(const int*, const int*, const int*, double*, const int*, double*, const int*, int*,
        const double*, int*, double*, const int*, int*);
    void
    dgemqrt_(const char*, const char*, const int*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*, int*);
    void
    dgeqlf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    dgeqp3_(const int*, const int*, double*, const int*, int*, double*, double*, const int*, int*);
    void
    dgeqr2_(const int*, const int*, double*, const int*, double*, double*, int*);
    void
    dgeqrf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    dgeqrfp_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    dgeqrt_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        int*);
    void
    dgeqrt2_(const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    dgeqrt3_(const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    dgerfs_(const char*, const int*, const int*, const double*, const int*, const double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        int*, int*);
    void
    dgerqf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    dgesdd_(const char*, const int*, const int*, double*, const int*, double*, double*, const int*,
        double*, const int*, double*, const int*, int*, int*);
    void
    dgesv_(const int*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    dgesvd_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        const int*, double*, const int*, double*, const int*, int*);
    void
    dgesvx_(const char*, const char*, const int*, const int*, double*, const int*, double*,
        const int*, int*, const char*, double*, double*, double*, const int*, double*, const int*,
        double*, double*, double*, double*, int*, int*);
    void
    dgetf2_(const int*, const int*, double*, const int*, int*, int*);
    void
    dgetrf_(const int*, const int*, double*, const int*, int*, int*);
    void
    dgetri_(const int*, double*, const int*, int*, double*, const int*, int*);
    void
    dgetrs_(
        const char*, const int*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    dggbak_(const char*, const char*, const int*, const int*, const int*, const double*,
        const double*, const int*, double*, const int*, int*);
    void
    dggbal_(const char*, const int*, double*, const int*, double*, const int*, int*, int*, double*,
        double*, double*, int*);
    void
    dgges_(const char*, const char*, const char*,
        int (*)(const double*, const double*, const double*), const int*, double*, const int*,
        double*, const int*, int*, double*, double*, double*, double*, const int*, double*,
        const int*, double*, const int*, int*, int*);
    void
    dggesx_(const char*, const char*, const char*,
        int (*)(const double*, const double*, const double*), const char*, const int*, double*,
        const int*, double*, const int*, int*, double*, double*, double*, double*, const int*,
        double*, const int*, double*, double*, double*, const int*, int*, const int*, int*, int*);
    void
    dggev_(const char*, const char*, const int*, double*, const int*, double*, const int*, double*,
        double*, double*, double*, const int*, double*, const int*, double*, const int*, int*);
    void
    dggevx_(const char*, const char*, const char*, const char*, const int*, double*, const int*,
        double*, const int*, double*, double*, double*, double*, const int*, double*, const int*,
        int*, int*, double*, double*, double*, double*, double*, double*, double*, const int*, int*,
        int*, int*);
    void
    dggglm_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, double*, double*, const int*, int*);
    void
    dgghrd_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, const int*, double*, const int*, int*);
    void
    dgglse_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, double*, double*, const int*, int*);
    void
    dggqrf_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        double*, double*, const int*, int*);
    void
    dggrqf_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        double*, double*, const int*, int*);
    void
    dgtcon_(const char*, const int*, const double*, const double*, const double*, const double*,
        int*, double*, double*, double*, int*, int*);
    void
    dgtrfs_(const char*, const int*, const int*, const double*, const double*, const double*,
        const double*, const double*, const double*, const double*, int*, const double*, const int*,
        double*, const int*, double*, double*, double*, int*, int*);
    void
    dgtsv_(const int*, const int*, double*, double*, double*, double*, const int*, int*);
    void
    dgtsvx_(const char*, const char*, const int*, const int*, const double*, const double*,
        const double*, double*, double*, double*, double*, int*, const double*, const int*, double*,
        const int*, double*, double*, double*, double*, int*, int*);
    void
    dgttrf_(const int*, double*, double*, double*, double*, int*, int*);
    void
    dgttrs_(const char*, const int*, const int*, const double*, const double*, const double*,
        const double*, int*, double*, const int*, int*);
    void
    dhgeqz_(const char*, const char*, const char*, const int*, const int*, const int*, double*,
        const int*, double*, const int*, double*, double*, double*, double*, const int*, double*,
        const int*, double*, const int*, int*);
    void
    dhseqr_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, double*, double*, const int*, double*, const int*, int*);
    void
    dlacpy_(const char*, const int*, const int*, double*, const int*, double*, const int*);
    void
    dlag2s_(const int*, const int*, const double*, const int*, float*, const int*, int*);
    double
    dlamch_(const char*);
    double
    dlange_(const char*, const int*, const int*, double*, const int*, double*);
    double
    dlansy_(const char*, const char*, const int*, double*, const int*, double*);
    double
    dlantr_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, double*);
    double
    dlapy2_(double*, double*);
    double
    dlapy3_(double*, double*, double*);
    void
    dlarfb_(const char*, const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*,
        const int*);
    void
    dlarfg_(const int*, double*, double*, const int*, double*);
    void
    dlarft_(const char*, const char*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*);
    void
    dlarfx_(
        const char*, const int*, const int*, const double*, double*, double*, const int*, double*);
    void
    dlartgp_(double*, double*, double*, double*, double*);
    void
    dlartgs_(double*, double*, double*, double*, double*);
    void
    dlaset_(const char*, const int*, const int*, double*, double*, double*, const int*);
    void
    dlasrt_(const char*, const int*, double*, int*);
    void
    dlaswp_(const int*, double*, const int*, const int*, const int*, int*, const int*);
    void
    dlauum_(const char*, const int*, double*, const int*, int*);
    void
    dopgtr_(
        const char*, const int*, const double*, const double*, double*, const int*, double*, int*);
    void
    dopmtr_(const char*, const char*, const char*, const int*, const int*, const double*,
        const double*, double*, const int*, double*, int*);
    void
    dorbdb_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, const int*, double*, const int*, double*, double*, double*,
        double*, double*, double*, double*, const int*, int*);
    void
    dorgbr_(const char*, const int*, const int*, const int*, double*, const int*, const double*,
        double*, const int*, int*);
    void
    dorghr_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    dorglq_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    dorgql_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    dorgqr_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        int*);
    void
    dorgrq_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    dorgtr_(const char*, const int*, double*, const int*, const double*, double*, const int*, int*);
    void
    dormbr_(const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    dormhr_(const char*, const char*, const int*, const int*, const int*, const int*, const double*,
        const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    dormlq_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*, double*, const int*, int*);
    void
    dormql_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*, double*, const int*, int*);
    void
    dormqr_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, double*, const int*, double*, const int*, int*);
    void
    dormrq_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*, double*, const int*, int*);
    void
    dormrz_(const char*, const char*, const int*, const int*, const int*, const int*, const double*,
        const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    dormtr_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    dpbcon_(const char*, const int*, const int*, const double*, const int*, double*, double*,
        double*, int*, int*);
    void
    dpbequ_(const char*, const int*, const int*, const double*, const int*, double*, double*,
        double*, int*);
    void
    dpbrfs_(const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*, double*,
        double*, int*, int*);
    void
    dpbstf_(const char*, const int*, const int*, double*, const int*, int*);
    void
    dpbsv_(const char*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, int*);
    void
    dpbsvx_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, const char*, double*, double*, const int*, double*, const int*,
        double*, double*, double*, double*, int*, int*);
    void
    dpbtrf_(const char*, const int*, const int*, double*, const int*, int*);
    void
    dpbtrs_(const char*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, int*);
    void
    dpftrf_(const char*, const char*, const int*, double*, int*);
    void
    dpftri_(const char*, const char*, const int*, double*, int*);
    void
    dpftrs_(
        const char*, const char*, const int*, const int*, const double*, double*, const int*, int*);
    void
    dpocon_(
        const char*, const int*, double*, const int*, const double*, double*, double*, int*, int*);
    void
    dpoequ_(const int*, const double*, const int*, double*, double*, double*, int*);
    void
    dpoequb_(const int*, const double*, const int*, double*, double*, double*, int*);
    void
    dporfs_(const char*, const int*, const int*, const double*, const int*, const double*,
        const int*, const double*, const int*, double*, const int*, double*, double*, double*, int*,
        int*);
    void
    dposv_(const char*, const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    dposvx_(const char*, const char*, const int*, const int*, double*, const int*, double*,
        const int*, const char*, double*, double*, const int*, double*, const int*, double*,
        double*, double*, double*, int*, int*);
    void
    dpotrf_(const char*, const int*, double*, const int*, int*);
    void
    dpotri_(const char*, const int*, double*, const int*, int*);
    void
    dpotrs_(const char*, const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    dppcon_(const char*, const int*, const double*, double*, double*, double*, int*, int*);
    void
    dppequ_(const char*, const int*, const double*, double*, double*, double*, int*);
    void
    dpprfs_(const char*, const int*, const int*, const double*, const double*, const double*,
        const int*, double*, const int*, double*, double*, double*, int*, int*);
    void
    dppsv_(const char*, const int*, const int*, double*, double*, const int*, int*);
    void
    dppsvx_(const char*, const char*, const int*, const int*, double*, double*, const char*,
        double*, double*, const int*, double*, const int*, double*, double*, double*, double*, int*,
        int*);
    void
    dpptrf_(const char*, const int*, double*, int*);
    void
    dpptri_(const char*, const int*, double*, int*);
    void
    dpptrs_(const char*, const int*, const int*, const double*, double*, const int*, int*);
    void
    dpstrf_(const char*, const int*, double*, const int*, int*, int*, double*, double*, int*);
    void
    dptcon_(const int*, const double*, const double*, double*, double*, double*, int*);
    void
    dpteqr_(const char*, const int*, double*, double*, double*, const int*, double*, int*);
    void
    dptrfs_(const int*, const int*, const double*, const double*, const double*, const double*,
        const double*, const int*, double*, const int*, double*, double*, double*, int*);
    void
    dptsv_(const int*, const int*, double*, double*, double*, const int*, int*);
    void
    dptsvx_(const char*, const int*, const int*, const double*, const double*, double*, double*,
        const double*, const int*, double*, const int*, double*, double*, double*, double*, int*);
    void
    dpttrf_(const int*, double*, double*, int*);
    void
    dpttrs_(const int*, const int*, const double*, const double*, double*, const int*, int*);
    void
    dsbev_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        const int*, double*, int*);
    void
    dsbevd_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        const int*, double*, const int*, int*, const int*, int*);
    void
    dsbevx_(const char*, const char*, const char*, const int*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, const int*, double*, int*, double*,
        double*, const int*, double*, int*, int*, int*);
    void
    dsbgst_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        const double*, const int*, double*, const int*, double*, int*);
    void
    dsbgv_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, double*, int*);
    void
    dsbgvd_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, double*, const int*, int*, const int*,
        int*);
    void
    dsbgvx_(const char*, const char*, const char*, const int*, const int*, const int*, double*,
        const int*, double*, const int*, double*, const int*, double*, double*, const int*,
        const int*, double*, int*, double*, double*, const int*, double*, int*, int*, int*);
    void
    dsbtrd_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        double*, const int*, double*, int*);
    void
    dsfrk_(const char*, const char*, const char*, const int*, const int*, double*, const double*,
        const int*, double*, double*);
    void
    dsgesv_(const int*, const int*, double*, const int*, int*, double*, const int*, double*,
        const int*, double*, float*, int*, int*);
    void
    dspcon_(const char*, const int*, const double*, int*, double*, double*, double*, int*, int*);
    void
    dspev_(
        const char*, const char*, const int*, double*, double*, double*, const int*, double*, int*);
    void
    dspevd_(const char*, const char*, const int*, double*, double*, double*, const int*, double*,
        const int*, int*, const int*, int*);
    void
    dspevx_(const char*, const char*, const char*, const int*, double*, double*, double*,
        const int*, const int*, double*, int*, double*, double*, const int*, double*, int*, int*,
        int*);
    void
    dspgst_(const int*, const char*, const int*, double*, const double*, int*);
    void
    dspgv_(const int*, const char*, const char*, const int*, double*, double*, double*, double*,
        const int*, double*, int*);
    void
    dspgvd_(const int*, const char*, const char*, const int*, double*, double*, double*, double*,
        const int*, double*, const int*, int*, const int*, int*);
    void
    dspgvx_(const int*, const char*, const char*, const char*, const int*, double*, double*,
        double*, double*, const int*, const int*, double*, int*, double*, double*, const int*,
        double*, int*, int*, int*);
    void
    dsposv_(const char*, const int*, const int*, double*, const int*, double*, const int*, double*,
        const int*, double*, float*, int*, int*);
    void
    dsprfs_(const char*, const int*, const int*, const double*, const double*, int*, const double*,
        const int*, double*, const int*, double*, double*, double*, int*, int*);
    void
    dspsv_(const char*, const int*, const int*, double*, int*, double*, const int*, int*);
    void
    dspsvx_(const char*, const char*, const int*, const int*, const double*, double*, int*,
        const double*, const int*, double*, const int*, double*, double*, double*, double*, int*,
        int*);
    void
    dsptrd_(const char*, const int*, double*, double*, double*, double*, int*);
    void
    dsptrf_(const char*, const int*, double*, int*, int*);
    void
    dsptri_(const char*, const int*, double*, int*, double*, int*);
    void
    dsptrs_(const char*, const int*, const int*, const double*, int*, double*, const int*, int*);
    void
    dstedc_(const char*, const int*, double*, double*, double*, const int*, double*, const int*,
        int*, const int*, int*);
    void
    dsteqr_(const char*, const int*, double*, double*, double*, const int*, double*, int*);
    void
    dsterf_(const int*, double*, double*, int*);
    void
    dstev_(const char*, const int*, double*, double*, double*, const int*, double*, int*);
    void
    dstevd_(const char*, const int*, double*, double*, double*, const int*, double*, const int*,
        int*, const int*, int*);
    void
    dstevr_(const char*, const char*, const int*, double*, double*, double*, double*, const int*,
        const int*, double*, int*, double*, double*, const int*, int*, double*, const int*, int*,
        const int*, int*);
    void
    dstevx_(const char*, const char*, const int*, double*, double*, double*, double*, const int*,
        const int*, double*, int*, double*, double*, const int*, double*, int*, int*, int*);
    void
    dsycon_(const char*, const int*, const double*, const int*, int*, double*, double*, double*,
        int*, int*);
    void
    dsyequb_(const char*, const int*, const double*, const int*, double*, double*, double*, double*,
        int*);
    void
    dsyev_(const char*, const char*, const int*, double*, const int*, double*, double*, const int*,
        int*);
    void
    dsyevd_(const char*, const char*, const int*, double*, const int*, double*, double*, const int*,
        int*, const int*, int*);
    void
    dsyevr_(const char*, const char*, const char*, const int*, double*, const int*, double*,
        double*, const int*, const int*, double*, int*, double*, double*, const int*, int*, double*,
        const int*, int*, const int*, int*);
    void
    dsyevx_(const char*, const char*, const char*, const int*, double*, const int*, double*,
        double*, const int*, const int*, double*, int*, double*, double*, const int*, double*,
        const int*, int*, int*, int*);
    void
    dsygst_(
        const int*, const char*, const int*, double*, const int*, const double*, const int*, int*);
    void
    dsygv_(const int*, const char*, const char*, const int*, double*, const int*, double*,
        const int*, double*, double*, const int*, int*);
    void
    dsygvd_(const int*, const char*, const char*, const int*, double*, const int*, double*,
        const int*, double*, double*, const int*, int*, const int*, int*);
    void
    dsygvx_(const int*, const char*, const char*, const char*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, const int*, double*, int*, double*,
        double*, const int*, double*, const int*, int*, int*, int*);
    void
    dsyrfs_(const char*, const int*, const int*, const double*, const int*, const double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        int*, int*);
    void
    dsysv_(const char*, const int*, const int*, double*, const int*, int*, double*, const int*,
        double*, const int*, int*);
    void
    dsysvx_(const char*, const char*, const int*, const int*, const double*, const int*, double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, const int*, int*, int*);
    void
    dsyswapr_(const char*, const int*, double*, const int*, const int*);
    void
    dsytrd_(const char*, const int*, double*, const int*, double*, double*, double*, double*,
        const int*, int*);
    void
    dsytrf_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    dsytri_(const char*, const int*, double*, const int*, int*, double*, int*);
    void
    dsytri2_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    dsytri2x_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    dsytrs_(
        const char*, const int*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    dsytrs2_(const char*, const int*, const int*, const double*, const int*, int*, double*,
        const int*, double*, int*);
    void
    dtbcon_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, double*, double*, int*, int*);
    void
    dtbrfs_(const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, const double*, const int*, double*,
        double*, double*, int*, int*);
    void
    dtbtrs_(const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, double*, const int*, int*);
    void
    dtfsm_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        double*, const double*, double*, const int*);
    void
    dtftri_(const char*, const char*, const char*, const int*, double*, int*);
    void
    dtfttp_(const char*, const char*, const int*, const double*, double*, int*);
    void
    dtfttr_(const char*, const char*, const int*, const double*, double*, const int*, int*);
    void
    dtgevc_(const char*, const char*, int*, const int*, const double*, const int*, const double*,
        const int*, double*, const int*, double*, const int*, const int*, int*, double*, int*);
    void
    dtgexc_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        const int*, double*, const int*, int*, int*, double*, const int*, int*);
    void
    dtgsen_(const int*, const int*, const int*, int*, const int*, double*, const int*, double*,
        const int*, double*, double*, double*, double*, const int*, double*, const int*, int*,
        double*, double*, double*, double*, const int*, int*, const int*, int*);
    void
    dtgsja_(const char*, const char*, const char*, const int*, const int*, const int*, const int*,
        const int*, double*, const int*, double*, const int*, double*, double*, double*, double*,
        double*, const int*, double*, const int*, double*, const int*, double*, int*, int*);
    void
    dtpcon_(const char*, const char*, const char*, const int*, const double*, double*, double*,
        int*, int*);
    void
    dtpmqrt_(const char*, const char*, const int*, const int*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*,
        const int*, double*, int*);
    void
    dtpqrt_(const int*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, double*, const int*, double*, int*);
    void
    dtpqrt2_(const int*, const int*, double*, const int*, double*, const int*, double*, const int*,
        int*);
    void
    dtprfs_(const char*, const char*, const char*, const int*, const int*, const double*,
        const double*, const int*, const double*, const int*, double*, double*, double*, int*,
        int*);
    void
    dtptri_(const char*, const char*, const int*, double*, int*);
    void
    dtptrs_(const char*, const char*, const char*, const int*, const int*, const double*, double*,
        const int*, int*);
    void
    dtpttf_(const char*, const char*, const int*, const double*, double*, int*);
    void
    dtpttr_(const char*, const int*, const double*, double*, const int*, int*);
    void
    dtrcon_(const char*, const char*, const char*, const int*, const double*, const int*, double*,
        double*, int*, int*);
    void
    dtrevc_(const char*, const char*, int*, const int*, const double*, const int*, double*,
        const int*, double*, const int*, const int*, int*, double*, int*);
    void
    dtrexc_(const char*, const int*, double*, const int*, double*, const int*, int*, int*, double*,
        int*);
    void
    dtrrfs_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, const double*, const int*, const double*, const int*, double*, double*, double*,
        int*, int*);
    void
    dtrsen_(const char*, const char*, int*, const int*, double*, const int*, double*, const int*,
        double*, double*, int*, double*, double*, double*, const int*, int*, const int*, int*);
    void
    dtrsyl_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, const int*, double*, const int*, double*, int*);
    void
    dtrtri_(const char*, const char*, const int*, double*, const int*, int*);
    void
    dtrtrs_(const char*, const char*, const char*, const int*, const int*, double*, const int*,
        double*, const int*, int*);
    void
    dtrttf_(const char*, const char*, const int*, const double*, const int*, double*, int*);
    void
    dtrttp_(const char*, const int*, const double*, const int*, double*, int*);
    void
    dtzrzf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    sbbcsd_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        const int*, float*, float*, float*, const int*, float*, const int*, float*, const int*,
        float*, const int*, float*, float*, float*, float*, float*, float*, float*, float*, float*,
        const int*, int*);
    void
    sbdsqr_(const char*, const int*, const int*, const int*, const int*, float*, float*, float*,
        const int*, float*, const int*, float*, const int*, float*, int*);
    void
    sdisna_(const char*, const int*, const int*, const float*, float*, int*);
    void
    sgbbrd_(const char*, const int*, const int*, const int*, const int*, const int*, float*,
        const int*, float*, float*, float*, const int*, float*, const int*, float*, const int*,
        float*, int*);
    void
    sgbcon_(const char*, const int*, const int*, const int*, const float*, const int*, int*, float*,
        float*, float*, int*, int*);
    void
    sgbequ_(const int*, const int*, const int*, const int*, const float*, const int*, float*,
        float*, float*, float*, float*, int*);
    void
    sgbequb_(const int*, const int*, const int*, const int*, const float*, const int*, float*,
        float*, float*, float*, float*, int*);
    void
    sgbrfs_(const char*, const int*, const int*, const int*, const int*, const float*, const int*,
        const float*, const int*, int*, const float*, const int*, float*, const int*, float*,
        float*, float*, int*, int*);
    void
    sgbsv_(const int*, const int*, const int*, const int*, float*, const int*, int*, float*,
        const int*, int*);
    void
    sgbsvx_(const char*, const char*, const int*, const int*, const int*, const int*, float*,
        const int*, float*, const int*, int*, const char*, float*, float*, float*, const int*,
        float*, const int*, float*, float*, float*, float*, int*, int*);
    void
    sgbtrf_(const int*, const int*, const int*, const int*, float*, const int*, int*, int*);
    void
    sgbtrs_(const char*, const int*, const int*, const int*, const int*, float*, const int*, int*,
        float*, const int*, int*);
    void
    sgebak_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        float*, const int*, int*);
    void
    sgebal_(const char*, const int*, float*, const int*, int*, int*, float*, int*);
    void
    sgebrd_(const int*, const int*, float*, const int*, float*, float*, float*, float*, float*,
        const int*, int*);
    void
    sgecon_(const char*, const int*, float*, const int*, const float*, float*, float*, int*, int*);
    void
    sgeequ_(const int*, const int*, const float*, const int*, float*, float*, float*, float*,
        float*, int*);
    void
    sgeequb_(const int*, const int*, const float*, const int*, float*, float*, float*, float*,
        float*, int*);
    void
    sgees_(const char*, const char*, int (*)(const float*, const float*), const int*, float*,
        const int*, int*, float*, float*, float*, const int*, float*, const int*, int*, int*);
    void
    sgeesx_(const char*, const char*, int (*)(const float*, const float*), const char*, const int*,
        float*, const int*, int*, float*, float*, float*, const int*, float*, float*, float*,
        const int*, int*, const int*, int*, int*);
    void
    sgeev_(const char*, const char*, const int*, float*, const int*, float*, float*, float*,
        const int*, float*, const int*, float*, const int*, int*);
    void
    sgeevx_(const char*, const char*, const char*, const char*, const int*, float*, const int*,
        float*, float*, float*, const int*, float*, const int*, int*, int*, float*, float*, float*,
        float*, float*, const int*, int*, int*);
    void
    sgehrd_(
        const int*, const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    sgelq2_(const int*, const int*, float*, const int*, float*, float*, int*);
    void
    sgelqf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    sgels_(const char*, const int*, const int*, const int*, float*, const int*, float*, const int*,
        float*, const int*, int*);
    void
    sgelsd_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, int*, float*, const int*, int*, int*);
    void
    sgelss_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, int*, float*, const int*, int*);
    void
    sgelsy_(const int*, const int*, const int*, float*, const int*, float*, const int*, int*,
        const float*, int*, float*, const int*, int*);
    void
    sgemqrt_(const char*, const char*, const int*, const int*, const int*, const int*, const float*,
        const int*, const float*, const int*, float*, const int*, float*, int*);
    void
    sgeqlf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    sgeqp3_(const int*, const int*, float*, const int*, int*, float*, float*, const int*, int*);
    void
    sgeqr2_(const int*, const int*, float*, const int*, float*, float*, int*);
    void
    sgeqrf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    sgeqrfp_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    sgeqrt_(
        const int*, const int*, const int*, float*, const int*, float*, const int*, float*, int*);
    void
    sgeqrt2_(const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    sgeqrt3_(const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    sgerfs_(const char*, const int*, const int*, const float*, const int*, const float*, const int*,
        int*, const float*, const int*, float*, const int*, float*, float*, float*, int*, int*);
    void
    sgerqf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    sgesdd_(const char*, const int*, const int*, float*, const int*, float*, float*, const int*,
        float*, const int*, float*, const int*, int*, int*);
    void
    sgesv_(const int*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    sgesvd_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        const int*, float*, const int*, float*, const int*, int*);
    void
    sgesvx_(const char*, const char*, const int*, const int*, float*, const int*, float*,
        const int*, int*, const char*, float*, float*, float*, const int*, float*, const int*,
        float*, float*, float*, float*, int*, int*);
    void
    sgetf2_(const int*, const int*, float*, const int*, int*, int*);
    void
    sgetrf_(const int*, const int*, float*, const int*, int*, int*);
    void
    sgetri_(const int*, float*, const int*, int*, float*, const int*, int*);
    void
    sgetrs_(
        const char*, const int*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    sggbak_(const char*, const char*, const int*, const int*, const int*, const float*,
        const float*, const int*, float*, const int*, int*);
    void
    sggbal_(const char*, const int*, float*, const int*, float*, const int*, int*, int*, float*,
        float*, float*, int*);
    void
    sgges_(const char*, const char*, const char*, int (*)(const float*, const float*, const float*),
        const int*, float*, const int*, float*, const int*, int*, float*, float*, float*, float*,
        const int*, float*, const int*, float*, const int*, int*, int*);
    void
    sggesx_(const char*, const char*, const char*,
        int (*)(const float*, const float*, const float*), const char*, const int*, float*,
        const int*, float*, const int*, int*, float*, float*, float*, float*, const int*, float*,
        const int*, float*, float*, float*, const int*, int*, const int*, int*, int*);
    void
    sggev_(const char*, const char*, const int*, float*, const int*, float*, const int*, float*,
        float*, float*, float*, const int*, float*, const int*, float*, const int*, int*);
    void
    sggevx_(const char*, const char*, const char*, const char*, const int*, float*, const int*,
        float*, const int*, float*, float*, float*, float*, const int*, float*, const int*, int*,
        int*, float*, float*, float*, float*, float*, float*, float*, const int*, int*, int*, int*);
    void
    sggglm_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, float*, float*, const int*, int*);
    void
    sgghrd_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, float*, const int*, float*, const int*, int*);
    void
    sgglse_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        float*, float*, float*, const int*, int*);
    void
    sggqrf_(const int*, const int*, const int*, float*, const int*, float*, float*, const int*,
        float*, float*, const int*, int*);
    void
    sggrqf_(const int*, const int*, const int*, float*, const int*, float*, float*, const int*,
        float*, float*, const int*, int*);
    void
    sgtcon_(const char*, const int*, const float*, const float*, const float*, const float*, int*,
        float*, float*, float*, int*, int*);
    void
    sgtrfs_(const char*, const int*, const int*, const float*, const float*, const float*,
        const float*, const float*, const float*, const float*, int*, const float*, const int*,
        float*, const int*, float*, float*, float*, int*, int*);
    void
    sgtsv_(const int*, const int*, float*, float*, float*, float*, const int*, int*);
    void
    sgtsvx_(const char*, const char*, const int*, const int*, const float*, const float*,
        const float*, float*, float*, float*, float*, int*, const float*, const int*, float*,
        const int*, float*, float*, float*, float*, int*, int*);
    void
    sgttrf_(const int*, float*, float*, float*, float*, int*, int*);
    void
    sgttrs_(const char*, const int*, const int*, const float*, const float*, const float*,
        const float*, int*, float*, const int*, int*);
    void
    shgeqz_(const char*, const char*, const char*, const int*, const int*, const int*, float*,
        const int*, float*, const int*, float*, float*, float*, float*, const int*, float*,
        const int*, float*, const int*, int*);
    void
    shseqr_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, float*, float*, const int*, float*, const int*, int*);
    void
    slacpy_(const char*, const int*, const int*, float*, const int*, float*, const int*);
    void
    slag2d_(const int*, const int*, const float*, const int*, double*, const int*, int*);
    float
    slamch_(const char*);
    float
    slange_(const char*, const int*, const int*, float*, const int*, float*);
    float
    slansy_(const char*, const char*, const int*, float*, const int*, float*);
    float
    slantr_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        float*);
    float
    slapy2_(float*, float*);
    float
    slapy3_(float*, float*, float*);
    void
    slarfb_(const char*, const char*, const char*, const char*, const int*, const int*, const int*,
        const float*, const int*, const float*, const int*, float*, const int*, float*, const int*);
    void
    slarfg_(const int*, float*, float*, const int*, float*);
    void
    slarft_(const char*, const char*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*);
    void
    slarfx_(const char*, const int*, const int*, const float*, float*, float*, const int*, float*);
    void
    slartgp_(float*, float*, float*, float*, float*);
    void
    slartgs_(float*, float*, float*, float*, float*);
    void
    slaset_(const char*, const int*, const int*, float*, float*, float*, const int*);
    void
    slasrt_(const char*, const int*, float*, int*);
    void
    slaswp_(const int*, float*, const int*, const int*, const int*, int*, const int*);
    void
    slauum_(const char*, const int*, float*, const int*, int*);
    void
    sopgtr_(const char*, const int*, const float*, const float*, float*, const int*, float*, int*);
    void
    sopmtr_(const char*, const char*, const char*, const int*, const int*, const float*,
        const float*, float*, const int*, float*, int*);
    void
    sorbdb_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, float*, const int*, float*, const int*, float*, float*, float*, float*,
        float*, float*, float*, const int*, int*);
    void
    sorgbr_(const char*, const int*, const int*, const int*, float*, const int*, const float*,
        float*, const int*, int*);
    void
    sorghr_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    sorglq_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    sorgql_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    sorgqr_(
        const int*, const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    sorgrq_(const int*, const int*, const int*, float*, const int*, const float*, float*,
        const int*, int*);
    void
    sorgtr_(const char*, const int*, float*, const int*, const float*, float*, const int*, int*);
    void
    sormbr_(const char*, const char*, const char*, const int*, const int*, const int*, const float*,
        const int*, const float*, float*, const int*, float*, const int*, int*);
    void
    sormhr_(const char*, const char*, const int*, const int*, const int*, const int*, const float*,
        const int*, const float*, float*, const int*, float*, const int*, int*);
    void
    sormlq_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    sormql_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    sormqr_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, float*, const int*, float*, const int*, int*);
    void
    sormrq_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    sormrz_(const char*, const char*, const int*, const int*, const int*, const int*, const float*,
        const int*, const float*, float*, const int*, float*, const int*, int*);
    void
    sormtr_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        const float*, float*, const int*, float*, const int*, int*);
    void
    spbcon_(const char*, const int*, const int*, const float*, const int*, float*, float*, float*,
        int*, int*);
    void
    spbequ_(const char*, const int*, const int*, const float*, const int*, float*, float*, float*,
        int*);
    void
    spbrfs_(const char*, const int*, const int*, const int*, const float*, const int*, const float*,
        const int*, const float*, const int*, float*, const int*, float*, float*, float*, int*,
        int*);
    void
    spbstf_(const char*, const int*, const int*, float*, const int*, int*);
    void
    spbsv_(const char*, const int*, const int*, const int*, float*, const int*, float*, const int*,
        int*);
    void
    spbsvx_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, const char*, float*, float*, const int*, float*, const int*, float*,
        float*, float*, float*, int*, int*);
    void
    spbtrf_(const char*, const int*, const int*, float*, const int*, int*);
    void
    spbtrs_(const char*, const int*, const int*, const int*, float*, const int*, float*, const int*,
        int*);
    void
    spftrf_(const char*, const char*, const int*, float*, int*);
    void
    spftri_(const char*, const char*, const int*, float*, int*);
    void
    spftrs_(
        const char*, const char*, const int*, const int*, const float*, float*, const int*, int*);
    void
    spocon_(const char*, const int*, float*, const int*, const float*, float*, float*, int*, int*);
    void
    spoequ_(const int*, const float*, const int*, float*, float*, float*, int*);
    void
    spoequb_(const int*, const float*, const int*, float*, float*, float*, int*);
    void
    sporfs_(const char*, const int*, const int*, const float*, const int*, const float*, const int*,
        const float*, const int*, float*, const int*, float*, float*, float*, int*, int*);
    void
    sposv_(const char*, const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    sposvx_(const char*, const char*, const int*, const int*, float*, const int*, float*,
        const int*, const char*, float*, float*, const int*, float*, const int*, float*, float*,
        float*, float*, int*, int*);
    void
    spotrf_(const char*, const int*, float*, const int*, int*);
    void
    spotri_(const char*, const int*, float*, const int*, int*);
    void
    spotrs_(const char*, const int*, const int*, float*, const int*, float*, const int*, int*);
    void
    sppcon_(const char*, const int*, const float*, float*, float*, float*, int*, int*);
    void
    sppequ_(const char*, const int*, const float*, float*, float*, float*, int*);
    void
    spprfs_(const char*, const int*, const int*, const float*, const float*, const float*,
        const int*, float*, const int*, float*, float*, float*, int*, int*);
    void
    sppsv_(const char*, const int*, const int*, float*, float*, const int*, int*);
    void
    sppsvx_(const char*, const char*, const int*, const int*, float*, float*, const char*, float*,
        float*, const int*, float*, const int*, float*, float*, float*, float*, int*, int*);
    void
    spptrf_(const char*, const int*, float*, int*);
    void
    spptri_(const char*, const int*, float*, int*);
    void
    spptrs_(const char*, const int*, const int*, const float*, float*, const int*, int*);
    void
    spstrf_(const char*, const int*, float*, const int*, int*, int*, float*, float*, int*);
    void
    sptcon_(const int*, const float*, const float*, float*, float*, float*, int*);
    void
    spteqr_(const char*, const int*, float*, float*, float*, const int*, float*, int*);
    void
    sptrfs_(const int*, const int*, const float*, const float*, const float*, const float*,
        const float*, const int*, float*, const int*, float*, float*, float*, int*);
    void
    sptsv_(const int*, const int*, float*, float*, float*, const int*, int*);
    void
    sptsvx_(const char*, const int*, const int*, const float*, const float*, float*, float*,
        const float*, const int*, float*, const int*, float*, float*, float*, float*, int*);
    void
    spttrf_(const int*, float*, float*, int*);
    void
    spttrs_(const int*, const int*, const float*, const float*, float*, const int*, int*);
    void
    ssbev_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        const int*, float*, int*);
    void
    ssbevd_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        const int*, float*, const int*, int*, const int*, int*);
    void
    ssbevx_(const char*, const char*, const char*, const int*, const int*, float*, const int*,
        float*, const int*, float*, float*, const int*, const int*, float*, int*, float*, float*,
        const int*, float*, int*, int*, int*);
    void
    ssbgst_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        const float*, const int*, float*, const int*, float*, int*);
    void
    ssbgv_(const char*, const char*, const int*, const int*, const int*, float*, const int*, float*,
        const int*, float*, float*, const int*, float*, int*);
    void
    ssbgvd_(const char*, const char*, const int*, const int*, const int*, float*, const int*,
        float*, const int*, float*, float*, const int*, float*, const int*, int*, const int*, int*);
    void
    ssbgvx_(const char*, const char*, const char*, const int*, const int*, const int*, float*,
        const int*, float*, const int*, float*, const int*, float*, float*, const int*, const int*,
        float*, int*, float*, float*, const int*, float*, int*, int*, int*);
    void
    ssbtrd_(const char*, const char*, const int*, const int*, float*, const int*, float*, float*,
        float*, const int*, float*, int*);
    void
    ssfrk_(const char*, const char*, const char*, const int*, const int*, float*, const float*,
        const int*, float*, float*);
    void
    sspcon_(const char*, const int*, const float*, int*, float*, float*, float*, int*, int*);
    void
    sspev_(const char*, const char*, const int*, float*, float*, float*, const int*, float*, int*);
    void
    sspevd_(const char*, const char*, const int*, float*, float*, float*, const int*, float*,
        const int*, int*, const int*, int*);
    void
    sspevx_(const char*, const char*, const char*, const int*, float*, float*, float*, const int*,
        const int*, float*, int*, float*, float*, const int*, float*, int*, int*, int*);
    void
    sspgst_(const int*, const char*, const int*, float*, const float*, int*);
    void
    sspgv_(const int*, const char*, const char*, const int*, float*, float*, float*, float*,
        const int*, float*, int*);
    void
    sspgvd_(const int*, const char*, const char*, const int*, float*, float*, float*, float*,
        const int*, float*, const int*, int*, const int*, int*);
    void
    sspgvx_(const int*, const char*, const char*, const char*, const int*, float*, float*, float*,
        float*, const int*, const int*, float*, int*, float*, float*, const int*, float*, int*,
        int*, int*);
    void
    ssprfs_(const char*, const int*, const int*, const float*, const float*, int*, const float*,
        const int*, float*, const int*, float*, float*, float*, int*, int*);
    void
    sspsv_(const char*, const int*, const int*, float*, int*, float*, const int*, int*);
    void
    sspsvx_(const char*, const char*, const int*, const int*, const float*, float*, int*,
        const float*, const int*, float*, const int*, float*, float*, float*, float*, int*, int*);
    void
    ssptrd_(const char*, const int*, float*, float*, float*, float*, int*);
    void
    ssptrf_(const char*, const int*, float*, int*, int*);
    void
    ssptri_(const char*, const int*, float*, int*, float*, int*);
    void
    ssptrs_(const char*, const int*, const int*, const float*, int*, float*, const int*, int*);
    void
    sstedc_(const char*, const int*, float*, float*, float*, const int*, float*, const int*, int*,
        const int*, int*);
    void
    ssteqr_(const char*, const int*, float*, float*, float*, const int*, float*, int*);
    void
    ssterf_(const int*, float*, float*, int*);
    void
    sstev_(const char*, const int*, float*, float*, float*, const int*, float*, int*);
    void
    sstevd_(const char*, const int*, float*, float*, float*, const int*, float*, const int*, int*,
        const int*, int*);
    void
    sstevr_(const char*, const char*, const int*, float*, float*, float*, float*, const int*,
        const int*, float*, int*, float*, float*, const int*, int*, float*, const int*, int*,
        const int*, int*);
    void
    sstevx_(const char*, const char*, const int*, float*, float*, float*, float*, const int*,
        const int*, float*, int*, float*, float*, const int*, float*, int*, int*, int*);
    void
    ssycon_(const char*, const int*, const float*, const int*, int*, float*, float*, float*, int*,
        int*);
    void
    ssyequb_(
        const char*, const int*, const float*, const int*, float*, float*, float*, float*, int*);
    void
    ssyev_(
        const char*, const char*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    ssyevd_(const char*, const char*, const int*, float*, const int*, float*, float*, const int*,
        int*, const int*, int*);
    void
    ssyevr_(const char*, const char*, const char*, const int*, float*, const int*, float*, float*,
        const int*, const int*, float*, int*, float*, float*, const int*, int*, float*, const int*,
        int*, const int*, int*);
    void
    ssyevx_(const char*, const char*, const char*, const int*, float*, const int*, float*, float*,
        const int*, const int*, float*, int*, float*, float*, const int*, float*, const int*, int*,
        int*, int*);
    void
    ssygst_(
        const int*, const char*, const int*, float*, const int*, const float*, const int*, int*);
    void
    ssygv_(const int*, const char*, const char*, const int*, float*, const int*, float*, const int*,
        float*, float*, const int*, int*);
    void
    ssygvd_(const int*, const char*, const char*, const int*, float*, const int*, float*,
        const int*, float*, float*, const int*, int*, const int*, int*);
    void
    ssygvx_(const int*, const char*, const char*, const char*, const int*, float*, const int*,
        float*, const int*, float*, float*, const int*, const int*, float*, int*, float*, float*,
        const int*, float*, const int*, int*, int*, int*);
    void
    ssyrfs_(const char*, const int*, const int*, const float*, const int*, const float*, const int*,
        int*, const float*, const int*, float*, const int*, float*, float*, float*, int*, int*);
    void
    ssysv_(const char*, const int*, const int*, float*, const int*, int*, float*, const int*,
        float*, const int*, int*);
    void
    ssysvx_(const char*, const char*, const int*, const int*, const float*, const int*, float*,
        const int*, int*, const float*, const int*, float*, const int*, float*, float*, float*,
        float*, const int*, int*, int*);
    void
    ssyswapr_(const char*, const int*, float*, const int*, const int*);
    void
    ssytrd_(const char*, const int*, float*, const int*, float*, float*, float*, float*, const int*,
        int*);
    void
    ssytrf_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    ssytri_(const char*, const int*, float*, const int*, int*, float*, int*);
    void
    ssytri2_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    ssytri2x_(const char*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    ssytrs_(
        const char*, const int*, const int*, float*, const int*, int*, float*, const int*, int*);
    void
    ssytrs2_(const char*, const int*, const int*, const float*, const int*, int*, float*,
        const int*, float*, int*);
    void
    stbcon_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        float*, float*, int*, int*);
    void
    stbrfs_(const char*, const char*, const char*, const int*, const int*, const int*, const float*,
        const int*, const float*, const int*, const float*, const int*, float*, float*, float*,
        int*, int*);
    void
    stbtrs_(const char*, const char*, const char*, const int*, const int*, const int*, const float*,
        const int*, float*, const int*, int*);
    void
    stfsm_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        float*, const float*, float*, const int*);
    void
    stftri_(const char*, const char*, const char*, const int*, float*, int*);
    void
    stfttp_(const char*, const char*, const int*, const float*, float*, int*);
    void
    stfttr_(const char*, const char*, const int*, const float*, float*, const int*, int*);
    void
    stgevc_(const char*, const char*, int*, const int*, const float*, const int*, const float*,
        const int*, float*, const int*, float*, const int*, const int*, int*, float*, int*);
    void
    stgexc_(const int*, const int*, const int*, float*, const int*, float*, const int*, float*,
        const int*, float*, const int*, int*, int*, float*, const int*, int*);
    void
    stgsen_(const int*, const int*, const int*, int*, const int*, float*, const int*, float*,
        const int*, float*, float*, float*, float*, const int*, float*, const int*, int*, float*,
        float*, float*, float*, const int*, int*, const int*, int*);
    void
    stgsja_(const char*, const char*, const char*, const int*, const int*, const int*, const int*,
        const int*, float*, const int*, float*, const int*, float*, float*, float*, float*, float*,
        const int*, float*, const int*, float*, const int*, float*, int*, int*);
    void
    stpcon_(const char*, const char*, const char*, const int*, const float*, float*, float*, int*,
        int*);
    void
    stpmqrt_(const char*, const char*, const int*, const int*, const int*, const int*, const int*,
        const float*, const int*, const float*, const int*, float*, const int*, float*, const int*,
        float*, int*);
    void
    stpqrt2_(
        const int*, const int*, float*, const int*, float*, const int*, float*, const int*, int*);
    void
    stprfs_(const char*, const char*, const char*, const int*, const int*, const float*,
        const float*, const int*, const float*, const int*, float*, float*, float*, int*, int*);
    void
    stptri_(const char*, const char*, const int*, float*, int*);
    void
    stptrs_(const char*, const char*, const char*, const int*, const int*, const float*, float*,
        const int*, int*);
    void
    stpttf_(const char*, const char*, const int*, const float*, float*, int*);
    void
    stpttr_(const char*, const int*, const float*, float*, const int*, int*);
    void
    strcon_(const char*, const char*, const char*, const int*, const float*, const int*, float*,
        float*, int*, int*);
    void
    strevc_(const char*, const char*, int*, const int*, const float*, const int*, float*,
        const int*, float*, const int*, const int*, int*, float*, int*);
    void
    strexc_(
        const char*, const int*, float*, const int*, float*, const int*, int*, int*, float*, int*);
    void
    strrfs_(const char*, const char*, const char*, const int*, const int*, const float*, const int*,
        const float*, const int*, const float*, const int*, float*, float*, float*, int*, int*);
    void
    strsen_(const char*, const char*, int*, const int*, float*, const int*, float*, const int*,
        float*, float*, int*, float*, float*, float*, const int*, int*, const int*, int*);
    void
    strsyl_(const char*, const char*, const int*, const int*, const int*, const float*, const int*,
        const float*, const int*, float*, const int*, float*, int*);
    void
    strtri_(const char*, const char*, const int*, float*, const int*, int*);
    void
    strtrs_(const char*, const char*, const char*, const int*, const int*, float*, const int*,
        float*, const int*, int*);
    void
    strttf_(const char*, const char*, const int*, const float*, const int*, float*, int*);
    void
    strttp_(const char*, const int*, const float*, const int*, float*, int*);
    void
    stzrzf_(const int*, const int*, float*, const int*, float*, float*, const int*, int*);
    void
    zbbcsd_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        const int*, double*, double*, double*, const int*, double*, const int*, double*, const int*,
        double*, const int*, double*, double*, double*, double*, double*, double*, double*, double*,
        double*, const int*, int*);
    void
    zbdsqr_(const char*, const int*, const int*, const int*, const int*, double*, double*, double*,
        const int*, double*, const int*, double*, const int*, double*, int*);
    void
    zcgesv_(const int*, const int*, double*, const int*, int*, double*, const int*, double*,
        const int*, double*, float*, double*, int*, int*);
    void
    zcposv_(const char*, const int*, const int*, double*, const int*, double*, const int*, double*,
        const int*, double*, float*, double*, int*, int*);
    void
    zgbbrd_(const char*, const int*, const int*, const int*, const int*, const int*, double*,
        const int*, double*, double*, double*, const int*, double*, const int*, double*, const int*,
        double*, double*, int*);
    void
    zgbcon_(const char*, const int*, const int*, const int*, const double*, const int*, int*,
        double*, double*, double*, double*, int*);
    void
    zgbequ_(const int*, const int*, const int*, const int*, const double*, const int*, double*,
        double*, double*, double*, double*, int*);
    void
    zgbequb_(const int*, const int*, const int*, const int*, const double*, const int*, double*,
        double*, double*, double*, double*, int*);
    void
    zgbrfs_(const char*, const int*, const int*, const int*, const int*, const double*, const int*,
        const double*, const int*, int*, const double*, const int*, double*, const int*, double*,
        double*, double*, double*, int*);
    void
    zgbsv_(const int*, const int*, const int*, const int*, double*, const int*, int*, double*,
        const int*, int*);
    void
    zgbsvx_(const char*, const char*, const int*, const int*, const int*, const int*, double*,
        const int*, double*, const int*, int*, const char*, double*, double*, double*, const int*,
        double*, const int*, double*, double*, double*, double*, double*, int*);
    void
    zgbtrf_(const int*, const int*, const int*, const int*, double*, const int*, int*, int*);
    void
    zgbtrs_(const char*, const int*, const int*, const int*, const int*, double*, const int*, int*,
        double*, const int*, int*);
    void
    zgebak_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        double*, const int*, int*);
    void
    zgebal_(const char*, const int*, double*, const int*, int*, int*, double*, int*);
    void
    zgebrd_(const int*, const int*, double*, const int*, double*, double*, double*, double*,
        double*, const int*, int*);
    void
    zgecon_(const char*, const int*, double*, const int*, const double*, double*, double*, double*,
        int*);
    void
    zgeequ_(const int*, const int*, const double*, const int*, double*, double*, double*, double*,
        double*, int*);
    void
    zgeequb_(const int*, const int*, const double*, const int*, double*, double*, double*, double*,
        double*, int*);
    void
    zgees_(const char*, const char*, int (*)(const double*), const int*, double*, const int*, int*,
        double*, double*, const int*, double*, const int*, double*, int*, int*);
    void
    zgeesx_(const char*, const char*, int (*)(const double*), const char*, const int*, double*,
        const int*, int*, double*, double*, const int*, double*, double*, double*, const int*,
        double*, int*, int*);
    void
    zgeev_(const char*, const char*, const int*, double*, const int*, double*, double*, const int*,
        double*, const int*, double*, const int*, double*, int*);
    void
    zgeevx_(const char*, const char*, const char*, const char*, const int*, double*, const int*,
        double*, double*, const int*, double*, const int*, int*, int*, double*, double*, double*,
        double*, double*, const int*, double*, int*);
    void
    zgehrd_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        int*);
    void
    zgelq2_(const int*, const int*, double*, const int*, double*, double*, int*);
    void
    zgelqf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    zgels_(const char*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, double*, const int*, int*);
    void
    zgelsd_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, int*, double*, const int*, double*, int*, int*);
    void
    zgelss_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, int*, double*, const int*, double*, int*);
    void
    zgelsy_(const int*, const int*, const int*, double*, const int*, double*, const int*, int*,
        const double*, int*, double*, const int*, double*, int*);
    void
    zgemqrt_(const char*, const char*, const int*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*, int*);
    void
    zgeqlf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    zgeqp3_(const int*, const int*, double*, const int*, int*, double*, double*, const int*,
        double*, int*);
    void
    zgeqr2_(const int*, const int*, double*, const int*, double*, double*, int*);
    void
    zgeqrf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    zgeqrfp_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    zgeqrt_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        int*);
    void
    zgeqrt2_(const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    zgeqrt3_(const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    zgerfs_(const char*, const int*, const int*, const double*, const int*, const double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, int*);
    void
    zgerqf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    zgesdd_(const char*, const int*, const int*, double*, const int*, double*, double*, const int*,
        double*, const int*, double*, const int*, double*, int*, int*);
    void
    zgesv_(const int*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zgesvd_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        const int*, double*, const int*, double*, const int*, double*, int*);
    void
    zgesvx_(const char*, const char*, const int*, const int*, double*, const int*, double*,
        const int*, int*, const char*, double*, double*, double*, const int*, double*, const int*,
        double*, double*, double*, double*, double*, int*);
    void
    zgetf2_(const int*, const int*, double*, const int*, int*, int*);
    void
    zgetrf_(const int*, const int*, double*, const int*, int*, int*);
    void
    zgetri_(const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zgetrs_(
        const char*, const int*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zggbak_(const char*, const char*, const int*, const int*, const int*, const double*,
        const double*, const int*, double*, const int*, int*);
    void
    zggbal_(const char*, const int*, double*, const int*, double*, const int*, int*, int*, double*,
        double*, double*, int*);
    void
    zgges_(const char*, const char*, const char*, int (*)(const double*, const double*), const int*,
        double*, const int*, double*, const int*, int*, double*, double*, double*, const int*,
        double*, const int*, double*, const int*, double*, int*, int*);
    void
    zggesx_(const char*, const char*, const char*, int (*)(const double*, const double*),
        const char*, const int*, double*, const int*, double*, const int*, int*, double*, double*,
        double*, const int*, double*, const int*, double*, double*, double*, const int*, double*,
        int*, const int*, int*, int*);
    void
    zggev_(const char*, const char*, const int*, double*, const int*, double*, const int*, double*,
        double*, double*, const int*, double*, const int*, double*, const int*, double*, int*);
    void
    zggevx_(const char*, const char*, const char*, const char*, const int*, double*, const int*,
        double*, const int*, double*, double*, double*, const int*, double*, const int*, int*, int*,
        double*, double*, double*, double*, double*, double*, double*, const int*, double*, int*,
        int*, int*);
    void
    zggglm_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, double*, double*, const int*, int*);
    void
    zgghrd_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, const int*, double*, const int*, int*);
    void
    zgglse_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        double*, double*, double*, const int*, int*);
    void
    zggqrf_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        double*, double*, const int*, int*);
    void
    zggrqf_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        double*, double*, const int*, int*);
    void
    zgtcon_(const char*, const int*, const double*, const double*, const double*, const double*,
        int*, double*, double*, double*, int*);
    void
    zgtrfs_(const char*, const int*, const int*, const double*, const double*, const double*,
        const double*, const double*, const double*, const double*, int*, const double*, const int*,
        double*, const int*, double*, double*, double*, double*, int*);
    void
    zgtsv_(const int*, const int*, double*, double*, double*, double*, const int*, int*);
    void
    zgtsvx_(const char*, const char*, const int*, const int*, const double*, const double*,
        const double*, double*, double*, double*, double*, int*, const double*, const int*, double*,
        const int*, double*, double*, double*, double*, double*, int*);
    void
    zgttrf_(const int*, double*, double*, double*, double*, int*, int*);
    void
    zgttrs_(const char*, const int*, const int*, const double*, const double*, const double*,
        const double*, int*, double*, const int*, int*);
    void
    zhbev_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        const int*, double*, double*, int*);
    void
    zhbevd_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        const int*, double*, const int*, double*, const int*, int*, const int*, int*);
    void
    zhbevx_(const char*, const char*, const char*, const int*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, const int*, double*, int*, double*,
        double*, const int*, double*, double*, int*, int*, int*);
    void
    zhbgst_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        const double*, const int*, double*, const int*, double*, double*, int*);
    void
    zhbgv_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, double*, double*, int*);
    void
    zhbgvd_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, double*, const int*, double*, const int*,
        int*, const int*, int*);
    void
    zhbgvx_(const char*, const char*, const char*, const int*, const int*, const int*, double*,
        const int*, double*, const int*, double*, const int*, double*, double*, const int*,
        const int*, double*, int*, double*, double*, const int*, double*, double*, int*, int*,
        int*);
    void
    zhbtrd_(const char*, const char*, const int*, const int*, double*, const int*, double*, double*,
        double*, const int*, double*, int*);
    void
    zhecon_(
        const char*, const int*, const double*, const int*, int*, double*, double*, double*, int*);
    void
    zheequb_(const char*, const int*, const double*, const int*, double*, double*, double*, double*,
        int*);
    void
    zheev_(const char*, const char*, const int*, double*, const int*, double*, double*, const int*,
        double*, int*);
    void
    zheevd_(const char*, const char*, const int*, double*, const int*, double*, double*, const int*,
        double*, const int*, int*, const int*, int*);
    void
    zheevr_(const char*, const char*, const char*, const int*, double*, const int*, double*,
        double*, const int*, const int*, double*, int*, double*, double*, const int*, int*, double*,
        const int*, double*, const int*, int*, const int*, int*);
    void
    zheevx_(const char*, const char*, const char*, const int*, double*, const int*, double*,
        double*, const int*, const int*, double*, int*, double*, double*, const int*, double*,
        const int*, double*, int*, int*, int*);
    void
    zhegst_(
        const int*, const char*, const int*, double*, const int*, const double*, const int*, int*);
    void
    zhegv_(const int*, const char*, const char*, const int*, double*, const int*, double*,
        const int*, double*, double*, const int*, double*, int*);
    void
    zhegvd_(const int*, const char*, const char*, const int*, double*, const int*, double*,
        const int*, double*, double*, const int*, double*, const int*, int*, const int*, int*);
    void
    zhegvx_(const int*, const char*, const char*, const char*, const int*, double*, const int*,
        double*, const int*, double*, double*, const int*, const int*, double*, int*, double*,
        double*, const int*, double*, const int*, double*, int*, int*, int*);
    void
    zherfs_(const char*, const int*, const int*, const double*, const int*, const double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, int*);
    void
    zhesv_(const char*, const int*, const int*, double*, const int*, int*, double*, const int*,
        double*, const int*, int*);
    void
    zhesvx_(const char*, const char*, const int*, const int*, const double*, const int*, double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, const int*, double*, int*);
    void
    zheswapr_(const char*, const int*, double*, const int*, const int*);
    void
    zhetrd_(const char*, const int*, double*, const int*, double*, double*, double*, double*,
        const int*, int*);
    void
    zhetrf_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zhetri_(const char*, const int*, double*, const int*, int*, double*, int*);
    void
    zhetri2_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zhetri2x_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zhetrs_(
        const char*, const int*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zhetrs2_(const char*, const int*, const int*, const double*, const int*, int*, double*,
        const int*, double*, int*);
    void
    zhfrk_(const char*, const char*, const char*, const int*, const int*, double*, const double*,
        const int*, double*, double*);
    void
    zhgeqz_(const char*, const char*, const char*, const int*, const int*, const int*, double*,
        const int*, double*, const int*, double*, double*, double*, const int*, double*, const int*,
        double*, const int*, double*, int*);
    void
    zhpcon_(const char*, const int*, const double*, int*, double*, double*, double*, int*);
    void
    zhpev_(const char*, const char*, const int*, double*, double*, double*, const int*, double*,
        double*, int*);
    void
    zhpevd_(const char*, const char*, const int*, double*, double*, double*, const int*, double*,
        const int*, double*, const int*, int*, const int*, int*);
    void
    zhpevx_(const char*, const char*, const char*, const int*, double*, double*, double*,
        const int*, const int*, double*, int*, double*, double*, const int*, double*, double*, int*,
        int*, int*);
    void
    zhpgst_(const int*, const char*, const int*, double*, const double*, int*);
    void
    zhpgv_(const int*, const char*, const char*, const int*, double*, double*, double*, double*,
        const int*, double*, double*, int*);
    void
    zhpgvd_(const int*, const char*, const char*, const int*, double*, double*, double*, double*,
        const int*, double*, const int*, double*, const int*, int*, const int*, int*);
    void
    zhpgvx_(const int*, const char*, const char*, const char*, const int*, double*, double*,
        double*, double*, const int*, const int*, double*, int*, double*, double*, const int*,
        double*, double*, int*, int*, int*);
    void
    zhprfs_(const char*, const int*, const int*, const double*, const double*, int*, const double*,
        const int*, double*, const int*, double*, double*, double*, double*, int*);
    void
    zhpsv_(const char*, const int*, const int*, double*, int*, double*, const int*, int*);
    void
    zhpsvx_(const char*, const char*, const int*, const int*, const double*, double*, int*,
        const double*, const int*, double*, const int*, double*, double*, double*, double*, double*,
        int*);
    void
    zhptrd_(const char*, const int*, double*, double*, double*, double*, int*);
    void
    zhptrf_(const char*, const int*, double*, int*, int*);
    void
    zhptri_(const char*, const int*, double*, int*, double*, int*);
    void
    zhptrs_(const char*, const int*, const int*, const double*, int*, double*, const int*, int*);
    void
    zhseqr_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, double*, const int*, double*, const int*, int*);
    void
    zlacgv_(const int*, double*, const int*);
    void
    zlacpy_(const char*, const int*, const int*, double*, const int*, double*, const int*);
    void
    zlag2c_(const int*, const int*, const double*, const int*, float*, const int*, int*);
    double
    zlange_(const char*, const int*, const int*, double*, const int*, double*);
    double
    zlanhe_(const char*, const char*, const int*, double*, const int*, double*);
    double
    zlansy_(const char*, const char*, const int*, double*, const int*, double*);
    double
    zlantr_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, double*);
    void
    zlarfb_(const char*, const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*,
        const int*);
    void
    zlarfg_(const int*, double*, double*, const int*, double*);
    void
    zlarft_(const char*, const char*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*);
    void
    zlarfx_(
        const char*, const int*, const int*, const double*, double*, double*, const int*, double*);
    void
    zlaset_(const char*, const int*, const int*, double*, double*, double*, const int*);
    void
    zlaswp_(const int*, double*, const int*, const int*, const int*, int*, const int*);
    void
    zlauum_(const char*, const int*, double*, const int*, int*);
    void
    zpbcon_(const char*, const int*, const int*, const double*, const int*, double*, double*,
        double*, double*, int*);
    void
    zpbequ_(const char*, const int*, const int*, const double*, const int*, double*, double*,
        double*, int*);
    void
    zpbrfs_(const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*, double*,
        double*, double*, int*);
    void
    zpbstf_(const char*, const int*, const int*, double*, const int*, int*);
    void
    zpbsv_(const char*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, int*);
    void
    zpbsvx_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, const char*, double*, double*, const int*, double*, const int*,
        double*, double*, double*, double*, double*, int*);
    void
    zpbtrf_(const char*, const int*, const int*, double*, const int*, int*);
    void
    zpbtrs_(const char*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, int*);
    void
    zpftrf_(const char*, const char*, const int*, double*, int*);
    void
    zpftri_(const char*, const char*, const int*, double*, int*);
    void
    zpftrs_(
        const char*, const char*, const int*, const int*, const double*, double*, const int*, int*);
    void
    zpocon_(const char*, const int*, double*, const int*, const double*, double*, double*, double*,
        int*);
    void
    zpoequ_(const int*, const double*, const int*, double*, double*, double*, int*);
    void
    zpoequb_(const int*, const double*, const int*, double*, double*, double*, int*);
    void
    zporfs_(const char*, const int*, const int*, const double*, const int*, const double*,
        const int*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, int*);
    void
    zposv_(const char*, const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    zposvx_(const char*, const char*, const int*, const int*, double*, const int*, double*,
        const int*, const char*, double*, double*, const int*, double*, const int*, double*,
        double*, double*, double*, double*, int*);
    void
    zpotrf_(const char*, const int*, double*, const int*, int*);
    void
    zpotri_(const char*, const int*, double*, const int*, int*);
    void
    zpotrs_(const char*, const int*, const int*, double*, const int*, double*, const int*, int*);
    void
    zppcon_(const char*, const int*, const double*, double*, double*, double*, double*, int*);
    void
    zppequ_(const char*, const int*, const double*, double*, double*, double*, int*);
    void
    zpprfs_(const char*, const int*, const int*, const double*, const double*, const double*,
        const int*, double*, const int*, double*, double*, double*, double*, int*);
    void
    zppsv_(const char*, const int*, const int*, double*, double*, const int*, int*);
    void
    zppsvx_(const char*, const char*, const int*, const int*, double*, double*, const char*,
        double*, double*, const int*, double*, const int*, double*, double*, double*, double*,
        double*, int*);
    void
    zpptrf_(const char*, const int*, double*, int*);
    void
    zpptri_(const char*, const int*, double*, int*);
    void
    zpptrs_(const char*, const int*, const int*, const double*, double*, const int*, int*);
    void
    zpstrf_(const char*, const int*, double*, const int*, int*, int*, double*, double*, int*);
    void
    zptcon_(const int*, const double*, const double*, double*, double*, double*, int*);
    void
    zpteqr_(const char*, const int*, double*, double*, double*, const int*, double*, int*);
    void
    zptrfs_(const char*, const int*, const int*, const double*, const double*, const double*,
        const double*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, int*);
    void
    zptsv_(const int*, const int*, double*, double*, double*, const int*, int*);
    void
    zptsvx_(const char*, const int*, const int*, const double*, const double*, double*, double*,
        const double*, const int*, double*, const int*, double*, double*, double*, double*, double*,
        int*);
    void
    zpttrf_(const int*, double*, double*, int*);
    void
    zpttrs_(const char*, const int*, const int*, const double*, const double*, double*, const int*,
        int*);
    void
    zspcon_(const char*, const int*, const double*, int*, double*, double*, double*, int*);
    void
    zsprfs_(const char*, const int*, const int*, const double*, const double*, int*, const double*,
        const int*, double*, const int*, double*, double*, double*, double*, int*);
    void
    zspsv_(const char*, const int*, const int*, double*, int*, double*, const int*, int*);
    void
    zspsvx_(const char*, const char*, const int*, const int*, const double*, double*, int*,
        const double*, const int*, double*, const int*, double*, double*, double*, double*, double*,
        int*);
    void
    zsptrf_(const char*, const int*, double*, int*, int*);
    void
    zsptri_(const char*, const int*, double*, int*, double*, int*);
    void
    zsptrs_(const char*, const int*, const int*, const double*, int*, double*, const int*, int*);
    void
    zstedc_(const char*, const int*, double*, double*, double*, const int*, double*, const int*,
        double*, const int*, int*, const int*, int*);
    void
    zsteqr_(const char*, const int*, double*, double*, double*, const int*, double*, int*);
    void
    zsycon_(
        const char*, const int*, const double*, const int*, int*, double*, double*, double*, int*);
    void
    zsyequb_(const char*, const int*, const double*, const int*, double*, double*, double*, double*,
        int*);
    void
    zsyr_(const char*, const int*, double*, const double*, const int*, double*, const int*);
    void
    zsyrfs_(const char*, const int*, const int*, const double*, const int*, const double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, int*);
    void
    zsysv_(const char*, const int*, const int*, double*, const int*, int*, double*, const int*,
        double*, const int*, int*);
    void
    zsysvx_(const char*, const char*, const int*, const int*, const double*, const int*, double*,
        const int*, int*, const double*, const int*, double*, const int*, double*, double*, double*,
        double*, const int*, double*, int*);
    void
    zsyswapr_(const char*, const int*, double*, const int*, const int*);
    void
    zsytrf_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zsytri_(const char*, const int*, double*, const int*, int*, double*, int*);
    void
    zsytri2_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zsytri2x_(const char*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zsytrs_(
        const char*, const int*, const int*, double*, const int*, int*, double*, const int*, int*);
    void
    zsytrs2_(const char*, const int*, const int*, const double*, const int*, int*, double*,
        const int*, double*, int*);
    void
    ztbcon_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, double*, double*, double*, int*);
    void
    ztbrfs_(const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, const double*, const int*, double*,
        double*, double*, double*, int*);
    void
    ztbtrs_(const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, double*, const int*, int*);
    void
    ztfsm_(const char*, const char*, const char*, const char*, const char*, const int*, const int*,
        double*, const double*, double*, const int*);
    void
    ztftri_(const char*, const char*, const char*, const int*, double*, int*);
    void
    ztfttp_(const char*, const char*, const int*, const double*, double*, int*);
    void
    ztfttr_(const char*, const char*, const int*, const double*, double*, const int*, int*);
    void
    ztgevc_(const char*, const char*, int*, const int*, const double*, const int*, const double*,
        const int*, double*, const int*, double*, const int*, const int*, int*, double*, double*,
        int*);
    void
    ztgexc_(const int*, const int*, const int*, double*, const int*, double*, const int*, double*,
        const int*, double*, const int*, int*, int*, int*);
    void
    ztgsen_(const int*, const int*, const int*, int*, const int*, double*, const int*, double*,
        const int*, double*, double*, double*, const int*, double*, const int*, int*, double*,
        double*, double*, double*, const int*, int*, const int*, int*);
    void
    ztgsja_(const char*, const char*, const char*, const int*, const int*, const int*, const int*,
        const int*, double*, const int*, double*, const int*, double*, double*, double*, double*,
        double*, const int*, double*, const int*, double*, const int*, double*, int*, int*);
    void
    ztpcon_(const char*, const char*, const char*, const int*, const double*, double*, double*,
        double*, int*);
    void
    ztpmqrt_(const char*, const char*, const int*, const int*, const int*, const int*, const int*,
        const double*, const int*, const double*, const int*, double*, const int*, double*,
        const int*, double*, int*);
    void
    ztpqrt_(const int*, const int*, const int*, const int*, double*, const int*, double*,
        const int*, double*, const int*, double*, int*);
    void
    ztpqrt2_(const int*, const int*, double*, const int*, double*, const int*, double*, const int*,
        int*);
    void
    ztprfs_(const char*, const char*, const char*, const int*, const int*, const double*,
        const double*, const int*, const double*, const int*, double*, double*, double*, double*,
        int*);
    void
    ztptri_(const char*, const char*, const int*, double*, int*);
    void
    ztptrs_(const char*, const char*, const char*, const int*, const int*, const double*, double*,
        const int*, int*);
    void
    ztpttf_(const char*, const char*, const int*, const double*, double*, int*);
    void
    ztpttr_(const char*, const int*, const double*, double*, const int*, int*);
    void
    ztrcon_(const char*, const char*, const char*, const int*, const double*, const int*, double*,
        double*, double*, int*);
    void
    ztrevc_(const char*, const char*, int*, const int*, double*, const int*, double*, const int*,
        double*, const int*, const int*, int*, double*, double*, int*);
    void
    ztrexc_(const char*, const int*, double*, const int*, double*, const int*, int*, int*, int*);
    void
    ztrrfs_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, const double*, const int*, const double*, const int*, double*, double*, double*,
        double*, int*);
    void
    ztrsen_(const char*, const char*, int*, const int*, double*, const int*, double*, const int*,
        double*, int*, double*, double*, double*, const int*, int*);
    void
    ztrsyl_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, const int*, double*, const int*, double*, int*);
    void
    ztrtri_(const char*, const char*, const int*, double*, const int*, int*);
    void
    ztrtrs_(const char*, const char*, const char*, const int*, const int*, double*, const int*,
        double*, const int*, int*);
    void
    ztrttf_(const char*, const char*, const int*, const double*, const int*, double*, int*);
    void
    ztrttp_(const char*, const int*, const double*, const int*, double*, int*);
    void
    ztzrzf_(const int*, const int*, double*, const int*, double*, double*, const int*, int*);
    void
    zunbdb_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, const int*, double*, const int*, double*, const int*, double*, double*, double*,
        double*, double*, double*, double*, const int*, int*);
    void
    zungbr_(const char*, const int*, const int*, const int*, double*, const int*, const double*,
        double*, const int*, int*);
    void
    zunghr_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    zunglq_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    zungql_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    zungqr_(const int*, const int*, const int*, double*, const int*, double*, double*, const int*,
        int*);
    void
    zungrq_(const int*, const int*, const int*, double*, const int*, const double*, double*,
        const int*, int*);
    void
    zungtr_(const char*, const int*, double*, const int*, const double*, double*, const int*, int*);
    void
    zunmbr_(const char*, const char*, const char*, const int*, const int*, const int*,
        const double*, const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    zunmhr_(const char*, const char*, const int*, const int*, const int*, const int*, const double*,
        const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    zunmlq_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*, double*, const int*, int*);
    void
    zunmql_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*, double*, const int*, int*);
    void
    zunmqr_(const char*, const char*, const int*, const int*, const int*, double*, const int*,
        double*, double*, const int*, double*, const int*, int*);
    void
    zunmrq_(const char*, const char*, const int*, const int*, const int*, const double*, const int*,
        const double*, double*, const int*, double*, const int*, int*);
    void
    zunmrz_(const char*, const char*, const int*, const int*, const int*, const int*, const double*,
        const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    zunmtr_(const char*, const char*, const char*, const int*, const int*, const double*,
        const int*, const double*, double*, const int*, double*, const int*, int*);
    void
    zupgtr_(
        const char*, const int*, const double*, const double*, double*, const int*, double*, int*);
    void
    zupmtr_(const char*, const char*, const char*, const int*, const int*, const double*,
        const double*, double*, const int*, double*, int*);
}
//=============================================================================
namespace {
int
toInt(ptrdiff_t value)
{
    if (value > INT_MAX || value < INT_MIN) {
        mexErrMsgIdAndTxt("Nelson:mex:lapackSize", "LAPACK dimension too large.");
    }
    return (int)value;
}
//=============================================================================
size_t
arraySize(ptrdiff_t count)
{
    return (size_t)std::max<ptrdiff_t>(count, 1);
}
//=============================================================================
bool
isOption(const char* option, char upperCase)
{
    return *option == upperCase || *option == upperCase - 'A' + 'a';
}
//=============================================================================
class In
{
public:
    explicit In(const ptrdiff_t* value) : converted(toInt(*value)) { }
    operator const int*() const { return &converted; }

private:
    int converted;
};
//=============================================================================
class Out
{
public:
    explicit Out(ptrdiff_t* value) : result(value) { }
    ~Out() { *result = converted; }
    operator int*() { return &converted; }

private:
    ptrdiff_t* result;
    int converted = 0;
};
//=============================================================================
class InArray
{
public:
    // isUsed is false when the options of the call make LAPACK ignore the array.
    InArray(const ptrdiff_t* values, ptrdiff_t count, bool isUsed = true)
        : converted(arraySize(count))
    {
        for (ptrdiff_t k = 0; isUsed && k < count; ++k) {
            converted[k] = toInt(values[k]);
        }
    }
    operator int*() { return converted.data(); }

private:
    std::vector<int> converted;
};
//=============================================================================
class InOutArray
{
public:
    // The array can be uninitialized on entry: its values are not checked. LAPACK can need more
    // room (allocated) than the array of the caller.
    InOutArray(ptrdiff_t* values, ptrdiff_t count, bool isUsed = true, ptrdiff_t allocated = 0)
        : result(values)
        , resultCount(isUsed ? count : 0)
        , converted(arraySize(std::max(count, allocated)))
    {
        for (ptrdiff_t k = 0; k < resultCount; ++k) {
            converted[k] = (int)values[k];
        }
    }
    ~InOutArray()
    {
        for (ptrdiff_t k = 0; k < resultCount; ++k) {
            result[k] = converted[k];
        }
    }
    operator int*() { return converted.data(); }

private:
    ptrdiff_t* result;
    ptrdiff_t resultCount;
    std::vector<int> converted;
};
//=============================================================================
class Work
{
public:
    // The first element receives the optimal size, when the caller can ask for it.
    Work(ptrdiff_t* first, ptrdiff_t count) : result(first), converted(arraySize(count)) { }
    ~Work()
    {
        if (result != nullptr) {
            *result = converted[0];
        }
    }
    operator int*() { return converted.data(); }

private:
    ptrdiff_t* result;
    std::vector<int> converted;
};
//=============================================================================
// Eigenvalue selection function: the one of the caller returns a 64-bit integer.
template <class T, int argumentCount> class Select
{
public:
    explicit Select(ptrdiff_t (*function)()) : previous(current) { current = function; }
    ~Select() { current = previous; }
    operator auto() const
    {
        if constexpr (argumentCount == 1) {
            return +[](const T* a) { return call(a); };
        } else if constexpr (argumentCount == 2) {
            return +[](const T* a, const T* b) { return call(a, b); };
        } else {
            return +[](const T* a, const T* b, const T* c) { return call(a, b, c); };
        }
    }

private:
    template <class... Args>
    static int
    call(Args... args)
    {
        return ((ptrdiff_t (*)(Args...))current)(args...) != 0 ? 1 : 0;
    }
    inline static thread_local ptrdiff_t (*current)() = nullptr;
    ptrdiff_t (*previous)();
};
}
//=============================================================================
void
nlsmex_cbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
    const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q, float* theta,
    float* phi, float* u1, const ptrdiff_t* ldu1, float* u2, const ptrdiff_t* ldu2, float* v1t,
    const ptrdiff_t* ldv1t, float* v2t, const ptrdiff_t* ldv2t, float* b11d, float* b11e,
    float* b12d, float* b12e, float* b21d, float* b21e, float* b22d, float* b22e, float* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* info)
{
    cbbcsd_(jobu1, jobu2, jobv1t, jobv2t, trans, In(m), In(p), In(q), theta, phi, u1, In(ldu1), u2,
        In(ldu2), v1t, In(ldv1t), v2t, In(ldv2t), b11d, b11e, b12d, b12e, b21d, b21e, b22d, b22e,
        rwork, In(lrwork), Out(info));
}
//=============================================================================
void
nlsmex_cbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
    const ptrdiff_t* ncc, float* d, float* e, float* vt, const ptrdiff_t* ldvt, float* u,
    const ptrdiff_t* ldu, float* c, const ptrdiff_t* ldc, float* work, ptrdiff_t* info)
{
    cbdsqr_(uplo, In(n), In(ncvt), In(nru), In(ncc), d, e, vt, In(ldvt), u, In(ldu), c, In(ldc),
        work, Out(info));
}
//=============================================================================
void
nlsmex_cgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
    const ptrdiff_t* kl, const ptrdiff_t* ku, float* ab, const ptrdiff_t* ldab, float* d, float* e,
    float* q, const ptrdiff_t* ldq, float* pt, const ptrdiff_t* ldpt, float* c,
    const ptrdiff_t* ldc, float* work, float* rwork, ptrdiff_t* info)
{
    cgbbrd_(vect, In(m), In(n), In(ncc), In(kl), In(ku), ab, In(ldab), d, e, q, In(ldq), pt,
        In(ldpt), c, In(ldc), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* anorm, float* rcond,
    float* work, float* rwork, ptrdiff_t* info)
{
    cgbcon_(norm, In(n), In(kl), In(ku), ab, In(ldab), InArray(ipiv, *n), anorm, rcond, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_cgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
    float* amax, ptrdiff_t* info)
{
    cgbequ_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_cgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
    float* amax, ptrdiff_t* info)
{
    cgbequb_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_cgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab, const float* afb,
    const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    cgbrfs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb), InArray(ipiv, *n),
        b, In(ldb), x, In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku, const ptrdiff_t* nrhs,
    float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    cgbsv_(
        In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
    const ptrdiff_t* ku, const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb,
    const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, float* r, float* c, float* b,
    const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr,
    float* work, float* rwork, ptrdiff_t* info)
{
    cgbsvx_(fact, trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb),
        InOutArray(ipiv, *n), equed, r, c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_cgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    cgbtrf_(
        In(m), In(n), In(kl), In(ku), ab, In(ldab), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_cgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cgbtrs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InArray(ipiv, *n), b, In(ldb),
        Out(info));
}
//=============================================================================
void
nlsmex_cgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const float* scale, const ptrdiff_t* m, float* v, const ptrdiff_t* ldv,
    ptrdiff_t* info)
{
    cgebak_(job, side, In(n), In(ilo), In(ihi), scale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_cgebal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* ilo,
    ptrdiff_t* ihi, float* scale, ptrdiff_t* info)
{
    cgebal_(job, In(n), a, In(lda), Out(ilo), Out(ihi), scale, Out(info));
}
//=============================================================================
void
nlsmex_cgebrd(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
    float* e, float* tauq, float* taup, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgebrd_(In(m), In(n), a, In(lda), d, e, tauq, taup, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgecon(const char* norm, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const float* anorm, float* rcond, float* work, float* rwork, ptrdiff_t* info)
{
    cgecon_(norm, In(n), a, In(lda), anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
    float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info)
{
    cgeequ_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_cgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
    float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info)
{
    cgeequb_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_cgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
    float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* w, float* vs, const ptrdiff_t* ldvs,
    float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    cgees_(jobvs, sort, Select<float, 1>(select), In(n), a, In(lda), Out(sdim), w, vs, In(ldvs),
        work, In(lwork), rwork, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_cgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* w, float* vs,
    const ptrdiff_t* ldvs, float* rconde, float* rcondv, float* work, const ptrdiff_t* lwork,
    float* rwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    cgeesx_(jobvs, sort, Select<float, 1>(select), sense, In(n), a, In(lda), Out(sdim), w, vs,
        In(ldvs), rconde, rcondv, work, In(lwork), rwork, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_cgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* w, float* vl, const ptrdiff_t* ldvl, float* vr,
    const ptrdiff_t* ldvr, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    cgeev_(jobvl, jobvr, In(n), a, In(lda), w, vl, In(ldvl), vr, In(ldvr), work, In(lwork), rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_cgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* w, float* vl, const ptrdiff_t* ldvl,
    float* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, float* scale, float* abnrm,
    float* rconde, float* rcondv, float* work, const ptrdiff_t* lwork, float* rwork,
    ptrdiff_t* info)
{
    cgeevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), w, vl, In(ldvl), vr, In(ldvr), Out(ilo),
        Out(ihi), scale, abnrm, rconde, rcondv, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
    const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgehrd_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgelq2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, ptrdiff_t* info)
{
    cgelq2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_cgelqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgelqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgels_(trans, In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond, ptrdiff_t* rank,
    float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork, ptrdiff_t* info)
{
    cgelsd_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        rwork, Work(iwork, 107 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_cgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond, ptrdiff_t* rank,
    float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    cgelss_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const float* rcond,
    ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    cgelsy_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), InOutArray(jpvt, *n), rcond, Out(rank),
        work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* nb, const float* v, const ptrdiff_t* ldv, const float* t,
    const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc, float* work, ptrdiff_t* info)
{
    cgemqrt_(side, trans, In(m), In(n), In(k), In(nb), v, In(ldv), t, In(ldt), c, In(ldc), work,
        Out(info));
}
//=============================================================================
void
nlsmex_cgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgeqlf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    ptrdiff_t* jpvt, float* tau, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    cgeqp3_(In(m), In(n), a, In(lda), InOutArray(jpvt, *n), tau, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, ptrdiff_t* info)
{
    cgeqr2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_cgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgeqrf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgeqrfp_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, float* a,
    const ptrdiff_t* lda, float* t, const ptrdiff_t* ldt, float* work, ptrdiff_t* info)
{
    cgeqrt_(In(m), In(n), In(nb), a, In(lda), t, In(ldt), work, Out(info));
}
//=============================================================================
void
nlsmex_cgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    cgeqrt2_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_cgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    cgeqrt3_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_cgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, float* rwork, ptrdiff_t* info)
{
    cgerfs_(trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgerqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgerqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
    const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    cgesdd_(jobz, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork), rwork,
        Work(iwork, 8 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_cgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cgesv_(In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
    const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    cgesvd_(jobu, jobvt, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork),
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const char* equed, float* r, float* c, float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
    ptrdiff_t* info)
{
    cgesvx_(fact, trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), equed, r,
        c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgetf2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    cgetf2_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_cgetrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    cgetrf_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_cgetri(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgetri_(In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cgetrs_(trans, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const float* lscale, const float* rscale, const ptrdiff_t* m, float* v,
    const ptrdiff_t* ldv, ptrdiff_t* info)
{
    cggbak_(job, side, In(n), In(ilo), In(ihi), lscale, rscale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_cggbal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale, float* work,
    ptrdiff_t* info)
{
    cggbal_(
        job, In(n), a, In(lda), b, In(ldb), Out(ilo), Out(ihi), lscale, rscale, work, Out(info));
}
//=============================================================================
void
nlsmex_cgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
    ptrdiff_t* sdim, float* alpha, float* beta, float* vsl, const ptrdiff_t* ldvsl, float* vsr,
    const ptrdiff_t* ldvsr, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* bwork,
    ptrdiff_t* info)
{
    cgges_(jobvsl, jobvsr, sort, Select<float, 2>(selctg), In(n), a, In(lda), b, In(ldb), Out(sdim),
        alpha, beta, vsl, In(ldvsl), vsr, In(ldvsr), work, In(lwork), rwork, Work(nullptr, *n),
        Out(info));
}
//=============================================================================
void
nlsmex_cggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const char* sense, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* sdim, float* alpha, float* beta, float* vsl,
    const ptrdiff_t* ldvsl, float* vsr, const ptrdiff_t* ldvsr, float* rconde, float* rcondv,
    float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
    ptrdiff_t* bwork, ptrdiff_t* info)
{
    cggesx_(jobvsl, jobvsr, sort, Select<float, 2>(selctg), sense, In(n), a, In(lda), b, In(ldb),
        Out(sdim), alpha, beta, vsl, In(ldvsl), vsr, In(ldvsr), rconde, rcondv, work, In(lwork),
        rwork, Work(iwork, *liwork), In(liwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_cggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* alpha, float* beta, float* vl,
    const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, float* work, const ptrdiff_t* lwork,
    float* rwork, ptrdiff_t* info)
{
    cggev_(jobvl, jobvr, In(n), a, In(lda), b, In(ldb), alpha, beta, vl, In(ldvl), vr, In(ldvr),
        work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_cggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
    float* alpha, float* beta, float* vl, const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr,
    ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale, float* abnrm, float* bbnrm,
    float* rconde, float* rcondv, float* work, const ptrdiff_t* lwork, float* rwork,
    ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    cggevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), b, In(ldb), alpha, beta, vl, In(ldvl),
        vr, In(ldvr), Out(ilo), Out(ihi), lscale, rscale, abnrm, bbnrm, rconde, rcondv, work,
        In(lwork), rwork, Work(nullptr, *n + 6), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_cggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* d, float* x, float* y, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cggglm_(In(n), In(m), In(p), a, In(lda), b, In(ldb), d, x, y, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* q,
    const ptrdiff_t* ldq, float* z, const ptrdiff_t* ldz, ptrdiff_t* info)
{
    cgghrd_(compq, compz, In(n), In(ilo), In(ihi), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        Out(info));
}
//=============================================================================
void
nlsmex_cgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* c, float* d, float* x, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cgglse_(In(m), In(n), In(p), a, In(lda), b, In(ldb), c, d, x, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
    const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cggqrf_(In(n), In(m), In(p), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cggrqf_(In(m), In(p), In(n), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cgtcon(const char* norm, const ptrdiff_t* n, const float* dl, const float* d,
    const float* du, const float* du2, const ptrdiff_t* ipiv, float* anorm, float* rcond,
    float* work, ptrdiff_t* info)
{
    cgtcon_(norm, In(n), dl, d, du, du2, InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_cgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
    const float* d, const float* du, const float* dlf, const float* df, const float* duf,
    const float* du2, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    cgtrfs_(trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* dl, float* d, float* du, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cgtsv_(In(n), In(nrhs), dl, d, du, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* dl, const float* d, const float* du, float* dlf, float* df, float* duf, float* du2,
    ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
    float* rcond, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    cgtsvx_(fact, trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InOutArray(ipiv, *n), b,
        In(ldb), x, In(ldx), rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cgttrf(const ptrdiff_t* n, float* dl, float* d, float* du, float* du2, ptrdiff_t* ipiv,
    ptrdiff_t* info)
{
    cgttrf_(In(n), dl, d, du, du2, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_cgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
    const float* d, const float* du, const float* du2, const ptrdiff_t* ipiv, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cgttrs_(trans, In(n), In(nrhs), dl, d, du, du2, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_chbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, float* ab,
    const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork,
    ptrdiff_t* info)
{
    chbev_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_chbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    float* ab, const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work,
    const ptrdiff_t* lwork, float* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    chbevd_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, In(lwork), rwork,
        In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_chbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* kd, float* ab, const ptrdiff_t* ldab, float* q, const ptrdiff_t* ldq,
    float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
    float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* iwork,
    ptrdiff_t* ifail, ptrdiff_t* info)
{
    chbevx_(jobz, range, uplo, In(n), In(kd), ab, In(ldab), q, In(ldq), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_chbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, const float* bb, const ptrdiff_t* ldbb,
    float* x, const ptrdiff_t* ldx, float* work, float* rwork, ptrdiff_t* info)
{
    chbgst_(vect, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), x, In(ldx), work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_chbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
    float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* info)
{
    chbgv_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_chbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
    float* w, float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    chbgvd_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        In(lwork), rwork, In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_chbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* ka, const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb,
    const ptrdiff_t* ldbb, float* q, const ptrdiff_t* ldq, float* vl, float* vu,
    const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z,
    const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    chbgvx_(jobz, range, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), q, In(ldq), vl,
        vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz), work, rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_chbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    float* ab, const ptrdiff_t* ldab, float* d, float* e, float* q, const ptrdiff_t* ldq,
    float* work, ptrdiff_t* info)
{
    chbtrd_(vect, uplo, In(n), In(kd), ab, In(ldab), d, e, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_checon(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* anorm, float* rcond, float* work, ptrdiff_t* info)
{
    checon_(uplo, In(n), a, In(lda), InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_cheequb(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s,
    float* scond, float* amax, float* work, ptrdiff_t* info)
{
    cheequb_(uplo, In(n), a, In(lda), s, scond, amax, work, Out(info));
}
//=============================================================================
void
nlsmex_cheev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    float* w, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    cheev_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_cheevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* w, float* work, const ptrdiff_t* lwork, float* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    cheevd_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_cheevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz,
    float* work, const ptrdiff_t* lwork, float* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    cheevr_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz),
        InOutArray(
            isuppz, 2 * (isOption(range, 'I') ? *iu - *il + 1 : *n), isOption(jobz, 'V'), 2 * *n),
        work, In(lwork), rwork, In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_cheevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz, float* work,
    const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    cheevx_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz), work, In(lwork), rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_chegst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, const float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    chegst_(In(itype), uplo, In(n), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_chegv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
    const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    chegv_(
        In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_chegvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
    const ptrdiff_t* lwork, float* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    chegvd_(In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork), rwork,
        In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_chegvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* vl,
    float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w,
    float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
    ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    chegvx_(In(itype), jobz, range, uplo, In(n), a, In(lda), b, In(ldb), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, In(lwork), rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_cherfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, float* rwork, ptrdiff_t* info)
{
    cherfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_chesv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    chesv_(uplo, In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_chesvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr,
    float* berr, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    chesvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_cheswapr(
    const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* i1, const ptrdiff_t* i2)
{
    cheswapr_(uplo, In(n), a, In(i1), In(i2));
}
//=============================================================================
void
nlsmex_chetrd(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
    float* e, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    chetrd_(uplo, In(n), a, In(lda), d, e, tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_chetrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* ipiv,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    chetrf_(uplo, In(n), a, In(lda), InOutArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_chetri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, ptrdiff_t* info)
{
    chetri_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_chetri2(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    chetri2_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_chetri2x(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, const ptrdiff_t* nb, ptrdiff_t* info)
{
    chetri2x_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(nb), Out(info));
}
//=============================================================================
void
nlsmex_chetrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    chetrs_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_chetrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
    ptrdiff_t* info)
{
    chetrs2_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_chfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
    const ptrdiff_t* k, float* alpha, const float* a, const ptrdiff_t* lda, float* beta, float* c)
{
    chfrk_(transr, uplo, trans, In(n), In(k), alpha, a, In(lda), beta, c);
}
//=============================================================================
void
nlsmex_chgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* t,
    const ptrdiff_t* ldt, float* alpha, float* beta, float* q, const ptrdiff_t* ldq, float* z,
    const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    chgeqz_(job, compq, compz, In(n), In(ilo), In(ihi), h, In(ldh), t, In(ldt), alpha, beta, q,
        In(ldq), z, In(ldz), work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_chpcon(const char* uplo, const ptrdiff_t* n, const float* ap, const ptrdiff_t* ipiv,
    float* anorm, float* rcond, float* work, ptrdiff_t* info)
{
    chpcon_(uplo, In(n), ap, InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_chpev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w, float* z,
    const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* info)
{
    chpev_(jobz, uplo, In(n), ap, w, z, In(ldz), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_chpevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w, float* z,
    const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    chpevd_(jobz, uplo, In(n), ap, w, z, In(ldz), work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_chpevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, float* ap,
    float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
    float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* iwork,
    ptrdiff_t* ifail, ptrdiff_t* info)
{
    chpevx_(jobz, range, uplo, In(n), ap, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz),
        work, rwork, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_chpgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* ap,
    const float* bp, ptrdiff_t* info)
{
    chpgst_(In(itype), uplo, In(n), ap, bp, Out(info));
}
//=============================================================================
void
nlsmex_chpgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork,
    ptrdiff_t* info)
{
    chpgv_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_chpgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work,
    const ptrdiff_t* lwork, float* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    chpgvd_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_chpgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, float* ap, float* bp, float* vl, float* vu, const ptrdiff_t* il,
    const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
    float* work, float* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    chpgvx_(In(itype), jobz, range, uplo, In(n), ap, bp, vl, vu, In(il), In(iu), abstol, Out(m), w,
        z, In(ldz), work, rwork, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')),
        Out(info));
}
//=============================================================================
void
nlsmex_chprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const float* afp, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    chprfs_(uplo, In(n), In(nrhs), ap, afp, InArray(ipiv, *n), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_chpsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap,
    ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    chpsv_(uplo, In(n), In(nrhs), ap, InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_chpsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* ap, float* afp, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
    ptrdiff_t* info)
{
    chpsvx_(fact, uplo, In(n), In(nrhs), ap, afp, InOutArray(ipiv, *n), b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_chptrd(const char* uplo, const ptrdiff_t* n, float* ap, float* d, float* e, float* tau,
    ptrdiff_t* info)
{
    chptrd_(uplo, In(n), ap, d, e, tau, Out(info));
}
//=============================================================================
void
nlsmex_chptrf(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    chptrf_(uplo, In(n), ap, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_chptri(const char* uplo, const ptrdiff_t* n, float* ap, const ptrdiff_t* ipiv, float* work,
    ptrdiff_t* info)
{
    chptri_(uplo, In(n), ap, InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_chptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    chptrs_(uplo, In(n), In(nrhs), ap, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_chseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* w, float* z, const ptrdiff_t* ldz,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    chseqr_(
        job, compz, In(n), In(ilo), In(ihi), h, In(ldh), w, z, In(ldz), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_clacgv(const ptrdiff_t* n, float* x, const ptrdiff_t* incx)
{
    clacgv_(In(n), x, In(incx));
}
//=============================================================================
void
nlsmex_clacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb)
{
    clacpy_(uplo, In(m), In(n), a, In(lda), b, In(ldb));
}
//=============================================================================
void
nlsmex_clag2z(const ptrdiff_t* m, const ptrdiff_t* n, const float* sa, const ptrdiff_t* ldsa,
    double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    clag2z_(In(m), In(n), sa, In(ldsa), a, In(lda), Out(info));
}
//=============================================================================
float
nlsmex_clange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* work)
{
    return clange_(norm, In(m), In(n), a, In(lda), work);
}
//=============================================================================
float
nlsmex_clanhe(const char* norm, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* work)
{
    return clanhe_(norm, uplo, In(n), a, In(lda), work);
}
//=============================================================================
float
nlsmex_clansy(const char* norm, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* work)
{
    return clansy_(norm, uplo, In(n), a, In(lda), work);
}
//=============================================================================
float
nlsmex_clantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* work)
{
    return clantr_(norm, uplo, diag, In(m), In(n), a, In(lda), work);
}
//=============================================================================
void
nlsmex_clarfb(const char* side, const char* trans, const char* direct, const char* storev,
    const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const float* v,
    const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc,
    float* work, const ptrdiff_t* ldwork)
{
    clarfb_(side, trans, direct, storev, In(m), In(n), In(k), v, In(ldv), t, In(ldt), c, In(ldc),
        work, In(ldwork));
}
//=============================================================================
void
nlsmex_clarfg(const ptrdiff_t* n, float* alpha, float* x, const ptrdiff_t* incx, float* tau)
{
    clarfg_(In(n), alpha, x, In(incx), tau);
}
//=============================================================================
void
nlsmex_clarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
    const float* v, const ptrdiff_t* ldv, const float* tau, float* t, const ptrdiff_t* ldt)
{
    clarft_(direct, storev, In(n), In(k), v, In(ldv), tau, t, In(ldt));
}
//=============================================================================
void
nlsmex_clarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const float* v, float* tau,
    float* c, const ptrdiff_t* ldc, float* work)
{
    clarfx_(side, In(m), In(n), v, tau, c, In(ldc), work);
}
//=============================================================================
void
nlsmex_claset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha, float* beta,
    float* a, const ptrdiff_t* lda)
{
    claset_(uplo, In(m), In(n), alpha, beta, a, In(lda));
}
//=============================================================================
void
nlsmex_claswp(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
    const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx)
{
    claswp_(In(n), a, In(lda), In(k1), In(k2), InArray(ipiv, *k1 + (*k2 - *k1) * std::abs(*incx)),
        In(incx));
}
//=============================================================================
void
nlsmex_clauum(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    clauum_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_cpbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
    const ptrdiff_t* ldab, float* anorm, float* rcond, float* work, float* rwork, ptrdiff_t* info)
{
    cpbcon_(uplo, In(n), In(kd), ab, In(ldab), anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cpbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
    const ptrdiff_t* ldab, float* s, float* scond, float* amax, ptrdiff_t* info)
{
    cpbequ_(uplo, In(n), In(kd), ab, In(ldab), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_cpbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    const float* ab, const ptrdiff_t* ldab, const float* afb, const ptrdiff_t* ldafb,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, float* rwork, ptrdiff_t* info)
{
    cpbrfs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), b, In(ldb), x, In(ldx),
        ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cpbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, float* bb,
    const ptrdiff_t* ldbb, ptrdiff_t* info)
{
    cpbstf_(uplo, In(n), In(kb), bb, In(ldbb), Out(info));
}
//=============================================================================
void
nlsmex_cpbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cpbsv_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cpbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb, const ptrdiff_t* ldafb,
    const char* equed, float* s, float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
    float* rcond, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    cpbsvx_(fact, uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), equed, s, b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cpbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, float* ab,
    const ptrdiff_t* ldab, ptrdiff_t* info)
{
    cpbtrf_(uplo, In(n), In(kd), ab, In(ldab), Out(info));
}
//=============================================================================
void
nlsmex_cpbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cpbtrs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cpftrf(const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info)
{
    cpftrf_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_cpftri(const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info)
{
    cpftri_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_cpftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* a, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cpftrs_(transr, uplo, In(n), In(nrhs), a, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cpocon(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const float* anorm, float* rcond, float* work, float* rwork, ptrdiff_t* info)
{
    cpocon_(uplo, In(n), a, In(lda), anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cpoequ(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
    float* amax, ptrdiff_t* info)
{
    cpoequ_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_cpoequb(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
    float* amax, ptrdiff_t* info)
{
    cpoequb_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_cporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const float* b,
    const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work,
    float* rwork, ptrdiff_t* info)
{
    cporfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cposv_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, const char* equed, float* s,
    float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr,
    float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    cposvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), equed, s, b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cpotrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    cpotrf_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_cpotri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    cpotri_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_cpotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cpotrs_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cppcon(const char* uplo, const ptrdiff_t* n, const float* ap, float* anorm, float* rcond,
    float* work, float* rwork, ptrdiff_t* info)
{
    cppcon_(uplo, In(n), ap, anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cppequ(const char* uplo, const ptrdiff_t* n, const float* ap, float* s, float* scond,
    float* amax, ptrdiff_t* info)
{
    cppequ_(uplo, In(n), ap, s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_cpprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const float* afp, const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
    float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    cpprfs_(
        uplo, In(n), In(nrhs), ap, afp, b, In(ldb), x, In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cppsv_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* ap, float* afp, const char* equed, float* s, float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
    ptrdiff_t* info)
{
    cppsvx_(fact, uplo, In(n), In(nrhs), ap, afp, equed, s, b, In(ldb), x, In(ldx), rcond, ferr,
        berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cpptrf(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info)
{
    cpptrf_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_cpptri(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info)
{
    cpptri_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_cpptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cpptrs_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cpstrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* piv,
    ptrdiff_t* rank, float* tol, float* work, ptrdiff_t* info)
{
    cpstrf_(uplo, In(n), a, In(lda), InOutArray(piv, *n), Out(rank), tol, work, Out(info));
}
//=============================================================================
void
nlsmex_cptcon(const ptrdiff_t* n, const float* d, const float* e, float* anorm, float* rcond,
    float* work, ptrdiff_t* info)
{
    cptcon_(In(n), d, e, anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_cpteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    cpteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_cptrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
    const float* e, const float* df, const float* ef, const float* b, const ptrdiff_t* ldb,
    float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork,
    ptrdiff_t* info)
{
    cptrfs_(uplo, In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), ferr, berr, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_cptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* d, float* e, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cptsv_(In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
    const float* e, float* df, float* ef, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
    ptrdiff_t* info)
{
    cptsvx_(fact, In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), rcond, ferr, berr, work,
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_cpttrf(const ptrdiff_t* n, float* d, float* e, ptrdiff_t* info)
{
    cpttrf_(In(n), d, e, Out(info));
}
//=============================================================================
void
nlsmex_cpttrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
    const float* e, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cpttrs_(uplo, In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cspcon(const char* uplo, const ptrdiff_t* n, const float* ap, const ptrdiff_t* ipiv,
    float* anorm, float* rcond, float* work, ptrdiff_t* info)
{
    cspcon_(uplo, In(n), ap, InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_csprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const float* afp, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    csprfs_(uplo, In(n), In(nrhs), ap, afp, InArray(ipiv, *n), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_cspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap,
    ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    cspsv_(uplo, In(n), In(nrhs), ap, InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* ap, float* afp, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
    ptrdiff_t* info)
{
    cspsvx_(fact, uplo, In(n), In(nrhs), ap, afp, InOutArray(ipiv, *n), b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_csptrf(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    csptrf_(uplo, In(n), ap, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_csptri(const char* uplo, const ptrdiff_t* n, float* ap, const ptrdiff_t* ipiv, float* work,
    ptrdiff_t* info)
{
    csptri_(uplo, In(n), ap, InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_csptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    csptrs_(uplo, In(n), In(nrhs), ap, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_cstedc(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    cstedc_(compz, In(n), d, e, z, In(ldz), work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_csteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    csteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_csycon(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* anorm, float* rcond, float* work, ptrdiff_t* info)
{
    csycon_(uplo, In(n), a, In(lda), InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_csyequb(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s,
    float* scond, float* amax, float* work, ptrdiff_t* info)
{
    csyequb_(uplo, In(n), a, In(lda), s, scond, amax, work, Out(info));
}
//=============================================================================
void
nlsmex_csyr(const char* uplo, const ptrdiff_t* n, float* alpha, const float* x,
    const ptrdiff_t* incx, float* a, const ptrdiff_t* lda)
{
    csyr_(uplo, In(n), alpha, x, In(incx), a, In(lda));
}
//=============================================================================
void
nlsmex_csyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, float* rwork, ptrdiff_t* info)
{
    csyrfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_csysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    csysv_(uplo, In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_csysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr,
    float* berr, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info)
{
    csysvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_csyswapr(
    const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* i1, const ptrdiff_t* i2)
{
    csyswapr_(uplo, In(n), a, In(i1), In(i2));
}
//=============================================================================
void
nlsmex_csytrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* ipiv,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    csytrf_(uplo, In(n), a, In(lda), InOutArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_csytri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, ptrdiff_t* info)
{
    csytri_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_csytri2(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    csytri2_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_csytri2x(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, const ptrdiff_t* nb, ptrdiff_t* info)
{
    csytri2x_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(nb), Out(info));
}
//=============================================================================
void
nlsmex_csytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    csytrs_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_csytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
    ptrdiff_t* info)
{
    csytrs2_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_ctbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const float* ab, const ptrdiff_t* ldab, float* rcond, float* work,
    float* rwork, ptrdiff_t* info)
{
    ctbcon_(norm, uplo, diag, In(n), In(kd), ab, In(ldab), rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ctbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab,
    const float* b, const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr,
    float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    ctbrfs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), x, In(ldx), ferr,
        berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ctbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    ctbtrs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ctfsm(const char* transr, const char* side, const char* uplo, const char* trans,
    const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha, const float* a,
    float* b, const ptrdiff_t* ldb)
{
    ctfsm_(transr, side, uplo, trans, diag, In(m), In(n), alpha, a, b, In(ldb));
}
//=============================================================================
void
nlsmex_ctftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n, float* a,
    ptrdiff_t* info)
{
    ctftri_(transr, uplo, diag, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_ctfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf, float* ap,
    ptrdiff_t* info)
{
    ctfttp_(transr, uplo, In(n), arf, ap, Out(info));
}
//=============================================================================
void
nlsmex_ctfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf, float* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    ctfttr_(transr, uplo, In(n), arf, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_ctgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
    const float* s, const ptrdiff_t* lds, const float* p, const ptrdiff_t* ldp, float* vl,
    const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
    float* work, float* rwork, ptrdiff_t* info)
{
    ctgevc_(side, howmny, InArray(select, *n, isOption(howmny, 'S')), In(n), s, In(lds), p, In(ldp),
        vl, In(ldvl), vr, In(ldvr), In(mm), Out(m), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ctgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* q, const ptrdiff_t* ldq, float* z,
    const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info)
{
    ctgexc_(In(wantq), In(wantz), In(n), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        InOutArray(ifst, 1), InOutArray(ilst, 1), Out(info));
}
//=============================================================================
void
nlsmex_ctgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
    const ptrdiff_t* select, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, float* alpha, float* beta, float* q, const ptrdiff_t* ldq, float* z,
    const ptrdiff_t* ldz, ptrdiff_t* m, float* pl, float* pr, float* dif, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    ctgsen_(In(ijob), In(wantq), In(wantz), InArray(select, *n, true), In(n), a, In(lda), b,
        In(ldb), alpha, beta, q, In(ldq), z, In(ldz), Out(m), pl, pr, dif, work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_ctgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
    const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* tola, float* tolb, float* alpha,
    float* beta, float* u, const ptrdiff_t* ldu, float* v, const ptrdiff_t* ldv, float* q,
    const ptrdiff_t* ldq, float* work, ptrdiff_t* ncycle, ptrdiff_t* info)
{
    ctgsja_(jobu, jobv, jobq, In(m), In(p), In(n), In(k), In(l), a, In(lda), b, In(ldb), tola, tolb,
        alpha, beta, u, In(ldu), v, In(ldv), q, In(ldq), work, Out(ncycle), Out(info));
}
//=============================================================================
void
nlsmex_ctpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const float* ap, float* rcond, float* work, float* rwork, ptrdiff_t* info)
{
    ctpcon_(norm, uplo, diag, In(n), ap, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ctpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const float* v,
    const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* a, const ptrdiff_t* lda,
    float* b, const ptrdiff_t* ldb, float* work, ptrdiff_t* info)
{
    ctpmqrt_(side, trans, In(m), In(n), In(k), In(l), In(nb), v, In(ldv), t, In(ldt), a, In(lda), b,
        In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_ctpqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* l, const ptrdiff_t* nb,
    float* a, const ptrdiff_t* lda, float* t, float* b, const ptrdiff_t* ldb, const ptrdiff_t* ldt,
    float* work, ptrdiff_t* info)
{
    ctpqrt_(In(m), In(n), In(l), In(nb), a, In(lda), t, b, In(ldb), In(ldt), work, Out(info));
}
//=============================================================================
void
nlsmex_ctpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, float* t, const ptrdiff_t* ldt, ptrdiff_t* info)
{
    ctpqrt2_(In(m), In(n), a, In(lda), b, In(ldb), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_ctprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const float* ap, const float* b, const ptrdiff_t* ldb, const float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info)
{
    ctprfs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), x, In(ldx), ferr, berr, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_ctptri(const char* uplo, const char* diag, const ptrdiff_t* n, float* ap, ptrdiff_t* info)
{
    ctptri_(uplo, diag, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_ctptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const float* ap, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    ctptrs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ctpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* ap, float* arf,
    ptrdiff_t* info)
{
    ctpttf_(transr, uplo, In(n), ap, arf, Out(info));
}
//=============================================================================
void
nlsmex_ctpttr(const char* uplo, const ptrdiff_t* n, const float* ap, float* a, const ptrdiff_t* lda,
    ptrdiff_t* info)
{
    ctpttr_(uplo, In(n), ap, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_ctrcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const float* a, const ptrdiff_t* lda, float* rcond, float* work, float* rwork, ptrdiff_t* info)
{
    ctrcon_(norm, uplo, diag, In(n), a, In(lda), rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ctrevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
    float* t, const ptrdiff_t* ldt, float* vl, const ptrdiff_t* ldvl, float* vr,
    const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, float* work, float* rwork,
    ptrdiff_t* info)
{
    ctrevc_(side, howmny, InArray(select, *n, isOption(howmny, 'S')), In(n), t, In(ldt), vl,
        In(ldvl), vr, In(ldvr), In(mm), Out(m), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ctrexc(const char* compq, const ptrdiff_t* n, float* t, const ptrdiff_t* ldt, float* q,
    const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info)
{
    ctrexc_(
        compq, In(n), t, In(ldt), q, In(ldq), InOutArray(ifst, 1), InOutArray(ilst, 1), Out(info));
}
//=============================================================================
void
nlsmex_ctrrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const float* a, const ptrdiff_t* lda, const float* b,
    const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, float* rwork, ptrdiff_t* info)
{
    ctrrfs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ctrsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
    float* t, const ptrdiff_t* ldt, float* q, const ptrdiff_t* ldq, float* w, ptrdiff_t* m,
    float* s, float* sep, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ctrsen_(job, compq, InArray(select, *n, true), In(n), t, In(ldt), q, In(ldq), w, Out(m), s, sep,
        work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_ctrsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* b, const ptrdiff_t* ldb,
    float* c, const ptrdiff_t* ldc, float* scale, ptrdiff_t* info)
{
    ctrsyl_(
        trana, tranb, In(isgn), In(m), In(n), a, In(lda), b, In(ldb), c, In(ldc), scale, Out(info));
}
//=============================================================================
void
nlsmex_ctrtri(const char* uplo, const char* diag, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    ctrtri_(uplo, diag, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_ctrtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    ctrtrs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ctrttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* a,
    const ptrdiff_t* lda, float* arf, ptrdiff_t* info)
{
    ctrttf_(transr, uplo, In(n), a, In(lda), arf, Out(info));
}
//=============================================================================
void
nlsmex_ctrttp(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* ap,
    ptrdiff_t* info)
{
    ctrttp_(uplo, In(n), a, In(lda), ap, Out(info));
}
//=============================================================================
void
nlsmex_ctzrzf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ctzrzf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
    const ptrdiff_t* q, float* x11, const ptrdiff_t* ldx11, float* x12, const ptrdiff_t* ldx12,
    float* x21, const ptrdiff_t* ldx21, float* x22, const ptrdiff_t* ldx22, float* theta,
    float* phi, float* taup1, float* taup2, float* tauq1, float* tauq2, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunbdb_(trans, signs, In(m), In(p), In(q), x11, In(ldx11), x12, In(ldx12), x21, In(ldx21), x22,
        In(ldx22), theta, phi, taup1, taup2, tauq1, tauq2, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cungbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
    float* a, const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    cungbr_(vect, In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunghr_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunglq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cungql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cungql_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cungqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cungqr_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cungrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cungrq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cungtr(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cungtr_(uplo, In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunmbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau,
    float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunmbr_(vect, side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_cunmhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, const float* a, const ptrdiff_t* lda,
    const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    cunmhr_(side, trans, In(m), In(n), In(ilo), In(ihi), a, In(lda), tau, c, In(ldc), work,
        In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunmlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunmlq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunmql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunmql_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunmqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, float* a, const ptrdiff_t* lda, float* tau, float* c, const ptrdiff_t* ldc,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunmqr_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunmrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunmrq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cunmrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const float* a, const ptrdiff_t* lda, const float* tau,
    float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunmrz_(side, trans, In(m), In(n), In(k), In(l), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_cunmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    cunmtr_(
        side, uplo, trans, In(m), In(n), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_cupgtr(const char* uplo, const ptrdiff_t* n, const float* ap, const float* tau, float* q,
    const ptrdiff_t* ldq, float* work, ptrdiff_t* info)
{
    cupgtr_(uplo, In(n), ap, tau, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_cupmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* ap, const float* tau, float* c, const ptrdiff_t* ldc,
    float* work, ptrdiff_t* info)
{
    cupmtr_(side, uplo, trans, In(m), In(n), ap, tau, c, In(ldc), work, Out(info));
}
//=============================================================================
void
nlsmex_dbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
    const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q, double* theta,
    double* phi, double* u1, const ptrdiff_t* ldu1, double* u2, const ptrdiff_t* ldu2, double* v1t,
    const ptrdiff_t* ldv1t, double* v2t, const ptrdiff_t* ldv2t, double* b11d, double* b11e,
    double* b12d, double* b12e, double* b21d, double* b21e, double* b22d, double* b22e,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dbbcsd_(jobu1, jobu2, jobv1t, jobv2t, trans, In(m), In(p), In(q), theta, phi, u1, In(ldu1), u2,
        In(ldu2), v1t, In(ldv1t), v2t, In(ldv2t), b11d, b11e, b12d, b12e, b21d, b21e, b22d, b22e,
        work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
    const ptrdiff_t* ncc, double* d, double* e, double* vt, const ptrdiff_t* ldvt, double* u,
    const ptrdiff_t* ldu, double* c, const ptrdiff_t* ldc, double* work, ptrdiff_t* info)
{
    dbdsqr_(uplo, In(n), In(ncvt), In(nru), In(ncc), d, e, vt, In(ldvt), u, In(ldu), c, In(ldc),
        work, Out(info));
}
//=============================================================================
void
nlsmex_ddisna(const char* job, const ptrdiff_t* m, const ptrdiff_t* n, const double* d, double* sep,
    ptrdiff_t* info)
{
    ddisna_(job, In(m), In(n), d, sep, Out(info));
}
//=============================================================================
void
nlsmex_dgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
    const ptrdiff_t* kl, const ptrdiff_t* ku, double* ab, const ptrdiff_t* ldab, double* d,
    double* e, double* q, const ptrdiff_t* ldq, double* pt, const ptrdiff_t* ldpt, double* c,
    const ptrdiff_t* ldc, double* work, ptrdiff_t* info)
{
    dgbbrd_(vect, In(m), In(n), In(ncc), In(kl), In(ku), ab, In(ldab), d, e, q, In(ldq), pt,
        In(ldpt), c, In(ldc), work, Out(info));
}
//=============================================================================
void
nlsmex_dgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* anorm, double* rcond,
    double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgbcon_(norm, In(n), In(kl), In(ku), ab, In(ldab), InArray(ipiv, *n), anorm, rcond, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd, double* colcnd,
    double* amax, ptrdiff_t* info)
{
    dgbequ_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_dgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd, double* colcnd,
    double* amax, ptrdiff_t* info)
{
    dgbequb_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_dgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab, const double* afb,
    const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dgbrfs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb), InArray(ipiv, *n),
        b, In(ldb), x, In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku, const ptrdiff_t* nrhs,
    double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    dgbsv_(
        In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
    const ptrdiff_t* ku, const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb,
    const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, double* r, double* c, double* b,
    const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond, double* ferr,
    double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgbsvx_(fact, trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb),
        InOutArray(ipiv, *n), equed, r, c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    dgbtrf_(
        In(m), In(n), In(kl), In(ku), ab, In(ldab), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_dgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dgbtrs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InArray(ipiv, *n), b, In(ldb),
        Out(info));
}
//=============================================================================
void
nlsmex_dgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const double* scale, const ptrdiff_t* m, double* v, const ptrdiff_t* ldv,
    ptrdiff_t* info)
{
    dgebak_(job, side, In(n), In(ilo), In(ihi), scale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_dgebal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* ilo,
    ptrdiff_t* ihi, double* scale, ptrdiff_t* info)
{
    dgebal_(job, In(n), a, In(lda), Out(ilo), Out(ihi), scale, Out(info));
}
//=============================================================================
void
nlsmex_dgebrd(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* d,
    double* e, double* tauq, double* taup, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgebrd_(In(m), In(n), a, In(lda), d, e, tauq, taup, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgecon(const char* norm, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const double* anorm, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgecon_(norm, In(n), a, In(lda), anorm, rcond, work, Work(iwork, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info)
{
    dgeequ_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_dgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info)
{
    dgeequb_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_dgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* wr, double* wi, double* vs,
    const ptrdiff_t* ldvs, double* work, const ptrdiff_t* lwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    dgees_(jobvs, sort, Select<double, 2>(select), In(n), a, In(lda), Out(sdim), wr, wi, vs,
        In(ldvs), work, In(lwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* wr, double* wi,
    double* vs, const ptrdiff_t* ldvs, double* rconde, double* rcondv, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* bwork,
    ptrdiff_t* info)
{
    dgeesx_(jobvs, sort, Select<double, 2>(select), sense, In(n), a, In(lda), Out(sdim), wr, wi, vs,
        In(ldvs), rconde, rcondv, work, In(lwork), Work(iwork, *liwork), In(liwork),
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* wr, double* wi, double* vl, const ptrdiff_t* ldvl, double* vr,
    const ptrdiff_t* ldvr, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgeev_(jobvl, jobvr, In(n), a, In(lda), wr, wi, vl, In(ldvl), vr, In(ldvr), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* wr, double* wi, double* vl,
    const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi,
    double* scale, double* abnrm, double* rconde, double* rcondv, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgeevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), wr, wi, vl, In(ldvl), vr, In(ldvr),
        Out(ilo), Out(ihi), scale, abnrm, rconde, rcondv, work, In(lwork), Work(nullptr, 2 * *n),
        Out(info));
}
//=============================================================================
void
nlsmex_dgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
    const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgehrd_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgelq2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, ptrdiff_t* info)
{
    dgelq2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_dgelqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgelqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgels_(trans, In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
    ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgelsd_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        Work(iwork, 107 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_dgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
    ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgelss_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const double* rcond,
    ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgelsy_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), InOutArray(jpvt, *n), rcond, Out(rank),
        work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* nb, const double* v, const ptrdiff_t* ldv, const double* t,
    const ptrdiff_t* ldt, double* c, const ptrdiff_t* ldc, double* work, ptrdiff_t* info)
{
    dgemqrt_(side, trans, In(m), In(n), In(k), In(nb), v, In(ldv), t, In(ldt), c, In(ldc), work,
        Out(info));
}
//=============================================================================
void
nlsmex_dgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgeqlf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* jpvt, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgeqp3_(In(m), In(n), a, In(lda), InOutArray(jpvt, *n), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, ptrdiff_t* info)
{
    dgeqr2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_dgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgeqrf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgeqrfp_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, double* a,
    const ptrdiff_t* lda, double* t, const ptrdiff_t* ldt, double* work, ptrdiff_t* info)
{
    dgeqrt_(In(m), In(n), In(nb), a, In(lda), t, In(ldt), work, Out(info));
}
//=============================================================================
void
nlsmex_dgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    dgeqrt2_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_dgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    dgeqrt3_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_dgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgerfs_(trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgerqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgerqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
    const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgesdd_(jobz, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork),
        Work(iwork, 8 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_dgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dgesv_(In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
    const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgesvd_(jobu, jobvt, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const char* equed, double* r, double* c, double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dgesvx_(fact, trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), equed, r,
        c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgetf2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    dgetf2_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_dgetrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    dgetrf_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_dgetri(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgetri_(In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dgetrs_(trans, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const double* lscale, const double* rscale, const ptrdiff_t* m, double* v,
    const ptrdiff_t* ldv, ptrdiff_t* info)
{
    dggbak_(job, side, In(n), In(ilo), In(ihi), lscale, rscale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_dggbal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
    double* work, ptrdiff_t* info)
{
    dggbal_(
        job, In(n), a, In(lda), b, In(ldb), Out(ilo), Out(ihi), lscale, rscale, work, Out(info));
}
//=============================================================================
void
nlsmex_dgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    ptrdiff_t* sdim, double* alphar, double* alphai, double* beta, double* vsl,
    const ptrdiff_t* ldvsl, double* vsr, const ptrdiff_t* ldvsr, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    dgges_(jobvsl, jobvsr, sort, Select<double, 3>(selctg), In(n), a, In(lda), b, In(ldb),
        Out(sdim), alphar, alphai, beta, vsl, In(ldvsl), vsr, In(ldvsr), work, In(lwork),
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const char* sense, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* sdim, double* alphar, double* alphai, double* beta,
    double* vsl, const ptrdiff_t* ldvsl, double* vsr, const ptrdiff_t* ldvsr, double* rconde,
    double* rcondv, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
    ptrdiff_t* bwork, ptrdiff_t* info)
{
    dggesx_(jobvsl, jobvsr, sort, Select<double, 3>(selctg), sense, In(n), a, In(lda), b, In(ldb),
        Out(sdim), alphar, alphai, beta, vsl, In(ldvsl), vsr, In(ldvsr), rconde, rcondv, work,
        In(lwork), Work(iwork, *liwork), In(liwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* alphar, double* alphai,
    double* beta, double* vl, const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dggev_(jobvl, jobvr, In(n), a, In(lda), b, In(ldb), alphar, alphai, beta, vl, In(ldvl), vr,
        In(ldvr), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    double* alphar, double* alphai, double* beta, double* vl, const ptrdiff_t* ldvl, double* vr,
    const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
    double* abnrm, double* bbnrm, double* rconde, double* rcondv, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    dggevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), b, In(ldb), alphar, alphai, beta, vl,
        In(ldvl), vr, In(ldvr), Out(ilo), Out(ihi), lscale, rscale, abnrm, bbnrm, rconde, rcondv,
        work, In(lwork), Work(nullptr, *n + 6), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* d, double* x, double* y,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dggglm_(In(n), In(m), In(p), a, In(lda), b, In(ldb), d, x, y, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    double* q, const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, ptrdiff_t* info)
{
    dgghrd_(compq, compz, In(n), In(ilo), In(ihi), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        Out(info));
}
//=============================================================================
void
nlsmex_dgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* c, double* d, double* x,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dgglse_(In(m), In(n), In(p), a, In(lda), b, In(ldb), c, d, x, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
    const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dggqrf_(In(n), In(m), In(p), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dggrqf_(In(m), In(p), In(n), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dgtcon(const char* norm, const ptrdiff_t* n, const double* dl, const double* d,
    const double* du, const double* du2, const ptrdiff_t* ipiv, double* anorm, double* rcond,
    double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dgtcon_(norm, In(n), dl, d, du, du2, InArray(ipiv, *n), anorm, rcond, work, Work(nullptr, *n),
        Out(info));
}
//=============================================================================
void
nlsmex_dgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
    const double* d, const double* du, const double* dlf, const double* df, const double* duf,
    const double* du2, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dgtrfs_(trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* dl, double* d, double* du,
    double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dgtsv_(In(n), In(nrhs), dl, d, du, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* dl, const double* d, const double* du, double* dlf, double* df, double* duf,
    double* du2, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dgtsvx_(fact, trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InOutArray(ipiv, *n), b,
        In(ldb), x, In(ldx), rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgttrf(const ptrdiff_t* n, double* dl, double* d, double* du, double* du2, ptrdiff_t* ipiv,
    ptrdiff_t* info)
{
    dgttrf_(In(n), dl, d, du, du2, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_dgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
    const double* d, const double* du, const double* du2, const ptrdiff_t* ipiv, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dgttrs_(trans, In(n), In(nrhs), dl, d, du, du2, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dhgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* t,
    const ptrdiff_t* ldt, double* alphar, double* alphai, double* beta, double* q,
    const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    dhgeqz_(job, compq, compz, In(n), In(ilo), In(ihi), h, In(ldh), t, In(ldt), alphar, alphai,
        beta, q, In(ldq), z, In(ldz), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dhseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* wr, double* wi, double* z,
    const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dhseqr_(job, compz, In(n), In(ilo), In(ihi), h, In(ldh), wr, wi, z, In(ldz), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dlacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb)
{
    dlacpy_(uplo, In(m), In(n), a, In(lda), b, In(ldb));
}
//=============================================================================
void
nlsmex_dlag2s(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    float* sa, const ptrdiff_t* ldsa, ptrdiff_t* info)
{
    dlag2s_(In(m), In(n), a, In(lda), sa, In(ldsa), Out(info));
}
//=============================================================================
double
nlsmex_dlamch(const char* cmach)
{
    return dlamch_(cmach);
}
//=============================================================================
double
nlsmex_dlange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* work)
{
    return dlange_(norm, In(m), In(n), a, In(lda), work);
}
//=============================================================================
double
nlsmex_dlansy(const char* norm, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* work)
{
    return dlansy_(norm, uplo, In(n), a, In(lda), work);
}
//=============================================================================
double
nlsmex_dlantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* work)
{
    return dlantr_(norm, uplo, diag, In(m), In(n), a, In(lda), work);
}
//=============================================================================
double
nlsmex_dlapy2(double* x, double* y)
{
    return dlapy2_(x, y);
}
//=============================================================================
double
nlsmex_dlapy3(double* x, double* y, double* z)
{
    return dlapy3_(x, y, z);
}
//=============================================================================
void
nlsmex_dlarfb(const char* side, const char* trans, const char* direct, const char* storev,
    const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const double* v,
    const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* c, const ptrdiff_t* ldc,
    double* work, const ptrdiff_t* ldwork)
{
    dlarfb_(side, trans, direct, storev, In(m), In(n), In(k), v, In(ldv), t, In(ldt), c, In(ldc),
        work, In(ldwork));
}
//=============================================================================
void
nlsmex_dlarfg(const ptrdiff_t* n, double* alpha, double* x, const ptrdiff_t* incx, double* tau)
{
    dlarfg_(In(n), alpha, x, In(incx), tau);
}
//=============================================================================
void
nlsmex_dlarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
    const double* v, const ptrdiff_t* ldv, const double* tau, double* t, const ptrdiff_t* ldt)
{
    dlarft_(direct, storev, In(n), In(k), v, In(ldv), tau, t, In(ldt));
}
//=============================================================================
void
nlsmex_dlarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const double* v,
    double* tau, double* c, const ptrdiff_t* ldc, double* work)
{
    dlarfx_(side, In(m), In(n), v, tau, c, In(ldc), work);
}
//=============================================================================
void
nlsmex_dlartgp(double* f, double* g, double* cs, double* sn, double* r)
{
    dlartgp_(f, g, cs, sn, r);
}
//=============================================================================
void
nlsmex_dlartgs(double* x, double* y, double* sigma, double* cs, double* sn)
{
    dlartgs_(x, y, sigma, cs, sn);
}
//=============================================================================
void
nlsmex_dlaset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha, double* beta,
    double* a, const ptrdiff_t* lda)
{
    dlaset_(uplo, In(m), In(n), alpha, beta, a, In(lda));
}
//=============================================================================
void
nlsmex_dlasrt(const char* id, const ptrdiff_t* n, double* d, ptrdiff_t* info)
{
    dlasrt_(id, In(n), d, Out(info));
}
//=============================================================================
void
nlsmex_dlaswp(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
    const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx)
{
    dlaswp_(In(n), a, In(lda), In(k1), In(k2), InArray(ipiv, *k1 + (*k2 - *k1) * std::abs(*incx)),
        In(incx));
}
//=============================================================================
void
nlsmex_dlauum(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    dlauum_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_dopgtr(const char* uplo, const ptrdiff_t* n, const double* ap, const double* tau, double* q,
    const ptrdiff_t* ldq, double* work, ptrdiff_t* info)
{
    dopgtr_(uplo, In(n), ap, tau, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_dopmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* ap, const double* tau, double* c, const ptrdiff_t* ldc,
    double* work, ptrdiff_t* info)
{
    dopmtr_(side, uplo, trans, In(m), In(n), ap, tau, c, In(ldc), work, Out(info));
}
//=============================================================================
void
nlsmex_dorbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
    const ptrdiff_t* q, double* x11, const ptrdiff_t* ldx11, double* x12, const ptrdiff_t* ldx12,
    double* x21, const ptrdiff_t* ldx21, double* x22, const ptrdiff_t* ldx22, double* theta,
    double* phi, double* taup1, double* taup2, double* tauq1, double* tauq2, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dorbdb_(trans, signs, In(m), In(p), In(q), x11, In(ldx11), x12, In(ldx12), x21, In(ldx21), x22,
        In(ldx22), theta, phi, taup1, taup2, tauq1, tauq2, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dorgbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
    double* a, const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    dorgbr_(vect, In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dorghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dorghr_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dorglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dorglq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dorgql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dorgql_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dorgqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dorgqr_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dorgrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dorgrq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dorgtr(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dorgtr_(uplo, In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dormbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const ptrdiff_t* k, const double* a, const ptrdiff_t* lda,
    const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    dormbr_(vect, side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dormhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, const double* a, const ptrdiff_t* lda,
    const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    dormhr_(side, trans, In(m), In(n), In(ilo), In(ihi), a, In(lda), tau, c, In(ldc), work,
        In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dormlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dormlq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dormql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dormql_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dormqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, double* a, const ptrdiff_t* lda, double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dormqr_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dormrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dormrq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dormrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const double* a, const ptrdiff_t* lda,
    const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    dormrz_(side, trans, In(m), In(n), In(k), In(l), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dormtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dormtr_(
        side, uplo, trans, In(m), In(n), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dpbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
    const ptrdiff_t* ldab, double* anorm, double* rcond, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dpbcon_(uplo, In(n), In(kd), ab, In(ldab), anorm, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dpbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
    const ptrdiff_t* ldab, double* s, double* scond, double* amax, ptrdiff_t* info)
{
    dpbequ_(uplo, In(n), In(kd), ab, In(ldab), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_dpbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    const double* ab, const ptrdiff_t* ldab, const double* afb, const ptrdiff_t* ldafb,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dpbrfs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), b, In(ldb), x, In(ldx),
        ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dpbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, double* bb,
    const ptrdiff_t* ldbb, ptrdiff_t* info)
{
    dpbstf_(uplo, In(n), In(kb), bb, In(ldbb), Out(info));
}
//=============================================================================
void
nlsmex_dpbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dpbsv_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dpbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb, const ptrdiff_t* ldafb,
    const char* equed, double* s, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
    double* rcond, double* ferr, double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dpbsvx_(fact, uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), equed, s, b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dpbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, double* ab,
    const ptrdiff_t* ldab, ptrdiff_t* info)
{
    dpbtrf_(uplo, In(n), In(kd), ab, In(ldab), Out(info));
}
//=============================================================================
void
nlsmex_dpbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dpbtrs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dpftrf(const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info)
{
    dpftrf_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_dpftri(const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info)
{
    dpftri_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_dpftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* a, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dpftrs_(transr, uplo, In(n), In(nrhs), a, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dpocon(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const double* anorm, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dpocon_(uplo, In(n), a, In(lda), anorm, rcond, work, Work(iwork, *n), Out(info));
}
//=============================================================================
void
nlsmex_dpoequ(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s, double* scond,
    double* amax, ptrdiff_t* info)
{
    dpoequ_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_dpoequb(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s, double* scond,
    double* amax, ptrdiff_t* info)
{
    dpoequb_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_dporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const double* b,
    const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work,
    ptrdiff_t* iwork, ptrdiff_t* info)
{
    dporfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), b, In(ldb), x, In(ldx), ferr, berr,
        work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dposv_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, const char* equed,
    double* s, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
    double* ferr, double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dposvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), equed, s, b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dpotrf(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    dpotrf_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_dpotri(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    dpotri_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_dpotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dpotrs_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dppcon(const char* uplo, const ptrdiff_t* n, const double* ap, double* anorm, double* rcond,
    double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dppcon_(uplo, In(n), ap, anorm, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dppequ(const char* uplo, const ptrdiff_t* n, const double* ap, double* s, double* scond,
    double* amax, ptrdiff_t* info)
{
    dppequ_(uplo, In(n), ap, s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_dpprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const double* afp, const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
    double* ferr, double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dpprfs_(uplo, In(n), In(nrhs), ap, afp, b, In(ldb), x, In(ldx), ferr, berr, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dppsv_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* ap, double* afp, const char* equed, double* s, double* b, const ptrdiff_t* ldb,
    double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
    ptrdiff_t* iwork, ptrdiff_t* info)
{
    dppsvx_(fact, uplo, In(n), In(nrhs), ap, afp, equed, s, b, In(ldb), x, In(ldx), rcond, ferr,
        berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dpptrf(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info)
{
    dpptrf_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_dpptri(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info)
{
    dpptri_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_dpptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dpptrs_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dpstrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* piv,
    ptrdiff_t* rank, double* tol, double* work, ptrdiff_t* info)
{
    dpstrf_(uplo, In(n), a, In(lda), InOutArray(piv, *n), Out(rank), tol, work, Out(info));
}
//=============================================================================
void
nlsmex_dptcon(const ptrdiff_t* n, const double* d, const double* e, double* anorm, double* rcond,
    double* work, ptrdiff_t* info)
{
    dptcon_(In(n), d, e, anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_dpteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, ptrdiff_t* info)
{
    dpteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_dptrfs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d, const double* e,
    const double* df, const double* ef, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* info)
{
    dptrfs_(In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), ferr, berr, work, Out(info));
}
//=============================================================================
void
nlsmex_dptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* d, double* e, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dptsv_(In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
    const double* e, double* df, double* ef, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work, ptrdiff_t* info)
{
    dptsvx_(fact, In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), rcond, ferr, berr, work,
        Out(info));
}
//=============================================================================
void
nlsmex_dpttrf(const ptrdiff_t* n, double* d, double* e, ptrdiff_t* info)
{
    dpttrf_(In(n), d, e, Out(info));
}
//=============================================================================
void
nlsmex_dpttrs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d, const double* e,
    double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dpttrs_(In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dsbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
    ptrdiff_t* info)
{
    dsbev_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_dsbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dsbevd_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dsbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* kd, double* ab, const ptrdiff_t* ldab, double* q, const ptrdiff_t* ldq,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    dsbevx_(jobz, range, uplo, In(n), In(kd), ab, In(ldab), q, In(ldq), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_dsbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, const double* bb, const ptrdiff_t* ldbb,
    double* x, const ptrdiff_t* ldx, double* work, ptrdiff_t* info)
{
    dsbgst_(
        vect, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), x, In(ldx), work, Out(info));
}
//=============================================================================
void
nlsmex_dsbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
    double* w, double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* info)
{
    dsbgv_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        Out(info));
}
//=============================================================================
void
nlsmex_dsbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
    double* w, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dsbgvd_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dsbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* ka, const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb,
    const ptrdiff_t* ldbb, double* q, const ptrdiff_t* ldq, double* vl, double* vu,
    const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
    const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    dsbgvx_(jobz, range, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), q, In(ldq), vl,
        vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz), work, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_dsbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    double* ab, const ptrdiff_t* ldab, double* d, double* e, double* q, const ptrdiff_t* ldq,
    double* work, ptrdiff_t* info)
{
    dsbtrd_(vect, uplo, In(n), In(kd), ab, In(ldab), d, e, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_dsfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
    const ptrdiff_t* k, double* alpha, const double* a, const ptrdiff_t* lda, double* beta,
    double* c)
{
    dsfrk_(transr, uplo, trans, In(n), In(k), alpha, a, In(lda), beta, c);
}
//=============================================================================
void
nlsmex_dsgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* work,
    float* swork, ptrdiff_t* iter, ptrdiff_t* info)
{
    dsgesv_(In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), x, In(ldx), work, swork,
        Out(iter), Out(info));
}
//=============================================================================
void
nlsmex_dspcon(const char* uplo, const ptrdiff_t* n, const double* ap, const ptrdiff_t* ipiv,
    double* anorm, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dspcon_(uplo, In(n), ap, InArray(ipiv, *n), anorm, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dspev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
    double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* info)
{
    dspev_(jobz, uplo, In(n), ap, w, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_dspevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
    double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dspevd_(jobz, uplo, In(n), ap, w, z, In(ldz), work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dspevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, double* ap,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    dspevx_(jobz, range, uplo, In(n), ap, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz),
        work, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_dspgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* ap,
    const double* bp, ptrdiff_t* info)
{
    dspgst_(In(itype), uplo, In(n), ap, bp, Out(info));
}
//=============================================================================
void
nlsmex_dspgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work,
    ptrdiff_t* info)
{
    dspgv_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_dspgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dspgvd_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dspgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, double* ap, double* bp, double* vl, double* vu, const ptrdiff_t* il,
    const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz,
    double* work, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    dspgvx_(In(itype), jobz, range, uplo, In(n), ap, bp, vl, vu, In(il), In(iu), abstol, Out(m), w,
        z, In(ldz), work, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')),
        Out(info));
}
//=============================================================================
void
nlsmex_dsposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
    double* work, float* swork, ptrdiff_t* iter, ptrdiff_t* info)
{
    dsposv_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), x, In(ldx), work, swork, Out(iter),
        Out(info));
}
//=============================================================================
void
nlsmex_dsprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const double* afp, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dsprfs_(uplo, In(n), In(nrhs), ap, afp, InArray(ipiv, *n), b, In(ldb), x, In(ldx), ferr, berr,
        work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap,
    ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dspsv_(uplo, In(n), In(nrhs), ap, InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* ap, double* afp, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
    double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
    ptrdiff_t* iwork, ptrdiff_t* info)
{
    dspsvx_(fact, uplo, In(n), In(nrhs), ap, afp, InOutArray(ipiv, *n), b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dsptrd(const char* uplo, const ptrdiff_t* n, double* ap, double* d, double* e, double* tau,
    ptrdiff_t* info)
{
    dsptrd_(uplo, In(n), ap, d, e, tau, Out(info));
}
//=============================================================================
void
nlsmex_dsptrf(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    dsptrf_(uplo, In(n), ap, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_dsptri(const char* uplo, const ptrdiff_t* n, double* ap, const ptrdiff_t* ipiv, double* work,
    ptrdiff_t* info)
{
    dsptri_(uplo, In(n), ap, InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_dsptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dsptrs_(uplo, In(n), In(nrhs), ap, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dstedc(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dstedc_(compz, In(n), d, e, z, In(ldz), work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dsteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, ptrdiff_t* info)
{
    dsteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_dsterf(const ptrdiff_t* n, double* d, double* e, ptrdiff_t* info)
{
    dsterf_(In(n), d, e, Out(info));
}
//=============================================================================
void
nlsmex_dstev(const char* jobz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, ptrdiff_t* info)
{
    dstev_(jobz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_dstevd(const char* jobz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dstevd_(jobz, In(n), d, e, z, In(ldz), work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dstevr(const char* jobz, const char* range, const ptrdiff_t* n, double* d, double* e,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dstevr_(jobz, range, In(n), d, e, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz),
        InOutArray(
            isuppz, 2 * (isOption(range, 'I') ? *iu - *il + 1 : *n), isOption(jobz, 'V'), 2 * *n),
        work, In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dstevx(const char* jobz, const char* range, const ptrdiff_t* n, double* d, double* e,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    dstevx_(jobz, range, In(n), d, e, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz), work,
        Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_dsycon(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* anorm, double* rcond, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dsycon_(uplo, In(n), a, In(lda), InArray(ipiv, *n), anorm, rcond, work, Work(nullptr, *n),
        Out(info));
}
//=============================================================================
void
nlsmex_dsyequb(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* s, double* scond, double* amax, double* work, ptrdiff_t* info)
{
    dsyequb_(uplo, In(n), a, In(lda), s, scond, amax, work, Out(info));
}
//=============================================================================
void
nlsmex_dsyev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dsyev_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dsyevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dsyevd_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dsyevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
    ptrdiff_t* info)
{
    dsyevr_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz),
        InOutArray(
            isuppz, 2 * (isOption(range, 'I') ? *iu - *il + 1 : *n), isOption(jobz, 'V'), 2 * *n),
        work, In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dsyevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    dsyevx_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz), work, In(lwork), Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')),
        Out(info));
}
//=============================================================================
void
nlsmex_dsygst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, const double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dsygst_(In(itype), uplo, In(n), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dsygv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dsygv_(In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dsygvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dsygvd_(In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dsygvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    dsygvx_(In(itype), jobz, range, uplo, In(n), a, In(lda), b, In(ldb), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, In(lwork), Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_dsyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dsyrfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dsysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dsysv_(uplo, In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_dsysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
    double* ferr, double* berr, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dsysvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, In(lwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dsyswapr(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* i1, const ptrdiff_t* i2)
{
    dsyswapr_(uplo, In(n), a, In(i1), In(i2));
}
//=============================================================================
void
nlsmex_dsytrd(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* d,
    double* e, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dsytrd_(uplo, In(n), a, In(lda), d, e, tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dsytrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dsytrf_(uplo, In(n), a, In(lda), InOutArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dsytri(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, ptrdiff_t* info)
{
    dsytri_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_dsytri2(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dsytri2_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dsytri2x(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, const ptrdiff_t* nb, ptrdiff_t* info)
{
    dsytri2x_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(nb), Out(info));
}
//=============================================================================
void
nlsmex_dsytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dsytrs_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dsytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
    ptrdiff_t* info)
{
    dsytrs2_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_dtbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const double* ab, const ptrdiff_t* ldab, double* rcond, double* work,
    ptrdiff_t* iwork, ptrdiff_t* info)
{
    dtbcon_(
        norm, uplo, diag, In(n), In(kd), ab, In(ldab), rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dtbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab,
    const double* b, const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dtbrfs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), x, In(ldx), ferr,
        berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dtbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dtbtrs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dtfsm(const char* transr, const char* side, const char* uplo, const char* trans,
    const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha, const double* a,
    double* b, const ptrdiff_t* ldb)
{
    dtfsm_(transr, side, uplo, trans, diag, In(m), In(n), alpha, a, b, In(ldb));
}
//=============================================================================
void
nlsmex_dtftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n, double* a,
    ptrdiff_t* info)
{
    dtftri_(transr, uplo, diag, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_dtfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
    double* ap, ptrdiff_t* info)
{
    dtfttp_(transr, uplo, In(n), arf, ap, Out(info));
}
//=============================================================================
void
nlsmex_dtfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
    double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    dtfttr_(transr, uplo, In(n), arf, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_dtgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
    const double* s, const ptrdiff_t* lds, const double* p, const ptrdiff_t* ldp, double* vl,
    const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
    double* work, ptrdiff_t* info)
{
    dtgevc_(side, howmny, InArray(select, *n, isOption(howmny, 'S')), In(n), s, In(lds), p, In(ldp),
        vl, In(ldvl), vr, In(ldvr), In(mm), Out(m), work, Out(info));
}
//=============================================================================
void
nlsmex_dtgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* q, const ptrdiff_t* ldq,
    double* z, const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dtgexc_(In(wantq), In(wantz), In(n), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        InOutArray(ifst, 1), InOutArray(ilst, 1), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_dtgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
    const ptrdiff_t* select, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, double* alphar, double* alphai, double* beta, double* q,
    const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, ptrdiff_t* m, double* pl, double* pr,
    double* dif, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
    ptrdiff_t* info)
{
    dtgsen_(In(ijob), In(wantq), In(wantz), InArray(select, *n, true), In(n), a, In(lda), b,
        In(ldb), alphar, alphai, beta, q, In(ldq), z, In(ldz), Out(m), pl, pr, dif, work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dtgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
    const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* tola, double* tolb,
    double* alpha, double* beta, double* u, const ptrdiff_t* ldu, double* v, const ptrdiff_t* ldv,
    double* q, const ptrdiff_t* ldq, double* work, ptrdiff_t* ncycle, ptrdiff_t* info)
{
    dtgsja_(jobu, jobv, jobq, In(m), In(p), In(n), In(k), In(l), a, In(lda), b, In(ldb), tola, tolb,
        alpha, beta, u, In(ldu), v, In(ldv), q, In(ldq), work, Out(ncycle), Out(info));
}
//=============================================================================
void
nlsmex_dtpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const double* ap, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dtpcon_(norm, uplo, diag, In(n), ap, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dtpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const double* v,
    const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* a, const ptrdiff_t* lda,
    double* b, const ptrdiff_t* ldb, double* work, ptrdiff_t* info)
{
    dtpmqrt_(side, trans, In(m), In(n), In(k), In(l), In(nb), v, In(ldv), t, In(ldt), a, In(lda), b,
        In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_dtpqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* l, const ptrdiff_t* nb,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* t,
    const ptrdiff_t* ldt, double* work, ptrdiff_t* info)
{
    dtpqrt_(In(m), In(n), In(l), In(nb), a, In(lda), b, In(ldb), t, In(ldt), work, Out(info));
}
//=============================================================================
void
nlsmex_dtpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, double* t, const ptrdiff_t* ldt, ptrdiff_t* info)
{
    dtpqrt2_(In(m), In(n), a, In(lda), b, In(ldb), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_dtprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const double* ap, const double* b, const ptrdiff_t* ldb, const double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dtprfs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), x, In(ldx), ferr, berr, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dtptri(const char* uplo, const char* diag, const ptrdiff_t* n, double* ap, ptrdiff_t* info)
{
    dtptri_(uplo, diag, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_dtptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const double* ap, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    dtptrs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dtpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* ap,
    double* arf, ptrdiff_t* info)
{
    dtpttf_(transr, uplo, In(n), ap, arf, Out(info));
}
//=============================================================================
void
nlsmex_dtpttr(const char* uplo, const ptrdiff_t* n, const double* ap, double* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    dtpttr_(uplo, In(n), ap, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_dtrcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const double* a, const ptrdiff_t* lda, double* rcond, double* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    dtrcon_(norm, uplo, diag, In(n), a, In(lda), rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dtrevc(const char* side, const char* howmny, ptrdiff_t* select, const ptrdiff_t* n,
    const double* t, const ptrdiff_t* ldt, double* vl, const ptrdiff_t* ldvl, double* vr,
    const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, double* work, ptrdiff_t* info)
{
    dtrevc_(side, howmny, InOutArray(select, *n, isOption(howmny, 'S')), In(n), t, In(ldt), vl,
        In(ldvl), vr, In(ldvr), In(mm), Out(m), work, Out(info));
}
//=============================================================================
void
nlsmex_dtrexc(const char* compq, const ptrdiff_t* n, double* t, const ptrdiff_t* ldt, double* q,
    const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, double* work, ptrdiff_t* info)
{
    dtrexc_(compq, In(n), t, In(ldt), q, In(ldq), InOutArray(ifst, 1), InOutArray(ilst, 1), work,
        Out(info));
}
//=============================================================================
void
nlsmex_dtrrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const double* a, const ptrdiff_t* lda, const double* b,
    const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr, double* berr,
    double* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    dtrrfs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), x, In(ldx), ferr, berr,
        work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_dtrsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
    double* t, const ptrdiff_t* ldt, double* q, const ptrdiff_t* ldq, double* wr, double* wi,
    ptrdiff_t* m, double* s, double* sep, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    dtrsen_(job, compq, InArray(select, *n, true), In(n), t, In(ldt), q, In(ldq), wr, wi, Out(m), s,
        sep, work, In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_dtrsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* b,
    const ptrdiff_t* ldb, double* c, const ptrdiff_t* ldc, double* scale, ptrdiff_t* info)
{
    dtrsyl_(
        trana, tranb, In(isgn), In(m), In(n), a, In(lda), b, In(ldb), c, In(ldc), scale, Out(info));
}
//=============================================================================
void
nlsmex_dtrtri(const char* uplo, const char* diag, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    dtrtri_(uplo, diag, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_dtrtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    dtrtrs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_dtrttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* a,
    const ptrdiff_t* lda, double* arf, ptrdiff_t* info)
{
    dtrttf_(transr, uplo, In(n), a, In(lda), arf, Out(info));
}
//=============================================================================
void
nlsmex_dtrttp(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* ap, ptrdiff_t* info)
{
    dtrttp_(uplo, In(n), a, In(lda), ap, Out(info));
}
//=============================================================================
void
nlsmex_dtzrzf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    dtzrzf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
    const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q, float* theta,
    float* phi, float* u1, const ptrdiff_t* ldu1, float* u2, const ptrdiff_t* ldu2, float* v1t,
    const ptrdiff_t* ldv1t, float* v2t, const ptrdiff_t* ldv2t, float* b11d, float* b11e,
    float* b12d, float* b12e, float* b21d, float* b21e, float* b22d, float* b22e, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sbbcsd_(jobu1, jobu2, jobv1t, jobv2t, trans, In(m), In(p), In(q), theta, phi, u1, In(ldu1), u2,
        In(ldu2), v1t, In(ldv1t), v2t, In(ldv2t), b11d, b11e, b12d, b12e, b21d, b21e, b22d, b22e,
        work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
    const ptrdiff_t* ncc, float* d, float* e, float* vt, const ptrdiff_t* ldvt, float* u,
    const ptrdiff_t* ldu, float* c, const ptrdiff_t* ldc, float* work, ptrdiff_t* info)
{
    sbdsqr_(uplo, In(n), In(ncvt), In(nru), In(ncc), d, e, vt, In(ldvt), u, In(ldu), c, In(ldc),
        work, Out(info));
}
//=============================================================================
void
nlsmex_sdisna(const char* job, const ptrdiff_t* m, const ptrdiff_t* n, const float* d, float* sep,
    ptrdiff_t* info)
{
    sdisna_(job, In(m), In(n), d, sep, Out(info));
}
//=============================================================================
void
nlsmex_sgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
    const ptrdiff_t* kl, const ptrdiff_t* ku, float* ab, const ptrdiff_t* ldab, float* d, float* e,
    float* q, const ptrdiff_t* ldq, float* pt, const ptrdiff_t* ldpt, float* c,
    const ptrdiff_t* ldc, float* work, ptrdiff_t* info)
{
    sgbbrd_(vect, In(m), In(n), In(ncc), In(kl), In(ku), ab, In(ldab), d, e, q, In(ldq), pt,
        In(ldpt), c, In(ldc), work, Out(info));
}
//=============================================================================
void
nlsmex_sgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* anorm, float* rcond,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgbcon_(norm, In(n), In(kl), In(ku), ab, In(ldab), InArray(ipiv, *n), anorm, rcond, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
    float* amax, ptrdiff_t* info)
{
    sgbequ_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_sgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
    float* amax, ptrdiff_t* info)
{
    sgbequb_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_sgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab, const float* afb,
    const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgbrfs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb), InArray(ipiv, *n),
        b, In(ldb), x, In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku, const ptrdiff_t* nrhs,
    float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    sgbsv_(
        In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
    const ptrdiff_t* ku, const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb,
    const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, float* r, float* c, float* b,
    const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgbsvx_(fact, trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb),
        InOutArray(ipiv, *n), equed, r, c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    sgbtrf_(
        In(m), In(n), In(kl), In(ku), ab, In(ldab), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_sgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sgbtrs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InArray(ipiv, *n), b, In(ldb),
        Out(info));
}
//=============================================================================
void
nlsmex_sgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const float* scale, const ptrdiff_t* m, float* v, const ptrdiff_t* ldv,
    ptrdiff_t* info)
{
    sgebak_(job, side, In(n), In(ilo), In(ihi), scale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_sgebal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* ilo,
    ptrdiff_t* ihi, float* scale, ptrdiff_t* info)
{
    sgebal_(job, In(n), a, In(lda), Out(ilo), Out(ihi), scale, Out(info));
}
//=============================================================================
void
nlsmex_sgebrd(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
    float* e, float* tauq, float* taup, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgebrd_(In(m), In(n), a, In(lda), d, e, tauq, taup, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgecon(const char* norm, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const float* anorm, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgecon_(norm, In(n), a, In(lda), anorm, rcond, work, Work(iwork, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
    float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info)
{
    sgeequ_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_sgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
    float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info)
{
    sgeequb_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_sgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
    float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* wr, float* wi, float* vs,
    const ptrdiff_t* ldvs, float* work, const ptrdiff_t* lwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    sgees_(jobvs, sort, Select<float, 2>(select), In(n), a, In(lda), Out(sdim), wr, wi, vs,
        In(ldvs), work, In(lwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* wr, float* wi,
    float* vs, const ptrdiff_t* ldvs, float* rconde, float* rcondv, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* bwork,
    ptrdiff_t* info)
{
    sgeesx_(jobvs, sort, Select<float, 2>(select), sense, In(n), a, In(lda), Out(sdim), wr, wi, vs,
        In(ldvs), rconde, rcondv, work, In(lwork), Work(iwork, *liwork), In(liwork),
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* wr, float* wi, float* vl, const ptrdiff_t* ldvl, float* vr,
    const ptrdiff_t* ldvr, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgeev_(jobvl, jobvr, In(n), a, In(lda), wr, wi, vl, In(ldvl), vr, In(ldvr), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_sgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* wr, float* wi, float* vl,
    const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi,
    float* scale, float* abnrm, float* rconde, float* rcondv, float* work, const ptrdiff_t* lwork,
    ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgeevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), wr, wi, vl, In(ldvl), vr, In(ldvr),
        Out(ilo), Out(ihi), scale, abnrm, rconde, rcondv, work, In(lwork), Work(nullptr, 2 * *n),
        Out(info));
}
//=============================================================================
void
nlsmex_sgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
    const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgehrd_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgelq2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, ptrdiff_t* info)
{
    sgelq2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_sgelqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgelqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgels_(trans, In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond, ptrdiff_t* rank,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgelsd_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        Work(iwork, 107 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_sgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond, ptrdiff_t* rank,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgelss_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_sgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const float* rcond,
    ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgelsy_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), InOutArray(jpvt, *n), rcond, Out(rank),
        work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* nb, const float* v, const ptrdiff_t* ldv, const float* t,
    const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc, float* work, ptrdiff_t* info)
{
    sgemqrt_(side, trans, In(m), In(n), In(k), In(nb), v, In(ldv), t, In(ldt), c, In(ldc), work,
        Out(info));
}
//=============================================================================
void
nlsmex_sgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgeqlf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    ptrdiff_t* jpvt, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgeqp3_(In(m), In(n), a, In(lda), InOutArray(jpvt, *n), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, ptrdiff_t* info)
{
    sgeqr2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_sgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgeqrf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgeqrfp_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, float* a,
    const ptrdiff_t* lda, float* t, const ptrdiff_t* ldt, float* work, ptrdiff_t* info)
{
    sgeqrt_(In(m), In(n), In(nb), a, In(lda), t, In(ldt), work, Out(info));
}
//=============================================================================
void
nlsmex_sgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    sgeqrt2_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_sgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    sgeqrt3_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_sgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgerfs_(trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgerqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgerqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
    const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgesdd_(jobz, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork),
        Work(iwork, 8 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_sgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sgesv_(In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
    const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgesvd_(jobu, jobvt, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_sgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const char* equed, float* r, float* c, float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    sgesvx_(fact, trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), equed, r,
        c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgetf2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    sgetf2_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_sgetrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    sgetrf_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_sgetri(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgetri_(In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sgetrs_(trans, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const float* lscale, const float* rscale, const ptrdiff_t* m, float* v,
    const ptrdiff_t* ldv, ptrdiff_t* info)
{
    sggbak_(job, side, In(n), In(ilo), In(ihi), lscale, rscale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_sggbal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale, float* work,
    ptrdiff_t* info)
{
    sggbal_(
        job, In(n), a, In(lda), b, In(ldb), Out(ilo), Out(ihi), lscale, rscale, work, Out(info));
}
//=============================================================================
void
nlsmex_sgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
    ptrdiff_t* sdim, float* alphar, float* alphai, float* beta, float* vsl, const ptrdiff_t* ldvsl,
    float* vsr, const ptrdiff_t* ldvsr, float* work, const ptrdiff_t* lwork, ptrdiff_t* bwork,
    ptrdiff_t* info)
{
    sgges_(jobvsl, jobvsr, sort, Select<float, 3>(selctg), In(n), a, In(lda), b, In(ldb), Out(sdim),
        alphar, alphai, beta, vsl, In(ldvsl), vsr, In(ldvsr), work, In(lwork), Work(nullptr, *n),
        Out(info));
}
//=============================================================================
void
nlsmex_sggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const char* sense, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* sdim, float* alphar, float* alphai, float* beta, float* vsl,
    const ptrdiff_t* ldvsl, float* vsr, const ptrdiff_t* ldvsr, float* rconde, float* rcondv,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
    ptrdiff_t* bwork, ptrdiff_t* info)
{
    sggesx_(jobvsl, jobvsr, sort, Select<float, 3>(selctg), sense, In(n), a, In(lda), b, In(ldb),
        Out(sdim), alphar, alphai, beta, vsl, In(ldvsl), vsr, In(ldvsr), rconde, rcondv, work,
        In(lwork), Work(iwork, *liwork), In(liwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* alphar, float* alphai, float* beta,
    float* vl, const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sggev_(jobvl, jobvr, In(n), a, In(lda), b, In(ldb), alphar, alphai, beta, vl, In(ldvl), vr,
        In(ldvr), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
    float* alphar, float* alphai, float* beta, float* vl, const ptrdiff_t* ldvl, float* vr,
    const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale,
    float* abnrm, float* bbnrm, float* rconde, float* rcondv, float* work, const ptrdiff_t* lwork,
    ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    sggevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), b, In(ldb), alphar, alphai, beta, vl,
        In(ldvl), vr, In(ldvr), Out(ilo), Out(ihi), lscale, rscale, abnrm, bbnrm, rconde, rcondv,
        work, In(lwork), Work(nullptr, *n + 6), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* d, float* x, float* y, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sggglm_(In(n), In(m), In(p), a, In(lda), b, In(ldb), d, x, y, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* q,
    const ptrdiff_t* ldq, float* z, const ptrdiff_t* ldz, ptrdiff_t* info)
{
    sgghrd_(compq, compz, In(n), In(ilo), In(ihi), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        Out(info));
}
//=============================================================================
void
nlsmex_sgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* c, float* d, float* x, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sgglse_(In(m), In(n), In(p), a, In(lda), b, In(ldb), c, d, x, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
    const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sggqrf_(In(n), In(m), In(p), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sggrqf_(In(m), In(p), In(n), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sgtcon(const char* norm, const ptrdiff_t* n, const float* dl, const float* d,
    const float* du, const float* du2, const ptrdiff_t* ipiv, float* anorm, float* rcond,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgtcon_(norm, In(n), dl, d, du, du2, InArray(ipiv, *n), anorm, rcond, work, Work(nullptr, *n),
        Out(info));
}
//=============================================================================
void
nlsmex_sgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
    const float* d, const float* du, const float* dlf, const float* df, const float* duf,
    const float* du2, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgtrfs_(trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* dl, float* d, float* du, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sgtsv_(In(n), In(nrhs), dl, d, du, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* dl, const float* d, const float* du, float* dlf, float* df, float* duf, float* du2,
    ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
    float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sgtsvx_(fact, trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InOutArray(ipiv, *n), b,
        In(ldb), x, In(ldx), rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgttrf(const ptrdiff_t* n, float* dl, float* d, float* du, float* du2, ptrdiff_t* ipiv,
    ptrdiff_t* info)
{
    sgttrf_(In(n), dl, d, du, du2, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_sgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
    const float* d, const float* du, const float* du2, const ptrdiff_t* ipiv, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sgttrs_(trans, In(n), In(nrhs), dl, d, du, du2, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_shgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* t,
    const ptrdiff_t* ldt, float* alphar, float* alphai, float* beta, float* q, const ptrdiff_t* ldq,
    float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    shgeqz_(job, compq, compz, In(n), In(ilo), In(ihi), h, In(ldh), t, In(ldt), alphar, alphai,
        beta, q, In(ldq), z, In(ldz), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_shseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* wr, float* wi, float* z,
    const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    shseqr_(job, compz, In(n), In(ilo), In(ihi), h, In(ldh), wr, wi, z, In(ldz), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_slacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb)
{
    slacpy_(uplo, In(m), In(n), a, In(lda), b, In(ldb));
}
//=============================================================================
void
nlsmex_slag2d(const ptrdiff_t* m, const ptrdiff_t* n, const float* sa, const ptrdiff_t* ldsa,
    double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    slag2d_(In(m), In(n), sa, In(ldsa), a, In(lda), Out(info));
}
//=============================================================================
float
nlsmex_slamch(const char* cmach)
{
    return slamch_(cmach);
}
//=============================================================================
float
nlsmex_slange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* work)
{
    return slange_(norm, In(m), In(n), a, In(lda), work);
}
//=============================================================================
float
nlsmex_slansy(const char* norm, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* work)
{
    return slansy_(norm, uplo, In(n), a, In(lda), work);
}
//=============================================================================
float
nlsmex_slantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* work)
{
    return slantr_(norm, uplo, diag, In(m), In(n), a, In(lda), work);
}
//=============================================================================
float
nlsmex_slapy2(float* x, float* y)
{
    return slapy2_(x, y);
}
//=============================================================================
float
nlsmex_slapy3(float* x, float* y, float* z)
{
    return slapy3_(x, y, z);
}
//=============================================================================
void
nlsmex_slarfb(const char* side, const char* trans, const char* direct, const char* storev,
    const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const float* v,
    const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc,
    float* work, const ptrdiff_t* ldwork)
{
    slarfb_(side, trans, direct, storev, In(m), In(n), In(k), v, In(ldv), t, In(ldt), c, In(ldc),
        work, In(ldwork));
}
//=============================================================================
void
nlsmex_slarfg(const ptrdiff_t* n, float* alpha, float* x, const ptrdiff_t* incx, float* tau)
{
    slarfg_(In(n), alpha, x, In(incx), tau);
}
//=============================================================================
void
nlsmex_slarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
    const float* v, const ptrdiff_t* ldv, const float* tau, float* t, const ptrdiff_t* ldt)
{
    slarft_(direct, storev, In(n), In(k), v, In(ldv), tau, t, In(ldt));
}
//=============================================================================
void
nlsmex_slarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const float* v, float* tau,
    float* c, const ptrdiff_t* ldc, float* work)
{
    slarfx_(side, In(m), In(n), v, tau, c, In(ldc), work);
}
//=============================================================================
void
nlsmex_slartgp(float* f, float* g, float* cs, float* sn, float* r)
{
    slartgp_(f, g, cs, sn, r);
}
//=============================================================================
void
nlsmex_slartgs(float* x, float* y, float* sigma, float* cs, float* sn)
{
    slartgs_(x, y, sigma, cs, sn);
}
//=============================================================================
void
nlsmex_slaset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha, float* beta,
    float* a, const ptrdiff_t* lda)
{
    slaset_(uplo, In(m), In(n), alpha, beta, a, In(lda));
}
//=============================================================================
void
nlsmex_slasrt(const char* id, const ptrdiff_t* n, float* d, ptrdiff_t* info)
{
    slasrt_(id, In(n), d, Out(info));
}
//=============================================================================
void
nlsmex_slaswp(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
    const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx)
{
    slaswp_(In(n), a, In(lda), In(k1), In(k2), InArray(ipiv, *k1 + (*k2 - *k1) * std::abs(*incx)),
        In(incx));
}
//=============================================================================
void
nlsmex_slauum(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    slauum_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_sopgtr(const char* uplo, const ptrdiff_t* n, const float* ap, const float* tau, float* q,
    const ptrdiff_t* ldq, float* work, ptrdiff_t* info)
{
    sopgtr_(uplo, In(n), ap, tau, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_sopmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* ap, const float* tau, float* c, const ptrdiff_t* ldc,
    float* work, ptrdiff_t* info)
{
    sopmtr_(side, uplo, trans, In(m), In(n), ap, tau, c, In(ldc), work, Out(info));
}
//=============================================================================
void
nlsmex_sorbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
    const ptrdiff_t* q, float* x11, const ptrdiff_t* ldx11, float* x12, const ptrdiff_t* ldx12,
    float* x21, const ptrdiff_t* ldx21, float* x22, const ptrdiff_t* ldx22, float* theta,
    float* phi, float* taup1, float* taup2, float* tauq1, float* tauq2, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sorbdb_(trans, signs, In(m), In(p), In(q), x11, In(ldx11), x12, In(ldx12), x21, In(ldx21), x22,
        In(ldx22), theta, phi, taup1, taup2, tauq1, tauq2, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sorgbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
    float* a, const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    sorgbr_(vect, In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sorghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sorghr_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sorglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sorglq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sorgql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sorgql_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sorgqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sorgqr_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sorgrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
    const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sorgrq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sorgtr(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sorgtr_(uplo, In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sormbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau,
    float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sormbr_(vect, side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_sormhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, const float* a, const ptrdiff_t* lda,
    const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    sormhr_(side, trans, In(m), In(n), In(ilo), In(ihi), a, In(lda), tau, c, In(ldc), work,
        In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sormlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sormlq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sormql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sormql_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sormqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, float* a, const ptrdiff_t* lda, float* tau, float* c, const ptrdiff_t* ldc,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sormqr_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sormrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sormrq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_sormrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const float* a, const ptrdiff_t* lda, const float* tau,
    float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sormrz_(side, trans, In(m), In(n), In(k), In(l), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_sormtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
    const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    sormtr_(
        side, uplo, trans, In(m), In(n), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_spbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
    const ptrdiff_t* ldab, float* anorm, float* rcond, float* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    spbcon_(uplo, In(n), In(kd), ab, In(ldab), anorm, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_spbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
    const ptrdiff_t* ldab, float* s, float* scond, float* amax, ptrdiff_t* info)
{
    spbequ_(uplo, In(n), In(kd), ab, In(ldab), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_spbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    const float* ab, const ptrdiff_t* ldab, const float* afb, const ptrdiff_t* ldafb,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    spbrfs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), b, In(ldb), x, In(ldx),
        ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_spbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, float* bb,
    const ptrdiff_t* ldbb, ptrdiff_t* info)
{
    spbstf_(uplo, In(n), In(kb), bb, In(ldbb), Out(info));
}
//=============================================================================
void
nlsmex_spbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    spbsv_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_spbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb, const ptrdiff_t* ldafb,
    const char* equed, float* s, float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
    float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    spbsvx_(fact, uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), equed, s, b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_spbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, float* ab,
    const ptrdiff_t* ldab, ptrdiff_t* info)
{
    spbtrf_(uplo, In(n), In(kd), ab, In(ldab), Out(info));
}
//=============================================================================
void
nlsmex_spbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    spbtrs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_spftrf(const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info)
{
    spftrf_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_spftri(const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info)
{
    spftri_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_spftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* a, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    spftrs_(transr, uplo, In(n), In(nrhs), a, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_spocon(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const float* anorm, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    spocon_(uplo, In(n), a, In(lda), anorm, rcond, work, Work(iwork, *n), Out(info));
}
//=============================================================================
void
nlsmex_spoequ(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
    float* amax, ptrdiff_t* info)
{
    spoequ_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_spoequb(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
    float* amax, ptrdiff_t* info)
{
    spoequb_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_sporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const float* b,
    const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work,
    ptrdiff_t* iwork, ptrdiff_t* info)
{
    sporfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), b, In(ldb), x, In(ldx), ferr, berr,
        work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sposv_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, const char* equed, float* s,
    float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr,
    float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sposvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), equed, s, b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_spotrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    spotrf_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_spotri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    spotri_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_spotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    spotrs_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sppcon(const char* uplo, const ptrdiff_t* n, const float* ap, float* anorm, float* rcond,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sppcon_(uplo, In(n), ap, anorm, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sppequ(const char* uplo, const ptrdiff_t* n, const float* ap, float* s, float* scond,
    float* amax, ptrdiff_t* info)
{
    sppequ_(uplo, In(n), ap, s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_spprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const float* afp, const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
    float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    spprfs_(uplo, In(n), In(nrhs), ap, afp, b, In(ldb), x, In(ldx), ferr, berr, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sppsv_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    float* ap, float* afp, const char* equed, float* s, float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    sppsvx_(fact, uplo, In(n), In(nrhs), ap, afp, equed, s, b, In(ldb), x, In(ldx), rcond, ferr,
        berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_spptrf(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info)
{
    spptrf_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_spptri(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info)
{
    spptri_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_spptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    spptrs_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_spstrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* piv,
    ptrdiff_t* rank, float* tol, float* work, ptrdiff_t* info)
{
    spstrf_(uplo, In(n), a, In(lda), InOutArray(piv, *n), Out(rank), tol, work, Out(info));
}
//=============================================================================
void
nlsmex_sptcon(const ptrdiff_t* n, const float* d, const float* e, float* anorm, float* rcond,
    float* work, ptrdiff_t* info)
{
    sptcon_(In(n), d, e, anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_spteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    spteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_sptrfs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d, const float* e,
    const float* df, const float* ef, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* info)
{
    sptrfs_(In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), ferr, berr, work, Out(info));
}
//=============================================================================
void
nlsmex_sptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* d, float* e, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sptsv_(In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
    const float* e, float* df, float* ef, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* info)
{
    sptsvx_(fact, In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), rcond, ferr, berr, work,
        Out(info));
}
//=============================================================================
void
nlsmex_spttrf(const ptrdiff_t* n, float* d, float* e, ptrdiff_t* info)
{
    spttrf_(In(n), d, e, Out(info));
}
//=============================================================================
void
nlsmex_spttrs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d, const float* e, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    spttrs_(In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ssbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, float* ab,
    const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    ssbev_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_ssbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    float* ab, const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    ssbevd_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_ssbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* kd, float* ab, const ptrdiff_t* ldab, float* q, const ptrdiff_t* ldq,
    float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
    float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    ssbevx_(jobz, range, uplo, In(n), In(kd), ab, In(ldab), q, In(ldq), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_ssbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, const float* bb, const ptrdiff_t* ldbb,
    float* x, const ptrdiff_t* ldx, float* work, ptrdiff_t* info)
{
    ssbgst_(
        vect, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), x, In(ldx), work, Out(info));
}
//=============================================================================
void
nlsmex_ssbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
    float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    ssbgv_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        Out(info));
}
//=============================================================================
void
nlsmex_ssbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
    float* w, float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    ssbgvd_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_ssbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* ka, const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb,
    const ptrdiff_t* ldbb, float* q, const ptrdiff_t* ldq, float* vl, float* vu,
    const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z,
    const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    ssbgvx_(jobz, range, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), q, In(ldq), vl,
        vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz), work, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_ssbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    float* ab, const ptrdiff_t* ldab, float* d, float* e, float* q, const ptrdiff_t* ldq,
    float* work, ptrdiff_t* info)
{
    ssbtrd_(vect, uplo, In(n), In(kd), ab, In(ldab), d, e, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_ssfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
    const ptrdiff_t* k, float* alpha, const float* a, const ptrdiff_t* lda, float* beta, float* c)
{
    ssfrk_(transr, uplo, trans, In(n), In(k), alpha, a, In(lda), beta, c);
}
//=============================================================================
void
nlsmex_sspcon(const char* uplo, const ptrdiff_t* n, const float* ap, const ptrdiff_t* ipiv,
    float* anorm, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    sspcon_(uplo, In(n), ap, InArray(ipiv, *n), anorm, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sspev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w, float* z,
    const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    sspev_(jobz, uplo, In(n), ap, w, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_sspevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w, float* z,
    const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    sspevd_(jobz, uplo, In(n), ap, w, z, In(ldz), work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_sspevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, float* ap,
    float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
    float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    sspevx_(jobz, range, uplo, In(n), ap, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz),
        work, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_sspgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* ap,
    const float* bp, ptrdiff_t* info)
{
    sspgst_(In(itype), uplo, In(n), ap, bp, Out(info));
}
//=============================================================================
void
nlsmex_sspgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    sspgv_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_sspgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    sspgvd_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_sspgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, float* ap, float* bp, float* vl, float* vu, const ptrdiff_t* il,
    const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
    float* work, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    sspgvx_(In(itype), jobz, range, uplo, In(n), ap, bp, vl, vu, In(il), In(iu), abstol, Out(m), w,
        z, In(ldz), work, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')),
        Out(info));
}
//=============================================================================
void
nlsmex_ssprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const float* afp, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    ssprfs_(uplo, In(n), In(nrhs), ap, afp, InArray(ipiv, *n), b, In(ldb), x, In(ldx), ferr, berr,
        work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_sspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap,
    ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    sspsv_(uplo, In(n), In(nrhs), ap, InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* ap, float* afp, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
    const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    sspsvx_(fact, uplo, In(n), In(nrhs), ap, afp, InOutArray(ipiv, *n), b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_ssptrd(const char* uplo, const ptrdiff_t* n, float* ap, float* d, float* e, float* tau,
    ptrdiff_t* info)
{
    ssptrd_(uplo, In(n), ap, d, e, tau, Out(info));
}
//=============================================================================
void
nlsmex_ssptrf(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    ssptrf_(uplo, In(n), ap, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_ssptri(const char* uplo, const ptrdiff_t* n, float* ap, const ptrdiff_t* ipiv, float* work,
    ptrdiff_t* info)
{
    ssptri_(uplo, In(n), ap, InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_ssptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
    const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    ssptrs_(uplo, In(n), In(nrhs), ap, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_sstedc(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    sstedc_(compz, In(n), d, e, z, In(ldz), work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_ssteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    ssteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_ssterf(const ptrdiff_t* n, float* d, float* e, ptrdiff_t* info)
{
    ssterf_(In(n), d, e, Out(info));
}
//=============================================================================
void
nlsmex_sstev(const char* jobz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, ptrdiff_t* info)
{
    sstev_(jobz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_sstevd(const char* jobz, const ptrdiff_t* n, float* d, float* e, float* z,
    const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    sstevd_(jobz, In(n), d, e, z, In(ldz), work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_sstevr(const char* jobz, const char* range, const ptrdiff_t* n, float* d, float* e,
    float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
    float* w, float* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    sstevr_(jobz, range, In(n), d, e, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz),
        InOutArray(
            isuppz, 2 * (isOption(range, 'I') ? *iu - *il + 1 : *n), isOption(jobz, 'V'), 2 * *n),
        work, In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_sstevx(const char* jobz, const char* range, const ptrdiff_t* n, float* d, float* e,
    float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
    float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    sstevx_(jobz, range, In(n), d, e, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz), work,
        Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_ssycon(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* anorm, float* rcond, float* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    ssycon_(uplo, In(n), a, In(lda), InArray(ipiv, *n), anorm, rcond, work, Work(nullptr, *n),
        Out(info));
}
//=============================================================================
void
nlsmex_ssyequb(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s,
    float* scond, float* amax, float* work, ptrdiff_t* info)
{
    ssyequb_(uplo, In(n), a, In(lda), s, scond, amax, work, Out(info));
}
//=============================================================================
void
nlsmex_ssyev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    float* w, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ssyev_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_ssyevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* w, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    ssyevd_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), Work(iwork, *liwork), In(liwork),
        Out(info));
}
//=============================================================================
void
nlsmex_ssyevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    ssyevr_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz),
        InOutArray(
            isuppz, 2 * (isOption(range, 'I') ? *iu - *il + 1 : *n), isOption(jobz, 'V'), 2 * *n),
        work, In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_ssyevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    ssyevx_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz), work, In(lwork), Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')),
        Out(info));
}
//=============================================================================
void
nlsmex_ssygst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, const float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    ssygst_(In(itype), uplo, In(n), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ssygv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ssygv_(In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_ssygvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    ssygvd_(In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_ssygvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* vl,
    float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w,
    float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    ptrdiff_t* ifail, ptrdiff_t* info)
{
    ssygvx_(In(itype), jobz, range, uplo, In(n), a, In(lda), b, In(ldb), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, In(lwork), Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_ssyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    ssyrfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_ssysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ssysv_(uplo, In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_ssysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr,
    float* berr, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info)
{
    ssysvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, In(lwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_ssyswapr(
    const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* i1, const ptrdiff_t* i2)
{
    ssyswapr_(uplo, In(n), a, In(i1), In(i2));
}
//=============================================================================
void
nlsmex_ssytrd(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
    float* e, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ssytrd_(uplo, In(n), a, In(lda), d, e, tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_ssytrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* ipiv,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ssytrf_(uplo, In(n), a, In(lda), InOutArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_ssytri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, ptrdiff_t* info)
{
    ssytri_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_ssytri2(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ssytri2_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_ssytri2x(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, float* work, const ptrdiff_t* nb, ptrdiff_t* info)
{
    ssytri2x_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(nb), Out(info));
}
//=============================================================================
void
nlsmex_ssytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    ssytrs_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ssytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
    ptrdiff_t* info)
{
    ssytrs2_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_stbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const float* ab, const ptrdiff_t* ldab, float* rcond, float* work,
    ptrdiff_t* iwork, ptrdiff_t* info)
{
    stbcon_(
        norm, uplo, diag, In(n), In(kd), ab, In(ldab), rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_stbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab,
    const float* b, const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr,
    float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    stbrfs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), x, In(ldx), ferr,
        berr, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_stbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab, float* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    stbtrs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_stfsm(const char* transr, const char* side, const char* uplo, const char* trans,
    const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha, const float* a,
    float* b, const ptrdiff_t* ldb)
{
    stfsm_(transr, side, uplo, trans, diag, In(m), In(n), alpha, a, b, In(ldb));
}
//=============================================================================
void
nlsmex_stftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n, float* a,
    ptrdiff_t* info)
{
    stftri_(transr, uplo, diag, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_stfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf, float* ap,
    ptrdiff_t* info)
{
    stfttp_(transr, uplo, In(n), arf, ap, Out(info));
}
//=============================================================================
void
nlsmex_stfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf, float* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    stfttr_(transr, uplo, In(n), arf, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_stgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
    const float* s, const ptrdiff_t* lds, const float* p, const ptrdiff_t* ldp, float* vl,
    const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
    float* work, ptrdiff_t* info)
{
    stgevc_(side, howmny, InArray(select, *n, isOption(howmny, 'S')), In(n), s, In(lds), p, In(ldp),
        vl, In(ldvl), vr, In(ldvr), In(mm), Out(m), work, Out(info));
}
//=============================================================================
void
nlsmex_stgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* q, const ptrdiff_t* ldq, float* z,
    const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, float* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    stgexc_(In(wantq), In(wantz), In(n), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        InOutArray(ifst, 1), InOutArray(ilst, 1), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_stgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
    const ptrdiff_t* select, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, float* alphar, float* alphai, float* beta, float* q, const ptrdiff_t* ldq,
    float* z, const ptrdiff_t* ldz, ptrdiff_t* m, float* pl, float* pr, float* dif, float* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    stgsen_(In(ijob), In(wantq), In(wantz), InArray(select, *n, true), In(n), a, In(lda), b,
        In(ldb), alphar, alphai, beta, q, In(ldq), z, In(ldz), Out(m), pl, pr, dif, work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_stgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
    const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, float* a,
    const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* tola, float* tolb, float* alpha,
    float* beta, float* u, const ptrdiff_t* ldu, float* v, const ptrdiff_t* ldv, float* q,
    const ptrdiff_t* ldq, float* work, ptrdiff_t* ncycle, ptrdiff_t* info)
{
    stgsja_(jobu, jobv, jobq, In(m), In(p), In(n), In(k), In(l), a, In(lda), b, In(ldb), tola, tolb,
        alpha, beta, u, In(ldu), v, In(ldv), q, In(ldq), work, Out(ncycle), Out(info));
}
//=============================================================================
void
nlsmex_stpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const float* ap, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    stpcon_(norm, uplo, diag, In(n), ap, rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_stpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const float* v,
    const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* a, const ptrdiff_t* lda,
    float* b, const ptrdiff_t* ldb, float* work, ptrdiff_t* info)
{
    stpmqrt_(side, trans, In(m), In(n), In(k), In(l), In(nb), v, In(ldv), t, In(ldt), a, In(lda), b,
        In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_stpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
    const ptrdiff_t* ldb, float* t, const ptrdiff_t* ldt, ptrdiff_t* info)
{
    stpqrt2_(In(m), In(n), a, In(lda), b, In(ldb), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_stprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const float* ap, const float* b, const ptrdiff_t* ldb, const float* x,
    const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    stprfs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), x, In(ldx), ferr, berr, work,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_stptri(const char* uplo, const char* diag, const ptrdiff_t* n, float* ap, ptrdiff_t* info)
{
    stptri_(uplo, diag, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_stptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const float* ap, float* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    stptrs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_stpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* ap, float* arf,
    ptrdiff_t* info)
{
    stpttf_(transr, uplo, In(n), ap, arf, Out(info));
}
//=============================================================================
void
nlsmex_stpttr(const char* uplo, const ptrdiff_t* n, const float* ap, float* a, const ptrdiff_t* lda,
    ptrdiff_t* info)
{
    stpttr_(uplo, In(n), ap, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_strcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const float* a, const ptrdiff_t* lda, float* rcond, float* work, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    strcon_(norm, uplo, diag, In(n), a, In(lda), rcond, work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_strevc(const char* side, const char* howmny, ptrdiff_t* select, const ptrdiff_t* n,
    const float* t, const ptrdiff_t* ldt, float* vl, const ptrdiff_t* ldvl, float* vr,
    const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, float* work, ptrdiff_t* info)
{
    strevc_(side, howmny, InOutArray(select, *n, isOption(howmny, 'S')), In(n), t, In(ldt), vl,
        In(ldvl), vr, In(ldvr), In(mm), Out(m), work, Out(info));
}
//=============================================================================
void
nlsmex_strexc(const char* compq, const ptrdiff_t* n, float* t, const ptrdiff_t* ldt, float* q,
    const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, float* work, ptrdiff_t* info)
{
    strexc_(compq, In(n), t, In(ldt), q, In(ldq), InOutArray(ifst, 1), InOutArray(ilst, 1), work,
        Out(info));
}
//=============================================================================
void
nlsmex_strrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const float* a, const ptrdiff_t* lda, const float* b,
    const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
    float* work, ptrdiff_t* iwork, ptrdiff_t* info)
{
    strrfs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), x, In(ldx), ferr, berr,
        work, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_strsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
    float* t, const ptrdiff_t* ldt, float* q, const ptrdiff_t* ldq, float* wr, float* wi,
    ptrdiff_t* m, float* s, float* sep, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    strsen_(job, compq, InArray(select, *n, true), In(n), t, In(ldt), q, In(ldq), wr, wi, Out(m), s,
        sep, work, In(lwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_strsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
    const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* b, const ptrdiff_t* ldb,
    float* c, const ptrdiff_t* ldc, float* scale, ptrdiff_t* info)
{
    strsyl_(
        trana, tranb, In(isgn), In(m), In(n), a, In(lda), b, In(ldb), c, In(ldc), scale, Out(info));
}
//=============================================================================
void
nlsmex_strtri(const char* uplo, const char* diag, const ptrdiff_t* n, float* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    strtri_(uplo, diag, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_strtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    strtrs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_strttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* a,
    const ptrdiff_t* lda, float* arf, ptrdiff_t* info)
{
    strttf_(transr, uplo, In(n), a, In(lda), arf, Out(info));
}
//=============================================================================
void
nlsmex_strttp(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* ap,
    ptrdiff_t* info)
{
    strttp_(uplo, In(n), a, In(lda), ap, Out(info));
}
//=============================================================================
void
nlsmex_stzrzf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* tau,
    float* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    stzrzf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
    const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q, double* theta,
    double* phi, double* u1, const ptrdiff_t* ldu1, double* u2, const ptrdiff_t* ldu2, double* v1t,
    const ptrdiff_t* ldv1t, double* v2t, const ptrdiff_t* ldv2t, double* b11d, double* b11e,
    double* b12d, double* b12e, double* b21d, double* b21e, double* b22d, double* b22e,
    double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* info)
{
    zbbcsd_(jobu1, jobu2, jobv1t, jobv2t, trans, In(m), In(p), In(q), theta, phi, u1, In(ldu1), u2,
        In(ldu2), v1t, In(ldv1t), v2t, In(ldv2t), b11d, b11e, b12d, b12e, b21d, b21e, b22d, b22e,
        rwork, In(lrwork), Out(info));
}
//=============================================================================
void
nlsmex_zbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
    const ptrdiff_t* ncc, double* d, double* e, double* vt, const ptrdiff_t* ldvt, double* u,
    const ptrdiff_t* ldu, double* c, const ptrdiff_t* ldc, double* work, ptrdiff_t* info)
{
    zbdsqr_(uplo, In(n), In(ncvt), In(nru), In(ncc), d, e, vt, In(ldvt), u, In(ldu), c, In(ldc),
        work, Out(info));
}
//=============================================================================
void
nlsmex_zcgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* work,
    float* swork, double* rwork, ptrdiff_t* iter, ptrdiff_t* info)
{
    zcgesv_(In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), x, In(ldx), work, swork,
        rwork, Out(iter), Out(info));
}
//=============================================================================
void
nlsmex_zcposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
    double* work, float* swork, double* rwork, ptrdiff_t* iter, ptrdiff_t* info)
{
    zcposv_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), x, In(ldx), work, swork, rwork,
        Out(iter), Out(info));
}
//=============================================================================
void
nlsmex_zgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
    const ptrdiff_t* kl, const ptrdiff_t* ku, double* ab, const ptrdiff_t* ldab, double* d,
    double* e, double* q, const ptrdiff_t* ldq, double* pt, const ptrdiff_t* ldpt, double* c,
    const ptrdiff_t* ldc, double* work, double* rwork, ptrdiff_t* info)
{
    zgbbrd_(vect, In(m), In(n), In(ncc), In(kl), In(ku), ab, In(ldab), d, e, q, In(ldq), pt,
        In(ldpt), c, In(ldc), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* anorm, double* rcond,
    double* work, double* rwork, ptrdiff_t* info)
{
    zgbcon_(norm, In(n), In(kl), In(ku), ab, In(ldab), InArray(ipiv, *n), anorm, rcond, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_zgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd, double* colcnd,
    double* amax, ptrdiff_t* info)
{
    zgbequ_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_zgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd, double* colcnd,
    double* amax, ptrdiff_t* info)
{
    zgbequb_(In(m), In(n), In(kl), In(ku), ab, In(ldab), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_zgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab, const double* afb,
    const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zgbrfs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb), InArray(ipiv, *n),
        b, In(ldb), x, In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku, const ptrdiff_t* nrhs,
    double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    zgbsv_(
        In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
    const ptrdiff_t* ku, const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb,
    const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, double* r, double* c, double* b,
    const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond, double* ferr,
    double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zgbsvx_(fact, trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), afb, In(ldafb),
        InOutArray(ipiv, *n), equed, r, c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_zgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    zgbtrf_(
        In(m), In(n), In(kl), In(ku), ab, In(ldab), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_zgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
    const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zgbtrs_(trans, In(n), In(kl), In(ku), In(nrhs), ab, In(ldab), InArray(ipiv, *n), b, In(ldb),
        Out(info));
}
//=============================================================================
void
nlsmex_zgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const double* scale, const ptrdiff_t* m, double* v, const ptrdiff_t* ldv,
    ptrdiff_t* info)
{
    zgebak_(job, side, In(n), In(ilo), In(ihi), scale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_zgebal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* ilo,
    ptrdiff_t* ihi, double* scale, ptrdiff_t* info)
{
    zgebal_(job, In(n), a, In(lda), Out(ilo), Out(ihi), scale, Out(info));
}
//=============================================================================
void
nlsmex_zgebrd(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* d,
    double* e, double* tauq, double* taup, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgebrd_(In(m), In(n), a, In(lda), d, e, tauq, taup, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgecon(const char* norm, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const double* anorm, double* rcond, double* work, double* rwork, ptrdiff_t* info)
{
    zgecon_(norm, In(n), a, In(lda), anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info)
{
    zgeequ_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_zgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info)
{
    zgeequb_(In(m), In(n), a, In(lda), r, c, rowcnd, colcnd, amax, Out(info));
}
//=============================================================================
void
nlsmex_zgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* w, double* vs, const ptrdiff_t* ldvs,
    double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    zgees_(jobvs, sort, Select<double, 1>(select), In(n), a, In(lda), Out(sdim), w, vs, In(ldvs),
        work, In(lwork), rwork, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_zgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* w, double* vs,
    const ptrdiff_t* ldvs, double* rconde, double* rcondv, double* work, const ptrdiff_t* lwork,
    double* rwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    zgeesx_(jobvs, sort, Select<double, 1>(select), sense, In(n), a, In(lda), Out(sdim), w, vs,
        In(ldvs), rconde, rcondv, work, In(lwork), rwork, Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_zgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* w, double* vl, const ptrdiff_t* ldvl, double* vr,
    const ptrdiff_t* ldvr, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info)
{
    zgeev_(jobvl, jobvr, In(n), a, In(lda), w, vl, In(ldvl), vr, In(ldvr), work, In(lwork), rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_zgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* w, double* vl,
    const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi,
    double* scale, double* abnrm, double* rconde, double* rcondv, double* work,
    const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info)
{
    zgeevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), w, vl, In(ldvl), vr, In(ldvr), Out(ilo),
        Out(ihi), scale, abnrm, rconde, rcondv, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
    const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgehrd_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgelq2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, ptrdiff_t* info)
{
    zgelq2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_zgelqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgelqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgels_(trans, In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
    ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    zgelsd_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        rwork, Work(iwork, 107 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_zgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
    ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info)
{
    zgelss_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), s, rcond, Out(rank), work, In(lwork),
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const double* rcond,
    ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info)
{
    zgelsy_(In(m), In(n), In(nrhs), a, In(lda), b, In(ldb), InOutArray(jpvt, *n), rcond, Out(rank),
        work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* nb, const double* v, const ptrdiff_t* ldv, const double* t,
    const ptrdiff_t* ldt, double* c, const ptrdiff_t* ldc, double* work, ptrdiff_t* info)
{
    zgemqrt_(side, trans, In(m), In(n), In(k), In(nb), v, In(ldv), t, In(ldt), c, In(ldc), work,
        Out(info));
}
//=============================================================================
void
nlsmex_zgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgeqlf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* jpvt, double* tau, double* work, const ptrdiff_t* lwork, double* rwork,
    ptrdiff_t* info)
{
    zgeqp3_(In(m), In(n), a, In(lda), InOutArray(jpvt, *n), tau, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, ptrdiff_t* info)
{
    zgeqr2_(In(m), In(n), a, In(lda), tau, work, Out(info));
}
//=============================================================================
void
nlsmex_zgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgeqrf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgeqrfp_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, double* a,
    const ptrdiff_t* lda, double* t, const ptrdiff_t* ldt, double* work, ptrdiff_t* info)
{
    zgeqrt_(In(m), In(n), In(nb), a, In(lda), t, In(ldt), work, Out(info));
}
//=============================================================================
void
nlsmex_zgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    zgeqrt2_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_zgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* t,
    const ptrdiff_t* ldt, ptrdiff_t* info)
{
    zgeqrt3_(In(m), In(n), a, In(lda), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_zgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zgerfs_(trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgerqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgerqf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
    const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork,
    ptrdiff_t* info)
{
    zgesdd_(jobz, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork), rwork,
        Work(iwork, 8 * std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_zgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zgesv_(In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
    const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info)
{
    zgesvd_(jobu, jobvt, In(m), In(n), a, In(lda), s, u, In(ldu), vt, In(ldvt), work, In(lwork),
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const char* equed, double* r, double* c, double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work, double* rwork,
    ptrdiff_t* info)
{
    zgesvx_(fact, trans, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), equed, r,
        c, b, In(ldb), x, In(ldx), rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgetf2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    zgetf2_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_zgetrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, ptrdiff_t* info)
{
    zgetrf_(In(m), In(n), a, In(lda), InOutArray(ipiv, std::min(*m, *n)), Out(info));
}
//=============================================================================
void
nlsmex_zgetri(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgetri_(In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zgetrs_(trans, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, const double* lscale, const double* rscale, const ptrdiff_t* m, double* v,
    const ptrdiff_t* ldv, ptrdiff_t* info)
{
    zggbak_(job, side, In(n), In(ilo), In(ihi), lscale, rscale, In(m), v, In(ldv), Out(info));
}
//=============================================================================
void
nlsmex_zggbal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
    double* work, ptrdiff_t* info)
{
    zggbal_(
        job, In(n), a, In(lda), b, In(ldb), Out(ilo), Out(ihi), lscale, rscale, work, Out(info));
}
//=============================================================================
void
nlsmex_zgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    ptrdiff_t* sdim, double* alpha, double* beta, double* vsl, const ptrdiff_t* ldvsl, double* vsr,
    const ptrdiff_t* ldvsr, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* bwork,
    ptrdiff_t* info)
{
    zgges_(jobvsl, jobvsr, sort, Select<double, 2>(selctg), In(n), a, In(lda), b, In(ldb),
        Out(sdim), alpha, beta, vsl, In(ldvsl), vsr, In(ldvsr), work, In(lwork), rwork,
        Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_zggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
    const char* sense, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* sdim, double* alpha, double* beta, double* vsl,
    const ptrdiff_t* ldvsl, double* vsr, const ptrdiff_t* ldvsr, double* rconde, double* rcondv,
    double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
    ptrdiff_t* bwork, ptrdiff_t* info)
{
    zggesx_(jobvsl, jobvsr, sort, Select<double, 2>(selctg), sense, In(n), a, In(lda), b, In(ldb),
        Out(sdim), alpha, beta, vsl, In(ldvsl), vsr, In(ldvsr), rconde, rcondv, work, In(lwork),
        rwork, Work(iwork, *liwork), In(liwork), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_zggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* alpha, double* beta, double* vl,
    const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, double* work, const ptrdiff_t* lwork,
    double* rwork, ptrdiff_t* info)
{
    zggev_(jobvl, jobvr, In(n), a, In(lda), b, In(ldb), alpha, beta, vl, In(ldvl), vr, In(ldvr),
        work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    double* alpha, double* beta, double* vl, const ptrdiff_t* ldvl, double* vr,
    const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
    double* abnrm, double* bbnrm, double* rconde, double* rcondv, double* work,
    const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info)
{
    zggevx_(balanc, jobvl, jobvr, sense, In(n), a, In(lda), b, In(ldb), alpha, beta, vl, In(ldvl),
        vr, In(ldvr), Out(ilo), Out(ihi), lscale, rscale, abnrm, bbnrm, rconde, rcondv, work,
        In(lwork), rwork, Work(nullptr, *n + 6), Work(nullptr, *n), Out(info));
}
//=============================================================================
void
nlsmex_zggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* d, double* x, double* y,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zggglm_(In(n), In(m), In(p), a, In(lda), b, In(ldb), d, x, y, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    double* q, const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, ptrdiff_t* info)
{
    zgghrd_(compq, compz, In(n), In(ilo), In(ihi), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        Out(info));
}
//=============================================================================
void
nlsmex_zgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* c, double* d, double* x,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zgglse_(In(m), In(n), In(p), a, In(lda), b, In(ldb), c, d, x, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
    const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zggqrf_(In(n), In(m), In(p), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zggrqf_(In(m), In(p), In(n), a, In(lda), taua, b, In(ldb), taub, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zgtcon(const char* norm, const ptrdiff_t* n, const double* dl, const double* d,
    const double* du, const double* du2, const ptrdiff_t* ipiv, double* anorm, double* rcond,
    double* work, ptrdiff_t* info)
{
    zgtcon_(norm, In(n), dl, d, du, du2, InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_zgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
    const double* d, const double* du, const double* dlf, const double* df, const double* duf,
    const double* du2, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zgtrfs_(trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* dl, double* d, double* du,
    double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zgtsv_(In(n), In(nrhs), dl, d, du, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* dl, const double* d, const double* du, double* dlf, double* df, double* duf,
    double* du2, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work, double* rwork,
    ptrdiff_t* info)
{
    zgtsvx_(fact, trans, In(n), In(nrhs), dl, d, du, dlf, df, duf, du2, InOutArray(ipiv, *n), b,
        In(ldb), x, In(ldx), rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zgttrf(const ptrdiff_t* n, double* dl, double* d, double* du, double* du2, ptrdiff_t* ipiv,
    ptrdiff_t* info)
{
    zgttrf_(In(n), dl, d, du, du2, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_zgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
    const double* d, const double* du, const double* du2, const ptrdiff_t* ipiv, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zgttrs_(trans, In(n), In(nrhs), dl, d, du, du2, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zhbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
    double* rwork, ptrdiff_t* info)
{
    zhbev_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
    const ptrdiff_t* lwork, double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zhbevd_(jobz, uplo, In(n), In(kd), ab, In(ldab), w, z, In(ldz), work, In(lwork), rwork,
        In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zhbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* kd, double* ab, const ptrdiff_t* ldab, double* q, const ptrdiff_t* ldq,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* iwork,
    ptrdiff_t* ifail, ptrdiff_t* info)
{
    zhbevx_(jobz, range, uplo, In(n), In(kd), ab, In(ldab), q, In(ldq), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_zhbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, const double* bb, const ptrdiff_t* ldbb,
    double* x, const ptrdiff_t* ldx, double* work, double* rwork, ptrdiff_t* info)
{
    zhbgst_(vect, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), x, In(ldx), work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_zhbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
    double* w, double* z, const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* info)
{
    zhbgv_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
    const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
    double* w, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zhbgvd_(jobz, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), w, z, In(ldz), work,
        In(lwork), rwork, In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zhbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
    const ptrdiff_t* ka, const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb,
    const ptrdiff_t* ldbb, double* q, const ptrdiff_t* ldq, double* vl, double* vu,
    const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
    const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail,
    ptrdiff_t* info)
{
    zhbgvx_(jobz, range, uplo, In(n), In(ka), In(kb), ab, In(ldab), bb, In(ldbb), q, In(ldq), vl,
        vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz), work, rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_zhbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    double* ab, const ptrdiff_t* ldab, double* d, double* e, double* q, const ptrdiff_t* ldq,
    double* work, ptrdiff_t* info)
{
    zhbtrd_(vect, uplo, In(n), In(kd), ab, In(ldab), d, e, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_zhecon(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* anorm, double* rcond, double* work, ptrdiff_t* info)
{
    zhecon_(uplo, In(n), a, In(lda), InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_zheequb(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* s, double* scond, double* amax, double* work, ptrdiff_t* info)
{
    zheequb_(uplo, In(n), a, In(lda), s, scond, amax, work, Out(info));
}
//=============================================================================
void
nlsmex_zheev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, double* rwork,
    ptrdiff_t* info)
{
    zheev_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zheevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, double* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zheevd_(jobz, uplo, In(n), a, In(lda), w, work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zheevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz,
    double* work, const ptrdiff_t* lwork, double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zheevr_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz),
        InOutArray(
            isuppz, 2 * (isOption(range, 'I') ? *iu - *il + 1 : *n), isOption(jobz, 'V'), 2 * *n),
        work, In(lwork), rwork, In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zheevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
    double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work,
    const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    zheevx_(jobz, range, uplo, In(n), a, In(lda), vl, vu, In(il), In(iu), abstol, Out(m), w, z,
        In(ldz), work, In(lwork), rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_zhegst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, const double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zhegst_(In(itype), uplo, In(n), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zhegv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
    const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info)
{
    zhegv_(
        In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhegvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
    const ptrdiff_t* lwork, double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zhegvd_(In(itype), jobz, uplo, In(n), a, In(lda), b, In(ldb), w, work, In(lwork), rwork,
        In(lrwork), Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zhegvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork,
    ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    zhegvx_(In(itype), jobz, range, uplo, In(n), a, In(lda), b, In(ldb), vl, vu, In(il), In(iu),
        abstol, Out(m), w, z, In(ldz), work, In(lwork), rwork, Work(nullptr, 5 * *n),
        InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_zherfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zherfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhesv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zhesv_(uplo, In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_zhesvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
    double* ferr, double* berr, double* work, const ptrdiff_t* lwork, double* rwork,
    ptrdiff_t* info)
{
    zhesvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zheswapr(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* i1, const ptrdiff_t* i2)
{
    zheswapr_(uplo, In(n), a, In(i1), In(i2));
}
//=============================================================================
void
nlsmex_zhetrd(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* d,
    double* e, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zhetrd_(uplo, In(n), a, In(lda), d, e, tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zhetrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zhetrf_(uplo, In(n), a, In(lda), InOutArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zhetri(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, ptrdiff_t* info)
{
    zhetri_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_zhetri2(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zhetri2_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zhetri2x(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, const ptrdiff_t* nb, ptrdiff_t* info)
{
    zhetri2x_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(nb), Out(info));
}
//=============================================================================
void
nlsmex_zhetrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zhetrs_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zhetrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
    ptrdiff_t* info)
{
    zhetrs2_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_zhfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
    const ptrdiff_t* k, double* alpha, const double* a, const ptrdiff_t* lda, double* beta,
    double* c)
{
    zhfrk_(transr, uplo, trans, In(n), In(k), alpha, a, In(lda), beta, c);
}
//=============================================================================
void
nlsmex_zhgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* t,
    const ptrdiff_t* ldt, double* alpha, double* beta, double* q, const ptrdiff_t* ldq, double* z,
    const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info)
{
    zhgeqz_(job, compq, compz, In(n), In(ilo), In(ihi), h, In(ldh), t, In(ldt), alpha, beta, q,
        In(ldq), z, In(ldz), work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhpcon(const char* uplo, const ptrdiff_t* n, const double* ap, const ptrdiff_t* ipiv,
    double* anorm, double* rcond, double* work, ptrdiff_t* info)
{
    zhpcon_(uplo, In(n), ap, InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_zhpev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
    double* z, const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* info)
{
    zhpev_(jobz, uplo, In(n), ap, w, z, In(ldz), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhpevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
    double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zhpevd_(jobz, uplo, In(n), ap, w, z, In(ldz), work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zhpevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n, double* ap,
    double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m,
    double* w, double* z, const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* iwork,
    ptrdiff_t* ifail, ptrdiff_t* info)
{
    zhpevx_(jobz, range, uplo, In(n), ap, vl, vu, In(il), In(iu), abstol, Out(m), w, z, In(ldz),
        work, rwork, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')), Out(info));
}
//=============================================================================
void
nlsmex_zhpgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* ap,
    const double* bp, ptrdiff_t* info)
{
    zhpgst_(In(itype), uplo, In(n), ap, bp, Out(info));
}
//=============================================================================
void
nlsmex_zhpgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work, double* rwork,
    ptrdiff_t* info)
{
    zhpgv_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhpgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
    double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work,
    const ptrdiff_t* lwork, double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
    const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zhpgvd_(In(itype), jobz, uplo, In(n), ap, bp, w, z, In(ldz), work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zhpgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
    const ptrdiff_t* n, double* ap, double* bp, double* vl, double* vu, const ptrdiff_t* il,
    const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz,
    double* work, double* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info)
{
    zhpgvx_(In(itype), jobz, range, uplo, In(n), ap, bp, vl, vu, In(il), In(iu), abstol, Out(m), w,
        z, In(ldz), work, rwork, Work(nullptr, 5 * *n), InOutArray(ifail, *n, isOption(jobz, 'V')),
        Out(info));
}
//=============================================================================
void
nlsmex_zhprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const double* afp, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zhprfs_(uplo, In(n), In(nrhs), ap, afp, InArray(ipiv, *n), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhpsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap,
    ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zhpsv_(uplo, In(n), In(nrhs), ap, InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zhpsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* ap, double* afp, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
    double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
    double* rwork, ptrdiff_t* info)
{
    zhpsvx_(fact, uplo, In(n), In(nrhs), ap, afp, InOutArray(ipiv, *n), b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zhptrd(const char* uplo, const ptrdiff_t* n, double* ap, double* d, double* e, double* tau,
    ptrdiff_t* info)
{
    zhptrd_(uplo, In(n), ap, d, e, tau, Out(info));
}
//=============================================================================
void
nlsmex_zhptrf(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    zhptrf_(uplo, In(n), ap, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_zhptri(const char* uplo, const ptrdiff_t* n, double* ap, const ptrdiff_t* ipiv, double* work,
    ptrdiff_t* info)
{
    zhptri_(uplo, In(n), ap, InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_zhptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zhptrs_(uplo, In(n), In(nrhs), ap, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zhseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
    const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* w, double* z,
    const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zhseqr_(
        job, compz, In(n), In(ilo), In(ihi), h, In(ldh), w, z, In(ldz), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zlacgv(const ptrdiff_t* n, double* x, const ptrdiff_t* incx)
{
    zlacgv_(In(n), x, In(incx));
}
//=============================================================================
void
nlsmex_zlacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb)
{
    zlacpy_(uplo, In(m), In(n), a, In(lda), b, In(ldb));
}
//=============================================================================
void
nlsmex_zlag2c(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    float* sa, const ptrdiff_t* ldsa, ptrdiff_t* info)
{
    zlag2c_(In(m), In(n), a, In(lda), sa, In(ldsa), Out(info));
}
//=============================================================================
double
nlsmex_zlange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* work)
{
    return zlange_(norm, In(m), In(n), a, In(lda), work);
}
//=============================================================================
double
nlsmex_zlanhe(const char* norm, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* work)
{
    return zlanhe_(norm, uplo, In(n), a, In(lda), work);
}
//=============================================================================
double
nlsmex_zlansy(const char* norm, const char* uplo, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* work)
{
    return zlansy_(norm, uplo, In(n), a, In(lda), work);
}
//=============================================================================
double
nlsmex_zlantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* work)
{
    return zlantr_(norm, uplo, diag, In(m), In(n), a, In(lda), work);
}
//=============================================================================
void
nlsmex_zlarfb(const char* side, const char* trans, const char* direct, const char* storev,
    const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const double* v,
    const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* c, const ptrdiff_t* ldc,
    double* work, const ptrdiff_t* ldwork)
{
    zlarfb_(side, trans, direct, storev, In(m), In(n), In(k), v, In(ldv), t, In(ldt), c, In(ldc),
        work, In(ldwork));
}
//=============================================================================
void
nlsmex_zlarfg(const ptrdiff_t* n, double* alpha, double* x, const ptrdiff_t* incx, double* tau)
{
    zlarfg_(In(n), alpha, x, In(incx), tau);
}
//=============================================================================
void
nlsmex_zlarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
    const double* v, const ptrdiff_t* ldv, const double* tau, double* t, const ptrdiff_t* ldt)
{
    zlarft_(direct, storev, In(n), In(k), v, In(ldv), tau, t, In(ldt));
}
//=============================================================================
void
nlsmex_zlarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const double* v,
    double* tau, double* c, const ptrdiff_t* ldc, double* work)
{
    zlarfx_(side, In(m), In(n), v, tau, c, In(ldc), work);
}
//=============================================================================
void
nlsmex_zlaset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha, double* beta,
    double* a, const ptrdiff_t* lda)
{
    zlaset_(uplo, In(m), In(n), alpha, beta, a, In(lda));
}
//=============================================================================
void
nlsmex_zlaswp(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
    const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx)
{
    zlaswp_(In(n), a, In(lda), In(k1), In(k2), InArray(ipiv, *k1 + (*k2 - *k1) * std::abs(*incx)),
        In(incx));
}
//=============================================================================
void
nlsmex_zlauum(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    zlauum_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_zpbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
    const ptrdiff_t* ldab, double* anorm, double* rcond, double* work, double* rwork,
    ptrdiff_t* info)
{
    zpbcon_(uplo, In(n), In(kd), ab, In(ldab), anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zpbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
    const ptrdiff_t* ldab, double* s, double* scond, double* amax, ptrdiff_t* info)
{
    zpbequ_(uplo, In(n), In(kd), ab, In(ldab), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_zpbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    const double* ab, const ptrdiff_t* ldab, const double* afb, const ptrdiff_t* ldafb,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zpbrfs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), b, In(ldb), x, In(ldx),
        ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zpbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, double* bb,
    const ptrdiff_t* ldbb, ptrdiff_t* info)
{
    zpbstf_(uplo, In(n), In(kb), bb, In(ldbb), Out(info));
}
//=============================================================================
void
nlsmex_zpbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zpbsv_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zpbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
    const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb, const ptrdiff_t* ldafb,
    const char* equed, double* s, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
    double* rcond, double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zpbsvx_(fact, uplo, In(n), In(kd), In(nrhs), ab, In(ldab), afb, In(ldafb), equed, s, b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zpbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, double* ab,
    const ptrdiff_t* ldab, ptrdiff_t* info)
{
    zpbtrf_(uplo, In(n), In(kd), ab, In(ldab), Out(info));
}
//=============================================================================
void
nlsmex_zpbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
    double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zpbtrs_(uplo, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zpftrf(const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info)
{
    zpftrf_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_zpftri(const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info)
{
    zpftri_(transr, uplo, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_zpftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* a, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zpftrs_(transr, uplo, In(n), In(nrhs), a, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zpocon(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const double* anorm, double* rcond, double* work, double* rwork, ptrdiff_t* info)
{
    zpocon_(uplo, In(n), a, In(lda), anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zpoequ(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s, double* scond,
    double* amax, ptrdiff_t* info)
{
    zpoequ_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_zpoequb(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s, double* scond,
    double* amax, ptrdiff_t* info)
{
    zpoequb_(In(n), a, In(lda), s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_zporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const double* b,
    const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work,
    double* rwork, ptrdiff_t* info)
{
    zporfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zposv_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, const char* equed,
    double* s, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
    double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zposvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), equed, s, b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zpotrf(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    zpotrf_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_zpotri(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    zpotri_(uplo, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_zpotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zpotrs_(uplo, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zppcon(const char* uplo, const ptrdiff_t* n, const double* ap, double* anorm, double* rcond,
    double* work, double* rwork, ptrdiff_t* info)
{
    zppcon_(uplo, In(n), ap, anorm, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zppequ(const char* uplo, const ptrdiff_t* n, const double* ap, double* s, double* scond,
    double* amax, ptrdiff_t* info)
{
    zppequ_(uplo, In(n), ap, s, scond, amax, Out(info));
}
//=============================================================================
void
nlsmex_zpprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const double* afp, const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
    double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zpprfs_(
        uplo, In(n), In(nrhs), ap, afp, b, In(ldb), x, In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zppsv_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    double* ap, double* afp, const char* equed, double* s, double* b, const ptrdiff_t* ldb,
    double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
    double* rwork, ptrdiff_t* info)
{
    zppsvx_(fact, uplo, In(n), In(nrhs), ap, afp, equed, s, b, In(ldb), x, In(ldx), rcond, ferr,
        berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zpptrf(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info)
{
    zpptrf_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_zpptri(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info)
{
    zpptri_(uplo, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_zpptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zpptrs_(uplo, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zpstrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* piv,
    ptrdiff_t* rank, double* tol, double* work, ptrdiff_t* info)
{
    zpstrf_(uplo, In(n), a, In(lda), InOutArray(piv, *n), Out(rank), tol, work, Out(info));
}
//=============================================================================
void
nlsmex_zptcon(const ptrdiff_t* n, const double* d, const double* e, double* anorm, double* rcond,
    double* work, ptrdiff_t* info)
{
    zptcon_(In(n), d, e, anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_zpteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, ptrdiff_t* info)
{
    zpteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_zptrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
    const double* e, const double* df, const double* ef, const double* b, const ptrdiff_t* ldb,
    double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork,
    ptrdiff_t* info)
{
    zptrfs_(uplo, In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), ferr, berr, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_zptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* d, double* e, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zptsv_(In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
    const double* e, double* df, double* ef, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work, double* rwork,
    ptrdiff_t* info)
{
    zptsvx_(fact, In(n), In(nrhs), d, e, df, ef, b, In(ldb), x, In(ldx), rcond, ferr, berr, work,
        rwork, Out(info));
}
//=============================================================================
void
nlsmex_zpttrf(const ptrdiff_t* n, double* d, double* e, ptrdiff_t* info)
{
    zpttrf_(In(n), d, e, Out(info));
}
//=============================================================================
void
nlsmex_zpttrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
    const double* e, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zpttrs_(uplo, In(n), In(nrhs), d, e, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zspcon(const char* uplo, const ptrdiff_t* n, const double* ap, const ptrdiff_t* ipiv,
    double* anorm, double* rcond, double* work, ptrdiff_t* info)
{
    zspcon_(uplo, In(n), ap, InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_zsprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const double* afp, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zsprfs_(uplo, In(n), In(nrhs), ap, afp, InArray(ipiv, *n), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap,
    ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zspsv_(uplo, In(n), In(nrhs), ap, InOutArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* ap, double* afp, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
    double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
    double* rwork, ptrdiff_t* info)
{
    zspsvx_(fact, uplo, In(n), In(nrhs), ap, afp, InOutArray(ipiv, *n), b, In(ldb), x, In(ldx),
        rcond, ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zsptrf(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* ipiv, ptrdiff_t* info)
{
    zsptrf_(uplo, In(n), ap, InOutArray(ipiv, *n), Out(info));
}
//=============================================================================
void
nlsmex_zsptri(const char* uplo, const ptrdiff_t* n, double* ap, const ptrdiff_t* ipiv, double* work,
    ptrdiff_t* info)
{
    zsptri_(uplo, In(n), ap, InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_zsptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
    const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zsptrs_(uplo, In(n), In(nrhs), ap, InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zstedc(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork,
    const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    zstedc_(compz, In(n), d, e, z, In(ldz), work, In(lwork), rwork, In(lrwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_zsteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
    const ptrdiff_t* ldz, double* work, ptrdiff_t* info)
{
    zsteqr_(compz, In(n), d, e, z, In(ldz), work, Out(info));
}
//=============================================================================
void
nlsmex_zsycon(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* anorm, double* rcond, double* work, ptrdiff_t* info)
{
    zsycon_(uplo, In(n), a, In(lda), InArray(ipiv, *n), anorm, rcond, work, Out(info));
}
//=============================================================================
void
nlsmex_zsyequb(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* s, double* scond, double* amax, double* work, ptrdiff_t* info)
{
    zsyequb_(uplo, In(n), a, In(lda), s, scond, amax, work, Out(info));
}
//=============================================================================
void
nlsmex_zsyr(const char* uplo, const ptrdiff_t* n, double* alpha, const double* x,
    const ptrdiff_t* incx, double* a, const ptrdiff_t* lda)
{
    zsyr_(uplo, In(n), alpha, x, In(incx), a, In(lda));
}
//=============================================================================
void
nlsmex_zsyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    zsyrfs_(uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InArray(ipiv, *n), b, In(ldb), x,
        In(ldx), ferr, berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_zsysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zsysv_(uplo, In(n), In(nrhs), a, In(lda), InOutArray(ipiv, *n), b, In(ldb), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_zsysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
    const double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
    const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
    double* ferr, double* berr, double* work, const ptrdiff_t* lwork, double* rwork,
    ptrdiff_t* info)
{
    zsysvx_(fact, uplo, In(n), In(nrhs), a, In(lda), af, In(ldaf), InOutArray(ipiv, *n), b, In(ldb),
        x, In(ldx), rcond, ferr, berr, work, In(lwork), rwork, Out(info));
}
//=============================================================================
void
nlsmex_zsyswapr(
    const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* i1, const ptrdiff_t* i2)
{
    zsyswapr_(uplo, In(n), a, In(i1), In(i2));
}
//=============================================================================
void
nlsmex_zsytrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zsytrf_(uplo, In(n), a, In(lda), InOutArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zsytri(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, ptrdiff_t* info)
{
    zsytri_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, Out(info));
}
//=============================================================================
void
nlsmex_zsytri2(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zsytri2_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zsytri2x(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const ptrdiff_t* ipiv, double* work, const ptrdiff_t* nb, ptrdiff_t* info)
{
    zsytri2x_(uplo, In(n), a, In(lda), InArray(ipiv, *n), work, In(nb), Out(info));
}
//=============================================================================
void
nlsmex_zsytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    zsytrs_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_zsytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
    const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
    ptrdiff_t* info)
{
    zsytrs2_(uplo, In(n), In(nrhs), a, In(lda), InArray(ipiv, *n), b, In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_ztbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const double* ab, const ptrdiff_t* ldab, double* rcond, double* work,
    double* rwork, ptrdiff_t* info)
{
    ztbcon_(norm, uplo, diag, In(n), In(kd), ab, In(ldab), rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ztbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab,
    const double* b, const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr,
    double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    ztbrfs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), x, In(ldx), ferr,
        berr, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ztbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab, double* b,
    const ptrdiff_t* ldb, ptrdiff_t* info)
{
    ztbtrs_(uplo, trans, diag, In(n), In(kd), In(nrhs), ab, In(ldab), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ztfsm(const char* transr, const char* side, const char* uplo, const char* trans,
    const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha, const double* a,
    double* b, const ptrdiff_t* ldb)
{
    ztfsm_(transr, side, uplo, trans, diag, In(m), In(n), alpha, a, b, In(ldb));
}
//=============================================================================
void
nlsmex_ztftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n, double* a,
    ptrdiff_t* info)
{
    ztftri_(transr, uplo, diag, In(n), a, Out(info));
}
//=============================================================================
void
nlsmex_ztfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
    double* ap, ptrdiff_t* info)
{
    ztfttp_(transr, uplo, In(n), arf, ap, Out(info));
}
//=============================================================================
void
nlsmex_ztfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
    double* a, const ptrdiff_t* lda, ptrdiff_t* info)
{
    ztfttr_(transr, uplo, In(n), arf, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_ztgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
    const double* s, const ptrdiff_t* lds, const double* p, const ptrdiff_t* ldp, double* vl,
    const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
    double* work, double* rwork, ptrdiff_t* info)
{
    ztgevc_(side, howmny, InArray(select, *n, isOption(howmny, 'S')), In(n), s, In(lds), p, In(ldp),
        vl, In(ldvl), vr, In(ldvr), In(mm), Out(m), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ztgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* q, const ptrdiff_t* ldq,
    double* z, const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info)
{
    ztgexc_(In(wantq), In(wantz), In(n), a, In(lda), b, In(ldb), q, In(ldq), z, In(ldz),
        InOutArray(ifst, 1), InOutArray(ilst, 1), Out(info));
}
//=============================================================================
void
nlsmex_ztgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
    const ptrdiff_t* select, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, double* alpha, double* beta, double* q, const ptrdiff_t* ldq, double* z,
    const ptrdiff_t* ldz, ptrdiff_t* m, double* pl, double* pr, double* dif, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info)
{
    ztgsen_(In(ijob), In(wantq), In(wantz), InArray(select, *n, true), In(n), a, In(lda), b,
        In(ldb), alpha, beta, q, In(ldq), z, In(ldz), Out(m), pl, pr, dif, work, In(lwork),
        Work(iwork, *liwork), In(liwork), Out(info));
}
//=============================================================================
void
nlsmex_ztgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
    const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, double* a,
    const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* tola, double* tolb,
    double* alpha, double* beta, double* u, const ptrdiff_t* ldu, double* v, const ptrdiff_t* ldv,
    double* q, const ptrdiff_t* ldq, double* work, ptrdiff_t* ncycle, ptrdiff_t* info)
{
    ztgsja_(jobu, jobv, jobq, In(m), In(p), In(n), In(k), In(l), a, In(lda), b, In(ldb), tola, tolb,
        alpha, beta, u, In(ldu), v, In(ldv), q, In(ldq), work, Out(ncycle), Out(info));
}
//=============================================================================
void
nlsmex_ztpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const double* ap, double* rcond, double* work, double* rwork, ptrdiff_t* info)
{
    ztpcon_(norm, uplo, diag, In(n), ap, rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ztpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const double* v,
    const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* a, const ptrdiff_t* lda,
    double* b, const ptrdiff_t* ldb, double* work, ptrdiff_t* info)
{
    ztpmqrt_(side, trans, In(m), In(n), In(k), In(l), In(nb), v, In(ldv), t, In(ldt), a, In(lda), b,
        In(ldb), work, Out(info));
}
//=============================================================================
void
nlsmex_ztpqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* l, const ptrdiff_t* nb,
    double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* t,
    const ptrdiff_t* ldt, double* work, ptrdiff_t* info)
{
    ztpqrt_(In(m), In(n), In(l), In(nb), a, In(lda), b, In(ldb), t, In(ldt), work, Out(info));
}
//=============================================================================
void
nlsmex_ztpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
    const ptrdiff_t* ldb, double* t, const ptrdiff_t* ldt, ptrdiff_t* info)
{
    ztpqrt2_(In(m), In(n), a, In(lda), b, In(ldb), t, In(ldt), Out(info));
}
//=============================================================================
void
nlsmex_ztprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const double* ap, const double* b, const ptrdiff_t* ldb, const double* x,
    const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info)
{
    ztprfs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), x, In(ldx), ferr, berr, work, rwork,
        Out(info));
}
//=============================================================================
void
nlsmex_ztptri(const char* uplo, const char* diag, const ptrdiff_t* n, double* ap, ptrdiff_t* info)
{
    ztptri_(uplo, diag, In(n), ap, Out(info));
}
//=============================================================================
void
nlsmex_ztptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const double* ap, double* b, const ptrdiff_t* ldb, ptrdiff_t* info)
{
    ztptrs_(uplo, trans, diag, In(n), In(nrhs), ap, b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ztpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* ap,
    double* arf, ptrdiff_t* info)
{
    ztpttf_(transr, uplo, In(n), ap, arf, Out(info));
}
//=============================================================================
void
nlsmex_ztpttr(const char* uplo, const ptrdiff_t* n, const double* ap, double* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    ztpttr_(uplo, In(n), ap, a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_ztrcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
    const double* a, const ptrdiff_t* lda, double* rcond, double* work, double* rwork,
    ptrdiff_t* info)
{
    ztrcon_(norm, uplo, diag, In(n), a, In(lda), rcond, work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ztrevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
    double* t, const ptrdiff_t* ldt, double* vl, const ptrdiff_t* ldvl, double* vr,
    const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, double* work, double* rwork,
    ptrdiff_t* info)
{
    ztrevc_(side, howmny, InArray(select, *n, isOption(howmny, 'S')), In(n), t, In(ldt), vl,
        In(ldvl), vr, In(ldvr), In(mm), Out(m), work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ztrexc(const char* compq, const ptrdiff_t* n, double* t, const ptrdiff_t* ldt, double* q,
    const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info)
{
    ztrexc_(
        compq, In(n), t, In(ldt), q, In(ldq), InOutArray(ifst, 1), InOutArray(ilst, 1), Out(info));
}
//=============================================================================
void
nlsmex_ztrrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, const double* a, const ptrdiff_t* lda, const double* b,
    const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr, double* berr,
    double* work, double* rwork, ptrdiff_t* info)
{
    ztrrfs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), x, In(ldx), ferr, berr,
        work, rwork, Out(info));
}
//=============================================================================
void
nlsmex_ztrsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
    double* t, const ptrdiff_t* ldt, double* q, const ptrdiff_t* ldq, double* w, ptrdiff_t* m,
    double* s, double* sep, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ztrsen_(job, compq, InArray(select, *n, true), In(n), t, In(ldt), q, In(ldq), w, Out(m), s, sep,
        work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_ztrsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* b,
    const ptrdiff_t* ldb, double* c, const ptrdiff_t* ldc, double* scale, ptrdiff_t* info)
{
    ztrsyl_(
        trana, tranb, In(isgn), In(m), In(n), a, In(lda), b, In(ldb), c, In(ldc), scale, Out(info));
}
//=============================================================================
void
nlsmex_ztrtri(const char* uplo, const char* diag, const ptrdiff_t* n, double* a,
    const ptrdiff_t* lda, ptrdiff_t* info)
{
    ztrtri_(uplo, diag, In(n), a, In(lda), Out(info));
}
//=============================================================================
void
nlsmex_ztrtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
    const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
    ptrdiff_t* info)
{
    ztrtrs_(uplo, trans, diag, In(n), In(nrhs), a, In(lda), b, In(ldb), Out(info));
}
//=============================================================================
void
nlsmex_ztrttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* a,
    const ptrdiff_t* lda, double* arf, ptrdiff_t* info)
{
    ztrttf_(transr, uplo, In(n), a, In(lda), arf, Out(info));
}
//=============================================================================
void
nlsmex_ztrttp(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
    double* ap, ptrdiff_t* info)
{
    ztrttp_(uplo, In(n), a, In(lda), ap, Out(info));
}
//=============================================================================
void
nlsmex_ztzrzf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* tau,
    double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    ztzrzf_(In(m), In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
    const ptrdiff_t* q, double* x11, const ptrdiff_t* ldx11, double* x12, const ptrdiff_t* ldx12,
    double* x21, const ptrdiff_t* ldx21, double* x22, const ptrdiff_t* ldx22, double* theta,
    double* phi, double* taup1, double* taup2, double* tauq1, double* tauq2, double* work,
    const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunbdb_(trans, signs, In(m), In(p), In(q), x11, In(ldx11), x12, In(ldx12), x21, In(ldx21), x22,
        In(ldx22), theta, phi, taup1, taup2, tauq1, tauq2, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zungbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
    double* a, const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    zungbr_(vect, In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunghr_(In(n), In(ilo), In(ihi), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunglq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zungql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zungql_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zungqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zungqr_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zungrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
    const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zungrq_(In(m), In(n), In(k), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zungtr(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
    const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zungtr_(uplo, In(n), a, In(lda), tau, work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunmbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const ptrdiff_t* k, const double* a, const ptrdiff_t* lda,
    const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    zunmbr_(vect, side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_zunmhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* ilo, const ptrdiff_t* ihi, const double* a, const ptrdiff_t* lda,
    const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    zunmhr_(side, trans, In(m), In(n), In(ilo), In(ihi), a, In(lda), tau, c, In(ldc), work,
        In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunmlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunmlq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunmql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunmql_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunmqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, double* a, const ptrdiff_t* lda, double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunmqr_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunmrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunmrq_(
        side, trans, In(m), In(n), In(k), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zunmrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
    const ptrdiff_t* k, const ptrdiff_t* l, const double* a, const ptrdiff_t* lda,
    const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
    ptrdiff_t* info)
{
    zunmrz_(side, trans, In(m), In(n), In(k), In(l), a, In(lda), tau, c, In(ldc), work, In(lwork),
        Out(info));
}
//=============================================================================
void
nlsmex_zunmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
    const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info)
{
    zunmtr_(
        side, uplo, trans, In(m), In(n), a, In(lda), tau, c, In(ldc), work, In(lwork), Out(info));
}
//=============================================================================
void
nlsmex_zupgtr(const char* uplo, const ptrdiff_t* n, const double* ap, const double* tau, double* q,
    const ptrdiff_t* ldq, double* work, ptrdiff_t* info)
{
    zupgtr_(uplo, In(n), ap, tau, q, In(ldq), work, Out(info));
}
//=============================================================================
void
nlsmex_zupmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
    const ptrdiff_t* n, const double* ap, const double* tau, double* c, const ptrdiff_t* ldc,
    double* work, ptrdiff_t* info)
{
    zupmtr_(side, uplo, trans, In(m), In(n), ap, tau, c, In(ldc), work, Out(info));
}
//=============================================================================
