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
// LAPACK interface for MEX functions. Integers are 64-bit on 64-bit platforms (ptrdiff_t) and are
// converted for the LAPACK library of Nelson. Complex arrays hold interleaved real and imaginary
// parts. Only the functions declared here are available.
//=============================================================================
#include <stddef.h>
#include "nlsMex_exports.h"
//=============================================================================
#if !defined(FORTRAN_WRAPPER)
/* the names with a final underscore exist on all platforms */
#define FORTRAN_WRAPPER(x) x##_
#endif
//=============================================================================
#define cbbcsd nlsmex_cbbcsd
#define cbbcsd_ nlsmex_cbbcsd
#define cbdsqr nlsmex_cbdsqr
#define cbdsqr_ nlsmex_cbdsqr
#define cgbbrd nlsmex_cgbbrd
#define cgbbrd_ nlsmex_cgbbrd
#define cgbcon nlsmex_cgbcon
#define cgbcon_ nlsmex_cgbcon
#define cgbequ nlsmex_cgbequ
#define cgbequ_ nlsmex_cgbequ
#define cgbequb nlsmex_cgbequb
#define cgbequb_ nlsmex_cgbequb
#define cgbrfs nlsmex_cgbrfs
#define cgbrfs_ nlsmex_cgbrfs
#define cgbsv nlsmex_cgbsv
#define cgbsv_ nlsmex_cgbsv
#define cgbsvx nlsmex_cgbsvx
#define cgbsvx_ nlsmex_cgbsvx
#define cgbtrf nlsmex_cgbtrf
#define cgbtrf_ nlsmex_cgbtrf
#define cgbtrs nlsmex_cgbtrs
#define cgbtrs_ nlsmex_cgbtrs
#define cgebak nlsmex_cgebak
#define cgebak_ nlsmex_cgebak
#define cgebal nlsmex_cgebal
#define cgebal_ nlsmex_cgebal
#define cgebrd nlsmex_cgebrd
#define cgebrd_ nlsmex_cgebrd
#define cgecon nlsmex_cgecon
#define cgecon_ nlsmex_cgecon
#define cgeequ nlsmex_cgeequ
#define cgeequ_ nlsmex_cgeequ
#define cgeequb nlsmex_cgeequb
#define cgeequb_ nlsmex_cgeequb
#define cgees nlsmex_cgees
#define cgees_ nlsmex_cgees
#define cgeesx nlsmex_cgeesx
#define cgeesx_ nlsmex_cgeesx
#define cgeev nlsmex_cgeev
#define cgeev_ nlsmex_cgeev
#define cgeevx nlsmex_cgeevx
#define cgeevx_ nlsmex_cgeevx
#define cgehrd nlsmex_cgehrd
#define cgehrd_ nlsmex_cgehrd
#define cgelq2 nlsmex_cgelq2
#define cgelq2_ nlsmex_cgelq2
#define cgelqf nlsmex_cgelqf
#define cgelqf_ nlsmex_cgelqf
#define cgels nlsmex_cgels
#define cgels_ nlsmex_cgels
#define cgelsd nlsmex_cgelsd
#define cgelsd_ nlsmex_cgelsd
#define cgelss nlsmex_cgelss
#define cgelss_ nlsmex_cgelss
#define cgelsy nlsmex_cgelsy
#define cgelsy_ nlsmex_cgelsy
#define cgemqrt nlsmex_cgemqrt
#define cgemqrt_ nlsmex_cgemqrt
#define cgeqlf nlsmex_cgeqlf
#define cgeqlf_ nlsmex_cgeqlf
#define cgeqp3 nlsmex_cgeqp3
#define cgeqp3_ nlsmex_cgeqp3
#define cgeqr2 nlsmex_cgeqr2
#define cgeqr2_ nlsmex_cgeqr2
#define cgeqrf nlsmex_cgeqrf
#define cgeqrf_ nlsmex_cgeqrf
#define cgeqrfp nlsmex_cgeqrfp
#define cgeqrfp_ nlsmex_cgeqrfp
#define cgeqrt nlsmex_cgeqrt
#define cgeqrt_ nlsmex_cgeqrt
#define cgeqrt2 nlsmex_cgeqrt2
#define cgeqrt2_ nlsmex_cgeqrt2
#define cgeqrt3 nlsmex_cgeqrt3
#define cgeqrt3_ nlsmex_cgeqrt3
#define cgerfs nlsmex_cgerfs
#define cgerfs_ nlsmex_cgerfs
#define cgerqf nlsmex_cgerqf
#define cgerqf_ nlsmex_cgerqf
#define cgesdd nlsmex_cgesdd
#define cgesdd_ nlsmex_cgesdd
#define cgesv nlsmex_cgesv
#define cgesv_ nlsmex_cgesv
#define cgesvd nlsmex_cgesvd
#define cgesvd_ nlsmex_cgesvd
#define cgesvx nlsmex_cgesvx
#define cgesvx_ nlsmex_cgesvx
#define cgetf2 nlsmex_cgetf2
#define cgetf2_ nlsmex_cgetf2
#define cgetrf nlsmex_cgetrf
#define cgetrf_ nlsmex_cgetrf
#define cgetri nlsmex_cgetri
#define cgetri_ nlsmex_cgetri
#define cgetrs nlsmex_cgetrs
#define cgetrs_ nlsmex_cgetrs
#define cggbak nlsmex_cggbak
#define cggbak_ nlsmex_cggbak
#define cggbal nlsmex_cggbal
#define cggbal_ nlsmex_cggbal
#define cgges nlsmex_cgges
#define cgges_ nlsmex_cgges
#define cggesx nlsmex_cggesx
#define cggesx_ nlsmex_cggesx
#define cggev nlsmex_cggev
#define cggev_ nlsmex_cggev
#define cggevx nlsmex_cggevx
#define cggevx_ nlsmex_cggevx
#define cggglm nlsmex_cggglm
#define cggglm_ nlsmex_cggglm
#define cgghrd nlsmex_cgghrd
#define cgghrd_ nlsmex_cgghrd
#define cgglse nlsmex_cgglse
#define cgglse_ nlsmex_cgglse
#define cggqrf nlsmex_cggqrf
#define cggqrf_ nlsmex_cggqrf
#define cggrqf nlsmex_cggrqf
#define cggrqf_ nlsmex_cggrqf
#define cgtcon nlsmex_cgtcon
#define cgtcon_ nlsmex_cgtcon
#define cgtrfs nlsmex_cgtrfs
#define cgtrfs_ nlsmex_cgtrfs
#define cgtsv nlsmex_cgtsv
#define cgtsv_ nlsmex_cgtsv
#define cgtsvx nlsmex_cgtsvx
#define cgtsvx_ nlsmex_cgtsvx
#define cgttrf nlsmex_cgttrf
#define cgttrf_ nlsmex_cgttrf
#define cgttrs nlsmex_cgttrs
#define cgttrs_ nlsmex_cgttrs
#define chbev nlsmex_chbev
#define chbev_ nlsmex_chbev
#define chbevd nlsmex_chbevd
#define chbevd_ nlsmex_chbevd
#define chbevx nlsmex_chbevx
#define chbevx_ nlsmex_chbevx
#define chbgst nlsmex_chbgst
#define chbgst_ nlsmex_chbgst
#define chbgv nlsmex_chbgv
#define chbgv_ nlsmex_chbgv
#define chbgvd nlsmex_chbgvd
#define chbgvd_ nlsmex_chbgvd
#define chbgvx nlsmex_chbgvx
#define chbgvx_ nlsmex_chbgvx
#define chbtrd nlsmex_chbtrd
#define chbtrd_ nlsmex_chbtrd
#define checon nlsmex_checon
#define checon_ nlsmex_checon
#define cheequb nlsmex_cheequb
#define cheequb_ nlsmex_cheequb
#define cheev nlsmex_cheev
#define cheev_ nlsmex_cheev
#define cheevd nlsmex_cheevd
#define cheevd_ nlsmex_cheevd
#define cheevr nlsmex_cheevr
#define cheevr_ nlsmex_cheevr
#define cheevx nlsmex_cheevx
#define cheevx_ nlsmex_cheevx
#define chegst nlsmex_chegst
#define chegst_ nlsmex_chegst
#define chegv nlsmex_chegv
#define chegv_ nlsmex_chegv
#define chegvd nlsmex_chegvd
#define chegvd_ nlsmex_chegvd
#define chegvx nlsmex_chegvx
#define chegvx_ nlsmex_chegvx
#define cherfs nlsmex_cherfs
#define cherfs_ nlsmex_cherfs
#define chesv nlsmex_chesv
#define chesv_ nlsmex_chesv
#define chesvx nlsmex_chesvx
#define chesvx_ nlsmex_chesvx
#define cheswapr nlsmex_cheswapr
#define cheswapr_ nlsmex_cheswapr
#define chetrd nlsmex_chetrd
#define chetrd_ nlsmex_chetrd
#define chetrf nlsmex_chetrf
#define chetrf_ nlsmex_chetrf
#define chetri nlsmex_chetri
#define chetri_ nlsmex_chetri
#define chetri2 nlsmex_chetri2
#define chetri2_ nlsmex_chetri2
#define chetri2x nlsmex_chetri2x
#define chetri2x_ nlsmex_chetri2x
#define chetrs nlsmex_chetrs
#define chetrs_ nlsmex_chetrs
#define chetrs2 nlsmex_chetrs2
#define chetrs2_ nlsmex_chetrs2
#define chfrk nlsmex_chfrk
#define chfrk_ nlsmex_chfrk
#define chgeqz nlsmex_chgeqz
#define chgeqz_ nlsmex_chgeqz
#define chpcon nlsmex_chpcon
#define chpcon_ nlsmex_chpcon
#define chpev nlsmex_chpev
#define chpev_ nlsmex_chpev
#define chpevd nlsmex_chpevd
#define chpevd_ nlsmex_chpevd
#define chpevx nlsmex_chpevx
#define chpevx_ nlsmex_chpevx
#define chpgst nlsmex_chpgst
#define chpgst_ nlsmex_chpgst
#define chpgv nlsmex_chpgv
#define chpgv_ nlsmex_chpgv
#define chpgvd nlsmex_chpgvd
#define chpgvd_ nlsmex_chpgvd
#define chpgvx nlsmex_chpgvx
#define chpgvx_ nlsmex_chpgvx
#define chprfs nlsmex_chprfs
#define chprfs_ nlsmex_chprfs
#define chpsv nlsmex_chpsv
#define chpsv_ nlsmex_chpsv
#define chpsvx nlsmex_chpsvx
#define chpsvx_ nlsmex_chpsvx
#define chptrd nlsmex_chptrd
#define chptrd_ nlsmex_chptrd
#define chptrf nlsmex_chptrf
#define chptrf_ nlsmex_chptrf
#define chptri nlsmex_chptri
#define chptri_ nlsmex_chptri
#define chptrs nlsmex_chptrs
#define chptrs_ nlsmex_chptrs
#define chseqr nlsmex_chseqr
#define chseqr_ nlsmex_chseqr
#define clacgv nlsmex_clacgv
#define clacgv_ nlsmex_clacgv
#define clacpy nlsmex_clacpy
#define clacpy_ nlsmex_clacpy
#define clag2z nlsmex_clag2z
#define clag2z_ nlsmex_clag2z
#define clange nlsmex_clange
#define clange_ nlsmex_clange
#define clanhe nlsmex_clanhe
#define clanhe_ nlsmex_clanhe
#define clansy nlsmex_clansy
#define clansy_ nlsmex_clansy
#define clantr nlsmex_clantr
#define clantr_ nlsmex_clantr
#define clarfb nlsmex_clarfb
#define clarfb_ nlsmex_clarfb
#define clarfg nlsmex_clarfg
#define clarfg_ nlsmex_clarfg
#define clarft nlsmex_clarft
#define clarft_ nlsmex_clarft
#define clarfx nlsmex_clarfx
#define clarfx_ nlsmex_clarfx
#define claset nlsmex_claset
#define claset_ nlsmex_claset
#define claswp nlsmex_claswp
#define claswp_ nlsmex_claswp
#define clauum nlsmex_clauum
#define clauum_ nlsmex_clauum
#define cpbcon nlsmex_cpbcon
#define cpbcon_ nlsmex_cpbcon
#define cpbequ nlsmex_cpbequ
#define cpbequ_ nlsmex_cpbequ
#define cpbrfs nlsmex_cpbrfs
#define cpbrfs_ nlsmex_cpbrfs
#define cpbstf nlsmex_cpbstf
#define cpbstf_ nlsmex_cpbstf
#define cpbsv nlsmex_cpbsv
#define cpbsv_ nlsmex_cpbsv
#define cpbsvx nlsmex_cpbsvx
#define cpbsvx_ nlsmex_cpbsvx
#define cpbtrf nlsmex_cpbtrf
#define cpbtrf_ nlsmex_cpbtrf
#define cpbtrs nlsmex_cpbtrs
#define cpbtrs_ nlsmex_cpbtrs
#define cpftrf nlsmex_cpftrf
#define cpftrf_ nlsmex_cpftrf
#define cpftri nlsmex_cpftri
#define cpftri_ nlsmex_cpftri
#define cpftrs nlsmex_cpftrs
#define cpftrs_ nlsmex_cpftrs
#define cpocon nlsmex_cpocon
#define cpocon_ nlsmex_cpocon
#define cpoequ nlsmex_cpoequ
#define cpoequ_ nlsmex_cpoequ
#define cpoequb nlsmex_cpoequb
#define cpoequb_ nlsmex_cpoequb
#define cporfs nlsmex_cporfs
#define cporfs_ nlsmex_cporfs
#define cposv nlsmex_cposv
#define cposv_ nlsmex_cposv
#define cposvx nlsmex_cposvx
#define cposvx_ nlsmex_cposvx
#define cpotrf nlsmex_cpotrf
#define cpotrf_ nlsmex_cpotrf
#define cpotri nlsmex_cpotri
#define cpotri_ nlsmex_cpotri
#define cpotrs nlsmex_cpotrs
#define cpotrs_ nlsmex_cpotrs
#define cppcon nlsmex_cppcon
#define cppcon_ nlsmex_cppcon
#define cppequ nlsmex_cppequ
#define cppequ_ nlsmex_cppequ
#define cpprfs nlsmex_cpprfs
#define cpprfs_ nlsmex_cpprfs
#define cppsv nlsmex_cppsv
#define cppsv_ nlsmex_cppsv
#define cppsvx nlsmex_cppsvx
#define cppsvx_ nlsmex_cppsvx
#define cpptrf nlsmex_cpptrf
#define cpptrf_ nlsmex_cpptrf
#define cpptri nlsmex_cpptri
#define cpptri_ nlsmex_cpptri
#define cpptrs nlsmex_cpptrs
#define cpptrs_ nlsmex_cpptrs
#define cpstrf nlsmex_cpstrf
#define cpstrf_ nlsmex_cpstrf
#define cptcon nlsmex_cptcon
#define cptcon_ nlsmex_cptcon
#define cpteqr nlsmex_cpteqr
#define cpteqr_ nlsmex_cpteqr
#define cptrfs nlsmex_cptrfs
#define cptrfs_ nlsmex_cptrfs
#define cptsv nlsmex_cptsv
#define cptsv_ nlsmex_cptsv
#define cptsvx nlsmex_cptsvx
#define cptsvx_ nlsmex_cptsvx
#define cpttrf nlsmex_cpttrf
#define cpttrf_ nlsmex_cpttrf
#define cpttrs nlsmex_cpttrs
#define cpttrs_ nlsmex_cpttrs
#define cspcon nlsmex_cspcon
#define cspcon_ nlsmex_cspcon
#define csprfs nlsmex_csprfs
#define csprfs_ nlsmex_csprfs
#define cspsv nlsmex_cspsv
#define cspsv_ nlsmex_cspsv
#define cspsvx nlsmex_cspsvx
#define cspsvx_ nlsmex_cspsvx
#define csptrf nlsmex_csptrf
#define csptrf_ nlsmex_csptrf
#define csptri nlsmex_csptri
#define csptri_ nlsmex_csptri
#define csptrs nlsmex_csptrs
#define csptrs_ nlsmex_csptrs
#define cstedc nlsmex_cstedc
#define cstedc_ nlsmex_cstedc
#define csteqr nlsmex_csteqr
#define csteqr_ nlsmex_csteqr
#define csycon nlsmex_csycon
#define csycon_ nlsmex_csycon
#define csyequb nlsmex_csyequb
#define csyequb_ nlsmex_csyequb
#define csyr nlsmex_csyr
#define csyr_ nlsmex_csyr
#define csyrfs nlsmex_csyrfs
#define csyrfs_ nlsmex_csyrfs
#define csysv nlsmex_csysv
#define csysv_ nlsmex_csysv
#define csysvx nlsmex_csysvx
#define csysvx_ nlsmex_csysvx
#define csyswapr nlsmex_csyswapr
#define csyswapr_ nlsmex_csyswapr
#define csytrf nlsmex_csytrf
#define csytrf_ nlsmex_csytrf
#define csytri nlsmex_csytri
#define csytri_ nlsmex_csytri
#define csytri2 nlsmex_csytri2
#define csytri2_ nlsmex_csytri2
#define csytri2x nlsmex_csytri2x
#define csytri2x_ nlsmex_csytri2x
#define csytrs nlsmex_csytrs
#define csytrs_ nlsmex_csytrs
#define csytrs2 nlsmex_csytrs2
#define csytrs2_ nlsmex_csytrs2
#define ctbcon nlsmex_ctbcon
#define ctbcon_ nlsmex_ctbcon
#define ctbrfs nlsmex_ctbrfs
#define ctbrfs_ nlsmex_ctbrfs
#define ctbtrs nlsmex_ctbtrs
#define ctbtrs_ nlsmex_ctbtrs
#define ctfsm nlsmex_ctfsm
#define ctfsm_ nlsmex_ctfsm
#define ctftri nlsmex_ctftri
#define ctftri_ nlsmex_ctftri
#define ctfttp nlsmex_ctfttp
#define ctfttp_ nlsmex_ctfttp
#define ctfttr nlsmex_ctfttr
#define ctfttr_ nlsmex_ctfttr
#define ctgevc nlsmex_ctgevc
#define ctgevc_ nlsmex_ctgevc
#define ctgexc nlsmex_ctgexc
#define ctgexc_ nlsmex_ctgexc
#define ctgsen nlsmex_ctgsen
#define ctgsen_ nlsmex_ctgsen
#define ctgsja nlsmex_ctgsja
#define ctgsja_ nlsmex_ctgsja
#define ctpcon nlsmex_ctpcon
#define ctpcon_ nlsmex_ctpcon
#define ctpmqrt nlsmex_ctpmqrt
#define ctpmqrt_ nlsmex_ctpmqrt
#define ctpqrt nlsmex_ctpqrt
#define ctpqrt_ nlsmex_ctpqrt
#define ctpqrt2 nlsmex_ctpqrt2
#define ctpqrt2_ nlsmex_ctpqrt2
#define ctprfs nlsmex_ctprfs
#define ctprfs_ nlsmex_ctprfs
#define ctptri nlsmex_ctptri
#define ctptri_ nlsmex_ctptri
#define ctptrs nlsmex_ctptrs
#define ctptrs_ nlsmex_ctptrs
#define ctpttf nlsmex_ctpttf
#define ctpttf_ nlsmex_ctpttf
#define ctpttr nlsmex_ctpttr
#define ctpttr_ nlsmex_ctpttr
#define ctrcon nlsmex_ctrcon
#define ctrcon_ nlsmex_ctrcon
#define ctrevc nlsmex_ctrevc
#define ctrevc_ nlsmex_ctrevc
#define ctrexc nlsmex_ctrexc
#define ctrexc_ nlsmex_ctrexc
#define ctrrfs nlsmex_ctrrfs
#define ctrrfs_ nlsmex_ctrrfs
#define ctrsen nlsmex_ctrsen
#define ctrsen_ nlsmex_ctrsen
#define ctrsyl nlsmex_ctrsyl
#define ctrsyl_ nlsmex_ctrsyl
#define ctrtri nlsmex_ctrtri
#define ctrtri_ nlsmex_ctrtri
#define ctrtrs nlsmex_ctrtrs
#define ctrtrs_ nlsmex_ctrtrs
#define ctrttf nlsmex_ctrttf
#define ctrttf_ nlsmex_ctrttf
#define ctrttp nlsmex_ctrttp
#define ctrttp_ nlsmex_ctrttp
#define ctzrzf nlsmex_ctzrzf
#define ctzrzf_ nlsmex_ctzrzf
#define cunbdb nlsmex_cunbdb
#define cunbdb_ nlsmex_cunbdb
#define cungbr nlsmex_cungbr
#define cungbr_ nlsmex_cungbr
#define cunghr nlsmex_cunghr
#define cunghr_ nlsmex_cunghr
#define cunglq nlsmex_cunglq
#define cunglq_ nlsmex_cunglq
#define cungql nlsmex_cungql
#define cungql_ nlsmex_cungql
#define cungqr nlsmex_cungqr
#define cungqr_ nlsmex_cungqr
#define cungrq nlsmex_cungrq
#define cungrq_ nlsmex_cungrq
#define cungtr nlsmex_cungtr
#define cungtr_ nlsmex_cungtr
#define cunmbr nlsmex_cunmbr
#define cunmbr_ nlsmex_cunmbr
#define cunmhr nlsmex_cunmhr
#define cunmhr_ nlsmex_cunmhr
#define cunmlq nlsmex_cunmlq
#define cunmlq_ nlsmex_cunmlq
#define cunmql nlsmex_cunmql
#define cunmql_ nlsmex_cunmql
#define cunmqr nlsmex_cunmqr
#define cunmqr_ nlsmex_cunmqr
#define cunmrq nlsmex_cunmrq
#define cunmrq_ nlsmex_cunmrq
#define cunmrz nlsmex_cunmrz
#define cunmrz_ nlsmex_cunmrz
#define cunmtr nlsmex_cunmtr
#define cunmtr_ nlsmex_cunmtr
#define cupgtr nlsmex_cupgtr
#define cupgtr_ nlsmex_cupgtr
#define cupmtr nlsmex_cupmtr
#define cupmtr_ nlsmex_cupmtr
#define dbbcsd nlsmex_dbbcsd
#define dbbcsd_ nlsmex_dbbcsd
#define dbdsqr nlsmex_dbdsqr
#define dbdsqr_ nlsmex_dbdsqr
#define ddisna nlsmex_ddisna
#define ddisna_ nlsmex_ddisna
#define dgbbrd nlsmex_dgbbrd
#define dgbbrd_ nlsmex_dgbbrd
#define dgbcon nlsmex_dgbcon
#define dgbcon_ nlsmex_dgbcon
#define dgbequ nlsmex_dgbequ
#define dgbequ_ nlsmex_dgbequ
#define dgbequb nlsmex_dgbequb
#define dgbequb_ nlsmex_dgbequb
#define dgbrfs nlsmex_dgbrfs
#define dgbrfs_ nlsmex_dgbrfs
#define dgbsv nlsmex_dgbsv
#define dgbsv_ nlsmex_dgbsv
#define dgbsvx nlsmex_dgbsvx
#define dgbsvx_ nlsmex_dgbsvx
#define dgbtrf nlsmex_dgbtrf
#define dgbtrf_ nlsmex_dgbtrf
#define dgbtrs nlsmex_dgbtrs
#define dgbtrs_ nlsmex_dgbtrs
#define dgebak nlsmex_dgebak
#define dgebak_ nlsmex_dgebak
#define dgebal nlsmex_dgebal
#define dgebal_ nlsmex_dgebal
#define dgebrd nlsmex_dgebrd
#define dgebrd_ nlsmex_dgebrd
#define dgecon nlsmex_dgecon
#define dgecon_ nlsmex_dgecon
#define dgeequ nlsmex_dgeequ
#define dgeequ_ nlsmex_dgeequ
#define dgeequb nlsmex_dgeequb
#define dgeequb_ nlsmex_dgeequb
#define dgees nlsmex_dgees
#define dgees_ nlsmex_dgees
#define dgeesx nlsmex_dgeesx
#define dgeesx_ nlsmex_dgeesx
#define dgeev nlsmex_dgeev
#define dgeev_ nlsmex_dgeev
#define dgeevx nlsmex_dgeevx
#define dgeevx_ nlsmex_dgeevx
#define dgehrd nlsmex_dgehrd
#define dgehrd_ nlsmex_dgehrd
#define dgelq2 nlsmex_dgelq2
#define dgelq2_ nlsmex_dgelq2
#define dgelqf nlsmex_dgelqf
#define dgelqf_ nlsmex_dgelqf
#define dgels nlsmex_dgels
#define dgels_ nlsmex_dgels
#define dgelsd nlsmex_dgelsd
#define dgelsd_ nlsmex_dgelsd
#define dgelss nlsmex_dgelss
#define dgelss_ nlsmex_dgelss
#define dgelsy nlsmex_dgelsy
#define dgelsy_ nlsmex_dgelsy
#define dgemqrt nlsmex_dgemqrt
#define dgemqrt_ nlsmex_dgemqrt
#define dgeqlf nlsmex_dgeqlf
#define dgeqlf_ nlsmex_dgeqlf
#define dgeqp3 nlsmex_dgeqp3
#define dgeqp3_ nlsmex_dgeqp3
#define dgeqr2 nlsmex_dgeqr2
#define dgeqr2_ nlsmex_dgeqr2
#define dgeqrf nlsmex_dgeqrf
#define dgeqrf_ nlsmex_dgeqrf
#define dgeqrfp nlsmex_dgeqrfp
#define dgeqrfp_ nlsmex_dgeqrfp
#define dgeqrt nlsmex_dgeqrt
#define dgeqrt_ nlsmex_dgeqrt
#define dgeqrt2 nlsmex_dgeqrt2
#define dgeqrt2_ nlsmex_dgeqrt2
#define dgeqrt3 nlsmex_dgeqrt3
#define dgeqrt3_ nlsmex_dgeqrt3
#define dgerfs nlsmex_dgerfs
#define dgerfs_ nlsmex_dgerfs
#define dgerqf nlsmex_dgerqf
#define dgerqf_ nlsmex_dgerqf
#define dgesdd nlsmex_dgesdd
#define dgesdd_ nlsmex_dgesdd
#define dgesv nlsmex_dgesv
#define dgesv_ nlsmex_dgesv
#define dgesvd nlsmex_dgesvd
#define dgesvd_ nlsmex_dgesvd
#define dgesvx nlsmex_dgesvx
#define dgesvx_ nlsmex_dgesvx
#define dgetf2 nlsmex_dgetf2
#define dgetf2_ nlsmex_dgetf2
#define dgetrf nlsmex_dgetrf
#define dgetrf_ nlsmex_dgetrf
#define dgetri nlsmex_dgetri
#define dgetri_ nlsmex_dgetri
#define dgetrs nlsmex_dgetrs
#define dgetrs_ nlsmex_dgetrs
#define dggbak nlsmex_dggbak
#define dggbak_ nlsmex_dggbak
#define dggbal nlsmex_dggbal
#define dggbal_ nlsmex_dggbal
#define dgges nlsmex_dgges
#define dgges_ nlsmex_dgges
#define dggesx nlsmex_dggesx
#define dggesx_ nlsmex_dggesx
#define dggev nlsmex_dggev
#define dggev_ nlsmex_dggev
#define dggevx nlsmex_dggevx
#define dggevx_ nlsmex_dggevx
#define dggglm nlsmex_dggglm
#define dggglm_ nlsmex_dggglm
#define dgghrd nlsmex_dgghrd
#define dgghrd_ nlsmex_dgghrd
#define dgglse nlsmex_dgglse
#define dgglse_ nlsmex_dgglse
#define dggqrf nlsmex_dggqrf
#define dggqrf_ nlsmex_dggqrf
#define dggrqf nlsmex_dggrqf
#define dggrqf_ nlsmex_dggrqf
#define dgtcon nlsmex_dgtcon
#define dgtcon_ nlsmex_dgtcon
#define dgtrfs nlsmex_dgtrfs
#define dgtrfs_ nlsmex_dgtrfs
#define dgtsv nlsmex_dgtsv
#define dgtsv_ nlsmex_dgtsv
#define dgtsvx nlsmex_dgtsvx
#define dgtsvx_ nlsmex_dgtsvx
#define dgttrf nlsmex_dgttrf
#define dgttrf_ nlsmex_dgttrf
#define dgttrs nlsmex_dgttrs
#define dgttrs_ nlsmex_dgttrs
#define dhgeqz nlsmex_dhgeqz
#define dhgeqz_ nlsmex_dhgeqz
#define dhseqr nlsmex_dhseqr
#define dhseqr_ nlsmex_dhseqr
#define dlacpy nlsmex_dlacpy
#define dlacpy_ nlsmex_dlacpy
#define dlag2s nlsmex_dlag2s
#define dlag2s_ nlsmex_dlag2s
#define dlamch nlsmex_dlamch
#define dlamch_ nlsmex_dlamch
#define dlange nlsmex_dlange
#define dlange_ nlsmex_dlange
#define dlansy nlsmex_dlansy
#define dlansy_ nlsmex_dlansy
#define dlantr nlsmex_dlantr
#define dlantr_ nlsmex_dlantr
#define dlapy2 nlsmex_dlapy2
#define dlapy2_ nlsmex_dlapy2
#define dlapy3 nlsmex_dlapy3
#define dlapy3_ nlsmex_dlapy3
#define dlarfb nlsmex_dlarfb
#define dlarfb_ nlsmex_dlarfb
#define dlarfg nlsmex_dlarfg
#define dlarfg_ nlsmex_dlarfg
#define dlarft nlsmex_dlarft
#define dlarft_ nlsmex_dlarft
#define dlarfx nlsmex_dlarfx
#define dlarfx_ nlsmex_dlarfx
#define dlartgp nlsmex_dlartgp
#define dlartgp_ nlsmex_dlartgp
#define dlartgs nlsmex_dlartgs
#define dlartgs_ nlsmex_dlartgs
#define dlaset nlsmex_dlaset
#define dlaset_ nlsmex_dlaset
#define dlasrt nlsmex_dlasrt
#define dlasrt_ nlsmex_dlasrt
#define dlaswp nlsmex_dlaswp
#define dlaswp_ nlsmex_dlaswp
#define dlauum nlsmex_dlauum
#define dlauum_ nlsmex_dlauum
#define dopgtr nlsmex_dopgtr
#define dopgtr_ nlsmex_dopgtr
#define dopmtr nlsmex_dopmtr
#define dopmtr_ nlsmex_dopmtr
#define dorbdb nlsmex_dorbdb
#define dorbdb_ nlsmex_dorbdb
#define dorgbr nlsmex_dorgbr
#define dorgbr_ nlsmex_dorgbr
#define dorghr nlsmex_dorghr
#define dorghr_ nlsmex_dorghr
#define dorglq nlsmex_dorglq
#define dorglq_ nlsmex_dorglq
#define dorgql nlsmex_dorgql
#define dorgql_ nlsmex_dorgql
#define dorgqr nlsmex_dorgqr
#define dorgqr_ nlsmex_dorgqr
#define dorgrq nlsmex_dorgrq
#define dorgrq_ nlsmex_dorgrq
#define dorgtr nlsmex_dorgtr
#define dorgtr_ nlsmex_dorgtr
#define dormbr nlsmex_dormbr
#define dormbr_ nlsmex_dormbr
#define dormhr nlsmex_dormhr
#define dormhr_ nlsmex_dormhr
#define dormlq nlsmex_dormlq
#define dormlq_ nlsmex_dormlq
#define dormql nlsmex_dormql
#define dormql_ nlsmex_dormql
#define dormqr nlsmex_dormqr
#define dormqr_ nlsmex_dormqr
#define dormrq nlsmex_dormrq
#define dormrq_ nlsmex_dormrq
#define dormrz nlsmex_dormrz
#define dormrz_ nlsmex_dormrz
#define dormtr nlsmex_dormtr
#define dormtr_ nlsmex_dormtr
#define dpbcon nlsmex_dpbcon
#define dpbcon_ nlsmex_dpbcon
#define dpbequ nlsmex_dpbequ
#define dpbequ_ nlsmex_dpbequ
#define dpbrfs nlsmex_dpbrfs
#define dpbrfs_ nlsmex_dpbrfs
#define dpbstf nlsmex_dpbstf
#define dpbstf_ nlsmex_dpbstf
#define dpbsv nlsmex_dpbsv
#define dpbsv_ nlsmex_dpbsv
#define dpbsvx nlsmex_dpbsvx
#define dpbsvx_ nlsmex_dpbsvx
#define dpbtrf nlsmex_dpbtrf
#define dpbtrf_ nlsmex_dpbtrf
#define dpbtrs nlsmex_dpbtrs
#define dpbtrs_ nlsmex_dpbtrs
#define dpftrf nlsmex_dpftrf
#define dpftrf_ nlsmex_dpftrf
#define dpftri nlsmex_dpftri
#define dpftri_ nlsmex_dpftri
#define dpftrs nlsmex_dpftrs
#define dpftrs_ nlsmex_dpftrs
#define dpocon nlsmex_dpocon
#define dpocon_ nlsmex_dpocon
#define dpoequ nlsmex_dpoequ
#define dpoequ_ nlsmex_dpoequ
#define dpoequb nlsmex_dpoequb
#define dpoequb_ nlsmex_dpoequb
#define dporfs nlsmex_dporfs
#define dporfs_ nlsmex_dporfs
#define dposv nlsmex_dposv
#define dposv_ nlsmex_dposv
#define dposvx nlsmex_dposvx
#define dposvx_ nlsmex_dposvx
#define dpotrf nlsmex_dpotrf
#define dpotrf_ nlsmex_dpotrf
#define dpotri nlsmex_dpotri
#define dpotri_ nlsmex_dpotri
#define dpotrs nlsmex_dpotrs
#define dpotrs_ nlsmex_dpotrs
#define dppcon nlsmex_dppcon
#define dppcon_ nlsmex_dppcon
#define dppequ nlsmex_dppequ
#define dppequ_ nlsmex_dppequ
#define dpprfs nlsmex_dpprfs
#define dpprfs_ nlsmex_dpprfs
#define dppsv nlsmex_dppsv
#define dppsv_ nlsmex_dppsv
#define dppsvx nlsmex_dppsvx
#define dppsvx_ nlsmex_dppsvx
#define dpptrf nlsmex_dpptrf
#define dpptrf_ nlsmex_dpptrf
#define dpptri nlsmex_dpptri
#define dpptri_ nlsmex_dpptri
#define dpptrs nlsmex_dpptrs
#define dpptrs_ nlsmex_dpptrs
#define dpstrf nlsmex_dpstrf
#define dpstrf_ nlsmex_dpstrf
#define dptcon nlsmex_dptcon
#define dptcon_ nlsmex_dptcon
#define dpteqr nlsmex_dpteqr
#define dpteqr_ nlsmex_dpteqr
#define dptrfs nlsmex_dptrfs
#define dptrfs_ nlsmex_dptrfs
#define dptsv nlsmex_dptsv
#define dptsv_ nlsmex_dptsv
#define dptsvx nlsmex_dptsvx
#define dptsvx_ nlsmex_dptsvx
#define dpttrf nlsmex_dpttrf
#define dpttrf_ nlsmex_dpttrf
#define dpttrs nlsmex_dpttrs
#define dpttrs_ nlsmex_dpttrs
#define dsbev nlsmex_dsbev
#define dsbev_ nlsmex_dsbev
#define dsbevd nlsmex_dsbevd
#define dsbevd_ nlsmex_dsbevd
#define dsbevx nlsmex_dsbevx
#define dsbevx_ nlsmex_dsbevx
#define dsbgst nlsmex_dsbgst
#define dsbgst_ nlsmex_dsbgst
#define dsbgv nlsmex_dsbgv
#define dsbgv_ nlsmex_dsbgv
#define dsbgvd nlsmex_dsbgvd
#define dsbgvd_ nlsmex_dsbgvd
#define dsbgvx nlsmex_dsbgvx
#define dsbgvx_ nlsmex_dsbgvx
#define dsbtrd nlsmex_dsbtrd
#define dsbtrd_ nlsmex_dsbtrd
#define dsfrk nlsmex_dsfrk
#define dsfrk_ nlsmex_dsfrk
#define dsgesv nlsmex_dsgesv
#define dsgesv_ nlsmex_dsgesv
#define dspcon nlsmex_dspcon
#define dspcon_ nlsmex_dspcon
#define dspev nlsmex_dspev
#define dspev_ nlsmex_dspev
#define dspevd nlsmex_dspevd
#define dspevd_ nlsmex_dspevd
#define dspevx nlsmex_dspevx
#define dspevx_ nlsmex_dspevx
#define dspgst nlsmex_dspgst
#define dspgst_ nlsmex_dspgst
#define dspgv nlsmex_dspgv
#define dspgv_ nlsmex_dspgv
#define dspgvd nlsmex_dspgvd
#define dspgvd_ nlsmex_dspgvd
#define dspgvx nlsmex_dspgvx
#define dspgvx_ nlsmex_dspgvx
#define dsposv nlsmex_dsposv
#define dsposv_ nlsmex_dsposv
#define dsprfs nlsmex_dsprfs
#define dsprfs_ nlsmex_dsprfs
#define dspsv nlsmex_dspsv
#define dspsv_ nlsmex_dspsv
#define dspsvx nlsmex_dspsvx
#define dspsvx_ nlsmex_dspsvx
#define dsptrd nlsmex_dsptrd
#define dsptrd_ nlsmex_dsptrd
#define dsptrf nlsmex_dsptrf
#define dsptrf_ nlsmex_dsptrf
#define dsptri nlsmex_dsptri
#define dsptri_ nlsmex_dsptri
#define dsptrs nlsmex_dsptrs
#define dsptrs_ nlsmex_dsptrs
#define dstedc nlsmex_dstedc
#define dstedc_ nlsmex_dstedc
#define dsteqr nlsmex_dsteqr
#define dsteqr_ nlsmex_dsteqr
#define dsterf nlsmex_dsterf
#define dsterf_ nlsmex_dsterf
#define dstev nlsmex_dstev
#define dstev_ nlsmex_dstev
#define dstevd nlsmex_dstevd
#define dstevd_ nlsmex_dstevd
#define dstevr nlsmex_dstevr
#define dstevr_ nlsmex_dstevr
#define dstevx nlsmex_dstevx
#define dstevx_ nlsmex_dstevx
#define dsycon nlsmex_dsycon
#define dsycon_ nlsmex_dsycon
#define dsyequb nlsmex_dsyequb
#define dsyequb_ nlsmex_dsyequb
#define dsyev nlsmex_dsyev
#define dsyev_ nlsmex_dsyev
#define dsyevd nlsmex_dsyevd
#define dsyevd_ nlsmex_dsyevd
#define dsyevr nlsmex_dsyevr
#define dsyevr_ nlsmex_dsyevr
#define dsyevx nlsmex_dsyevx
#define dsyevx_ nlsmex_dsyevx
#define dsygst nlsmex_dsygst
#define dsygst_ nlsmex_dsygst
#define dsygv nlsmex_dsygv
#define dsygv_ nlsmex_dsygv
#define dsygvd nlsmex_dsygvd
#define dsygvd_ nlsmex_dsygvd
#define dsygvx nlsmex_dsygvx
#define dsygvx_ nlsmex_dsygvx
#define dsyrfs nlsmex_dsyrfs
#define dsyrfs_ nlsmex_dsyrfs
#define dsysv nlsmex_dsysv
#define dsysv_ nlsmex_dsysv
#define dsysvx nlsmex_dsysvx
#define dsysvx_ nlsmex_dsysvx
#define dsyswapr nlsmex_dsyswapr
#define dsyswapr_ nlsmex_dsyswapr
#define dsytrd nlsmex_dsytrd
#define dsytrd_ nlsmex_dsytrd
#define dsytrf nlsmex_dsytrf
#define dsytrf_ nlsmex_dsytrf
#define dsytri nlsmex_dsytri
#define dsytri_ nlsmex_dsytri
#define dsytri2 nlsmex_dsytri2
#define dsytri2_ nlsmex_dsytri2
#define dsytri2x nlsmex_dsytri2x
#define dsytri2x_ nlsmex_dsytri2x
#define dsytrs nlsmex_dsytrs
#define dsytrs_ nlsmex_dsytrs
#define dsytrs2 nlsmex_dsytrs2
#define dsytrs2_ nlsmex_dsytrs2
#define dtbcon nlsmex_dtbcon
#define dtbcon_ nlsmex_dtbcon
#define dtbrfs nlsmex_dtbrfs
#define dtbrfs_ nlsmex_dtbrfs
#define dtbtrs nlsmex_dtbtrs
#define dtbtrs_ nlsmex_dtbtrs
#define dtfsm nlsmex_dtfsm
#define dtfsm_ nlsmex_dtfsm
#define dtftri nlsmex_dtftri
#define dtftri_ nlsmex_dtftri
#define dtfttp nlsmex_dtfttp
#define dtfttp_ nlsmex_dtfttp
#define dtfttr nlsmex_dtfttr
#define dtfttr_ nlsmex_dtfttr
#define dtgevc nlsmex_dtgevc
#define dtgevc_ nlsmex_dtgevc
#define dtgexc nlsmex_dtgexc
#define dtgexc_ nlsmex_dtgexc
#define dtgsen nlsmex_dtgsen
#define dtgsen_ nlsmex_dtgsen
#define dtgsja nlsmex_dtgsja
#define dtgsja_ nlsmex_dtgsja
#define dtpcon nlsmex_dtpcon
#define dtpcon_ nlsmex_dtpcon
#define dtpmqrt nlsmex_dtpmqrt
#define dtpmqrt_ nlsmex_dtpmqrt
#define dtpqrt nlsmex_dtpqrt
#define dtpqrt_ nlsmex_dtpqrt
#define dtpqrt2 nlsmex_dtpqrt2
#define dtpqrt2_ nlsmex_dtpqrt2
#define dtprfs nlsmex_dtprfs
#define dtprfs_ nlsmex_dtprfs
#define dtptri nlsmex_dtptri
#define dtptri_ nlsmex_dtptri
#define dtptrs nlsmex_dtptrs
#define dtptrs_ nlsmex_dtptrs
#define dtpttf nlsmex_dtpttf
#define dtpttf_ nlsmex_dtpttf
#define dtpttr nlsmex_dtpttr
#define dtpttr_ nlsmex_dtpttr
#define dtrcon nlsmex_dtrcon
#define dtrcon_ nlsmex_dtrcon
#define dtrevc nlsmex_dtrevc
#define dtrevc_ nlsmex_dtrevc
#define dtrexc nlsmex_dtrexc
#define dtrexc_ nlsmex_dtrexc
#define dtrrfs nlsmex_dtrrfs
#define dtrrfs_ nlsmex_dtrrfs
#define dtrsen nlsmex_dtrsen
#define dtrsen_ nlsmex_dtrsen
#define dtrsyl nlsmex_dtrsyl
#define dtrsyl_ nlsmex_dtrsyl
#define dtrtri nlsmex_dtrtri
#define dtrtri_ nlsmex_dtrtri
#define dtrtrs nlsmex_dtrtrs
#define dtrtrs_ nlsmex_dtrtrs
#define dtrttf nlsmex_dtrttf
#define dtrttf_ nlsmex_dtrttf
#define dtrttp nlsmex_dtrttp
#define dtrttp_ nlsmex_dtrttp
#define dtzrzf nlsmex_dtzrzf
#define dtzrzf_ nlsmex_dtzrzf
#define sbbcsd nlsmex_sbbcsd
#define sbbcsd_ nlsmex_sbbcsd
#define sbdsqr nlsmex_sbdsqr
#define sbdsqr_ nlsmex_sbdsqr
#define sdisna nlsmex_sdisna
#define sdisna_ nlsmex_sdisna
#define sgbbrd nlsmex_sgbbrd
#define sgbbrd_ nlsmex_sgbbrd
#define sgbcon nlsmex_sgbcon
#define sgbcon_ nlsmex_sgbcon
#define sgbequ nlsmex_sgbequ
#define sgbequ_ nlsmex_sgbequ
#define sgbequb nlsmex_sgbequb
#define sgbequb_ nlsmex_sgbequb
#define sgbrfs nlsmex_sgbrfs
#define sgbrfs_ nlsmex_sgbrfs
#define sgbsv nlsmex_sgbsv
#define sgbsv_ nlsmex_sgbsv
#define sgbsvx nlsmex_sgbsvx
#define sgbsvx_ nlsmex_sgbsvx
#define sgbtrf nlsmex_sgbtrf
#define sgbtrf_ nlsmex_sgbtrf
#define sgbtrs nlsmex_sgbtrs
#define sgbtrs_ nlsmex_sgbtrs
#define sgebak nlsmex_sgebak
#define sgebak_ nlsmex_sgebak
#define sgebal nlsmex_sgebal
#define sgebal_ nlsmex_sgebal
#define sgebrd nlsmex_sgebrd
#define sgebrd_ nlsmex_sgebrd
#define sgecon nlsmex_sgecon
#define sgecon_ nlsmex_sgecon
#define sgeequ nlsmex_sgeequ
#define sgeequ_ nlsmex_sgeequ
#define sgeequb nlsmex_sgeequb
#define sgeequb_ nlsmex_sgeequb
#define sgees nlsmex_sgees
#define sgees_ nlsmex_sgees
#define sgeesx nlsmex_sgeesx
#define sgeesx_ nlsmex_sgeesx
#define sgeev nlsmex_sgeev
#define sgeev_ nlsmex_sgeev
#define sgeevx nlsmex_sgeevx
#define sgeevx_ nlsmex_sgeevx
#define sgehrd nlsmex_sgehrd
#define sgehrd_ nlsmex_sgehrd
#define sgelq2 nlsmex_sgelq2
#define sgelq2_ nlsmex_sgelq2
#define sgelqf nlsmex_sgelqf
#define sgelqf_ nlsmex_sgelqf
#define sgels nlsmex_sgels
#define sgels_ nlsmex_sgels
#define sgelsd nlsmex_sgelsd
#define sgelsd_ nlsmex_sgelsd
#define sgelss nlsmex_sgelss
#define sgelss_ nlsmex_sgelss
#define sgelsy nlsmex_sgelsy
#define sgelsy_ nlsmex_sgelsy
#define sgemqrt nlsmex_sgemqrt
#define sgemqrt_ nlsmex_sgemqrt
#define sgeqlf nlsmex_sgeqlf
#define sgeqlf_ nlsmex_sgeqlf
#define sgeqp3 nlsmex_sgeqp3
#define sgeqp3_ nlsmex_sgeqp3
#define sgeqr2 nlsmex_sgeqr2
#define sgeqr2_ nlsmex_sgeqr2
#define sgeqrf nlsmex_sgeqrf
#define sgeqrf_ nlsmex_sgeqrf
#define sgeqrfp nlsmex_sgeqrfp
#define sgeqrfp_ nlsmex_sgeqrfp
#define sgeqrt nlsmex_sgeqrt
#define sgeqrt_ nlsmex_sgeqrt
#define sgeqrt2 nlsmex_sgeqrt2
#define sgeqrt2_ nlsmex_sgeqrt2
#define sgeqrt3 nlsmex_sgeqrt3
#define sgeqrt3_ nlsmex_sgeqrt3
#define sgerfs nlsmex_sgerfs
#define sgerfs_ nlsmex_sgerfs
#define sgerqf nlsmex_sgerqf
#define sgerqf_ nlsmex_sgerqf
#define sgesdd nlsmex_sgesdd
#define sgesdd_ nlsmex_sgesdd
#define sgesv nlsmex_sgesv
#define sgesv_ nlsmex_sgesv
#define sgesvd nlsmex_sgesvd
#define sgesvd_ nlsmex_sgesvd
#define sgesvx nlsmex_sgesvx
#define sgesvx_ nlsmex_sgesvx
#define sgetf2 nlsmex_sgetf2
#define sgetf2_ nlsmex_sgetf2
#define sgetrf nlsmex_sgetrf
#define sgetrf_ nlsmex_sgetrf
#define sgetri nlsmex_sgetri
#define sgetri_ nlsmex_sgetri
#define sgetrs nlsmex_sgetrs
#define sgetrs_ nlsmex_sgetrs
#define sggbak nlsmex_sggbak
#define sggbak_ nlsmex_sggbak
#define sggbal nlsmex_sggbal
#define sggbal_ nlsmex_sggbal
#define sgges nlsmex_sgges
#define sgges_ nlsmex_sgges
#define sggesx nlsmex_sggesx
#define sggesx_ nlsmex_sggesx
#define sggev nlsmex_sggev
#define sggev_ nlsmex_sggev
#define sggevx nlsmex_sggevx
#define sggevx_ nlsmex_sggevx
#define sggglm nlsmex_sggglm
#define sggglm_ nlsmex_sggglm
#define sgghrd nlsmex_sgghrd
#define sgghrd_ nlsmex_sgghrd
#define sgglse nlsmex_sgglse
#define sgglse_ nlsmex_sgglse
#define sggqrf nlsmex_sggqrf
#define sggqrf_ nlsmex_sggqrf
#define sggrqf nlsmex_sggrqf
#define sggrqf_ nlsmex_sggrqf
#define sgtcon nlsmex_sgtcon
#define sgtcon_ nlsmex_sgtcon
#define sgtrfs nlsmex_sgtrfs
#define sgtrfs_ nlsmex_sgtrfs
#define sgtsv nlsmex_sgtsv
#define sgtsv_ nlsmex_sgtsv
#define sgtsvx nlsmex_sgtsvx
#define sgtsvx_ nlsmex_sgtsvx
#define sgttrf nlsmex_sgttrf
#define sgttrf_ nlsmex_sgttrf
#define sgttrs nlsmex_sgttrs
#define sgttrs_ nlsmex_sgttrs
#define shgeqz nlsmex_shgeqz
#define shgeqz_ nlsmex_shgeqz
#define shseqr nlsmex_shseqr
#define shseqr_ nlsmex_shseqr
#define slacpy nlsmex_slacpy
#define slacpy_ nlsmex_slacpy
#define slag2d nlsmex_slag2d
#define slag2d_ nlsmex_slag2d
#define slamch nlsmex_slamch
#define slamch_ nlsmex_slamch
#define slange nlsmex_slange
#define slange_ nlsmex_slange
#define slansy nlsmex_slansy
#define slansy_ nlsmex_slansy
#define slantr nlsmex_slantr
#define slantr_ nlsmex_slantr
#define slapy2 nlsmex_slapy2
#define slapy2_ nlsmex_slapy2
#define slapy3 nlsmex_slapy3
#define slapy3_ nlsmex_slapy3
#define slarfb nlsmex_slarfb
#define slarfb_ nlsmex_slarfb
#define slarfg nlsmex_slarfg
#define slarfg_ nlsmex_slarfg
#define slarft nlsmex_slarft
#define slarft_ nlsmex_slarft
#define slarfx nlsmex_slarfx
#define slarfx_ nlsmex_slarfx
#define slartgp nlsmex_slartgp
#define slartgp_ nlsmex_slartgp
#define slartgs nlsmex_slartgs
#define slartgs_ nlsmex_slartgs
#define slaset nlsmex_slaset
#define slaset_ nlsmex_slaset
#define slasrt nlsmex_slasrt
#define slasrt_ nlsmex_slasrt
#define slaswp nlsmex_slaswp
#define slaswp_ nlsmex_slaswp
#define slauum nlsmex_slauum
#define slauum_ nlsmex_slauum
#define sopgtr nlsmex_sopgtr
#define sopgtr_ nlsmex_sopgtr
#define sopmtr nlsmex_sopmtr
#define sopmtr_ nlsmex_sopmtr
#define sorbdb nlsmex_sorbdb
#define sorbdb_ nlsmex_sorbdb
#define sorgbr nlsmex_sorgbr
#define sorgbr_ nlsmex_sorgbr
#define sorghr nlsmex_sorghr
#define sorghr_ nlsmex_sorghr
#define sorglq nlsmex_sorglq
#define sorglq_ nlsmex_sorglq
#define sorgql nlsmex_sorgql
#define sorgql_ nlsmex_sorgql
#define sorgqr nlsmex_sorgqr
#define sorgqr_ nlsmex_sorgqr
#define sorgrq nlsmex_sorgrq
#define sorgrq_ nlsmex_sorgrq
#define sorgtr nlsmex_sorgtr
#define sorgtr_ nlsmex_sorgtr
#define sormbr nlsmex_sormbr
#define sormbr_ nlsmex_sormbr
#define sormhr nlsmex_sormhr
#define sormhr_ nlsmex_sormhr
#define sormlq nlsmex_sormlq
#define sormlq_ nlsmex_sormlq
#define sormql nlsmex_sormql
#define sormql_ nlsmex_sormql
#define sormqr nlsmex_sormqr
#define sormqr_ nlsmex_sormqr
#define sormrq nlsmex_sormrq
#define sormrq_ nlsmex_sormrq
#define sormrz nlsmex_sormrz
#define sormrz_ nlsmex_sormrz
#define sormtr nlsmex_sormtr
#define sormtr_ nlsmex_sormtr
#define spbcon nlsmex_spbcon
#define spbcon_ nlsmex_spbcon
#define spbequ nlsmex_spbequ
#define spbequ_ nlsmex_spbequ
#define spbrfs nlsmex_spbrfs
#define spbrfs_ nlsmex_spbrfs
#define spbstf nlsmex_spbstf
#define spbstf_ nlsmex_spbstf
#define spbsv nlsmex_spbsv
#define spbsv_ nlsmex_spbsv
#define spbsvx nlsmex_spbsvx
#define spbsvx_ nlsmex_spbsvx
#define spbtrf nlsmex_spbtrf
#define spbtrf_ nlsmex_spbtrf
#define spbtrs nlsmex_spbtrs
#define spbtrs_ nlsmex_spbtrs
#define spftrf nlsmex_spftrf
#define spftrf_ nlsmex_spftrf
#define spftri nlsmex_spftri
#define spftri_ nlsmex_spftri
#define spftrs nlsmex_spftrs
#define spftrs_ nlsmex_spftrs
#define spocon nlsmex_spocon
#define spocon_ nlsmex_spocon
#define spoequ nlsmex_spoequ
#define spoequ_ nlsmex_spoequ
#define spoequb nlsmex_spoequb
#define spoequb_ nlsmex_spoequb
#define sporfs nlsmex_sporfs
#define sporfs_ nlsmex_sporfs
#define sposv nlsmex_sposv
#define sposv_ nlsmex_sposv
#define sposvx nlsmex_sposvx
#define sposvx_ nlsmex_sposvx
#define spotrf nlsmex_spotrf
#define spotrf_ nlsmex_spotrf
#define spotri nlsmex_spotri
#define spotri_ nlsmex_spotri
#define spotrs nlsmex_spotrs
#define spotrs_ nlsmex_spotrs
#define sppcon nlsmex_sppcon
#define sppcon_ nlsmex_sppcon
#define sppequ nlsmex_sppequ
#define sppequ_ nlsmex_sppequ
#define spprfs nlsmex_spprfs
#define spprfs_ nlsmex_spprfs
#define sppsv nlsmex_sppsv
#define sppsv_ nlsmex_sppsv
#define sppsvx nlsmex_sppsvx
#define sppsvx_ nlsmex_sppsvx
#define spptrf nlsmex_spptrf
#define spptrf_ nlsmex_spptrf
#define spptri nlsmex_spptri
#define spptri_ nlsmex_spptri
#define spptrs nlsmex_spptrs
#define spptrs_ nlsmex_spptrs
#define spstrf nlsmex_spstrf
#define spstrf_ nlsmex_spstrf
#define sptcon nlsmex_sptcon
#define sptcon_ nlsmex_sptcon
#define spteqr nlsmex_spteqr
#define spteqr_ nlsmex_spteqr
#define sptrfs nlsmex_sptrfs
#define sptrfs_ nlsmex_sptrfs
#define sptsv nlsmex_sptsv
#define sptsv_ nlsmex_sptsv
#define sptsvx nlsmex_sptsvx
#define sptsvx_ nlsmex_sptsvx
#define spttrf nlsmex_spttrf
#define spttrf_ nlsmex_spttrf
#define spttrs nlsmex_spttrs
#define spttrs_ nlsmex_spttrs
#define ssbev nlsmex_ssbev
#define ssbev_ nlsmex_ssbev
#define ssbevd nlsmex_ssbevd
#define ssbevd_ nlsmex_ssbevd
#define ssbevx nlsmex_ssbevx
#define ssbevx_ nlsmex_ssbevx
#define ssbgst nlsmex_ssbgst
#define ssbgst_ nlsmex_ssbgst
#define ssbgv nlsmex_ssbgv
#define ssbgv_ nlsmex_ssbgv
#define ssbgvd nlsmex_ssbgvd
#define ssbgvd_ nlsmex_ssbgvd
#define ssbgvx nlsmex_ssbgvx
#define ssbgvx_ nlsmex_ssbgvx
#define ssbtrd nlsmex_ssbtrd
#define ssbtrd_ nlsmex_ssbtrd
#define ssfrk nlsmex_ssfrk
#define ssfrk_ nlsmex_ssfrk
#define sspcon nlsmex_sspcon
#define sspcon_ nlsmex_sspcon
#define sspev nlsmex_sspev
#define sspev_ nlsmex_sspev
#define sspevd nlsmex_sspevd
#define sspevd_ nlsmex_sspevd
#define sspevx nlsmex_sspevx
#define sspevx_ nlsmex_sspevx
#define sspgst nlsmex_sspgst
#define sspgst_ nlsmex_sspgst
#define sspgv nlsmex_sspgv
#define sspgv_ nlsmex_sspgv
#define sspgvd nlsmex_sspgvd
#define sspgvd_ nlsmex_sspgvd
#define sspgvx nlsmex_sspgvx
#define sspgvx_ nlsmex_sspgvx
#define ssprfs nlsmex_ssprfs
#define ssprfs_ nlsmex_ssprfs
#define sspsv nlsmex_sspsv
#define sspsv_ nlsmex_sspsv
#define sspsvx nlsmex_sspsvx
#define sspsvx_ nlsmex_sspsvx
#define ssptrd nlsmex_ssptrd
#define ssptrd_ nlsmex_ssptrd
#define ssptrf nlsmex_ssptrf
#define ssptrf_ nlsmex_ssptrf
#define ssptri nlsmex_ssptri
#define ssptri_ nlsmex_ssptri
#define ssptrs nlsmex_ssptrs
#define ssptrs_ nlsmex_ssptrs
#define sstedc nlsmex_sstedc
#define sstedc_ nlsmex_sstedc
#define ssteqr nlsmex_ssteqr
#define ssteqr_ nlsmex_ssteqr
#define ssterf nlsmex_ssterf
#define ssterf_ nlsmex_ssterf
#define sstev nlsmex_sstev
#define sstev_ nlsmex_sstev
#define sstevd nlsmex_sstevd
#define sstevd_ nlsmex_sstevd
#define sstevr nlsmex_sstevr
#define sstevr_ nlsmex_sstevr
#define sstevx nlsmex_sstevx
#define sstevx_ nlsmex_sstevx
#define ssycon nlsmex_ssycon
#define ssycon_ nlsmex_ssycon
#define ssyequb nlsmex_ssyequb
#define ssyequb_ nlsmex_ssyequb
#define ssyev nlsmex_ssyev
#define ssyev_ nlsmex_ssyev
#define ssyevd nlsmex_ssyevd
#define ssyevd_ nlsmex_ssyevd
#define ssyevr nlsmex_ssyevr
#define ssyevr_ nlsmex_ssyevr
#define ssyevx nlsmex_ssyevx
#define ssyevx_ nlsmex_ssyevx
#define ssygst nlsmex_ssygst
#define ssygst_ nlsmex_ssygst
#define ssygv nlsmex_ssygv
#define ssygv_ nlsmex_ssygv
#define ssygvd nlsmex_ssygvd
#define ssygvd_ nlsmex_ssygvd
#define ssygvx nlsmex_ssygvx
#define ssygvx_ nlsmex_ssygvx
#define ssyrfs nlsmex_ssyrfs
#define ssyrfs_ nlsmex_ssyrfs
#define ssysv nlsmex_ssysv
#define ssysv_ nlsmex_ssysv
#define ssysvx nlsmex_ssysvx
#define ssysvx_ nlsmex_ssysvx
#define ssyswapr nlsmex_ssyswapr
#define ssyswapr_ nlsmex_ssyswapr
#define ssytrd nlsmex_ssytrd
#define ssytrd_ nlsmex_ssytrd
#define ssytrf nlsmex_ssytrf
#define ssytrf_ nlsmex_ssytrf
#define ssytri nlsmex_ssytri
#define ssytri_ nlsmex_ssytri
#define ssytri2 nlsmex_ssytri2
#define ssytri2_ nlsmex_ssytri2
#define ssytri2x nlsmex_ssytri2x
#define ssytri2x_ nlsmex_ssytri2x
#define ssytrs nlsmex_ssytrs
#define ssytrs_ nlsmex_ssytrs
#define ssytrs2 nlsmex_ssytrs2
#define ssytrs2_ nlsmex_ssytrs2
#define stbcon nlsmex_stbcon
#define stbcon_ nlsmex_stbcon
#define stbrfs nlsmex_stbrfs
#define stbrfs_ nlsmex_stbrfs
#define stbtrs nlsmex_stbtrs
#define stbtrs_ nlsmex_stbtrs
#define stfsm nlsmex_stfsm
#define stfsm_ nlsmex_stfsm
#define stftri nlsmex_stftri
#define stftri_ nlsmex_stftri
#define stfttp nlsmex_stfttp
#define stfttp_ nlsmex_stfttp
#define stfttr nlsmex_stfttr
#define stfttr_ nlsmex_stfttr
#define stgevc nlsmex_stgevc
#define stgevc_ nlsmex_stgevc
#define stgexc nlsmex_stgexc
#define stgexc_ nlsmex_stgexc
#define stgsen nlsmex_stgsen
#define stgsen_ nlsmex_stgsen
#define stgsja nlsmex_stgsja
#define stgsja_ nlsmex_stgsja
#define stpcon nlsmex_stpcon
#define stpcon_ nlsmex_stpcon
#define stpmqrt nlsmex_stpmqrt
#define stpmqrt_ nlsmex_stpmqrt
#define stpqrt2 nlsmex_stpqrt2
#define stpqrt2_ nlsmex_stpqrt2
#define stprfs nlsmex_stprfs
#define stprfs_ nlsmex_stprfs
#define stptri nlsmex_stptri
#define stptri_ nlsmex_stptri
#define stptrs nlsmex_stptrs
#define stptrs_ nlsmex_stptrs
#define stpttf nlsmex_stpttf
#define stpttf_ nlsmex_stpttf
#define stpttr nlsmex_stpttr
#define stpttr_ nlsmex_stpttr
#define strcon nlsmex_strcon
#define strcon_ nlsmex_strcon
#define strevc nlsmex_strevc
#define strevc_ nlsmex_strevc
#define strexc nlsmex_strexc
#define strexc_ nlsmex_strexc
#define strrfs nlsmex_strrfs
#define strrfs_ nlsmex_strrfs
#define strsen nlsmex_strsen
#define strsen_ nlsmex_strsen
#define strsyl nlsmex_strsyl
#define strsyl_ nlsmex_strsyl
#define strtri nlsmex_strtri
#define strtri_ nlsmex_strtri
#define strtrs nlsmex_strtrs
#define strtrs_ nlsmex_strtrs
#define strttf nlsmex_strttf
#define strttf_ nlsmex_strttf
#define strttp nlsmex_strttp
#define strttp_ nlsmex_strttp
#define stzrzf nlsmex_stzrzf
#define stzrzf_ nlsmex_stzrzf
#define zbbcsd nlsmex_zbbcsd
#define zbbcsd_ nlsmex_zbbcsd
#define zbdsqr nlsmex_zbdsqr
#define zbdsqr_ nlsmex_zbdsqr
#define zcgesv nlsmex_zcgesv
#define zcgesv_ nlsmex_zcgesv
#define zcposv nlsmex_zcposv
#define zcposv_ nlsmex_zcposv
#define zgbbrd nlsmex_zgbbrd
#define zgbbrd_ nlsmex_zgbbrd
#define zgbcon nlsmex_zgbcon
#define zgbcon_ nlsmex_zgbcon
#define zgbequ nlsmex_zgbequ
#define zgbequ_ nlsmex_zgbequ
#define zgbequb nlsmex_zgbequb
#define zgbequb_ nlsmex_zgbequb
#define zgbrfs nlsmex_zgbrfs
#define zgbrfs_ nlsmex_zgbrfs
#define zgbsv nlsmex_zgbsv
#define zgbsv_ nlsmex_zgbsv
#define zgbsvx nlsmex_zgbsvx
#define zgbsvx_ nlsmex_zgbsvx
#define zgbtrf nlsmex_zgbtrf
#define zgbtrf_ nlsmex_zgbtrf
#define zgbtrs nlsmex_zgbtrs
#define zgbtrs_ nlsmex_zgbtrs
#define zgebak nlsmex_zgebak
#define zgebak_ nlsmex_zgebak
#define zgebal nlsmex_zgebal
#define zgebal_ nlsmex_zgebal
#define zgebrd nlsmex_zgebrd
#define zgebrd_ nlsmex_zgebrd
#define zgecon nlsmex_zgecon
#define zgecon_ nlsmex_zgecon
#define zgeequ nlsmex_zgeequ
#define zgeequ_ nlsmex_zgeequ
#define zgeequb nlsmex_zgeequb
#define zgeequb_ nlsmex_zgeequb
#define zgees nlsmex_zgees
#define zgees_ nlsmex_zgees
#define zgeesx nlsmex_zgeesx
#define zgeesx_ nlsmex_zgeesx
#define zgeev nlsmex_zgeev
#define zgeev_ nlsmex_zgeev
#define zgeevx nlsmex_zgeevx
#define zgeevx_ nlsmex_zgeevx
#define zgehrd nlsmex_zgehrd
#define zgehrd_ nlsmex_zgehrd
#define zgelq2 nlsmex_zgelq2
#define zgelq2_ nlsmex_zgelq2
#define zgelqf nlsmex_zgelqf
#define zgelqf_ nlsmex_zgelqf
#define zgels nlsmex_zgels
#define zgels_ nlsmex_zgels
#define zgelsd nlsmex_zgelsd
#define zgelsd_ nlsmex_zgelsd
#define zgelss nlsmex_zgelss
#define zgelss_ nlsmex_zgelss
#define zgelsy nlsmex_zgelsy
#define zgelsy_ nlsmex_zgelsy
#define zgemqrt nlsmex_zgemqrt
#define zgemqrt_ nlsmex_zgemqrt
#define zgeqlf nlsmex_zgeqlf
#define zgeqlf_ nlsmex_zgeqlf
#define zgeqp3 nlsmex_zgeqp3
#define zgeqp3_ nlsmex_zgeqp3
#define zgeqr2 nlsmex_zgeqr2
#define zgeqr2_ nlsmex_zgeqr2
#define zgeqrf nlsmex_zgeqrf
#define zgeqrf_ nlsmex_zgeqrf
#define zgeqrfp nlsmex_zgeqrfp
#define zgeqrfp_ nlsmex_zgeqrfp
#define zgeqrt nlsmex_zgeqrt
#define zgeqrt_ nlsmex_zgeqrt
#define zgeqrt2 nlsmex_zgeqrt2
#define zgeqrt2_ nlsmex_zgeqrt2
#define zgeqrt3 nlsmex_zgeqrt3
#define zgeqrt3_ nlsmex_zgeqrt3
#define zgerfs nlsmex_zgerfs
#define zgerfs_ nlsmex_zgerfs
#define zgerqf nlsmex_zgerqf
#define zgerqf_ nlsmex_zgerqf
#define zgesdd nlsmex_zgesdd
#define zgesdd_ nlsmex_zgesdd
#define zgesv nlsmex_zgesv
#define zgesv_ nlsmex_zgesv
#define zgesvd nlsmex_zgesvd
#define zgesvd_ nlsmex_zgesvd
#define zgesvx nlsmex_zgesvx
#define zgesvx_ nlsmex_zgesvx
#define zgetf2 nlsmex_zgetf2
#define zgetf2_ nlsmex_zgetf2
#define zgetrf nlsmex_zgetrf
#define zgetrf_ nlsmex_zgetrf
#define zgetri nlsmex_zgetri
#define zgetri_ nlsmex_zgetri
#define zgetrs nlsmex_zgetrs
#define zgetrs_ nlsmex_zgetrs
#define zggbak nlsmex_zggbak
#define zggbak_ nlsmex_zggbak
#define zggbal nlsmex_zggbal
#define zggbal_ nlsmex_zggbal
#define zgges nlsmex_zgges
#define zgges_ nlsmex_zgges
#define zggesx nlsmex_zggesx
#define zggesx_ nlsmex_zggesx
#define zggev nlsmex_zggev
#define zggev_ nlsmex_zggev
#define zggevx nlsmex_zggevx
#define zggevx_ nlsmex_zggevx
#define zggglm nlsmex_zggglm
#define zggglm_ nlsmex_zggglm
#define zgghrd nlsmex_zgghrd
#define zgghrd_ nlsmex_zgghrd
#define zgglse nlsmex_zgglse
#define zgglse_ nlsmex_zgglse
#define zggqrf nlsmex_zggqrf
#define zggqrf_ nlsmex_zggqrf
#define zggrqf nlsmex_zggrqf
#define zggrqf_ nlsmex_zggrqf
#define zgtcon nlsmex_zgtcon
#define zgtcon_ nlsmex_zgtcon
#define zgtrfs nlsmex_zgtrfs
#define zgtrfs_ nlsmex_zgtrfs
#define zgtsv nlsmex_zgtsv
#define zgtsv_ nlsmex_zgtsv
#define zgtsvx nlsmex_zgtsvx
#define zgtsvx_ nlsmex_zgtsvx
#define zgttrf nlsmex_zgttrf
#define zgttrf_ nlsmex_zgttrf
#define zgttrs nlsmex_zgttrs
#define zgttrs_ nlsmex_zgttrs
#define zhbev nlsmex_zhbev
#define zhbev_ nlsmex_zhbev
#define zhbevd nlsmex_zhbevd
#define zhbevd_ nlsmex_zhbevd
#define zhbevx nlsmex_zhbevx
#define zhbevx_ nlsmex_zhbevx
#define zhbgst nlsmex_zhbgst
#define zhbgst_ nlsmex_zhbgst
#define zhbgv nlsmex_zhbgv
#define zhbgv_ nlsmex_zhbgv
#define zhbgvd nlsmex_zhbgvd
#define zhbgvd_ nlsmex_zhbgvd
#define zhbgvx nlsmex_zhbgvx
#define zhbgvx_ nlsmex_zhbgvx
#define zhbtrd nlsmex_zhbtrd
#define zhbtrd_ nlsmex_zhbtrd
#define zhecon nlsmex_zhecon
#define zhecon_ nlsmex_zhecon
#define zheequb nlsmex_zheequb
#define zheequb_ nlsmex_zheequb
#define zheev nlsmex_zheev
#define zheev_ nlsmex_zheev
#define zheevd nlsmex_zheevd
#define zheevd_ nlsmex_zheevd
#define zheevr nlsmex_zheevr
#define zheevr_ nlsmex_zheevr
#define zheevx nlsmex_zheevx
#define zheevx_ nlsmex_zheevx
#define zhegst nlsmex_zhegst
#define zhegst_ nlsmex_zhegst
#define zhegv nlsmex_zhegv
#define zhegv_ nlsmex_zhegv
#define zhegvd nlsmex_zhegvd
#define zhegvd_ nlsmex_zhegvd
#define zhegvx nlsmex_zhegvx
#define zhegvx_ nlsmex_zhegvx
#define zherfs nlsmex_zherfs
#define zherfs_ nlsmex_zherfs
#define zhesv nlsmex_zhesv
#define zhesv_ nlsmex_zhesv
#define zhesvx nlsmex_zhesvx
#define zhesvx_ nlsmex_zhesvx
#define zheswapr nlsmex_zheswapr
#define zheswapr_ nlsmex_zheswapr
#define zhetrd nlsmex_zhetrd
#define zhetrd_ nlsmex_zhetrd
#define zhetrf nlsmex_zhetrf
#define zhetrf_ nlsmex_zhetrf
#define zhetri nlsmex_zhetri
#define zhetri_ nlsmex_zhetri
#define zhetri2 nlsmex_zhetri2
#define zhetri2_ nlsmex_zhetri2
#define zhetri2x nlsmex_zhetri2x
#define zhetri2x_ nlsmex_zhetri2x
#define zhetrs nlsmex_zhetrs
#define zhetrs_ nlsmex_zhetrs
#define zhetrs2 nlsmex_zhetrs2
#define zhetrs2_ nlsmex_zhetrs2
#define zhfrk nlsmex_zhfrk
#define zhfrk_ nlsmex_zhfrk
#define zhgeqz nlsmex_zhgeqz
#define zhgeqz_ nlsmex_zhgeqz
#define zhpcon nlsmex_zhpcon
#define zhpcon_ nlsmex_zhpcon
#define zhpev nlsmex_zhpev
#define zhpev_ nlsmex_zhpev
#define zhpevd nlsmex_zhpevd
#define zhpevd_ nlsmex_zhpevd
#define zhpevx nlsmex_zhpevx
#define zhpevx_ nlsmex_zhpevx
#define zhpgst nlsmex_zhpgst
#define zhpgst_ nlsmex_zhpgst
#define zhpgv nlsmex_zhpgv
#define zhpgv_ nlsmex_zhpgv
#define zhpgvd nlsmex_zhpgvd
#define zhpgvd_ nlsmex_zhpgvd
#define zhpgvx nlsmex_zhpgvx
#define zhpgvx_ nlsmex_zhpgvx
#define zhprfs nlsmex_zhprfs
#define zhprfs_ nlsmex_zhprfs
#define zhpsv nlsmex_zhpsv
#define zhpsv_ nlsmex_zhpsv
#define zhpsvx nlsmex_zhpsvx
#define zhpsvx_ nlsmex_zhpsvx
#define zhptrd nlsmex_zhptrd
#define zhptrd_ nlsmex_zhptrd
#define zhptrf nlsmex_zhptrf
#define zhptrf_ nlsmex_zhptrf
#define zhptri nlsmex_zhptri
#define zhptri_ nlsmex_zhptri
#define zhptrs nlsmex_zhptrs
#define zhptrs_ nlsmex_zhptrs
#define zhseqr nlsmex_zhseqr
#define zhseqr_ nlsmex_zhseqr
#define zlacgv nlsmex_zlacgv
#define zlacgv_ nlsmex_zlacgv
#define zlacpy nlsmex_zlacpy
#define zlacpy_ nlsmex_zlacpy
#define zlag2c nlsmex_zlag2c
#define zlag2c_ nlsmex_zlag2c
#define zlange nlsmex_zlange
#define zlange_ nlsmex_zlange
#define zlanhe nlsmex_zlanhe
#define zlanhe_ nlsmex_zlanhe
#define zlansy nlsmex_zlansy
#define zlansy_ nlsmex_zlansy
#define zlantr nlsmex_zlantr
#define zlantr_ nlsmex_zlantr
#define zlarfb nlsmex_zlarfb
#define zlarfb_ nlsmex_zlarfb
#define zlarfg nlsmex_zlarfg
#define zlarfg_ nlsmex_zlarfg
#define zlarft nlsmex_zlarft
#define zlarft_ nlsmex_zlarft
#define zlarfx nlsmex_zlarfx
#define zlarfx_ nlsmex_zlarfx
#define zlaset nlsmex_zlaset
#define zlaset_ nlsmex_zlaset
#define zlaswp nlsmex_zlaswp
#define zlaswp_ nlsmex_zlaswp
#define zlauum nlsmex_zlauum
#define zlauum_ nlsmex_zlauum
#define zpbcon nlsmex_zpbcon
#define zpbcon_ nlsmex_zpbcon
#define zpbequ nlsmex_zpbequ
#define zpbequ_ nlsmex_zpbequ
#define zpbrfs nlsmex_zpbrfs
#define zpbrfs_ nlsmex_zpbrfs
#define zpbstf nlsmex_zpbstf
#define zpbstf_ nlsmex_zpbstf
#define zpbsv nlsmex_zpbsv
#define zpbsv_ nlsmex_zpbsv
#define zpbsvx nlsmex_zpbsvx
#define zpbsvx_ nlsmex_zpbsvx
#define zpbtrf nlsmex_zpbtrf
#define zpbtrf_ nlsmex_zpbtrf
#define zpbtrs nlsmex_zpbtrs
#define zpbtrs_ nlsmex_zpbtrs
#define zpftrf nlsmex_zpftrf
#define zpftrf_ nlsmex_zpftrf
#define zpftri nlsmex_zpftri
#define zpftri_ nlsmex_zpftri
#define zpftrs nlsmex_zpftrs
#define zpftrs_ nlsmex_zpftrs
#define zpocon nlsmex_zpocon
#define zpocon_ nlsmex_zpocon
#define zpoequ nlsmex_zpoequ
#define zpoequ_ nlsmex_zpoequ
#define zpoequb nlsmex_zpoequb
#define zpoequb_ nlsmex_zpoequb
#define zporfs nlsmex_zporfs
#define zporfs_ nlsmex_zporfs
#define zposv nlsmex_zposv
#define zposv_ nlsmex_zposv
#define zposvx nlsmex_zposvx
#define zposvx_ nlsmex_zposvx
#define zpotrf nlsmex_zpotrf
#define zpotrf_ nlsmex_zpotrf
#define zpotri nlsmex_zpotri
#define zpotri_ nlsmex_zpotri
#define zpotrs nlsmex_zpotrs
#define zpotrs_ nlsmex_zpotrs
#define zppcon nlsmex_zppcon
#define zppcon_ nlsmex_zppcon
#define zppequ nlsmex_zppequ
#define zppequ_ nlsmex_zppequ
#define zpprfs nlsmex_zpprfs
#define zpprfs_ nlsmex_zpprfs
#define zppsv nlsmex_zppsv
#define zppsv_ nlsmex_zppsv
#define zppsvx nlsmex_zppsvx
#define zppsvx_ nlsmex_zppsvx
#define zpptrf nlsmex_zpptrf
#define zpptrf_ nlsmex_zpptrf
#define zpptri nlsmex_zpptri
#define zpptri_ nlsmex_zpptri
#define zpptrs nlsmex_zpptrs
#define zpptrs_ nlsmex_zpptrs
#define zpstrf nlsmex_zpstrf
#define zpstrf_ nlsmex_zpstrf
#define zptcon nlsmex_zptcon
#define zptcon_ nlsmex_zptcon
#define zpteqr nlsmex_zpteqr
#define zpteqr_ nlsmex_zpteqr
#define zptrfs nlsmex_zptrfs
#define zptrfs_ nlsmex_zptrfs
#define zptsv nlsmex_zptsv
#define zptsv_ nlsmex_zptsv
#define zptsvx nlsmex_zptsvx
#define zptsvx_ nlsmex_zptsvx
#define zpttrf nlsmex_zpttrf
#define zpttrf_ nlsmex_zpttrf
#define zpttrs nlsmex_zpttrs
#define zpttrs_ nlsmex_zpttrs
#define zspcon nlsmex_zspcon
#define zspcon_ nlsmex_zspcon
#define zsprfs nlsmex_zsprfs
#define zsprfs_ nlsmex_zsprfs
#define zspsv nlsmex_zspsv
#define zspsv_ nlsmex_zspsv
#define zspsvx nlsmex_zspsvx
#define zspsvx_ nlsmex_zspsvx
#define zsptrf nlsmex_zsptrf
#define zsptrf_ nlsmex_zsptrf
#define zsptri nlsmex_zsptri
#define zsptri_ nlsmex_zsptri
#define zsptrs nlsmex_zsptrs
#define zsptrs_ nlsmex_zsptrs
#define zstedc nlsmex_zstedc
#define zstedc_ nlsmex_zstedc
#define zsteqr nlsmex_zsteqr
#define zsteqr_ nlsmex_zsteqr
#define zsycon nlsmex_zsycon
#define zsycon_ nlsmex_zsycon
#define zsyequb nlsmex_zsyequb
#define zsyequb_ nlsmex_zsyequb
#define zsyr nlsmex_zsyr
#define zsyr_ nlsmex_zsyr
#define zsyrfs nlsmex_zsyrfs
#define zsyrfs_ nlsmex_zsyrfs
#define zsysv nlsmex_zsysv
#define zsysv_ nlsmex_zsysv
#define zsysvx nlsmex_zsysvx
#define zsysvx_ nlsmex_zsysvx
#define zsyswapr nlsmex_zsyswapr
#define zsyswapr_ nlsmex_zsyswapr
#define zsytrf nlsmex_zsytrf
#define zsytrf_ nlsmex_zsytrf
#define zsytri nlsmex_zsytri
#define zsytri_ nlsmex_zsytri
#define zsytri2 nlsmex_zsytri2
#define zsytri2_ nlsmex_zsytri2
#define zsytri2x nlsmex_zsytri2x
#define zsytri2x_ nlsmex_zsytri2x
#define zsytrs nlsmex_zsytrs
#define zsytrs_ nlsmex_zsytrs
#define zsytrs2 nlsmex_zsytrs2
#define zsytrs2_ nlsmex_zsytrs2
#define ztbcon nlsmex_ztbcon
#define ztbcon_ nlsmex_ztbcon
#define ztbrfs nlsmex_ztbrfs
#define ztbrfs_ nlsmex_ztbrfs
#define ztbtrs nlsmex_ztbtrs
#define ztbtrs_ nlsmex_ztbtrs
#define ztfsm nlsmex_ztfsm
#define ztfsm_ nlsmex_ztfsm
#define ztftri nlsmex_ztftri
#define ztftri_ nlsmex_ztftri
#define ztfttp nlsmex_ztfttp
#define ztfttp_ nlsmex_ztfttp
#define ztfttr nlsmex_ztfttr
#define ztfttr_ nlsmex_ztfttr
#define ztgevc nlsmex_ztgevc
#define ztgevc_ nlsmex_ztgevc
#define ztgexc nlsmex_ztgexc
#define ztgexc_ nlsmex_ztgexc
#define ztgsen nlsmex_ztgsen
#define ztgsen_ nlsmex_ztgsen
#define ztgsja nlsmex_ztgsja
#define ztgsja_ nlsmex_ztgsja
#define ztpcon nlsmex_ztpcon
#define ztpcon_ nlsmex_ztpcon
#define ztpmqrt nlsmex_ztpmqrt
#define ztpmqrt_ nlsmex_ztpmqrt
#define ztpqrt nlsmex_ztpqrt
#define ztpqrt_ nlsmex_ztpqrt
#define ztpqrt2 nlsmex_ztpqrt2
#define ztpqrt2_ nlsmex_ztpqrt2
#define ztprfs nlsmex_ztprfs
#define ztprfs_ nlsmex_ztprfs
#define ztptri nlsmex_ztptri
#define ztptri_ nlsmex_ztptri
#define ztptrs nlsmex_ztptrs
#define ztptrs_ nlsmex_ztptrs
#define ztpttf nlsmex_ztpttf
#define ztpttf_ nlsmex_ztpttf
#define ztpttr nlsmex_ztpttr
#define ztpttr_ nlsmex_ztpttr
#define ztrcon nlsmex_ztrcon
#define ztrcon_ nlsmex_ztrcon
#define ztrevc nlsmex_ztrevc
#define ztrevc_ nlsmex_ztrevc
#define ztrexc nlsmex_ztrexc
#define ztrexc_ nlsmex_ztrexc
#define ztrrfs nlsmex_ztrrfs
#define ztrrfs_ nlsmex_ztrrfs
#define ztrsen nlsmex_ztrsen
#define ztrsen_ nlsmex_ztrsen
#define ztrsyl nlsmex_ztrsyl
#define ztrsyl_ nlsmex_ztrsyl
#define ztrtri nlsmex_ztrtri
#define ztrtri_ nlsmex_ztrtri
#define ztrtrs nlsmex_ztrtrs
#define ztrtrs_ nlsmex_ztrtrs
#define ztrttf nlsmex_ztrttf
#define ztrttf_ nlsmex_ztrttf
#define ztrttp nlsmex_ztrttp
#define ztrttp_ nlsmex_ztrttp
#define ztzrzf nlsmex_ztzrzf
#define ztzrzf_ nlsmex_ztzrzf
#define zunbdb nlsmex_zunbdb
#define zunbdb_ nlsmex_zunbdb
#define zungbr nlsmex_zungbr
#define zungbr_ nlsmex_zungbr
#define zunghr nlsmex_zunghr
#define zunghr_ nlsmex_zunghr
#define zunglq nlsmex_zunglq
#define zunglq_ nlsmex_zunglq
#define zungql nlsmex_zungql
#define zungql_ nlsmex_zungql
#define zungqr nlsmex_zungqr
#define zungqr_ nlsmex_zungqr
#define zungrq nlsmex_zungrq
#define zungrq_ nlsmex_zungrq
#define zungtr nlsmex_zungtr
#define zungtr_ nlsmex_zungtr
#define zunmbr nlsmex_zunmbr
#define zunmbr_ nlsmex_zunmbr
#define zunmhr nlsmex_zunmhr
#define zunmhr_ nlsmex_zunmhr
#define zunmlq nlsmex_zunmlq
#define zunmlq_ nlsmex_zunmlq
#define zunmql nlsmex_zunmql
#define zunmql_ nlsmex_zunmql
#define zunmqr nlsmex_zunmqr
#define zunmqr_ nlsmex_zunmqr
#define zunmrq nlsmex_zunmrq
#define zunmrq_ nlsmex_zunmrq
#define zunmrz nlsmex_zunmrz
#define zunmrz_ nlsmex_zunmrz
#define zunmtr nlsmex_zunmtr
#define zunmtr_ nlsmex_zunmtr
#define zupgtr nlsmex_zupgtr
#define zupgtr_ nlsmex_zupgtr
#define zupmtr nlsmex_zupmtr
#define zupmtr_ nlsmex_zupmtr
//=============================================================================
#ifdef __cplusplus
extern "C"
{
#endif
    NLSMEX_IMPEXP void
    nlsmex_cbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
        const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q, float* theta,
        float* phi, float* u1, const ptrdiff_t* ldu1, float* u2, const ptrdiff_t* ldu2, float* v1t,
        const ptrdiff_t* ldv1t, float* v2t, const ptrdiff_t* ldv2t, float* b11d, float* b11e,
        float* b12d, float* b12e, float* b21d, float* b21e, float* b22d, float* b22e, float* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
        const ptrdiff_t* ncc, float* d, float* e, float* vt, const ptrdiff_t* ldvt, float* u,
        const ptrdiff_t* ldu, float* c, const ptrdiff_t* ldc, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
        const ptrdiff_t* kl, const ptrdiff_t* ku, float* ab, const ptrdiff_t* ldab, float* d,
        float* e, float* q, const ptrdiff_t* ldq, float* pt, const ptrdiff_t* ldpt, float* c,
        const ptrdiff_t* ldc, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* anorm, float* rcond,
        float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab, const float* afb,
        const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
        const ptrdiff_t* ku, const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb,
        const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, float* r, float* c, float* b,
        const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr,
        float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const float* scale, const ptrdiff_t* m, float* v,
        const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgebal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ilo, ptrdiff_t* ihi, float* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgebrd(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
        float* e, float* tauq, float* taup, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgecon(const char* norm, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const float* anorm, float* rcond, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* w, float* vs, const ptrdiff_t* ldvs,
        float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* w, float* vs,
        const ptrdiff_t* ldvs, float* rconde, float* rcondv, float* work, const ptrdiff_t* lwork,
        float* rwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* w, float* vl, const ptrdiff_t* ldvl, float* vr,
        const ptrdiff_t* ldvr, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* w, float* vl,
        const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi,
        float* scale, float* abnrm, float* rconde, float* rcondv, float* work,
        const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
        const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgelq2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgelqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond,
        ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond,
        ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const float* rcond,
        ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* nb, const float* v, const ptrdiff_t* ldv,
        const float* t, const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc, float* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* jpvt, float* tau, float* work, const ptrdiff_t* lwork, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, float* a,
        const ptrdiff_t* lda, float* t, const ptrdiff_t* ldt, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
        const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
        const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgerqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
        const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
        const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const char* equed, float* r, float* c, float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgetf2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgetrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgetri(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const float* lscale, const float* rscale, const ptrdiff_t* m,
        float* v, const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggbal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* sdim, float* alpha, float* beta, float* vsl, const ptrdiff_t* ldvsl, float* vsr,
        const ptrdiff_t* ldvsr, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* bwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const char* sense, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* sdim, float* alpha, float* beta, float* vsl,
        const ptrdiff_t* ldvsl, float* vsr, const ptrdiff_t* ldvsr, float* rconde, float* rcondv,
        float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* alpha, float* beta, float* vl,
        const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, float* work,
        const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        float* alpha, float* beta, float* vl, const ptrdiff_t* ldvl, float* vr,
        const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale,
        float* abnrm, float* bbnrm, float* rconde, float* rcondv, float* work,
        const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* d, float* x, float* y,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        float* q, const ptrdiff_t* ldq, float* z, const ptrdiff_t* ldz, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* c, float* d, float* x,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
        const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgtcon(const char* norm, const ptrdiff_t* n, const float* dl, const float* d,
        const float* du, const float* du2, const ptrdiff_t* ipiv, float* anorm, float* rcond,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
        const float* d, const float* du, const float* dlf, const float* df, const float* duf,
        const float* du2, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* dl, float* d, float* du,
        float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* dl, const float* d, const float* du, float* dlf, float* df, float* duf,
        float* du2, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgttrf(const ptrdiff_t* n, float* dl, float* d, float* du, float* du2, ptrdiff_t* ipiv,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
        const float* d, const float* du, const float* du2, const ptrdiff_t* ipiv, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        float* ab, const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work,
        float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        float* ab, const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work,
        const ptrdiff_t* lwork, float* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* kd, float* ab, const ptrdiff_t* ldab, float* q, const ptrdiff_t* ldq,
        float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
        float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* iwork,
        ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, const float* bb,
        const ptrdiff_t* ldbb, float* x, const ptrdiff_t* ldx, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
        float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
        float* w, float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* ka, const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb,
        const ptrdiff_t* ldbb, float* q, const ptrdiff_t* ldq, float* vl, float* vu,
        const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z,
        const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        float* ab, const ptrdiff_t* ldab, float* d, float* e, float* q, const ptrdiff_t* ldq,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_checon(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* anorm, float* rcond, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cheequb(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* s, float* scond, float* amax, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cheev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* w, float* work, const ptrdiff_t* lwork, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cheevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* w, float* work, const ptrdiff_t* lwork, float* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cheevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
        ptrdiff_t* isuppz, float* work, const ptrdiff_t* lwork, float* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cheevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
        float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chegst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, const float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chegv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
        const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chegvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
        const ptrdiff_t* lwork, float* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chegvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
        float* w, float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
        ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cherfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chesv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chesvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond,
        float* ferr, float* berr, float* work, const ptrdiff_t* lwork, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cheswapr(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* i1, const ptrdiff_t* i2);
    NLSMEX_IMPEXP void
    nlsmex_chetrd(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
        float* e, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chetrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chetri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chetri2(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chetri2x(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, const ptrdiff_t* nb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chetrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chetrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
        const ptrdiff_t* k, float* alpha, const float* a, const ptrdiff_t* lda, float* beta,
        float* c);
    NLSMEX_IMPEXP void
    nlsmex_chgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* t,
        const ptrdiff_t* ldt, float* alpha, float* beta, float* q, const ptrdiff_t* ldq, float* z,
        const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpcon(const char* uplo, const ptrdiff_t* n, const float* ap, const ptrdiff_t* ipiv,
        float* anorm, float* rcond, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w,
        float* z, const ptrdiff_t* ldz, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w,
        float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        float* ap, float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol,
        ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork,
        ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* ap,
        const float* bp, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work,
        const ptrdiff_t* lwork, float* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, float* ap, float* bp, float* vl, float* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
        float* work, float* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const float* afp, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap,
        ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chpsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* ap, float* afp, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work,
        float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chptrd(const char* uplo, const ptrdiff_t* n, float* ap, float* d, float* e, float* tau,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chptrf(
        const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chptri(const char* uplo, const ptrdiff_t* n, float* ap, const ptrdiff_t* ipiv,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_chseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* w, float* z,
        const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_clacgv(const ptrdiff_t* n, float* x, const ptrdiff_t* incx);
    NLSMEX_IMPEXP void
    nlsmex_clacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_clag2z(const ptrdiff_t* m, const ptrdiff_t* n, const float* sa, const ptrdiff_t* ldsa,
        double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP float
    nlsmex_clange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* work);
    NLSMEX_IMPEXP float
    nlsmex_clanhe(const char* norm, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* work);
    NLSMEX_IMPEXP float
    nlsmex_clansy(const char* norm, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* work);
    NLSMEX_IMPEXP float
    nlsmex_clantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* work);
    NLSMEX_IMPEXP void
    nlsmex_clarfb(const char* side, const char* trans, const char* direct, const char* storev,
        const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const float* v,
        const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc,
        float* work, const ptrdiff_t* ldwork);
    NLSMEX_IMPEXP void
    nlsmex_clarfg(const ptrdiff_t* n, float* alpha, float* x, const ptrdiff_t* incx, float* tau);
    NLSMEX_IMPEXP void
    nlsmex_clarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
        const float* v, const ptrdiff_t* ldv, const float* tau, float* t, const ptrdiff_t* ldt);
    NLSMEX_IMPEXP void
    nlsmex_clarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const float* v,
        float* tau, float* c, const ptrdiff_t* ldc, float* work);
    NLSMEX_IMPEXP void
    nlsmex_claset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha,
        float* beta, float* a, const ptrdiff_t* lda);
    NLSMEX_IMPEXP void
    nlsmex_claswp(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
        const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx);
    NLSMEX_IMPEXP void
    nlsmex_clauum(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
        const ptrdiff_t* ldab, float* anorm, float* rcond, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
        const ptrdiff_t* ldab, float* s, float* scond, float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        const float* ab, const ptrdiff_t* ldab, const float* afb, const ptrdiff_t* ldafb,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, float* bb,
        const ptrdiff_t* ldbb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb, const ptrdiff_t* ldafb,
        const char* equed, float* s, float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
        float* rcond, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, float* ab,
        const ptrdiff_t* ldab, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpftrf(
        const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpftri(
        const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* a, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpocon(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const float* anorm, float* rcond, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpoequ(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpoequb(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const float* b,
        const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work,
        float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, const char* equed,
        float* s, float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond,
        float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpotrf(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpotri(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cppcon(const char* uplo, const ptrdiff_t* n, const float* ap, float* anorm, float* rcond,
        float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cppequ(const char* uplo, const ptrdiff_t* n, const float* ap, float* s, float* scond,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const float* afp, const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
        float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* ap, float* afp, const char* equed, float* s, float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work,
        float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpptrf(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpptri(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpstrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* piv, ptrdiff_t* rank, float* tol, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cptcon(const ptrdiff_t* n, const float* d, const float* e, float* anorm, float* rcond,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cptrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
        const float* e, const float* df, const float* ef, const float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* d, float* e, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
        const float* e, float* df, float* ef, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpttrf(const ptrdiff_t* n, float* d, float* e, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cpttrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
        const float* e, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cspcon(const char* uplo, const ptrdiff_t* n, const float* ap, const ptrdiff_t* ipiv,
        float* anorm, float* rcond, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const float* afp, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap,
        ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* ap, float* afp, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work,
        float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csptrf(
        const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csptri(const char* uplo, const ptrdiff_t* n, float* ap, const ptrdiff_t* ipiv,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cstedc(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, float* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csycon(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* anorm, float* rcond, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csyequb(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* s, float* scond, float* amax, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csyr(const char* uplo, const ptrdiff_t* n, float* alpha, const float* x,
        const ptrdiff_t* incx, float* a, const ptrdiff_t* lda);
    NLSMEX_IMPEXP void
    nlsmex_csyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond,
        float* ferr, float* berr, float* work, const ptrdiff_t* lwork, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csyswapr(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* i1, const ptrdiff_t* i2);
    NLSMEX_IMPEXP void
    nlsmex_csytrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csytri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csytri2(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csytri2x(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, const ptrdiff_t* nb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_csytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const float* ab, const ptrdiff_t* ldab, float* rcond, float* work,
        float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab,
        const float* b, const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab,
        float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctfsm(const char* transr, const char* side, const char* uplo, const char* trans,
        const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha, const float* a,
        float* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_ctftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n,
        float* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf,
        float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf,
        float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
        const float* s, const ptrdiff_t* lds, const float* p, const ptrdiff_t* ldp, float* vl,
        const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
        float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* q, const ptrdiff_t* ldq,
        float* z, const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
        const ptrdiff_t* select, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, float* alpha, float* beta, float* q, const ptrdiff_t* ldq, float* z,
        const ptrdiff_t* ldz, ptrdiff_t* m, float* pl, float* pr, float* dif, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
        const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* tola, float* tolb,
        float* alpha, float* beta, float* u, const ptrdiff_t* ldu, float* v, const ptrdiff_t* ldv,
        float* q, const ptrdiff_t* ldq, float* work, ptrdiff_t* ncycle, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const float* ap, float* rcond, float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const float* v,
        const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* a, const ptrdiff_t* lda,
        float* b, const ptrdiff_t* ldb, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctpqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* l, const ptrdiff_t* nb,
        float* a, const ptrdiff_t* lda, float* t, float* b, const ptrdiff_t* ldb,
        const ptrdiff_t* ldt, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, float* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const float* ap, const float* b, const ptrdiff_t* ldb,
        const float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctptri(
        const char* uplo, const char* diag, const ptrdiff_t* n, float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const float* ap, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* ap,
        float* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctpttr(const char* uplo, const ptrdiff_t* n, const float* ap, float* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const float* a, const ptrdiff_t* lda, float* rcond, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
        float* t, const ptrdiff_t* ldt, float* vl, const ptrdiff_t* ldvl, float* vr,
        const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, float* work, float* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrexc(const char* compq, const ptrdiff_t* n, float* t, const ptrdiff_t* ldt, float* q,
        const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const float* a, const ptrdiff_t* lda, const float* b,
        const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
        float* work, float* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
        float* t, const ptrdiff_t* ldt, float* q, const ptrdiff_t* ldq, float* w, ptrdiff_t* m,
        float* s, float* sep, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* b,
        const ptrdiff_t* ldb, float* c, const ptrdiff_t* ldc, float* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrtri(const char* uplo, const char* diag, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* a,
        const ptrdiff_t* lda, float* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctrttp(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ctzrzf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
        const ptrdiff_t* q, float* x11, const ptrdiff_t* ldx11, float* x12, const ptrdiff_t* ldx12,
        float* x21, const ptrdiff_t* ldx21, float* x22, const ptrdiff_t* ldx22, float* theta,
        float* phi, float* taup1, float* taup2, float* tauq1, float* tauq2, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cungbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
        float* a, const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cungql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cungqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cungrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cungtr(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const ptrdiff_t* k, const float* a, const ptrdiff_t* lda,
        const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, const float* a, const ptrdiff_t* lda,
        const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, float* a, const ptrdiff_t* lda, float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const float* a, const ptrdiff_t* lda,
        const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cunmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cupgtr(const char* uplo, const ptrdiff_t* n, const float* ap, const float* tau, float* q,
        const ptrdiff_t* ldq, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_cupmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* ap, const float* tau, float* c, const ptrdiff_t* ldc,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
        const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q,
        double* theta, double* phi, double* u1, const ptrdiff_t* ldu1, double* u2,
        const ptrdiff_t* ldu2, double* v1t, const ptrdiff_t* ldv1t, double* v2t,
        const ptrdiff_t* ldv2t, double* b11d, double* b11e, double* b12d, double* b12e,
        double* b21d, double* b21e, double* b22d, double* b22e, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
        const ptrdiff_t* ncc, double* d, double* e, double* vt, const ptrdiff_t* ldvt, double* u,
        const ptrdiff_t* ldu, double* c, const ptrdiff_t* ldc, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ddisna(const char* job, const ptrdiff_t* m, const ptrdiff_t* n, const double* d,
        double* sep, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
        const ptrdiff_t* kl, const ptrdiff_t* ku, double* ab, const ptrdiff_t* ldab, double* d,
        double* e, double* q, const ptrdiff_t* ldq, double* pt, const ptrdiff_t* ldpt, double* c,
        const ptrdiff_t* ldc, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* anorm,
        double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd,
        double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd,
        double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab, const double* afb,
        const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
        const ptrdiff_t* ku, const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb,
        const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, double* r, double* c, double* b,
        const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond, double* ferr,
        double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const double* scale, const ptrdiff_t* m, double* v,
        const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgebal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ilo, ptrdiff_t* ihi, double* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgebrd(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* d, double* e, double* tauq, double* taup, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgecon(const char* norm, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const double* anorm, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* wr, double* wi, double* vs,
        const ptrdiff_t* ldvs, double* work, const ptrdiff_t* lwork, ptrdiff_t* bwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* wr,
        double* wi, double* vs, const ptrdiff_t* ldvs, double* rconde, double* rcondv, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* bwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* wr, double* wi, double* vl, const ptrdiff_t* ldvl, double* vr,
        const ptrdiff_t* ldvr, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* wr, double* wi, double* vl,
        const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi,
        double* scale, double* abnrm, double* rconde, double* rcondv, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
        const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgelq2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgelqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
        ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
        ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const double* rcond,
        ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* nb, const double* v, const ptrdiff_t* ldv,
        const double* t, const ptrdiff_t* ldt, double* c, const ptrdiff_t* ldc, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* jpvt, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, double* a,
        const ptrdiff_t* lda, double* t, const ptrdiff_t* ldt, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgerqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
        const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
        const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const char* equed, double* r, double* c, double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgetf2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgetrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgetri(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const double* lscale, const double* rscale, const ptrdiff_t* m,
        double* v, const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggbal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* sdim, double* alphar, double* alphai, double* beta, double* vsl,
        const ptrdiff_t* ldvsl, double* vsr, const ptrdiff_t* ldvsr, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const char* sense, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* sdim, double* alphar, double* alphai, double* beta,
        double* vsl, const ptrdiff_t* ldvsl, double* vsr, const ptrdiff_t* ldvsr, double* rconde,
        double* rcondv, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* alphar, double* alphai,
        double* beta, double* vl, const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        double* alphar, double* alphai, double* beta, double* vl, const ptrdiff_t* ldvl, double* vr,
        const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
        double* abnrm, double* bbnrm, double* rconde, double* rcondv, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* d, double* x, double* y,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        double* q, const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* c, double* d, double* x,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
        const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgtcon(const char* norm, const ptrdiff_t* n, const double* dl, const double* d,
        const double* du, const double* du2, const ptrdiff_t* ipiv, double* anorm, double* rcond,
        double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
        const double* d, const double* du, const double* dlf, const double* df, const double* duf,
        const double* du2, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* dl, double* d, double* du,
        double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* dl, const double* d, const double* du, double* dlf, double* df, double* duf,
        double* du2, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgttrf(const ptrdiff_t* n, double* dl, double* d, double* du, double* du2,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
        const double* d, const double* du, const double* du2, const ptrdiff_t* ipiv, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dhgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* t,
        const ptrdiff_t* ldt, double* alphar, double* alphai, double* beta, double* q,
        const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dhseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* wr, double* wi, double* z,
        const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dlacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_dlag2s(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        float* sa, const ptrdiff_t* ldsa, ptrdiff_t* info);
    NLSMEX_IMPEXP double
    nlsmex_dlamch(const char* cmach);
    NLSMEX_IMPEXP double
    nlsmex_dlange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* work);
    NLSMEX_IMPEXP double
    nlsmex_dlansy(const char* norm, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* work);
    NLSMEX_IMPEXP double
    nlsmex_dlantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* work);
    NLSMEX_IMPEXP double
    nlsmex_dlapy2(double* x, double* y);
    NLSMEX_IMPEXP double
    nlsmex_dlapy3(double* x, double* y, double* z);
    NLSMEX_IMPEXP void
    nlsmex_dlarfb(const char* side, const char* trans, const char* direct, const char* storev,
        const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const double* v,
        const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* ldwork);
    NLSMEX_IMPEXP void
    nlsmex_dlarfg(const ptrdiff_t* n, double* alpha, double* x, const ptrdiff_t* incx, double* tau);
    NLSMEX_IMPEXP void
    nlsmex_dlarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
        const double* v, const ptrdiff_t* ldv, const double* tau, double* t, const ptrdiff_t* ldt);
    NLSMEX_IMPEXP void
    nlsmex_dlarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const double* v,
        double* tau, double* c, const ptrdiff_t* ldc, double* work);
    NLSMEX_IMPEXP void
    nlsmex_dlartgp(double* f, double* g, double* cs, double* sn, double* r);
    NLSMEX_IMPEXP void
    nlsmex_dlartgs(double* x, double* y, double* sigma, double* cs, double* sn);
    NLSMEX_IMPEXP void
    nlsmex_dlaset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha,
        double* beta, double* a, const ptrdiff_t* lda);
    NLSMEX_IMPEXP void
    nlsmex_dlasrt(const char* id, const ptrdiff_t* n, double* d, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dlaswp(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
        const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx);
    NLSMEX_IMPEXP void
    nlsmex_dlauum(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dopgtr(const char* uplo, const ptrdiff_t* n, const double* ap, const double* tau,
        double* q, const ptrdiff_t* ldq, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dopmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* ap, const double* tau, double* c, const ptrdiff_t* ldc,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
        const ptrdiff_t* q, double* x11, const ptrdiff_t* ldx11, double* x12,
        const ptrdiff_t* ldx12, double* x21, const ptrdiff_t* ldx21, double* x22,
        const ptrdiff_t* ldx22, double* theta, double* phi, double* taup1, double* taup2,
        double* tauq1, double* tauq2, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorgbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
        double* a, const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorgql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorgqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorgrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dorgtr(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const ptrdiff_t* k, const double* a, const ptrdiff_t* lda,
        const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, const double* a, const ptrdiff_t* lda,
        const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, double* a, const ptrdiff_t* lda, double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const double* a, const ptrdiff_t* lda,
        const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dormtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
        const ptrdiff_t* ldab, double* anorm, double* rcond, double* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
        const ptrdiff_t* ldab, double* s, double* scond, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        const double* ab, const ptrdiff_t* ldab, const double* afb, const ptrdiff_t* ldafb,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, double* bb,
        const ptrdiff_t* ldbb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb,
        const ptrdiff_t* ldafb, const char* equed, double* s, double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, double* ab,
        const ptrdiff_t* ldab, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpftrf(
        const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpftri(
        const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* a, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpocon(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const double* anorm, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpoequ(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s,
        double* scond, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpoequb(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s,
        double* scond, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const double* b,
        const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr, double* berr,
        double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, const char* equed,
        double* s, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
        double* ferr, double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpotrf(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpotri(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dppcon(const char* uplo, const ptrdiff_t* n, const double* ap, double* anorm,
        double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dppequ(const char* uplo, const ptrdiff_t* n, const double* ap, double* s, double* scond,
        double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const double* afp, const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
        double* ferr, double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* ap, double* afp, const char* equed, double* s, double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpptrf(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpptri(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpstrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* piv, ptrdiff_t* rank, double* tol, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dptcon(const ptrdiff_t* n, const double* d, const double* e, double* anorm,
        double* rcond, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dptrfs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d, const double* e,
        const double* df, const double* ef, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* d, double* e, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
        const double* e, double* df, double* ef, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpttrf(const ptrdiff_t* n, double* d, double* e, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dpttrs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d, const double* e,
        double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* kd, double* ab, const ptrdiff_t* ldab, double* q, const ptrdiff_t* ldq,
        double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol,
        ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork,
        ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, const double* bb,
        const ptrdiff_t* ldbb, double* x, const ptrdiff_t* ldx, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
        double* w, double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
        double* w, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* ka, const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb,
        const ptrdiff_t* ldbb, double* q, const ptrdiff_t* ldq, double* vl, double* vu,
        const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w,
        double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        double* ab, const ptrdiff_t* ldab, double* d, double* e, double* q, const ptrdiff_t* ldq,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
        const ptrdiff_t* k, double* alpha, const double* a, const ptrdiff_t* lda, double* beta,
        double* c);
    NLSMEX_IMPEXP void
    nlsmex_dsgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
        double* work, float* swork, ptrdiff_t* iter, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspcon(const char* uplo, const ptrdiff_t* n, const double* ap, const ptrdiff_t* ipiv,
        double* anorm, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
        double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
        double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        double* ap, double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
        double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work,
        ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* ap,
        const double* bp, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, double* ap, double* bp, double* vl, double* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
        const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
        double* work, float* swork, ptrdiff_t* iter, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const double* afp, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* ferr, double* berr, double* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap,
        ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* ap, double* afp, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsptrd(const char* uplo, const ptrdiff_t* n, double* ap, double* d, double* e,
        double* tau, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsptrf(
        const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsptri(const char* uplo, const ptrdiff_t* n, double* ap, const ptrdiff_t* ipiv,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dstedc(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsterf(const ptrdiff_t* n, double* d, double* e, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dstev(const char* jobz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dstevd(const char* jobz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dstevr(const char* jobz, const char* range, const ptrdiff_t* n, double* d, double* e,
        double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol,
        ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dstevx(const char* jobz, const char* range, const ptrdiff_t* n, double* d, double* e,
        double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol,
        ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work, ptrdiff_t* iwork,
        ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsycon(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* anorm, double* rcond, double* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsyequb(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* s, double* scond, double* amax, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsyev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsyevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsyevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
        const ptrdiff_t* ldz, ptrdiff_t* isuppz, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsyevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
        const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsygst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, const double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsygv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsygvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsygvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol,
        ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
        double* ferr, double* berr, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsyswapr(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* i1, const ptrdiff_t* i2);
    NLSMEX_IMPEXP void
    nlsmex_dsytrd(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* d,
        double* e, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsytrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsytri(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsytri2(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsytri2x(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, const ptrdiff_t* nb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dsytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const double* ab, const ptrdiff_t* ldab, double* rcond, double* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab,
        const double* b, const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab,
        double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtfsm(const char* transr, const char* side, const char* uplo, const char* trans,
        const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha, const double* a,
        double* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_dtftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n,
        double* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
        double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
        double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
        const double* s, const ptrdiff_t* lds, const double* p, const ptrdiff_t* ldp, double* vl,
        const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* q, const ptrdiff_t* ldq,
        double* z, const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
        const ptrdiff_t* select, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
        const ptrdiff_t* ldb, double* alphar, double* alphai, double* beta, double* q,
        const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, ptrdiff_t* m, double* pl, double* pr,
        double* dif, double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
        const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* tola, double* tolb,
        double* alpha, double* beta, double* u, const ptrdiff_t* ldu, double* v,
        const ptrdiff_t* ldv, double* q, const ptrdiff_t* ldq, double* work, ptrdiff_t* ncycle,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const double* ap, double* rcond, double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const double* v,
        const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtpqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* l, const ptrdiff_t* nb,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* t,
        const ptrdiff_t* ldt, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* b, const ptrdiff_t* ldb, double* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const double* ap, const double* b, const ptrdiff_t* ldb,
        const double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtptri(
        const char* uplo, const char* diag, const ptrdiff_t* n, double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const double* ap, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* ap,
        double* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtpttr(const char* uplo, const ptrdiff_t* n, const double* ap, double* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const double* a, const ptrdiff_t* lda, double* rcond, double* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrevc(const char* side, const char* howmny, ptrdiff_t* select, const ptrdiff_t* n,
        const double* t, const ptrdiff_t* ldt, double* vl, const ptrdiff_t* ldvl, double* vr,
        const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrexc(const char* compq, const ptrdiff_t* n, double* t, const ptrdiff_t* ldt, double* q,
        const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const double* a, const ptrdiff_t* lda, const double* b,
        const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr, double* berr,
        double* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
        double* t, const ptrdiff_t* ldt, double* q, const ptrdiff_t* ldq, double* wr, double* wi,
        ptrdiff_t* m, double* s, double* sep, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* b,
        const ptrdiff_t* ldb, double* c, const ptrdiff_t* ldc, double* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrtri(const char* uplo, const char* diag, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* a,
        const ptrdiff_t* lda, double* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtrttp(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_dtzrzf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
        const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q, float* theta,
        float* phi, float* u1, const ptrdiff_t* ldu1, float* u2, const ptrdiff_t* ldu2, float* v1t,
        const ptrdiff_t* ldv1t, float* v2t, const ptrdiff_t* ldv2t, float* b11d, float* b11e,
        float* b12d, float* b12e, float* b21d, float* b21e, float* b22d, float* b22e, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
        const ptrdiff_t* ncc, float* d, float* e, float* vt, const ptrdiff_t* ldvt, float* u,
        const ptrdiff_t* ldu, float* c, const ptrdiff_t* ldc, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sdisna(const char* job, const ptrdiff_t* m, const ptrdiff_t* n, const float* d,
        float* sep, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
        const ptrdiff_t* kl, const ptrdiff_t* ku, float* ab, const ptrdiff_t* ldab, float* d,
        float* e, float* q, const ptrdiff_t* ldq, float* pt, const ptrdiff_t* ldpt, float* c,
        const ptrdiff_t* ldc, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* anorm, float* rcond,
        float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const float* ab, const ptrdiff_t* ldab, float* r, float* c, float* rowcnd, float* colcnd,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab, const float* afb,
        const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
        const ptrdiff_t* ku, const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb,
        const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, float* r, float* c, float* b,
        const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond, float* ferr,
        float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        float* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const float* scale, const ptrdiff_t* m, float* v,
        const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgebal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ilo, ptrdiff_t* ihi, float* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgebrd(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
        float* e, float* tauq, float* taup, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgecon(const char* norm, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const float* anorm, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* r, float* c, float* rowcnd, float* colcnd, float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* wr, float* wi, float* vs,
        const ptrdiff_t* ldvs, float* work, const ptrdiff_t* lwork, ptrdiff_t* bwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* sdim, float* wr, float* wi,
        float* vs, const ptrdiff_t* ldvs, float* rconde, float* rcondv, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* bwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* wr, float* wi, float* vl, const ptrdiff_t* ldvl, float* vr,
        const ptrdiff_t* ldvr, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* wr, float* wi, float* vl,
        const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi,
        float* scale, float* abnrm, float* rconde, float* rcondv, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
        const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgelq2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgelqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond,
        ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* s, float* rcond,
        ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const float* rcond,
        ptrdiff_t* rank, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* nb, const float* v, const ptrdiff_t* ldv,
        const float* t, const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc, float* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* jpvt, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, float* a,
        const ptrdiff_t* lda, float* t, const ptrdiff_t* ldt, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
        const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* t,
        const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgerqf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
        const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* s, float* u, const ptrdiff_t* ldu, float* vt,
        const ptrdiff_t* ldvt, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const char* equed, float* r, float* c, float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgetf2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgetrf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgetri(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const float* lscale, const float* rscale, const ptrdiff_t* m,
        float* v, const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggbal(const char* job, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* sdim, float* alphar, float* alphai, float* beta, float* vsl,
        const ptrdiff_t* ldvsl, float* vsr, const ptrdiff_t* ldvsr, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const char* sense, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* sdim, float* alphar, float* alphai, float* beta,
        float* vsl, const ptrdiff_t* ldvsl, float* vsr, const ptrdiff_t* ldvsr, float* rconde,
        float* rcondv, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* alphar, float* alphai,
        float* beta, float* vl, const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        float* alphar, float* alphai, float* beta, float* vl, const ptrdiff_t* ldvl, float* vr,
        const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, float* lscale, float* rscale,
        float* abnrm, float* bbnrm, float* rconde, float* rcondv, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* d, float* x, float* y,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        float* q, const ptrdiff_t* ldq, float* z, const ptrdiff_t* ldz, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* c, float* d, float* x,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, float* a,
        const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* taua, float* b, const ptrdiff_t* ldb, float* taub, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgtcon(const char* norm, const ptrdiff_t* n, const float* dl, const float* d,
        const float* du, const float* du2, const ptrdiff_t* ipiv, float* anorm, float* rcond,
        float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
        const float* d, const float* du, const float* dlf, const float* df, const float* duf,
        const float* du2, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* dl, float* d, float* du,
        float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* dl, const float* d, const float* du, float* dlf, float* df, float* duf,
        float* du2, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgttrf(const ptrdiff_t* n, float* dl, float* d, float* du, float* du2, ptrdiff_t* ipiv,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* dl,
        const float* d, const float* du, const float* du2, const ptrdiff_t* ipiv, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_shgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* t,
        const ptrdiff_t* ldt, float* alphar, float* alphai, float* beta, float* q,
        const ptrdiff_t* ldq, float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_shseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, float* h, const ptrdiff_t* ldh, float* wr, float* wi, float* z,
        const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_slacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_slag2d(const ptrdiff_t* m, const ptrdiff_t* n, const float* sa, const ptrdiff_t* ldsa,
        double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP float
    nlsmex_slamch(const char* cmach);
    NLSMEX_IMPEXP float
    nlsmex_slange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* work);
    NLSMEX_IMPEXP float
    nlsmex_slansy(const char* norm, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* work);
    NLSMEX_IMPEXP float
    nlsmex_slantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* work);
    NLSMEX_IMPEXP float
    nlsmex_slapy2(float* x, float* y);
    NLSMEX_IMPEXP float
    nlsmex_slapy3(float* x, float* y, float* z);
    NLSMEX_IMPEXP void
    nlsmex_slarfb(const char* side, const char* trans, const char* direct, const char* storev,
        const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const float* v,
        const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* c, const ptrdiff_t* ldc,
        float* work, const ptrdiff_t* ldwork);
    NLSMEX_IMPEXP void
    nlsmex_slarfg(const ptrdiff_t* n, float* alpha, float* x, const ptrdiff_t* incx, float* tau);
    NLSMEX_IMPEXP void
    nlsmex_slarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
        const float* v, const ptrdiff_t* ldv, const float* tau, float* t, const ptrdiff_t* ldt);
    NLSMEX_IMPEXP void
    nlsmex_slarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const float* v,
        float* tau, float* c, const ptrdiff_t* ldc, float* work);
    NLSMEX_IMPEXP void
    nlsmex_slartgp(float* f, float* g, float* cs, float* sn, float* r);
    NLSMEX_IMPEXP void
    nlsmex_slartgs(float* x, float* y, float* sigma, float* cs, float* sn);
    NLSMEX_IMPEXP void
    nlsmex_slaset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha,
        float* beta, float* a, const ptrdiff_t* lda);
    NLSMEX_IMPEXP void
    nlsmex_slasrt(const char* id, const ptrdiff_t* n, float* d, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_slaswp(const ptrdiff_t* n, float* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
        const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx);
    NLSMEX_IMPEXP void
    nlsmex_slauum(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sopgtr(const char* uplo, const ptrdiff_t* n, const float* ap, const float* tau, float* q,
        const ptrdiff_t* ldq, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sopmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* ap, const float* tau, float* c, const ptrdiff_t* ldc,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
        const ptrdiff_t* q, float* x11, const ptrdiff_t* ldx11, float* x12, const ptrdiff_t* ldx12,
        float* x21, const ptrdiff_t* ldx21, float* x22, const ptrdiff_t* ldx22, float* theta,
        float* phi, float* taup1, float* taup2, float* tauq1, float* tauq2, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorgbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
        float* a, const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorgql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorgqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorgrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, float* a,
        const ptrdiff_t* lda, const float* tau, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sorgtr(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const ptrdiff_t* k, const float* a, const ptrdiff_t* lda,
        const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, const float* a, const ptrdiff_t* lda,
        const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, float* a, const ptrdiff_t* lda, float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const float* a, const ptrdiff_t* lda,
        const float* tau, float* c, const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sormtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* tau, float* c,
        const ptrdiff_t* ldc, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
        const ptrdiff_t* ldab, float* anorm, float* rcond, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const float* ab,
        const ptrdiff_t* ldab, float* s, float* scond, float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        const float* ab, const ptrdiff_t* ldab, const float* afb, const ptrdiff_t* ldafb,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, float* bb,
        const ptrdiff_t* ldbb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        const ptrdiff_t* nrhs, float* ab, const ptrdiff_t* ldab, float* afb, const ptrdiff_t* ldafb,
        const char* equed, float* s, float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
        float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, float* ab,
        const ptrdiff_t* ldab, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        float* ab, const ptrdiff_t* ldab, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spftrf(
        const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spftri(
        const char* transr, const char* uplo, const ptrdiff_t* n, float* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* a, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spocon(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const float* anorm, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spoequ(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spoequb(const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, float* s, float* scond,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const float* b,
        const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, const char* equed,
        float* s, float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond,
        float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spotrf(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spotri(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sppcon(const char* uplo, const ptrdiff_t* n, const float* ap, float* anorm, float* rcond,
        float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sppequ(const char* uplo, const ptrdiff_t* n, const float* ap, float* s, float* scond,
        float* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const float* afp, const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx,
        float* ferr, float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        float* ap, float* afp, const char* equed, float* s, float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spptrf(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spptri(const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spstrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* piv, ptrdiff_t* rank, float* tol, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sptcon(const ptrdiff_t* n, const float* d, const float* e, float* anorm, float* rcond,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sptrfs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d, const float* e,
        const float* df, const float* ef, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, float* d, float* e, float* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d,
        const float* e, float* df, float* ef, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spttrf(const ptrdiff_t* n, float* d, float* e, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_spttrs(const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* d, const float* e,
        float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        float* ab, const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        float* ab, const ptrdiff_t* ldab, float* w, float* z, const ptrdiff_t* ldz, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* kd, float* ab, const ptrdiff_t* ldab, float* q, const ptrdiff_t* ldq,
        float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
        float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, const float* bb,
        const ptrdiff_t* ldbb, float* x, const ptrdiff_t* ldx, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
        float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb, const ptrdiff_t* ldbb,
        float* w, float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* ka, const ptrdiff_t* kb, float* ab, const ptrdiff_t* ldab, float* bb,
        const ptrdiff_t* ldbb, float* q, const ptrdiff_t* ldq, float* vl, float* vu,
        const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z,
        const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        float* ab, const ptrdiff_t* ldab, float* d, float* e, float* q, const ptrdiff_t* ldq,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
        const ptrdiff_t* k, float* alpha, const float* a, const ptrdiff_t* lda, float* beta,
        float* c);
    NLSMEX_IMPEXP void
    nlsmex_sspcon(const char* uplo, const ptrdiff_t* n, const float* ap, const ptrdiff_t* ipiv,
        float* anorm, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w,
        float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* ap, float* w,
        float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        float* ap, float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol,
        ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork,
        ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* ap,
        const float* bp, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* ap, float* bp, float* w, float* z, const ptrdiff_t* ldz, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, float* ap, float* bp, float* vl, float* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
        float* work, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const float* afp, const ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb, float* x,
        const ptrdiff_t* ldx, float* ferr, float* berr, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* ap,
        ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* ap, float* afp, ptrdiff_t* ipiv, const float* b, const ptrdiff_t* ldb,
        float* x, const ptrdiff_t* ldx, float* rcond, float* ferr, float* berr, float* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssptrd(const char* uplo, const ptrdiff_t* n, float* ap, float* d, float* e, float* tau,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssptrf(
        const char* uplo, const ptrdiff_t* n, float* ap, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssptri(const char* uplo, const ptrdiff_t* n, float* ap, const ptrdiff_t* ipiv,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* ap,
        const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sstedc(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssteqr(const char* compz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssterf(const ptrdiff_t* n, float* d, float* e, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sstev(const char* jobz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sstevd(const char* jobz, const ptrdiff_t* n, float* d, float* e, float* z,
        const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sstevr(const char* jobz, const char* range, const ptrdiff_t* n, float* d, float* e,
        float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
        float* w, float* z, const ptrdiff_t* ldz, ptrdiff_t* isuppz, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_sstevx(const char* jobz, const char* range, const ptrdiff_t* n, float* d, float* e,
        float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
        float* w, float* z, const ptrdiff_t* ldz, float* work, ptrdiff_t* iwork, ptrdiff_t* ifail,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssycon(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* anorm, float* rcond, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssyequb(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* s, float* scond, float* amax, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssyev(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* w, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssyevd(const char* jobz, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* w, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssyevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
        ptrdiff_t* isuppz, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssyevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* vl, float* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, float* abstol, ptrdiff_t* m, float* w, float* z, const ptrdiff_t* ldz,
        float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssygst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, const float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssygv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssygvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* w, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssygvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        float* vl, float* vu, const ptrdiff_t* il, const ptrdiff_t* iu, float* abstol, ptrdiff_t* m,
        float* w, float* z, const ptrdiff_t* ldz, float* work, const ptrdiff_t* lwork,
        ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const float* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const float* a, const ptrdiff_t* lda, float* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const float* b, const ptrdiff_t* ldb, float* x, const ptrdiff_t* ldx, float* rcond,
        float* ferr, float* berr, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssyswapr(
        const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* i1, const ptrdiff_t* i2);
    NLSMEX_IMPEXP void
    nlsmex_ssytrd(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* d,
        float* e, float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssytrf(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssytri(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssytri2(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssytri2x(const char* uplo, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, float* work, const ptrdiff_t* nb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ssytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const float* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, float* b, const ptrdiff_t* ldb, float* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const float* ab, const ptrdiff_t* ldab, float* rcond, float* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab,
        const float* b, const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr,
        float* berr, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const float* ab, const ptrdiff_t* ldab,
        float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stfsm(const char* transr, const char* side, const char* uplo, const char* trans,
        const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, float* alpha, const float* a,
        float* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_stftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n,
        float* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf,
        float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const float* arf,
        float* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
        const float* s, const ptrdiff_t* lds, const float* p, const ptrdiff_t* ldp, float* vl,
        const ptrdiff_t* ldvl, float* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
        float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* q, const ptrdiff_t* ldq,
        float* z, const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, float* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
        const ptrdiff_t* select, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, float* alphar, float* alphai, float* beta, float* q,
        const ptrdiff_t* ldq, float* z, const ptrdiff_t* ldz, ptrdiff_t* m, float* pl, float* pr,
        float* dif, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
        const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, float* a,
        const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb, float* tola, float* tolb,
        float* alpha, float* beta, float* u, const ptrdiff_t* ldu, float* v, const ptrdiff_t* ldv,
        float* q, const ptrdiff_t* ldq, float* work, ptrdiff_t* ncycle, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const float* ap, float* rcond, float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const float* v,
        const ptrdiff_t* ldv, const float* t, const ptrdiff_t* ldt, float* a, const ptrdiff_t* lda,
        float* b, const ptrdiff_t* ldb, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda, float* b,
        const ptrdiff_t* ldb, float* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const float* ap, const float* b, const ptrdiff_t* ldb,
        const float* x, const ptrdiff_t* ldx, float* ferr, float* berr, float* work,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stptri(
        const char* uplo, const char* diag, const ptrdiff_t* n, float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const float* ap, float* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* ap,
        float* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stpttr(const char* uplo, const ptrdiff_t* n, const float* ap, float* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const float* a, const ptrdiff_t* lda, float* rcond, float* work, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strevc(const char* side, const char* howmny, ptrdiff_t* select, const ptrdiff_t* n,
        const float* t, const ptrdiff_t* ldt, float* vl, const ptrdiff_t* ldvl, float* vr,
        const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strexc(const char* compq, const ptrdiff_t* n, float* t, const ptrdiff_t* ldt, float* q,
        const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, float* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const float* a, const ptrdiff_t* lda, const float* b,
        const ptrdiff_t* ldb, const float* x, const ptrdiff_t* ldx, float* ferr, float* berr,
        float* work, ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
        float* t, const ptrdiff_t* ldt, float* q, const ptrdiff_t* ldq, float* wr, float* wi,
        ptrdiff_t* m, float* s, float* sep, float* work, const ptrdiff_t* lwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
        const ptrdiff_t* n, const float* a, const ptrdiff_t* lda, const float* b,
        const ptrdiff_t* ldb, float* c, const ptrdiff_t* ldc, float* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strtri(const char* uplo, const char* diag, const ptrdiff_t* n, float* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, float* a, const ptrdiff_t* lda, float* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strttf(const char* transr, const char* uplo, const ptrdiff_t* n, const float* a,
        const ptrdiff_t* lda, float* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_strttp(const char* uplo, const ptrdiff_t* n, const float* a, const ptrdiff_t* lda,
        float* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_stzrzf(const ptrdiff_t* m, const ptrdiff_t* n, float* a, const ptrdiff_t* lda,
        float* tau, float* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zbbcsd(const char* jobu1, const char* jobu2, const char* jobv1t, const char* jobv2t,
        const char* trans, const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* q,
        double* theta, double* phi, double* u1, const ptrdiff_t* ldu1, double* u2,
        const ptrdiff_t* ldu2, double* v1t, const ptrdiff_t* ldv1t, double* v2t,
        const ptrdiff_t* ldv2t, double* b11d, double* b11e, double* b12d, double* b12e,
        double* b21d, double* b21e, double* b22d, double* b22e, double* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zbdsqr(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ncvt, const ptrdiff_t* nru,
        const ptrdiff_t* ncc, double* d, double* e, double* vt, const ptrdiff_t* ldvt, double* u,
        const ptrdiff_t* ldu, double* c, const ptrdiff_t* ldc, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zcgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
        double* work, float* swork, double* rwork, ptrdiff_t* iter, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zcposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
        double* work, float* swork, double* rwork, ptrdiff_t* iter, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbbrd(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* ncc,
        const ptrdiff_t* kl, const ptrdiff_t* ku, double* ab, const ptrdiff_t* ldab, double* d,
        double* e, double* q, const ptrdiff_t* ldq, double* pt, const ptrdiff_t* ldpt, double* c,
        const ptrdiff_t* ldc, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbcon(const char* norm, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* anorm,
        double* rcond, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbequ(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd,
        double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbequb(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const double* ab, const ptrdiff_t* ldab, double* r, double* c, double* rowcnd,
        double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab, const double* afb,
        const ptrdiff_t* ldafb, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbsv(const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl,
        const ptrdiff_t* ku, const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb,
        const ptrdiff_t* ldafb, ptrdiff_t* ipiv, const char* equed, double* r, double* c, double* b,
        const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond, double* ferr,
        double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbtrf(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        double* ab, const ptrdiff_t* ldab, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgbtrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* kl, const ptrdiff_t* ku,
        const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, const ptrdiff_t* ipiv, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgebak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const double* scale, const ptrdiff_t* m, double* v,
        const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgebal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ilo, ptrdiff_t* ihi, double* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgebrd(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* d, double* e, double* tauq, double* taup, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgecon(const char* norm, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const double* anorm, double* rcond, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeequ(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeequb(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* r, double* c, double* rowcnd, double* colcnd, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgees(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* w, double* vs,
        const ptrdiff_t* ldvs, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeesx(const char* jobvs, const char* sort, ptrdiff_t (*select)(), const char* sense,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* sdim, double* w, double* vs,
        const ptrdiff_t* ldvs, double* rconde, double* rcondv, double* work, const ptrdiff_t* lwork,
        double* rwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* w, double* vl, const ptrdiff_t* ldvl, double* vr,
        const ptrdiff_t* ldvr, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* w, double* vl,
        const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi,
        double* scale, double* abnrm, double* rconde, double* rcondv, double* work,
        const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgehrd(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
        const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgelq2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgelqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgels(const char* trans, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgelsd(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
        ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgelss(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* s, double* rcond,
        ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgelsy(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* jpvt, const double* rcond,
        ptrdiff_t* rank, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgemqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* nb, const double* v, const ptrdiff_t* ldv,
        const double* t, const ptrdiff_t* ldt, double* c, const ptrdiff_t* ldc, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqlf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqp3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* jpvt, double* tau, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqr2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqrfp(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* nb, double* a,
        const ptrdiff_t* lda, double* t, const ptrdiff_t* ldt, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgeqrt3(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgerfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgerqf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgesdd(const char* jobz, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
        const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* iwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgesv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgesvd(const char* jobu, const char* jobvt, const ptrdiff_t* m, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* s, double* u, const ptrdiff_t* ldu, double* vt,
        const ptrdiff_t* ldvt, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgesvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const char* equed, double* r, double* c, double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgetf2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgetrf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgetri(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* ipiv,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgetrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggbak(const char* job, const char* side, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, const double* lscale, const double* rscale, const ptrdiff_t* m,
        double* v, const ptrdiff_t* ldv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggbal(const char* job, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgges(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* sdim, double* alpha, double* beta, double* vsl, const ptrdiff_t* ldvsl,
        double* vsr, const ptrdiff_t* ldvsr, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggesx(const char* jobvsl, const char* jobvsr, const char* sort, ptrdiff_t (*selctg)(),
        const char* sense, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* sdim, double* alpha, double* beta, double* vsl,
        const ptrdiff_t* ldvsl, double* vsr, const ptrdiff_t* ldvsr, double* rconde, double* rcondv,
        double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggev(const char* jobvl, const char* jobvr, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* alpha, double* beta,
        double* vl, const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, double* work,
        const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggevx(const char* balanc, const char* jobvl, const char* jobvr, const char* sense,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        double* alpha, double* beta, double* vl, const ptrdiff_t* ldvl, double* vr,
        const ptrdiff_t* ldvr, ptrdiff_t* ilo, ptrdiff_t* ihi, double* lscale, double* rscale,
        double* abnrm, double* bbnrm, double* rconde, double* rcondv, double* work,
        const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork, ptrdiff_t* bwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggglm(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* d, double* x, double* y,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgghrd(const char* compq, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        double* q, const ptrdiff_t* ldq, double* z, const ptrdiff_t* ldz, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgglse(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* p, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* c, double* d, double* x,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggqrf(const ptrdiff_t* n, const ptrdiff_t* m, const ptrdiff_t* p, double* a,
        const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zggrqf(const ptrdiff_t* m, const ptrdiff_t* p, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* taua, double* b, const ptrdiff_t* ldb, double* taub,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgtcon(const char* norm, const ptrdiff_t* n, const double* dl, const double* d,
        const double* du, const double* du2, const ptrdiff_t* ipiv, double* anorm, double* rcond,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgtrfs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
        const double* d, const double* du, const double* dlf, const double* df, const double* duf,
        const double* du2, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgtsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* dl, double* d, double* du,
        double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgtsvx(const char* fact, const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* dl, const double* d, const double* du, double* dlf, double* df, double* duf,
        double* du2, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgttrf(const ptrdiff_t* n, double* dl, double* d, double* du, double* du2,
        ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zgttrs(const char* trans, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* dl,
        const double* d, const double* du, const double* du2, const ptrdiff_t* ipiv, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbev(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbevd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        double* ab, const ptrdiff_t* ldab, double* w, double* z, const ptrdiff_t* ldz, double* work,
        const ptrdiff_t* lwork, double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* kd, double* ab, const ptrdiff_t* ldab, double* q, const ptrdiff_t* ldq,
        double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol,
        ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work, double* rwork,
        ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbgst(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, const double* bb,
        const ptrdiff_t* ldbb, double* x, const ptrdiff_t* ldx, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbgv(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
        double* w, double* z, const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbgvd(const char* jobz, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* ka,
        const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb, const ptrdiff_t* ldbb,
        double* w, double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork,
        double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbgvx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        const ptrdiff_t* ka, const ptrdiff_t* kb, double* ab, const ptrdiff_t* ldab, double* bb,
        const ptrdiff_t* ldbb, double* q, const ptrdiff_t* ldq, double* vl, double* vu,
        const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w,
        double* z, const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* iwork,
        ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhbtrd(const char* vect, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        double* ab, const ptrdiff_t* ldab, double* d, double* e, double* q, const ptrdiff_t* ldq,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhecon(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* anorm, double* rcond, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zheequb(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* s, double* scond, double* amax, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zheev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zheevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* w, double* work, const ptrdiff_t* lwork, double* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zheevr(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
        const ptrdiff_t* ldz, ptrdiff_t* isuppz, double* work, const ptrdiff_t* lwork,
        double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zheevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* vl, double* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
        const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork,
        ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhegst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, const double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhegv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
        const ptrdiff_t* lwork, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhegvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* w, double* work,
        const ptrdiff_t* lwork, double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhegvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu, double* abstol,
        ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work,
        const ptrdiff_t* lwork, double* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zherfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhesv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhesvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
        double* ferr, double* berr, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zheswapr(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* i1, const ptrdiff_t* i2);
    NLSMEX_IMPEXP void
    nlsmex_zhetrd(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* d,
        double* e, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhetrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhetri(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhetri2(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhetri2x(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, const ptrdiff_t* nb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhetrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhetrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhfrk(const char* transr, const char* uplo, const char* trans, const ptrdiff_t* n,
        const ptrdiff_t* k, double* alpha, const double* a, const ptrdiff_t* lda, double* beta,
        double* c);
    NLSMEX_IMPEXP void
    nlsmex_zhgeqz(const char* job, const char* compq, const char* compz, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* t,
        const ptrdiff_t* ldt, double* alpha, double* beta, double* q, const ptrdiff_t* ldq,
        double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpcon(const char* uplo, const ptrdiff_t* n, const double* ap, const ptrdiff_t* ipiv,
        double* anorm, double* rcond, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpev(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
        double* z, const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpevd(const char* jobz, const char* uplo, const ptrdiff_t* n, double* ap, double* w,
        double* z, const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpevx(const char* jobz, const char* range, const char* uplo, const ptrdiff_t* n,
        double* ap, double* vl, double* vu, const ptrdiff_t* il, const ptrdiff_t* iu,
        double* abstol, ptrdiff_t* m, double* w, double* z, const ptrdiff_t* ldz, double* work,
        double* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpgst(const ptrdiff_t* itype, const char* uplo, const ptrdiff_t* n, double* ap,
        const double* bp, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpgv(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpgvd(const ptrdiff_t* itype, const char* jobz, const char* uplo, const ptrdiff_t* n,
        double* ap, double* bp, double* w, double* z, const ptrdiff_t* ldz, double* work,
        const ptrdiff_t* lwork, double* rwork, const ptrdiff_t* lrwork, ptrdiff_t* iwork,
        const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpgvx(const ptrdiff_t* itype, const char* jobz, const char* range, const char* uplo,
        const ptrdiff_t* n, double* ap, double* bp, double* vl, double* vu, const ptrdiff_t* il,
        const ptrdiff_t* iu, double* abstol, ptrdiff_t* m, double* w, double* z,
        const ptrdiff_t* ldz, double* work, double* rwork, ptrdiff_t* iwork, ptrdiff_t* ifail,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const double* afp, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap,
        ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhpsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* ap, double* afp, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhptrd(const char* uplo, const ptrdiff_t* n, double* ap, double* d, double* e,
        double* tau, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhptrf(
        const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhptri(const char* uplo, const ptrdiff_t* n, double* ap, const ptrdiff_t* ipiv,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zhseqr(const char* job, const char* compz, const ptrdiff_t* n, const ptrdiff_t* ilo,
        const ptrdiff_t* ihi, double* h, const ptrdiff_t* ldh, double* w, double* z,
        const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zlacgv(const ptrdiff_t* n, double* x, const ptrdiff_t* incx);
    NLSMEX_IMPEXP void
    nlsmex_zlacpy(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_zlag2c(const ptrdiff_t* m, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        float* sa, const ptrdiff_t* ldsa, ptrdiff_t* info);
    NLSMEX_IMPEXP double
    nlsmex_zlange(const char* norm, const ptrdiff_t* m, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* work);
    NLSMEX_IMPEXP double
    nlsmex_zlanhe(const char* norm, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* work);
    NLSMEX_IMPEXP double
    nlsmex_zlansy(const char* norm, const char* uplo, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* work);
    NLSMEX_IMPEXP double
    nlsmex_zlantr(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* work);
    NLSMEX_IMPEXP void
    nlsmex_zlarfb(const char* side, const char* trans, const char* direct, const char* storev,
        const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, const double* v,
        const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* ldwork);
    NLSMEX_IMPEXP void
    nlsmex_zlarfg(const ptrdiff_t* n, double* alpha, double* x, const ptrdiff_t* incx, double* tau);
    NLSMEX_IMPEXP void
    nlsmex_zlarft(const char* direct, const char* storev, const ptrdiff_t* n, const ptrdiff_t* k,
        const double* v, const ptrdiff_t* ldv, const double* tau, double* t, const ptrdiff_t* ldt);
    NLSMEX_IMPEXP void
    nlsmex_zlarfx(const char* side, const ptrdiff_t* m, const ptrdiff_t* n, const double* v,
        double* tau, double* c, const ptrdiff_t* ldc, double* work);
    NLSMEX_IMPEXP void
    nlsmex_zlaset(const char* uplo, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha,
        double* beta, double* a, const ptrdiff_t* lda);
    NLSMEX_IMPEXP void
    nlsmex_zlaswp(const ptrdiff_t* n, double* a, const ptrdiff_t* lda, const ptrdiff_t* k1,
        const ptrdiff_t* k2, const ptrdiff_t* ipiv, const ptrdiff_t* incx);
    NLSMEX_IMPEXP void
    nlsmex_zlauum(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbcon(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
        const ptrdiff_t* ldab, double* anorm, double* rcond, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbequ(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const double* ab,
        const ptrdiff_t* ldab, double* s, double* scond, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        const double* ab, const ptrdiff_t* ldab, const double* afb, const ptrdiff_t* ldafb,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbstf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kb, double* bb,
        const ptrdiff_t* ldbb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd,
        const ptrdiff_t* nrhs, double* ab, const ptrdiff_t* ldab, double* afb,
        const ptrdiff_t* ldafb, const char* equed, double* s, double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbtrf(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, double* ab,
        const ptrdiff_t* ldab, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpbtrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* kd, const ptrdiff_t* nrhs,
        double* ab, const ptrdiff_t* ldab, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpftrf(
        const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpftri(
        const char* transr, const char* uplo, const ptrdiff_t* n, double* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpftrs(const char* transr, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* a, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpocon(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const double* anorm, double* rcond, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpoequ(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s,
        double* scond, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpoequb(const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, double* s,
        double* scond, double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zporfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const double* b,
        const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr, double* berr,
        double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zposv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zposvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, const char* equed,
        double* s, double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
        double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpotrf(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpotri(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpotrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zppcon(const char* uplo, const ptrdiff_t* n, const double* ap, double* anorm,
        double* rcond, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zppequ(const char* uplo, const ptrdiff_t* n, const double* ap, double* s, double* scond,
        double* amax, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const double* afp, const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx,
        double* ferr, double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zppsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zppsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        double* ap, double* afp, const char* equed, double* s, double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpptrf(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpptri(const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpstrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* piv, ptrdiff_t* rank, double* tol, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zptcon(const ptrdiff_t* n, const double* d, const double* e, double* anorm,
        double* rcond, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zptrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
        const double* e, const double* df, const double* ef, const double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zptsv(const ptrdiff_t* n, const ptrdiff_t* nrhs, double* d, double* e, double* b,
        const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zptsvx(const char* fact, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
        const double* e, double* df, double* ef, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpttrf(const ptrdiff_t* n, double* d, double* e, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zpttrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* d,
        const double* e, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zspcon(const char* uplo, const ptrdiff_t* n, const double* ap, const ptrdiff_t* ipiv,
        double* anorm, double* rcond, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsprfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const double* afp, const ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb, double* x,
        const ptrdiff_t* ldx, double* ferr, double* berr, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zspsv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* ap,
        ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zspsvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* ap, double* afp, ptrdiff_t* ipiv, const double* b, const ptrdiff_t* ldb,
        double* x, const ptrdiff_t* ldx, double* rcond, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsptrf(
        const char* uplo, const ptrdiff_t* n, double* ap, ptrdiff_t* ipiv, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsptri(const char* uplo, const ptrdiff_t* n, double* ap, const ptrdiff_t* ipiv,
        double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsptrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* ap,
        const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zstedc(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, const ptrdiff_t* lwork, double* rwork,
        const ptrdiff_t* lrwork, ptrdiff_t* iwork, const ptrdiff_t* liwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsteqr(const char* compz, const ptrdiff_t* n, double* d, double* e, double* z,
        const ptrdiff_t* ldz, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsycon(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* anorm, double* rcond, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsyequb(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* s, double* scond, double* amax, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsyr(const char* uplo, const ptrdiff_t* n, double* alpha, const double* x,
        const ptrdiff_t* incx, double* a, const ptrdiff_t* lda);
    NLSMEX_IMPEXP void
    nlsmex_zsyrfs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const double* af, const ptrdiff_t* ldaf, const ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsysv(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
        const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsysvx(const char* fact, const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs,
        const double* a, const ptrdiff_t* lda, double* af, const ptrdiff_t* ldaf, ptrdiff_t* ipiv,
        const double* b, const ptrdiff_t* ldb, double* x, const ptrdiff_t* ldx, double* rcond,
        double* ferr, double* berr, double* work, const ptrdiff_t* lwork, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsyswapr(
        const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* i1, const ptrdiff_t* i2);
    NLSMEX_IMPEXP void
    nlsmex_zsytrf(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsytri(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsytri2(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsytri2x(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const ptrdiff_t* ipiv, double* work, const ptrdiff_t* nb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsytrs(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zsytrs2(const char* uplo, const ptrdiff_t* n, const ptrdiff_t* nrhs, const double* a,
        const ptrdiff_t* lda, const ptrdiff_t* ipiv, double* b, const ptrdiff_t* ldb, double* work,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztbcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const double* ab, const ptrdiff_t* ldab, double* rcond, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztbrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab,
        const double* b, const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr,
        double* berr, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztbtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* kd, const ptrdiff_t* nrhs, const double* ab, const ptrdiff_t* ldab,
        double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztfsm(const char* transr, const char* side, const char* uplo, const char* trans,
        const char* diag, const ptrdiff_t* m, const ptrdiff_t* n, double* alpha, const double* a,
        double* b, const ptrdiff_t* ldb);
    NLSMEX_IMPEXP void
    nlsmex_ztftri(const char* transr, const char* uplo, const char* diag, const ptrdiff_t* n,
        double* a, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztfttp(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
        double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztfttr(const char* transr, const char* uplo, const ptrdiff_t* n, const double* arf,
        double* a, const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztgevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
        const double* s, const ptrdiff_t* lds, const double* p, const ptrdiff_t* ldp, double* vl,
        const ptrdiff_t* ldvl, double* vr, const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m,
        double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztgexc(const ptrdiff_t* wantq, const ptrdiff_t* wantz, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* q, const ptrdiff_t* ldq,
        double* z, const ptrdiff_t* ldz, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztgsen(const ptrdiff_t* ijob, const ptrdiff_t* wantq, const ptrdiff_t* wantz,
        const ptrdiff_t* select, const ptrdiff_t* n, double* a, const ptrdiff_t* lda, double* b,
        const ptrdiff_t* ldb, double* alpha, double* beta, double* q, const ptrdiff_t* ldq,
        double* z, const ptrdiff_t* ldz, ptrdiff_t* m, double* pl, double* pr, double* dif,
        double* work, const ptrdiff_t* lwork, ptrdiff_t* iwork, const ptrdiff_t* liwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztgsja(const char* jobu, const char* jobv, const char* jobq, const ptrdiff_t* m,
        const ptrdiff_t* p, const ptrdiff_t* n, const ptrdiff_t* k, const ptrdiff_t* l, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* tola, double* tolb,
        double* alpha, double* beta, double* u, const ptrdiff_t* ldu, double* v,
        const ptrdiff_t* ldv, double* q, const ptrdiff_t* ldq, double* work, ptrdiff_t* ncycle,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztpcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const double* ap, double* rcond, double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztpmqrt(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const ptrdiff_t* nb, const double* v,
        const ptrdiff_t* ldv, const double* t, const ptrdiff_t* ldt, double* a,
        const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztpqrt(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* l, const ptrdiff_t* nb,
        double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb, double* t,
        const ptrdiff_t* ldt, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztpqrt2(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* b, const ptrdiff_t* ldb, double* t, const ptrdiff_t* ldt, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztprfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const double* ap, const double* b, const ptrdiff_t* ldb,
        const double* x, const ptrdiff_t* ldx, double* ferr, double* berr, double* work,
        double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztptri(
        const char* uplo, const char* diag, const ptrdiff_t* n, double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztptrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const double* ap, double* b, const ptrdiff_t* ldb, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztpttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* ap,
        double* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztpttr(const char* uplo, const ptrdiff_t* n, const double* ap, double* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrcon(const char* norm, const char* uplo, const char* diag, const ptrdiff_t* n,
        const double* a, const ptrdiff_t* lda, double* rcond, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrevc(const char* side, const char* howmny, const ptrdiff_t* select, const ptrdiff_t* n,
        double* t, const ptrdiff_t* ldt, double* vl, const ptrdiff_t* ldvl, double* vr,
        const ptrdiff_t* ldvr, const ptrdiff_t* mm, ptrdiff_t* m, double* work, double* rwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrexc(const char* compq, const ptrdiff_t* n, double* t, const ptrdiff_t* ldt, double* q,
        const ptrdiff_t* ldq, ptrdiff_t* ifst, ptrdiff_t* ilst, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrrfs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, const double* a, const ptrdiff_t* lda, const double* b,
        const ptrdiff_t* ldb, const double* x, const ptrdiff_t* ldx, double* ferr, double* berr,
        double* work, double* rwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrsen(const char* job, const char* compq, const ptrdiff_t* select, const ptrdiff_t* n,
        double* t, const ptrdiff_t* ldt, double* q, const ptrdiff_t* ldq, double* w, ptrdiff_t* m,
        double* s, double* sep, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrsyl(const char* trana, const char* tranb, const ptrdiff_t* isgn, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* b,
        const ptrdiff_t* ldb, double* c, const ptrdiff_t* ldc, double* scale, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrtri(const char* uplo, const char* diag, const ptrdiff_t* n, double* a,
        const ptrdiff_t* lda, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrtrs(const char* uplo, const char* trans, const char* diag, const ptrdiff_t* n,
        const ptrdiff_t* nrhs, double* a, const ptrdiff_t* lda, double* b, const ptrdiff_t* ldb,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrttf(const char* transr, const char* uplo, const ptrdiff_t* n, const double* a,
        const ptrdiff_t* lda, double* arf, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztrttp(const char* uplo, const ptrdiff_t* n, const double* a, const ptrdiff_t* lda,
        double* ap, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_ztzrzf(const ptrdiff_t* m, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunbdb(const char* trans, const char* signs, const ptrdiff_t* m, const ptrdiff_t* p,
        const ptrdiff_t* q, double* x11, const ptrdiff_t* ldx11, double* x12,
        const ptrdiff_t* ldx12, double* x21, const ptrdiff_t* ldx21, double* x22,
        const ptrdiff_t* ldx22, double* theta, double* phi, double* taup1, double* taup2,
        double* tauq1, double* tauq2, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zungbr(const char* vect, const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k,
        double* a, const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunghr(const ptrdiff_t* n, const ptrdiff_t* ilo, const ptrdiff_t* ihi, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunglq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zungql(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zungqr(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zungrq(const ptrdiff_t* m, const ptrdiff_t* n, const ptrdiff_t* k, double* a,
        const ptrdiff_t* lda, const double* tau, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zungtr(const char* uplo, const ptrdiff_t* n, double* a, const ptrdiff_t* lda,
        const double* tau, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmbr(const char* vect, const char* side, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const ptrdiff_t* k, const double* a, const ptrdiff_t* lda,
        const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmhr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* ilo, const ptrdiff_t* ihi, const double* a, const ptrdiff_t* lda,
        const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmlq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmql(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmqr(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, double* a, const ptrdiff_t* lda, double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmrq(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmrz(const char* side, const char* trans, const ptrdiff_t* m, const ptrdiff_t* n,
        const ptrdiff_t* k, const ptrdiff_t* l, const double* a, const ptrdiff_t* lda,
        const double* tau, double* c, const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork,
        ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zunmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* a, const ptrdiff_t* lda, const double* tau, double* c,
        const ptrdiff_t* ldc, double* work, const ptrdiff_t* lwork, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zupgtr(const char* uplo, const ptrdiff_t* n, const double* ap, const double* tau,
        double* q, const ptrdiff_t* ldq, double* work, ptrdiff_t* info);
    NLSMEX_IMPEXP void
    nlsmex_zupmtr(const char* side, const char* uplo, const char* trans, const ptrdiff_t* m,
        const ptrdiff_t* n, const double* ap, const double* tau, double* c, const ptrdiff_t* ldc,
        double* work, ptrdiff_t* info);
#ifdef __cplusplus
}
#endif
//=============================================================================
