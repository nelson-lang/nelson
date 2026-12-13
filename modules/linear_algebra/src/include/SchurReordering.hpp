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
#include "nlsLinear_algebra_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
enum class SchurOrdering
{
    SELECT, // logical vector: selected eigenvalues move to the leading block
    CLUSTERS, // cluster indices: the highest index moves to the leading block
    LEFT_HALF_PLANE, // real(e) < 0
    RIGHT_HALF_PLANE, // real(e) >= 0
    INSIDE_UNIT_DISK, // abs(e) < 1
    OUTSIDE_UNIT_DISK // abs(e) >= 1
};
//=============================================================================
/**
 * Eigenvalues of a quasitriangular matrix, in their order of appearance down
 * the diagonal (column vector).
 */
NLSLINEAR_ALGEBRA_IMPEXP ArrayOf
OrderedEigenvalues(const ArrayOf& T);
//=============================================================================
/**
 * Generalized eigenvalues of a quasitriangular pair, in their order of
 * appearance down the diagonal (column vector).
 */
NLSLINEAR_ALGEBRA_IMPEXP ArrayOf
OrderedEigenvalues(const ArrayOf& AA, const ArrayOf& BB);
//=============================================================================
/**
 * Reorders the Schur factorization X = U * T * U' so that the chosen
 * eigenvalues appear in the leading diagonal blocks of TS.
 * selection is read only for SELECT and CLUSTERS.
 */
NLSLINEAR_ALGEBRA_IMPEXP void
SchurReordering(const ArrayOf& U, const ArrayOf& T, SchurOrdering ordering,
    const ArrayOf& selection, ArrayOf& US, ArrayOf& TS);
//=============================================================================
/**
 * Reorders the generalized Schur factorization Q * A * Z = AA, Q * B * Z = BB
 * so that the chosen generalized eigenvalues appear in the leading diagonal
 * blocks of the pair (AAS, BBS).
 */
NLSLINEAR_ALGEBRA_IMPEXP void
GeneralizedSchurReordering(const ArrayOf& AA, const ArrayOf& BB, const ArrayOf& Q, const ArrayOf& Z,
    SchurOrdering ordering, const ArrayOf& selection, ArrayOf& AAS, ArrayOf& BBS, ArrayOf& QS,
    ArrayOf& ZS);
//=============================================================================
} // namespace Nelson
//=============================================================================
