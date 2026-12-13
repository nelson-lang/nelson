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
#include "GeometryQhull.hpp"
#include "nlsGeometry_exports.h"
//=============================================================================
namespace Nelson::Geometry {
//=============================================================================
// Delaunay triangulation of 2-D or 3-D points with exact predicates. Cospherical points are
// split by a symbolic perturbation in lexicographic order; simplices are positively oriented.
NLSGEOMETRY_IMPEXP FacetResult
exactDelaunay(const QhullInput& input);
//=============================================================================
} // namespace Nelson::Geometry
//=============================================================================
