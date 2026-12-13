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
namespace Nelson::Geometry {
//=============================================================================
// Exact sign of det(b - a, c - a): positive when a, b, c turn counterclockwise.
int
orientation2d(const double* a, const double* b, const double* c);
//=============================================================================
// Exact sign of det(b - a, c - a, d - a).
int
orientation3d(const double* a, const double* b, const double* c, const double* d);
//=============================================================================
// Exact sign, positive when d is inside the circle through the counterclockwise a, b, c.
int
inCircle(const double* a, const double* b, const double* c, const double* d);
//=============================================================================
// Exact sign, positive when e is inside the sphere through a, b, c, d of positive orientation.
int
inSphere(const double* a, const double* b, const double* c, const double* d, const double* e);
//=============================================================================
} // namespace Nelson::Geometry
//=============================================================================
