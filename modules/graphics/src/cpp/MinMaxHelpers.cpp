//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include <algorithm>
#include <limits>
#include "nlsBuildConfig.h"
#include "MinMaxHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// The smallest and largest finite values of v (0 when there are none).
static double
finiteMin(const double* v, indexType len);
//=============================================================================
static double
finiteMax(const double* v, indexType len);
//=============================================================================
double
findVectorMin(const std::vector<double>& v)
{
    return finiteMin(v.data(), (indexType)v.size());
}
//=============================================================================
double
findVectorMax(const std::vector<double>& v)
{
    return finiteMax(v.data(), (indexType)v.size());
}
//=============================================================================
double
ArrayOfMin(const ArrayOf& a)
{
    if (a.isEmpty()) {
        return 0;
    }
    ArrayOf _a(a);
    _a.promoteType(NLS_DOUBLE);
    return finiteMin((const double*)_a.dataPointer(), (indexType)_a.elementCount());
}
//=============================================================================
double
ArrayOfMax(const ArrayOf& a)
{
    if (a.isEmpty()) {
        return 0;
    }
    ArrayOf _a(a);
    _a.promoteType(NLS_DOUBLE);
    return finiteMax((const double*)_a.dataPointer(), (indexType)_a.elementCount());
}
//=============================================================================
void
PointsExtent::add(double x, double y, double z)
{
    if (!std::isfinite(x) || !std::isfinite(y) || !std::isfinite(z)) {
        return;
    }
    if (empty) {
        box[0] = box[1] = x;
        box[2] = box[3] = y;
        box[4] = box[5] = z;
        empty = false;
        return;
    }
    box[0] = std::min(box[0], x);
    box[1] = std::max(box[1], x);
    box[2] = std::min(box[2], y);
    box[3] = std::max(box[3], y);
    box[4] = std::min(box[4], z);
    box[5] = std::max(box[5], z);
}
//=============================================================================
void
PointsExtent::appendTo(std::vector<double>& limits) const
{
    const double inf = std::numeric_limits<double>::infinity();
    for (int k = 0; k < 6; k += 2) {
        limits.push_back(empty ? inf : box[k]);
        limits.push_back(empty ? -inf : box[k + 1]);
    }
}
//=============================================================================
void
appendPointsExtent(std::vector<double>& limits, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs)
{
    // one pass without calls: a point counts when its three coordinates are finite (v - v == 0)
    const double inf = std::numeric_limits<double>::infinity();
    double lo[3] = { inf, inf, inf };
    double hi[3] = { -inf, -inf, -inf };
    const size_t n = std::min(xs.size(), ys.size());
    const size_t withZ = std::min(n, zs.size());
    bool any = false;
    for (size_t i = 0; i < n; i++) {
        const double x = xs[i];
        const double y = ys[i];
        const double z = i < withZ ? zs[i] : 0.0;
        if ((x - x) == 0 && (y - y) == 0 && (z - z) == 0) {
            lo[0] = x < lo[0] ? x : lo[0];
            hi[0] = x > hi[0] ? x : hi[0];
            lo[1] = y < lo[1] ? y : lo[1];
            hi[1] = y > hi[1] ? y : hi[1];
            lo[2] = z < lo[2] ? z : lo[2];
            hi[2] = z > hi[2] ? z : hi[2];
            any = true;
        }
    }
    for (int k = 0; k < 3; k++) {
        limits.push_back(any ? lo[k] : inf);
        limits.push_back(any ? hi[k] : -inf);
    }
}
//=============================================================================
double
finiteMin(const double* v, indexType len)
{
    // a serial pass: memory bound, and threads woken here would spin during the drawing
    // NaN fails both comparisons and +inf never goes below the start value
    const double inf = std::numeric_limits<double>::infinity();
    double min = inf;
    for (indexType i = 0; i < len; i++) {
        const double value = v[i];
        min = (value < min && value > -inf) ? value : min;
    }
    return std::isfinite(min) ? min : 0.;
}
//=============================================================================
double
finiteMax(const double* v, indexType len)
{
    const double inf = std::numeric_limits<double>::infinity();
    double max = -inf;
    for (indexType i = 0; i < len; i++) {
        const double value = v[i];
        max = (value > max && value < inf) ? value : max;
    }
    return std::isfinite(max) ? max : 0.;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
