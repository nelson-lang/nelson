//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <array>
#include "nlsGraphics_exports.h"
//=============================================================================
namespace Nelson {
//=============================================================================
class GOAxis;
//=============================================================================
// Data -> mapped coordinates of an axes: log10 on log rulers, then a reflection
// about the limits on reversed rulers. The renderer projects mapped coordinates,
// so every child must draw through this map (or GOAxis::reMap). The axes state
// is read once at construction: build one per paint, not one per point.
class NLSGRAPHICS_IMPEXP GOAxisDataMap
{
public:
    GOAxisDataMap() = default;
    explicit GOAxisDataMap(GOAxis* axis);
    // True when mapped coordinates equal data coordinates (normal dir, linear).
    bool
    isIdentity() const
    {
        return m_identity;
    }
    bool
    isReversed(int dimension) const
    {
        return m_reverse[dimension];
    }
    double
    map(int dimension, double value) const;
    double
    x(double value) const
    {
        return map(0, value);
    }
    double
    y(double value) const
    {
        return map(1, value);
    }
    double
    z(double value) const
    {
        return map(2, value);
    }
    bool
    operator==(const GOAxisDataMap& other) const
    {
        return m_identity == other.m_identity && m_reverse == other.m_reverse
            && m_log == other.m_log && m_reverseSum == other.m_reverseSum;
    }
    bool
    operator!=(const GOAxisDataMap& other) const
    {
        return !(*this == other);
    }

private:
    bool m_identity = true;
    std::array<bool, 3> m_reverse { false, false, false };
    std::array<bool, 3> m_log { false, false, false };
    std::array<double, 3> m_reverseSum { 0., 0., 0. };
};
//=============================================================================
} // namespace Nelson
//=============================================================================
