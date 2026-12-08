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
#include <cmath>
#include <cstdint>
#include "ziggurat_normal_tables.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Try whose value x is outside the rectangle of layer iz: the last layer
// draws from the exponential tail, the others accept x in the wedge under the
// normal density. True with the deviate in value when the try is accepted.
template <typename Uniform>
inline bool
zigguratEdge(uint32_t iz, double x, Uniform& uniform, double& value)
{
    if (iz == 255) {
        /* Sample from the exponential tail (Marsaglia rejection). */
        double xtail, ytail;
        do {
            xtail = -std::log(uniform()) * ZIG_NORM_RINV;
            ytail = -std::log(uniform());
        } while (ytail + ytail < xtail * xtail);
        value = (x > 0.0) ? (ZIG_NORM_R + xtail) : -(ZIG_NORM_R + xtail);
        return true;
    }
    /* Wedge acceptance test against the normal density. */
    const double xval = x * ZIG_NORM_WN[iz];
    const int prev = (iz == 0) ? 255 : static_cast<int>(iz - 1);
    if (ZIG_NORM_FN[iz] + uniform() * (ZIG_NORM_FN[prev] - ZIG_NORM_FN[iz])
        < std::exp(-0.5 * xval * xval)) {
        value = xval;
        return true;
    }
    return false;
}
//=============================================================================
// Standard normal deviate by the 256-layer ziggurat. draw(iz, x) supplies the
// layer index iz in [0, 255] and the signed value x in [-2^31, 2^31). The
// wedge and the exponential tail draw uniform() values in (0, 1).
// Nothing is cached between calls, so the engine state alone fixes the sequence.
template <typename Draw, typename Uniform>
inline double
zigguratNormalFromDraw(Draw draw, Uniform uniform)
{
    for (;;) {
        uint32_t iz = 0;
        double x = 0.0;
        draw(iz, x);
        if (std::fabs(x) < static_cast<double>(ZIG_NORM_KN[iz])) {
            return x * ZIG_NORM_WN[iz];
        }
        double value = 0.0;
        if (zigguratEdge(iz, x, uniform, value)) {
            return value;
        }
    }
}
//=============================================================================
// 'twister' feed: nextWords(w0, w1) supplies two 32-bit words, iz is the top
// byte of w1 and a 53-bit signed value is built from w0 and the low bits of w1.
template <typename NextWords, typename Uniform>
inline double
zigguratNormal(NextWords nextWords, Uniform uniform)
{
    return zigguratNormalFromDraw(
        [&nextWords](uint32_t& iz, double& x) {
            uint32_t w0 = 0;
            uint32_t w1 = 0;
            nextWords(w0, w1);
            iz = w1 >> 24;
            uint64_t m53
                = (static_cast<uint64_t>(w0 >> 3) << 24) | static_cast<uint64_t>(w1 & 0xFFFFFF);
            // m53 < 2^53: the signed conversion is exact and cheaper than the unsigned one
            x = (static_cast<double>(static_cast<int64_t>(m53)) - 4503599627370496.0) / 2097152.0;
        },
        uniform);
}
//=============================================================================
// Feed from two uniform values u1, u2 in (0, 1): iz = floor(256 * u1) and
// x = (2 * u2 - 1) * 2^31.
template <typename Uniform>
inline double
zigguratNormalFromUniform(Uniform uniform)
{
    return zigguratNormalFromDraw(
        [&uniform](uint32_t& iz, double& x) {
            iz = static_cast<uint32_t>(uniform() * 256.0);
            x = (2.0 * uniform() - 1.0) * 2147483648.0;
        },
        uniform);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
