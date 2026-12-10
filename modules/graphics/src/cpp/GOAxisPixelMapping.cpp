//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include "GOAxisPixelMapping.hpp"
#include "GOAxis.hpp"
#include "GOAxisHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "RenderInterface.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
using Vec3 = GOAxisPixelMapping::Vec3;
//=============================================================================
static double
determinant(const std::array<Vec3, 3>& m)
{
    return m[0][0] * (m[1][1] * m[2][2] - m[2][1] * m[1][2])
        - m[1][0] * (m[0][1] * m[2][2] - m[2][1] * m[0][2])
        + m[2][0] * (m[0][1] * m[1][2] - m[1][1] * m[0][2]);
}
//=============================================================================
// Solves columns * d = rhs (Cramer), columns[i] being the i-th column.
static bool
solve3(const std::array<Vec3, 3>& columns, const Vec3& rhs, Vec3& d)
{
    double det = determinant(columns);
    if (!std::isfinite(det) || std::abs(det) < 1e-300) {
        return false;
    }
    for (int i = 0; i < 3; i++) {
        std::array<Vec3, 3> m = columns;
        m[i] = rhs;
        d[i] = determinant(m) / det;
    }
    return true;
}
//=============================================================================
// Inverse of GOAxis::mapX/mapY/mapZ: the log scale is applied first, then the
// reversed direction mirrors the value inside the limits.
static double
unmapCoordinate(GOAxis* axis, double value, const std::wstring& dirName,
    const std::wstring& limName, const std::wstring& scaleName)
{
    const bool logScale = axis->stringCheck(scaleName, GO_PROPERTY_VALUE_LOG_STR);
    if (axis->stringCheck(dirName, GO_PROPERTY_VALUE_REVERSE_STR)) {
        std::vector<double> lims = axis->findVectorDoubleProperty(limName);
        if (lims.size() == 2) {
            // a logarithmic axis is turned over in the logarithms of its limits, as mapped
            value = logScale ? tickLog(lims[0]) + tickLog(lims[1]) - value
                             : lims[0] + lims[1] - value;
        }
    }
    if (logScale) {
        value = std::pow(10.0, value);
    }
    return value;
}
//=============================================================================
Vec3
GOAxisPixelMapping::toWindow(const Vec3& p) const
{
    Vec3 w { 0, 0, 0 };
    double eyeX = 0;
    double eyeY = 0;
    m_gc->toPixels(p[0], p[1], p[2], w[0], w[1]);
    m_gc->mapPoint(p[0], p[1], p[2], eyeX, eyeY, w[2]);
    return w;
}
//=============================================================================
bool
GOAxisPixelMapping::initialize(GOAxis* axis, RenderInterface& gc)
{
    m_axis = axis;
    m_gc = &gc;
    std::vector<double> xlim = axis->findVectorDoubleProperty(GO_X_LIM_PROPERTY_NAME_STR);
    std::vector<double> ylim = axis->findVectorDoubleProperty(GO_Y_LIM_PROPERTY_NAME_STR);
    std::vector<double> zlim = axis->findVectorDoubleProperty(GO_Z_LIM_PROPERTY_NAME_STR);
    if (xlim.size() != 2 || ylim.size() != 2 || zlim.size() != 2) {
        return false;
    }
    std::vector<double> corners;
    corners.reserve(24);
    for (double cx : xlim) {
        for (double cy : ylim) {
            for (double cz : zlim) {
                corners.insert(corners.end(), { cx, cy, cz });
            }
        }
    }
    std::vector<double> mapped = axis->reMap(corners, false);
    if (mapped.size() < 3) {
        return false;
    }
    Vec3 low { mapped[0], mapped[1], mapped[2] };
    Vec3 high = low;
    m_nearDepth = -HUGE_VAL;
    m_farDepth = HUGE_VAL;
    for (size_t k = 0; k + 2 < mapped.size(); k += 3) {
        Vec3 corner { mapped[k], mapped[k + 1], mapped[k + 2] };
        for (int i = 0; i < 3; i++) {
            low[i] = std::min(low[i], corner[i]);
            high[i] = std::max(high[i], corner[i]);
        }
        double depth = toWindow(corner)[2];
        m_nearDepth = std::max(m_nearDepth, depth);
        m_farDepth = std::min(m_farDepth, depth);
    }
    for (int i = 0; i < 3; i++) {
        m_origin[i] = (low[i] + high[i]) / 2.0;
    }
    m_low = low;
    m_high = high;
    m_perspective = axis->stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, L"perspective");
    m_cameraPosition = axis->findVectorDoubleProperty(GO_CAMERA_POSITION_PROPERTY_NAME_STR);
    m_cameraTarget = axis->findVectorDoubleProperty(GO_CAMERA_TARGET_PROPERTY_NAME_STR);
    m_base = toWindow(m_origin);
    for (int i = 0; i < 3; i++) {
        double step = std::max(high[i] - low[i], 1.0);
        m_steps[i] = step;
        Vec3 shifted = m_origin;
        shifted[i] += step;
        Vec3 moved = toWindow(shifted);
        for (int r = 0; r < 3; r++) {
            m_columns[i][r] = (moved[r] - m_base[r]) / step;
        }
    }
    return true;
}
//=============================================================================
Vec3
GOAxisPixelMapping::dataToWindow(const std::vector<double>& data) const
{
    std::vector<double> mapped = m_axis->reMap(data, false);
    if (mapped.size() < 3) {
        return { 0, 0, 0 };
    }
    return toWindow({ mapped[0], mapped[1], mapped[2] });
}
//=============================================================================
bool
GOAxisPixelMapping::windowToData(double px, double py, double depth, Vec3& data) const
{
    Vec3 mapped { 0, 0, 0 };
    if (!windowToMapped(px, py, depth, mapped)) {
        return false;
    }
    data = mappedToData(mapped);
    return true;
}
//=============================================================================
bool
GOAxisPixelMapping::windowToMapped(double px, double py, double depth, Vec3& mapped) const
{
    Vec3 d { 0, 0, 0 };
    if (!solve3(m_columns, { px - m_base[0], py - m_base[1], depth - m_base[2] }, d)) {
        return false;
    }
    for (int i = 0; i < 3; i++) {
        mapped[i] = m_origin[i] + d[i];
    }
    if (!m_perspective) {
        return true;
    }
    // The perspective divides by the depth: Newton steps from the affine guess, on the
    // Jacobian sampled at each step.
    constexpr int maxSteps = 20;
    for (int step = 0; step < maxSteps; ++step) {
        const Vec3 window = toWindow(mapped);
        const Vec3 residual { px - window[0], py - window[1], depth - window[2] };
        if (std::abs(residual[0]) < 1e-9 && std::abs(residual[1]) < 1e-9
            && std::abs(residual[2]) <= 1e-12 * std::max(1.0, std::abs(depth))) {
            break;
        }
        std::array<Vec3, 3> jacobian {};
        for (int i = 0; i < 3; i++) {
            Vec3 shifted = mapped;
            const double h = m_steps[i] * 1e-4;
            shifted[i] += h;
            const Vec3 moved = toWindow(shifted);
            for (int r = 0; r < 3; r++) {
                jacobian[i][r] = (moved[r] - window[r]) / h;
            }
        }
        Vec3 delta { 0, 0, 0 };
        if (!solve3(jacobian, residual, delta)) {
            return false;
        }
        for (int i = 0; i < 3; i++) {
            mapped[i] += delta[i];
        }
    }
    return std::isfinite(mapped[0]) && std::isfinite(mapped[1]) && std::isfinite(mapped[2]);
}
//=============================================================================
Vec3
GOAxisPixelMapping::mappedToData(const Vec3& mapped) const
{
    return { unmapCoordinate(m_axis, mapped[0], GO_X_DIR_PROPERTY_NAME_STR,
                 GO_X_LIM_PROPERTY_NAME_STR, GO_X_SCALE_PROPERTY_NAME_STR),
        unmapCoordinate(m_axis, mapped[1], GO_Y_DIR_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR,
            GO_Y_SCALE_PROPERTY_NAME_STR),
        unmapCoordinate(m_axis, mapped[2], GO_Z_DIR_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR,
            GO_Z_SCALE_PROPERTY_NAME_STR) };
}
//=============================================================================
// Data coordinates with log10 on the logarithmic axes, where the view lines are straight.
Vec3
GOAxisPixelMapping::linearData(const Vec3& data) const
{
    Vec3 linear = data;
    const wchar_t* scales[3] = { GO_X_SCALE_PROPERTY_NAME_STR, GO_Y_SCALE_PROPERTY_NAME_STR,
        GO_Z_SCALE_PROPERTY_NAME_STR };
    for (int i = 0; i < 3; i++) {
        if (m_axis->stringCheck(scales[i], GO_PROPERTY_VALUE_LOG_STR)) {
            linear[i] = std::log10(linear[i]);
        }
    }
    return linear;
}
//=============================================================================
Vec3
GOAxisPixelMapping::fromLinearData(const Vec3& linear) const
{
    Vec3 data = linear;
    const wchar_t* scales[3] = { GO_X_SCALE_PROPERTY_NAME_STR, GO_Y_SCALE_PROPERTY_NAME_STR,
        GO_Z_SCALE_PROPERTY_NAME_STR };
    for (int i = 0; i < 3; i++) {
        if (m_axis->stringCheck(scales[i], GO_PROPERTY_VALUE_LOG_STR)) {
            data[i] = std::pow(10.0, data[i]);
        }
    }
    return data;
}
//=============================================================================
// Clips the line front + t (back - front) by the mapped axes box: false when it misses it.
bool
GOAxisPixelMapping::lineInBox(
    const Vec3& front, const Vec3& back, double& enter, double& leave) const
{
    enter = -HUGE_VAL;
    leave = HUGE_VAL;
    for (int i = 0; i < 3; i++) {
        const double tolerance = 1e-9 * std::max(m_high[i] - m_low[i], 1e-300);
        const double direction = back[i] - front[i];
        if (std::abs(direction) <= tolerance) {
            if (front[i] < m_low[i] - tolerance || front[i] > m_high[i] + tolerance) {
                return false;
            }
            continue;
        }
        double t1 = (m_low[i] - front[i]) / direction;
        double t2 = (m_high[i] - front[i]) / direction;
        if (t1 > t2) {
            std::swap(t1, t2);
        }
        enter = std::max(enter, t1);
        leave = std::min(leave, t2);
    }
    return enter <= leave + 1e-9;
}
//=============================================================================
bool
GOAxisPixelMapping::currentPointRows(double px, double py, Vec3& first, Vec3& second) const
{
    Vec3 front { 0, 0, 0 };
    Vec3 back { 0, 0, 0 };
    if (!windowToMapped(px, py, m_nearDepth, front) || !windowToMapped(px, py, m_farDepth, back)) {
        return false;
    }
    double enter = 0;
    double leave = 0;
    if (lineInBox(front, back, enter, leave)) {
        Vec3 entry { 0, 0, 0 };
        Vec3 exit { 0, 0, 0 };
        for (int i = 0; i < 3; i++) {
            entry[i] = front[i] + enter * (back[i] - front[i]);
            exit[i] = front[i] + leave * (back[i] - front[i]);
        }
        first = mappedToData(m_perspective ? exit : entry);
        second = mappedToData(m_perspective ? entry : exit);
        return true;
    }
    // Off the box: on the planes through the camera and through the target that are
    // perpendicular to the view direction in data units (log10 on a log axis); the
    // camera itself in perspective.
    if (m_cameraPosition.size() != 3 || m_cameraTarget.size() != 3) {
        first = mappedToData(front);
        second = mappedToData(back);
        return true;
    }
    const Vec3 lineStart = linearData(mappedToData(front));
    const Vec3 lineEnd = linearData(mappedToData(back));
    const Vec3 camera
        = linearData({ m_cameraPosition[0], m_cameraPosition[1], m_cameraPosition[2] });
    const Vec3 target = linearData({ m_cameraTarget[0], m_cameraTarget[1], m_cameraTarget[2] });
    const auto onPlane = [&](const Vec3& point, Vec3& result) {
        double along = 0;
        double offset = 0;
        for (int i = 0; i < 3; i++) {
            const double view = target[i] - camera[i];
            along += (lineEnd[i] - lineStart[i]) * view;
            offset += (point[i] - lineStart[i]) * view;
        }
        if (along == 0) {
            return false;
        }
        Vec3 linear { 0, 0, 0 };
        for (int i = 0; i < 3; i++) {
            linear[i] = lineStart[i] + offset / along * (lineEnd[i] - lineStart[i]);
        }
        result = fromLinearData(linear);
        return true;
    };
    if (!onPlane(target, second)) {
        return false;
    }
    if (m_perspective) {
        first = { m_cameraPosition[0], m_cameraPosition[1], m_cameraPosition[2] };
        return true;
    }
    return onPlane(camera, first);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
