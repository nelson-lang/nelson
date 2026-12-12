//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOAxis.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
//=============================================================================
namespace Nelson {
ArrayOf
GOAxis::navigationReferenceView(bool replace)
{
    if (replace || m_navigationReferenceView.isEmpty()) {
        updateStateIfDirty();
        const wstringVector names = { L"View", L"Projection", L"XScale", L"YScale", L"ZScale",
            L"XDir", L"YDir", L"ZDir", L"XLim", L"YLim", L"ZLim", L"DataAspectRatio",
            L"PlotBoxAspectRatio", L"CameraPosition", L"CameraTarget", L"CameraUpVector",
            L"CameraViewAngle", L"XLimMode", L"YLimMode", L"ZLimMode", L"DataAspectRatioMode",
            L"PlotBoxAspectRatioMode", L"CameraPositionMode", L"CameraTargetMode",
            L"CameraUpVectorMode", L"CameraViewAngleMode" };
        ArrayOfVector values;
        for (const auto& name : names) {
            values.push_back(findProperty(name)->get());
        }
        m_navigationReferenceView = ArrayOf::structScalar(names, values);
        m_navigationZoomOutLimits = limitsWithoutFixedAspect();
    }
    return m_navigationReferenceView;
}
//=============================================================================
std::vector<double>
GOAxis::navigationZoomOutLimits()
{
    navigationReferenceView();
    return m_navigationZoomOutLimits;
}
//=============================================================================
std::vector<double>
GOAxis::limitsWithoutFixedAspect()
{
    std::vector<double> limits = getAxisLimits();
    const bool anyAutoLimits = isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR)
        || isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR) || isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR);
    if (isAuto(GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR) || !anyAutoLimits) {
        return limits;
    }
    // the automatic limits are worked out once with an automatic ratio, then the ratio
    // and the box come back; nothing is reported to the rulers in between
    const std::vector<double> dar
        = findVectorDoubleProperty(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR);
    const std::vector<double> pba
        = findVectorDoubleProperty(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR);
    const std::wstring pbaMode
        = findStringProperty(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR);
    m_quietLimitsChanged = true;
    setRestrictedStringDefault(
        GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    markStateDirty();
    updateStateIfDirty();
    limits = getAxisLimits();
    setThreeVectorDefault(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR, dar[0], dar[1], dar[2]);
    setRestrictedStringDefault(
        GO_DATA_ASPECT_RATIO_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setThreeVectorDefault(GO_PLOT_BOX_ASPECT_RATIO_PROPERTY_NAME_STR, pba[0], pba[1], pba[2]);
    setRestrictedStringDefault(GO_PLOT_BOX_ASPECT_RATIO_MODE_PROPERTY_NAME_STR, pbaMode);
    markStateDirty();
    updateStateIfDirty();
    m_quietLimitsChanged = false;
    return limits;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
