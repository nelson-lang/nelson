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
#include <string>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
// The dashboard block types (library "dashboard"). Their names are the ones of
// the de facto standard help pages and have no common prefix, so a dashboard
// block is recognized by its type in these lists.
//=============================================================================
// Observers display a signal (no output, no binding).
inline bool
isDashboardObserverType(const std::string& type)
{
    return type == "DashboardScope" || type == "DashboardDisplay" || type == "Gauge"
        || type == "HalfGauge" || type == "QuarterGauge" || type == "LinearGauge" || type == "Lamp"
        || type == "MultiStateImage";
}
//=============================================================================
// Controls write a value into a bound block parameter or variable.
// CallbackButton is a control without a bound value.
inline bool
isDashboardControlType(const std::string& type)
{
    return type == "Edit" || type == "Knob" || type == "Slider" || type == "PushButton"
        || type == "RotarySwitch" || type == "RadioButton" || type == "ComboBox"
        || type == "CheckBox" || type == "RockerSwitch" || type == "SliderSwitch"
        || type == "ToggleSwitch" || type == "CallbackButton";
}
//=============================================================================
inline bool
isDashboardType(const std::string& type)
{
    return isDashboardObserverType(type) || isDashboardControlType(type);
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
