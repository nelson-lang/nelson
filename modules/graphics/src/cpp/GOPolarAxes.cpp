//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _USE_MATH_DEFINES
#include <cmath>
#include "GOPolarAxes.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOColorProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOAxisHelpers.hpp"
#include "GOHelpers.hpp"
#include "GOVectorProperty.hpp"
#include "GORuler.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GONormalReverseProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOStringVectorProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Default colour for the theta/r axis lines, grid and minor grid.
static const double POLAR_AXIS_COLOR[3]
    = { 0.129411764705882, 0.129411764705882, 0.129411764705882 };
//=============================================================================
// Restricted-string dictionaries (nullptr terminated), first entry is the default.
static const wchar_t* THETA_DIR_DICT[]
    = { GO_PROPERTY_VALUE_COUNTERCLOCKWISE_STR, GO_PROPERTY_VALUE_CLOCKWISE_STR, nullptr };
static const wchar_t* THETA_ZERO_LOCATION_DICT[] = { GO_PROPERTY_VALUE_RIGHT_STR,
    GO_PROPERTY_VALUE_TOP_STR, GO_PROPERTY_VALUE_LEFT_STR, GO_PROPERTY_VALUE_BOTTOM_STR, nullptr };
//=============================================================================
static const wchar_t* TITLE_HORIZONTAL_ALIGNMENT_DICT[] = { GO_PROPERTY_VALUE_CENTER_STR,
    GO_PROPERTY_VALUE_LEFT_STR, GO_PROPERTY_VALUE_RIGHT_STR, nullptr };
//=============================================================================
static double
thetaZeroDegrees(GOPolarAxes* axis);
static double
wrapDegrees(double degrees);
static const wchar_t*
polarPropertyForRulerProperty(int axisKind, const std::wstring& rulerProperty);
static const wchar_t*
polarModeForProperty(const std::wstring& polarProperty);
static bool
isRulerOwnSharedProperty(const std::wstring& rulerProperty);
//=============================================================================
GOPolarAxes::GOPolarAxes()
{
    constructPolarProperties();
    setupPolarDefaults();
    sortProperties();
}
//=============================================================================
GOPolarAxes::~GOPolarAxes() = default;
//=============================================================================
std::string
GOPolarAxes::getClassName()
{
    return GO_CLASS_NAME_POLAR_AXES_STR;
}
//=============================================================================
void
GOPolarAxes::constructPolarProperties()
{
    registerProperty(new GOColorProperty, GO_R_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_THETA_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_THETA_COLOR_MODE_PROPERTY_NAME_STR);

    registerProperty(new GOAutoManualProperty, GO_GRID_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_MINOR_GRID_COLOR_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_GRID_ALPHA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty(0, 1), GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_MINOR_GRID_ALPHA_MODE_PROPERTY_NAME_STR);

    registerProperty(
        new GORestrictedStringProperty(THETA_DIR_DICT), GO_THETA_DIR_PROPERTY_NAME_STR);
    registerProperty(new GORestrictedStringProperty(THETA_ZERO_LOCATION_DICT),
        GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GONormalReverseProperty, GO_R_DIR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_R_AXIS_LOCATION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_AXIS_LOCATION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_R_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);

    registerProperty(new GOOnOffProperty, GO_THETA_MINOR_TICK_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_R_MINOR_TICK_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_THETA_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_R_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_THETA_MINOR_GRID_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_R_MINOR_GRID_PROPERTY_NAME_STR);

    registerProperty(new GORestrictedStringProperty(TITLE_HORIZONTAL_ALIGNMENT_DICT),
        GO_TITLE_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);

    // RAxis / ThetaAxis: the NumericRuler viewing each polar axis, mirroring the
    // XAxis/YAxis rulers on cartesian axes. Populated lazily by updateState.
    registerProperty(new GOGObjectsProperty, GO_R_AXIS_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_THETA_AXIS_PROPERTY_NAME_STR);
}
//=============================================================================
void
GOPolarAxes::ensurePolarRuler(const wchar_t* propName, int axisKind)
{
    int64 axisHandle = findGraphicsObjectHandle(this);
    if (axisHandle == -1) {
        return;
    }
    GOGObjectsProperty* ap = static_cast<GOGObjectsProperty*>(findProperty(propName));
    std::vector<int64> handles = ap->data();
    if (handles.empty()) {
        GORuler* ruler = new GORuler;
        int64 rulerHandle = assignGraphicsObject(ruler);
        ruler->linkToAxis(axisHandle, 1, axisKind);
        handles.push_back(rulerHandle);
        ap->data(handles);
    }
}
//=============================================================================
void
GOPolarAxes::updateState()
{
    // RAxisLocation is a theta value; its screen angle survives orientation changes.
    const bool radians
        = stringCheck(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RADIANS_STR);
    const double toDegrees = radians ? 180. / M_PI : 1.;
    const double zeroDegrees = thetaZeroDegrees(this);
    const double dirSign
        = stringCheck(GO_THETA_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CLOCKWISE_STR) ? -1. : 1.;
    const bool locationSet = hasChanged(GO_R_AXIS_LOCATION_PROPERTY_NAME_STR);
    if (locationSet && !hasChanged(GO_R_AXIS_LOCATION_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_R_AXIS_LOCATION_MODE_PROPERTY_NAME_STR);
    }
    if (isAuto(GO_R_AXIS_LOCATION_MODE_PROPERTY_NAME_STR)) {
        m_rAxisScreenAngle = 80.;
    } else if (locationSet) {
        double location
            = findScalarDoubleProperty(GO_R_AXIS_LOCATION_PROPERTY_NAME_STR) * toDegrees;
        m_rAxisScreenAngle = wrapDegrees(zeroDegrees + dirSign * wrapDegrees(location));
    }
    double locationDegrees = wrapDegrees(dirSign * (m_rAxisScreenAngle - zeroDegrees));
    setScalarDoubleDefault(GO_R_AXIS_LOCATION_PROPERTY_NAME_STR, locationDegrees / toDegrees);
    GOAxis::updateState();
    ensurePolarRuler(GO_R_AXIS_PROPERTY_NAME_STR, RULER_AXIS_R);
    ensurePolarRuler(GO_THETA_AXIS_PROPERTY_NAME_STR, RULER_AXIS_THETA);
    syncPolarRuler(GO_R_AXIS_PROPERTY_NAME_STR, RULER_AXIS_R);
    syncPolarRuler(GO_THETA_AXIS_PROPERTY_NAME_STR, RULER_AXIS_THETA);
}
//=============================================================================
void
GOPolarAxes::syncPolarRuler(const wchar_t* propName, int axisKind)
{
    GOGObjectsProperty* ap = static_cast<GOGObjectsProperty*>(findProperty(propName));
    std::vector<int64> handles = ap->data();
    GORuler* ruler
        = handles.empty() ? nullptr : dynamic_cast<GORuler*>(findGraphicsObject(handles[0], false));
    if (!ruler) {
        return;
    }
    // the label of the RAxis is the XLabel of the axes, that of the ThetaAxis its YLabel
    auto* label = static_cast<GOGObjectsProperty*>(ruler->findProperty(GO_LABEL_PROPERTY_NAME_STR));
    const int64 labelHandle = findGoProperty(
        axisKind == RULER_AXIS_R ? GO_X_LABEL_PROPERTY_NAME_STR : GO_Y_LABEL_PROPERTY_NAME_STR);
    if (labelHandle != 0 && (label->data().empty() || label->data()[0] != labelHandle)) {
        label->data({ labelHandle });
    }
    for (const wchar_t* name : rulerMappedPropertyNames()) {
        const wchar_t* source = polarPropertyForRulerProperty(axisKind, name);
        GOGenericProperty* sp = source ? findProperty(source, false) : nullptr;
        GOGenericProperty* dp = ruler->findProperty(name, false);
        if (!sp || !dp) {
            continue;
        }
        if (isRulerOwnSharedProperty(name)) {
            // given to the ruler only when the polar axes value changes
            const std::wstring key = std::to_wstring(axisKind) + L":" + name;
            const std::wstring current = sp->toWideString();
            auto previous = m_rulerSharedValues.find(key);
            if (previous != m_rulerSharedValues.end() && previous->second == current) {
                continue;
            }
            m_rulerSharedValues[key] = current;
        }
        dp->set(sp->get());
        ruler->clearChanged(name);
    }
    // theta labels carry a degree sign, unless a format was given to the ruler
    if (ruler->isAuto(GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR)) {
        const bool degrees = axisKind == RULER_AXIS_THETA
            && !stringCheck(GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RADIANS_STR);
        ruler->setStringDefault(
            GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, degrees ? L"%g\u00B0" : L"%g");
        ruler->clearChanged(GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR);
    }
    // automatic minor values cut the major intervals as a linear ruler does
    if (ruler->isAuto(GO_MINOR_TICK_VALUES_MODE_PROPERTY_NAME_STR)) {
        GOVectorProperty* ticks = dynamic_cast<GOVectorProperty*>(
            ruler->findProperty(GO_TICK_VALUES_PROPERTY_NAME_STR, false));
        GOVectorProperty* limits = dynamic_cast<GOVectorProperty*>(
            ruler->findProperty(GO_LIMITS_PROPERTY_NAME_STR, false));
        GOVectorProperty* minor = dynamic_cast<GOVectorProperty*>(
            ruler->findProperty(GO_MINOR_TICK_VALUES_PROPERTY_NAME_STR, false));
        if (ticks && limits && minor && limits->data().size() == 2) {
            const std::vector<double> lim = limits->data();
            minor->data(getMinorTicks(ticks->data(), lim[0], lim[1], false));
            ruler->clearChanged(GO_MINOR_TICK_VALUES_PROPERTY_NAME_STR);
        }
    }
}
//=============================================================================
void
GOPolarAxes::applyPolarRulerProperty(
    int axisKind, const std::wstring& rulerProperty, const ArrayOf& value)
{
    // FontAngle, FontWeight and LineWidth given to one ruler stay on that ruler
    if (isRulerOwnSharedProperty(rulerProperty)) {
        return;
    }
    const wchar_t* target = polarPropertyForRulerProperty(axisKind, rulerProperty);
    GOGenericProperty* property = target ? findProperty(target, false) : nullptr;
    if (!property) {
        return;
    }
    property->set(value);
    // a value given through the ruler is no longer automatic
    const wchar_t* mode = polarModeForProperty(target);
    if (mode && findProperty(mode, false)) {
        setRestrictedStringDefault(mode, GO_PROPERTY_VALUE_MANUAL_STR);
    }
}
//=============================================================================
void
GOPolarAxes::setupPolarDefaults()
{
    // Force polar mode: this drives painting, class name and the Type property.
    setRestrictedStringDefault(GO_POLAR_AXES_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POLAR_AXES_STR);

    // Polar defaults that differ from the cartesian axes.
    setThreeVectorDefault(GO_GRID_COLOR_PROPERTY_NAME_STR, POLAR_AXIS_COLOR[0], POLAR_AXIS_COLOR[1],
        POLAR_AXIS_COLOR[2]);
    setTwoVectorDefault(GO_TICK_LENGTH_PROPERTY_NAME_STR, 0, 0);
    // Theta tick labels default to degree-suffixed values (U+00B0 DEGREE SIGN).
    static_cast<GOStringVectorProperty*>(findProperty(GO_THETA_TICK_LABEL_PROPERTY_NAME_STR))
        ->data({ L"0\u00B0", L"30\u00B0", L"60\u00B0", L"90\u00B0", L"120\u00B0", L"150\u00B0",
            L"180\u00B0", L"210\u00B0", L"240\u00B0", L"270\u00B0", L"300\u00B0", L"330\u00B0" });

    setThreeVectorDefault(GO_R_COLOR_PROPERTY_NAME_STR, POLAR_AXIS_COLOR[0], POLAR_AXIS_COLOR[1],
        POLAR_AXIS_COLOR[2]);
    setRestrictedStringDefault(GO_R_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_THETA_COLOR_PROPERTY_NAME_STR, POLAR_AXIS_COLOR[0],
        POLAR_AXIS_COLOR[1], POLAR_AXIS_COLOR[2]);
    setRestrictedStringDefault(GO_THETA_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);

    setRestrictedStringDefault(GO_GRID_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR, POLAR_AXIS_COLOR[0],
        POLAR_AXIS_COLOR[1], POLAR_AXIS_COLOR[2]);
    setRestrictedStringDefault(
        GO_MINOR_GRID_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_GRID_ALPHA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR, 0.15);
    setRestrictedStringDefault(
        GO_MINOR_GRID_ALPHA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);

    setRestrictedStringDefault(
        GO_THETA_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_COUNTERCLOCKWISE_STR);
    setRestrictedStringDefault(
        GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_RIGHT_STR);
    setRestrictedStringDefault(GO_R_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setScalarDoubleDefault(GO_R_AXIS_LOCATION_PROPERTY_NAME_STR, 80);
    setRestrictedStringDefault(
        GO_R_AXIS_LOCATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_R_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, 0);
    setRestrictedStringDefault(
        GO_R_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);

    setRestrictedStringDefault(GO_THETA_MINOR_TICK_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_R_MINOR_TICK_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_THETA_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_R_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_THETA_MINOR_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_R_MINOR_GRID_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);

    setRestrictedStringDefault(
        GO_TITLE_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR);
}
//=============================================================================
// Screen angle (degrees) of theta 0 for ThetaZeroLocation.
static double
thetaZeroDegrees(GOPolarAxes* axis)
{
    if (axis->stringCheck(GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TOP_STR)) {
        return 90.;
    }
    if (axis->stringCheck(GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR)) {
        return 180.;
    }
    if (axis->stringCheck(GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR)) {
        return 270.;
    }
    return 0.;
}
//=============================================================================
static double
wrapDegrees(double degrees)
{
    double wrapped = std::fmod(degrees, 360.);
    return wrapped < 0 ? wrapped + 360. : wrapped;
}
//=============================================================================
static const wchar_t*
polarPropertyForRulerProperty(int axisKind, const std::wstring& rulerProperty)
{
    struct PolarPair
    {
        const wchar_t* ruler;
        const wchar_t* theta;
        const wchar_t* r;
    };
    static const PolarPair pairs[] = {
        { GO_LIMITS_PROPERTY_NAME_STR, GO_THETA_LIM_PROPERTY_NAME_STR, GO_R_LIM_PROPERTY_NAME_STR },
        { GO_LIMITS_MODE_PROPERTY_NAME_STR, GO_THETA_LIM_MODE_PROPERTY_NAME_STR,
            GO_R_LIM_MODE_PROPERTY_NAME_STR },
        { GO_COLOR_PROPERTY_NAME_STR, GO_THETA_COLOR_PROPERTY_NAME_STR,
            GO_R_COLOR_PROPERTY_NAME_STR },
        { GO_DIRECTION_PROPERTY_NAME_STR, nullptr, GO_R_DIR_PROPERTY_NAME_STR },
        { GO_TICK_VALUES_PROPERTY_NAME_STR, GO_THETA_TICK_PROPERTY_NAME_STR,
            GO_R_TICK_PROPERTY_NAME_STR },
        { GO_TICK_VALUES_MODE_PROPERTY_NAME_STR, GO_THETA_TICK_MODE_PROPERTY_NAME_STR,
            GO_R_TICK_MODE_PROPERTY_NAME_STR },
        { GO_TICK_LABELS_PROPERTY_NAME_STR, GO_THETA_TICK_LABEL_PROPERTY_NAME_STR,
            GO_R_TICK_LABEL_PROPERTY_NAME_STR },
        { GO_TICK_LABELS_MODE_PROPERTY_NAME_STR, GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR,
            GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR },
        { GO_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, nullptr,
            GO_R_TICK_LABEL_ROTATION_PROPERTY_NAME_STR },
        { GO_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR, nullptr,
            GO_R_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR },
        { GO_MINOR_TICK_PROPERTY_NAME_STR, GO_THETA_MINOR_TICK_PROPERTY_NAME_STR,
            GO_R_MINOR_TICK_PROPERTY_NAME_STR },
    };
    for (const PolarPair& pair : pairs) {
        if (rulerProperty == pair.ruler) {
            return axisKind == RULER_AXIS_THETA ? pair.theta : pair.r;
        }
    }
    // font, tick length and grid state are shared by both polar rulers
    static const wchar_t* const shared[] = { GO_FONT_SIZE_PROPERTY_NAME_STR,
        GO_FONT_NAME_PROPERTY_NAME_STR, GO_FONT_WEIGHT_PROPERTY_NAME_STR,
        GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_TICK_LENGTH_PROPERTY_NAME_STR,
        GO_FONT_UNITS_PROPERTY_NAME_STR, GO_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_TICK_DIR_PROPERTY_NAME_STR, GO_GRID_COLOR_PROPERTY_NAME_STR,
        GO_GRID_ALPHA_PROPERTY_NAME_STR, GO_BOX_PROPERTY_NAME_STR, GO_UNITS_PROPERTY_NAME_STR };
    for (const wchar_t* name : shared) {
        if (rulerProperty == name) {
            return name;
        }
    }
    return nullptr;
}
//=============================================================================
static const wchar_t*
polarModeForProperty(const std::wstring& polarProperty)
{
    static const wchar_t* const pairs[][2] = {
        { GO_THETA_LIM_PROPERTY_NAME_STR, GO_THETA_LIM_MODE_PROPERTY_NAME_STR },
        { GO_R_LIM_PROPERTY_NAME_STR, GO_R_LIM_MODE_PROPERTY_NAME_STR },
        { GO_THETA_TICK_PROPERTY_NAME_STR, GO_THETA_TICK_MODE_PROPERTY_NAME_STR },
        { GO_R_TICK_PROPERTY_NAME_STR, GO_R_TICK_MODE_PROPERTY_NAME_STR },
        { GO_THETA_TICK_LABEL_PROPERTY_NAME_STR, GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR },
        { GO_R_TICK_LABEL_PROPERTY_NAME_STR, GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR },
        { GO_THETA_COLOR_PROPERTY_NAME_STR, GO_THETA_COLOR_MODE_PROPERTY_NAME_STR },
        { GO_R_COLOR_PROPERTY_NAME_STR, GO_R_COLOR_MODE_PROPERTY_NAME_STR },
        { GO_R_TICK_LABEL_ROTATION_PROPERTY_NAME_STR,
            GO_R_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR },
    };
    for (const auto& pair : pairs) {
        if (polarProperty == pair[0]) {
            return pair[1];
        }
    }
    return nullptr;
}
//=============================================================================
static bool
isRulerOwnSharedProperty(const std::wstring& rulerProperty)
{
    return rulerProperty == GO_FONT_ANGLE_PROPERTY_NAME_STR
        || rulerProperty == GO_FONT_WEIGHT_PROPERTY_NAME_STR
        || rulerProperty == GO_LINE_WIDTH_PROPERTY_NAME_STR;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
