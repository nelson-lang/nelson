//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define FMT_HEADER_ONLY
#include <fmt/format.h>
#include <fmt/xchar.h>
#include <algorithm>
#include <cmath>
#include "UITicksHelpers.h"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOStringVectorProperty.hpp"
#include "GOVectorProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::wstring
tickLabelOf(double value);
static double
niceStepOf(double span, int intervals);
static bool
tickLabelsReadable(const std::vector<double>& ticks, double minimum, double maximum,
    double pixelExtent, double fontSize);
static bool
hasFewDigits(double step);
//=============================================================================
bool
uiTicksSyncModes(GraphicsObject* go)
{
    bool majorTicksChanged = go->hasChanged(GO_MAJOR_TICKS_PROPERTY_NAME_STR);
    bool minorTicksChanged = go->hasChanged(GO_MINOR_TICKS_PROPERTY_NAME_STR);
    if (majorTicksChanged) {
        go->setRestrictedStringDefault(
            GO_MAJOR_TICKS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    }
    if (minorTicksChanged) {
        go->setRestrictedStringDefault(
            GO_MINOR_TICKS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    }
    if (go->hasChanged(GO_MAJOR_TICK_LABELS_PROPERTY_NAME_STR)) {
        go->setRestrictedStringDefault(
            GO_MAJOR_TICK_LABELS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    }
    return go->hasChanged(GO_LIMITS_PROPERTY_NAME_STR) || majorTicksChanged || minorTicksChanged;
}
//=============================================================================
void
uiTicksUpdateAuto(GraphicsObject* go, bool autoMinorTicks, int majorIntervals)
{
    std::vector<double> limits(go->findVectorDoubleProperty(GO_LIMITS_PROPERTY_NAME_STR));
    if (limits.size() != 2 || limits[1] <= limits[0]) {
        return;
    }
    double niceStep = niceStepOf(limits[1] - limits[0], majorIntervals);
    GOVectorProperty* majorProperty
        = static_cast<GOVectorProperty*>(go->findProperty(GO_MAJOR_TICKS_PROPERTY_NAME_STR));
    if (go->stringCheck(GO_MAJOR_TICKS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR)) {
        std::vector<double> major;
        for (double tick = limits[0]; tick <= limits[1] + niceStep * 1e-9; tick += niceStep) {
            major.push_back(tick);
        }
        majorProperty->data(major);
    }
    if (go->stringCheck(GO_MAJOR_TICK_LABELS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR)) {
        std::vector<double> major = majorProperty->data();
        wstringVector labels;
        labels.reserve(major.size());
        for (double tick : major) {
            labels.push_back(tickLabelOf(tick));
        }
        static_cast<GOStringVectorProperty*>(
            go->findProperty(GO_MAJOR_TICK_LABELS_PROPERTY_NAME_STR))
            ->data(labels);
    }
    if (autoMinorTicks
        && go->stringCheck(GO_MINOR_TICKS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR)) {
        std::vector<double> minor;
        double minorStep = niceStep / 5.0;
        for (double tick = limits[0]; tick <= limits[1] + minorStep * 1e-9; tick += minorStep) {
            minor.push_back(tick);
        }
        static_cast<GOVectorProperty*>(go->findProperty(GO_MINOR_TICKS_PROPERTY_NAME_STR))
            ->data(minor);
    }
}
//=============================================================================
void
uiDisplayMajorTicks(double minimum, double maximum, bool majorAuto,
    const std::vector<double>& majorProperty, const std::vector<std::wstring>& majorLabelProperty,
    double pixelExtent, double divisor, std::vector<double>& outTicks,
    std::vector<std::wstring>& outLabels)
{
    if (!majorAuto || maximum <= minimum || pixelExtent <= 0.0 || divisor <= 0.0) {
        outTicks = majorProperty;
        outLabels = majorLabelProperty;
        return;
    }
    int intervals = std::max(1, static_cast<int>(std::lround(pixelExtent / divisor)));
    double step = niceStepOf(maximum - minimum, intervals);
    outTicks.clear();
    outLabels.clear();
    for (double tick = minimum; tick <= maximum + step * 1e-9; tick += step) {
        outTicks.push_back(tick);
        outLabels.push_back(tickLabelOf(tick));
    }
}
//=============================================================================
void
uiReadableMajorTicks(double minimum, double maximum, bool majorAuto,
    const std::vector<double>& majorProperty, const std::vector<std::wstring>& majorLabelProperty,
    double pixelExtent, double fontSize, std::vector<double>& outTicks,
    std::vector<std::wstring>& outLabels)
{
    if (!majorAuto || !(maximum > minimum) || pixelExtent <= 0.0) {
        outTicks = majorProperty;
        outLabels = majorLabelProperty;
        return;
    }
    const double span = maximum - minimum;
    // a tick every 4 pixels at most
    const int maximumIntervals = static_cast<int>(pixelExtent / 4.0) + 2;
    std::vector<double> best = { minimum, maximum };
    // the limits split in equal steps of few digits: the largest count that stays readable
    for (int intervals = 1; intervals <= maximumIntervals; ++intervals) {
        const double step = span / intervals;
        if (!hasFewDigits(step)) {
            continue;
        }
        std::vector<double> ticks;
        for (int k = 0; k < intervals; ++k) {
            ticks.push_back(minimum + k * step);
        }
        ticks.push_back(maximum);
        if (tickLabelsReadable(ticks, minimum, maximum, pixelExtent, fontSize)) {
            best = ticks;
        }
    }
    // a step of 1, 2 or 5 from the lower limit, then the upper limit, when it gives more ticks
    const double smallest = span / (pixelExtent / 4.0);
    const int firstExponent = static_cast<int>(std::floor(std::log10(smallest)));
    const int lastExponent = static_cast<int>(std::ceil(std::log10(span)));
    for (int exponent = firstExponent; exponent <= lastExponent; ++exponent) {
        for (double base : { 1.0, 2.0, 5.0 }) {
            const double step = base * std::pow(10.0, exponent);
            if (step >= span || step < smallest) {
                continue;
            }
            std::vector<double> ticks;
            for (int k = 0; minimum + k * step < maximum - span * 1e-9; ++k) {
                ticks.push_back(minimum + k * step);
            }
            ticks.push_back(maximum);
            // the last step tick gives way to the upper limit when their labels meet
            while (ticks.size() > 2
                && !tickLabelsReadable({ ticks[ticks.size() - 2], ticks.back() }, minimum, maximum,
                    pixelExtent, fontSize)) {
                ticks.erase(ticks.end() - 2);
            }
            if (ticks.size() > best.size()
                && tickLabelsReadable(ticks, minimum, maximum, pixelExtent, fontSize)) {
                best = ticks;
            }
        }
    }
    outTicks = best;
    outLabels.clear();
    for (double tick : outTicks) {
        outLabels.push_back(tickLabelOf(tick));
    }
}
//=============================================================================
std::wstring
tickLabelOf(double value)
{
    return fmt::format(L"{:g}", value);
}
//=============================================================================
// "nice" major step producing about 'intervals' intervals
double
niceStepOf(double span, int intervals)
{
    double roughStep = span / intervals;
    double magnitude = std::pow(10.0, std::floor(std::log10(roughStep)));
    double residual = roughStep / magnitude;
    return (residual <= 1) ? magnitude
        : (residual <= 2)  ? 2 * magnitude
        : (residual <= 5)  ? 5 * magnitude
                           : 10 * magnitude;
}
//=============================================================================
// Two neighbouring labels are readable when their centres are 20 pixels apart and their
// half widths do not meet (widths of the sans-serif digits).
static bool
tickLabelsReadable(const std::vector<double>& ticks, double minimum, double maximum,
    double pixelExtent, double fontSize)
{
    auto labelWidth = [fontSize](double value) {
        double em = 0.0;
        for (wchar_t c : tickLabelOf(value)) {
            em += c == L'.' ? 0.278 : c == L'-' ? 0.333 : 0.556;
        }
        return em * fontSize;
    };
    const double scale = pixelExtent / (maximum - minimum);
    for (size_t k = 0; k + 1 < ticks.size(); ++k) {
        const double spacing = (ticks[k + 1] - ticks[k]) * scale;
        const double needed = std::max(20.0, (labelWidth(ticks[k]) + labelWidth(ticks[k + 1])) / 2);
        if (spacing < needed - 1e-9) {
            return false;
        }
    }
    return true;
}
//=============================================================================
// at most three significant digits, such as 4, 1.4, 125 or 0.03
static bool
hasFewDigits(double step)
{
    if (!(step > 0) || !std::isfinite(step)) {
        return false;
    }
    const double scaled = step / std::pow(10.0, std::floor(std::log10(step)) - 2);
    return std::fabs(scaled - std::round(scaled)) < 1e-6;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
