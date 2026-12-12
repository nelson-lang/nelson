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
#define _USE_MATH_DEFINES
#include <fmt/format.h>
#include <fmt/xchar.h>
#include <algorithm>
#include <cmath>
#include <limits>
#include <sstream>
#include <iomanip>
#include "GOAxisHelpers.hpp"
#include "GOPropertyValues.hpp"
#include "StringHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static int
tickLabelDecimals(const std::vector<double>& values);
//=============================================================================
static wstringVector
split(const std::wstring& str, const std::wstring& token)
{
    wstringVector result;
    std::wstring wstr(str);
    while (wstr.size()) {
        size_t index = wstr.find(token);
        if (index != std::wstring::npos) {
            result.push_back(wstr.substr(0, index));
            wstr = wstr.substr(index + token.size());
            if (str.size() == 0) {
                result.push_back(wstr);
            }
        } else {
            result.push_back(wstr);
            wstr = L"";
        }
    }
    return result;
}
//=============================================================================
static std::wstring
stripTrailingZeros(const std::wstring& input)
{
    size_t dotPos = input.find_last_of(L'.');
    if (dotPos == std::wstring::npos) {
        return input;
    }
    size_t lastNonZero = input.find_last_not_of(L'0');
    size_t length = (lastNonZero == dotPos) ? lastNonZero : lastNonZero + 1;
    return input.substr(0, length);
}
//=============================================================================
static std::wstring
formatTick(
    TEXT_INTERPRETER_FORMAT textFormat, double val, bool scientificNotation, int decimals = 6)
{
    if (val == 0.0) {
        return L"0";
    }
    if (scientificNotation) {
        std::wstring label = fmt::format(L"{:e}", val);
        if (textFormat == TEXT_INTERPRETER_FORMAT::TEX_MARKUP) {
            wstringVector elements = split(label, L"e");
            if (elements.size() == 2) {
                std::wstring& mantissa = elements[0];
                std::wstring& exponent = elements[1];
                mantissa = stripTrailingZeros(mantissa);
                wchar_t sign = L'+';
                if (!exponent.empty() && (exponent[0] == L'+' || exponent[0] == L'-')) {
                    sign = exponent[0];
                    exponent = exponent.substr(1);
                }
                if (exponent.empty()) {
                    exponent = L"0";
                }

                int expValue = std::stoi(exponent);
                exponent = std::to_wstring(expValue);

                if (sign == L'-' && expValue != 0) {
                    exponent = L"-" + exponent;
                }

                std::wostringstream labelBuilder;
                if (exponent == L"0") {
                    labelBuilder << L"10^{0}";
                } else {
                    if (mantissa == L"1") {
                        labelBuilder << L"10^{" << exponent << L"}";
                    } else {
                        labelBuilder << mantissa << L"×10^{" << exponent << L"}";
                    }
                }
                label = labelBuilder.str();
            }
        } else {
            size_t ePtr = label.size() - 1;
            while ((label[ePtr] != L'e') && (label[ePtr] != L'E')) {
                ePtr--;
            }
            ePtr--;
            while (label[ePtr] == L'0') {
                label.erase(ePtr, 1);
                ePtr--;
            }
            if ((label[ePtr] == L'.') || (label[ePtr] == L',')) {
                label.insert(ePtr + 1, L"0");
            }
            ePtr = label.size() - 1;
            while ((label[ePtr] != L'e') && (label[ePtr] != L'E')) {
                ePtr--;
            }
            ePtr += 2;
            while (ePtr < (unsigned int)(label.size()) && (label[ePtr] == L'0')) {
                label.erase(ePtr, 1);
            }
            if (ePtr == (unsigned int)(label.size())) {
                label.append(L"0");
            }
        }
        return label;
    } else {
        // a value that the decimals write exactly loses its trailing zeros (0.25, 1.000001);
        // any other keeps them all (pi gives 3.1416 at four decimals, 0.3000001 gives 0.3000)
        const double unit = std::pow(10.0, -decimals);
        const double rounded = std::round(val / unit) * unit;
        const double tolerance
            = std::max(1e-6 * unit, 64.0 * std::numeric_limits<double>::epsilon() * std::fabs(val));
        std::wstring buffer = fmt::format(L"{:.{}f}", val, decimals);
        if (std::fabs(val - rounded) <= tolerance && buffer.find(L'.') != std::wstring::npos) {
            while (buffer.back() == L'0') {
                buffer.pop_back();
            }
            if ((buffer.back() == L'.') || (buffer.back() == L',')) {
                buffer.pop_back();
            }
        }
        if (buffer.find_first_not_of(L"-0.,") == std::wstring::npos) {
            return L"0";
        }
        return buffer;
    }
}
//=============================================================================
int
tickLabelCommonExponent(const std::vector<double>& tickLocations, bool isLogarithmic)
{
    if (isLogarithmic || tickLocations.empty()) {
        return 0;
    }
    double maxAbs = 0.0;
    double sum = 0.0;
    double low = std::numeric_limits<double>::infinity();
    double high = -std::numeric_limits<double>::infinity();
    for (double tickLocation : tickLocations) {
        if (!std::isfinite(tickLocation)) {
            return 0;
        }
        maxAbs = std::max(maxAbs, std::fabs(tickLocation));
        sum += tickLocation;
        low = std::min(low, tickLocation);
        high = std::max(high, tickLocation);
    }
    if (maxAbs == 0.0) {
        return 0;
    }
    // An exact power of ten must not fall one decade short on a rounding error.
    auto decade
        = [](double value) { return static_cast<int>(std::floor(std::log10(value) + 1e-9)); };
    // Large values: the decade of the middle of the ticks, from 10^4 on (0:2000:20000 reads
    // 0..2 x10^4); ticks on both sides of zero take the decade of their shorter side.
    const double middle = (low < 0.0 && high > 0.0)
        ? std::min(-low, high)
        : std::fabs(sum / static_cast<double>(tickLocations.size()));
    if (middle > 0.0 && decade(middle) >= 4) {
        return decade(middle);
    }
    // Small values: that decade too, under 0.01 (0.002:0.001:0.01 reads 2..10 x10^-3); ticks
    // that start or end at zero take the decade of their other end.
    const double small = (low == 0.0 || high == 0.0) ? maxAbs : middle;
    const int exponent = small > 0.0 ? decade(small) : 0;
    return exponent <= -3 ? exponent : 0;
}
//=============================================================================
double
tickLog(double x)
{
    if (x > 0) {
        return log10(x);
    }
    return -10;
}
//=============================================================================
static bool
tickLessEqual(double value, double limit, double step)
{
    return value <= limit + std::fabs(step) * 1e-10;
}
//=============================================================================
static bool
tickGreaterEqual(double value, double limit, double step)
{
    return value >= limit - std::fabs(step) * 1e-10;
}
//=============================================================================
// Snap tolerance of a step index, widened to the rounding error of a large value.
static double
stepIndexTolerance(double ratio, double tolerance)
{
    return std::max(tolerance, 8.0 * std::numeric_limits<double>::epsilon() * std::fabs(ratio));
}
//=============================================================================
// True when a step is too fine for step indices of the limits: within 64 ulps of the larger one.
static bool
stepUnderResolution(double lo, double hi, double step)
{
    return step
        < 64.0 * std::numeric_limits<double>::epsilon() * std::max(std::fabs(lo), std::fabs(hi));
}
//=============================================================================
// Step index at or below value.
static double
stepIndexFloor(double value, double step, double tolerance)
{
    double ratio = value / step;
    return std::floor(ratio + stepIndexTolerance(ratio, tolerance));
}
//=============================================================================
// Step index at or above value.
static double
stepIndexCeil(double value, double step, double tolerance)
{
    double ratio = value / step;
    return std::ceil(ratio - stepIndexTolerance(ratio, tolerance));
}
//=============================================================================
static double
niceTickStep(double amin, double amax, int requestedCounts, int maxIntervals = 10)
{
    double range = std::fabs(amax - amin);
    if (!std::isfinite(range) || range <= 0) {
        return 1.0;
    }
    int targetIntervals = std::max(1, std::min(requestedCounts - 1, maxIntervals));
    double rawStep = range / static_cast<double>(targetIntervals);
    if (!std::isfinite(rawStep) || rawStep <= 0) {
        return 1.0;
    }
    double magnitude = std::pow(10.0, std::floor(std::log10(rawStep)));
    double normalized = rawStep / magnitude;
    static const double SQRT_2 = std::sqrt(2.0);
    static const double SQRT_10 = std::sqrt(10.0);
    if (normalized < SQRT_2) {
        return magnitude;
    }
    if (normalized < SQRT_10) {
        return 2.0 * magnitude;
    }
    if (normalized <= 5.8) {
        return 5.0 * magnitude;
    }
    return 10.0 * magnitude;
}
//=============================================================================
static bool
isAlignedWithStep(double value, double step)
{
    if (!std::isfinite(value) || !std::isfinite(step) || step <= 0) {
        return false;
    }
    double ratio = value / step;
    return std::fabs(ratio - std::round(ratio)) <= 1e-10 * std::max(1.0, std::fabs(ratio));
}
//=============================================================================
static int
tickIntervalCount(double amin, double amax, double step)
{
    double first = std::ceil(amin / step) * step;
    double last = std::floor(amax / step) * step;
    if (last < first) {
        return 0;
    }
    return static_cast<int>(std::floor((last - first) / step + 0.5)) + 1;
}
//=============================================================================
static double
niceManualTickStep(double amin, double amax, int requestedCounts, int maxIntervals)
{
    (void)requestedCounts;
    double step = niceTickStep(amin, amax, maxIntervals + 1, maxIntervals);
    if (!std::isfinite(step) || step <= 0) {
        return 1.0;
    }
    int maxTickCount = std::max(2, maxIntervals + 1);
    if (isAlignedWithStep(amin, step) && isAlignedWithStep(amax, step)
        && tickIntervalCount(amin, amax, step) <= maxTickCount) {
        return step;
    }
    double magnitude = std::pow(10.0, std::floor(std::log10(step)));
    const double multipliers[] = { 1.0, 2.0, 5.0, 10.0 };
    for (int decade = 0; decade < 8; ++decade) {
        double scale = magnitude * std::pow(10.0, decade);
        for (double multiplier : multipliers) {
            double candidate = multiplier * scale;
            if (candidate < step) {
                continue;
            }
            if (isAlignedWithStep(amin, candidate) && isAlignedWithStep(amax, candidate)
                && tickIntervalCount(amin, amax, candidate) <= maxTickCount) {
                return candidate;
            }
        }
    }
    return step;
}
//=============================================================================
static std::list<double>
buildTicks(double amin, double amax, double astep, bool includeOuter)
{
    std::list<double> retvec;
    if (!std::isfinite(amin) || !std::isfinite(amax) || !std::isfinite(astep) || astep <= 0) {
        return retvec;
    }
    if (amax < amin) {
        std::swap(amin, amax);
    }
    // A step of a few ulps of the limits defeats step indices and sums: the ticks then start
    // at the lower limit, each rounded value kept once.
    if (stepUnderResolution(amin, amax, astep)) {
        const double count = std::min(std::ceil((amax - amin) / astep), 10000.0);
        retvec.push_back(amin);
        for (int k = 1; k <= static_cast<int>(count); ++k) {
            const double value = amin + k * astep;
            if (value > amax) {
                break;
            }
            if (value > retvec.back()) {
                retvec.push_back(value);
            }
        }
        if (includeOuter && retvec.back() < amax) {
            retvec.push_back(amax);
        }
        return retvec;
    }
    // An endpoint within 1e-5 step of a step multiple counts as on it.
    const double snapTolerance = 1e-5;
    double firstIndex = includeOuter ? stepIndexFloor(amin, astep, snapTolerance)
                                     : stepIndexCeil(amin, astep, snapTolerance);
    double lastIndex = includeOuter ? stepIndexCeil(amax, astep, snapTolerance)
                                    : stepIndexFloor(amax, astep, snapTolerance);
    if (lastIndex < firstIndex) {
        return retvec;
    }
    // The tick count comes from the indices: a sum of steps drifts on large values.
    double tickCount = std::min(lastIndex - firstIndex + 1.0, 10000.0);
    double value = firstIndex * astep;
    // A first tick that differs from the lower bound by rounding only is that bound.
    if (std::fabs(value - amin) <= stepIndexTolerance(amin / astep, 0.0) * astep) {
        value = amin;
    }
    for (int k = 0; k < static_cast<int>(tickCount); ++k, value += astep) {
        if (std::fabs(value) <= std::fabs(astep) * 1e-12) {
            value = 0;
        }
        retvec.push_back(value);
    }
    // A last tick that differs from the upper bound by rounding only is that bound.
    if (!retvec.empty()
        && std::fabs(retvec.back() - amax) <= stepIndexTolerance(amax / astep, 0.0) * astep) {
        retvec.back() = amax;
    }
    return retvec;
}
//=============================================================================
std::list<double>
getTicksInner(double amin, double amax, bool isLog, int requestedCounts, int maxIntervals)
{
    if (!std::isfinite(amin) || !std::isfinite(amax)) {
        return {};
    }
    if (amax < amin) {
        std::swap(amin, amax);
    }
    double astep = isLog ? 1.0 : niceManualTickStep(amin, amax, requestedCounts, maxIntervals);
    if (isLog && requestedCounts > 1 && std::fabs(amax - amin) > requestedCounts) {
        astep = std::ceil(std::fabs(amax - amin) / static_cast<double>(requestedCounts - 1));
    }
    return buildTicks(amin, amax, astep, false);
}
//=============================================================================
void
formatAxisManual(TEXT_INTERPRETER_FORMAT textFormat, double t1, double t2, int tickcount,
    bool isLogarithmic, double& tStart, double& tStop, std::vector<double>& tickLocations,
    wstringVector& tickLabels)
{
    tickLocations.clear();
    tickLabels.clear();
    bool exponentialForm = false;
    std::list<double> tick_locations(getTicksInner(t1, t2, isLogarithmic, tickcount, 10));
    if (tick_locations.empty()) {
        return;
    }
    tStart = tick_locations.front();
    tStop = tick_locations.back();
    size_t tCount = tick_locations.size();
    // A tick that is a negligible fraction of the axis span counts as zero in the
    // exponential-form test, so a near-zero residue does not force scientific
    // notation.
    double nearZeroTol = (!isLogarithmic && std::isfinite(tStop - tStart) && (tStop - tStart) > 0.0)
        ? 1e-9 * (tStop - tStart)
        : 0.0;
    for (size_t i = 0; i < tCount; i++) {
        auto l_front = tick_locations.begin();
        std::advance(l_front, i);
        double tloc = *l_front;
        if (!isLogarithmic) {
            tickLocations.push_back(tloc);
        } else {
            tickLocations.push_back(pow(10.0, tloc));
        }
        if (tloc != 0.0 && fabs(tloc) > nearZeroTol) {
            exponentialForm |= (fabs(log10(fabs(tloc))) >= 4.0);
        }
    }
    const int decimals = isLogarithmic ? 6 : tickLabelDecimals(tickLocations);
    for (size_t i = 0; i < tCount; i++) {
        auto l_front = tick_locations.begin();
        std::advance(l_front, i);
        double tloc = *l_front;
        if (!isLogarithmic) {
            tickLabels.push_back(formatTick(textFormat, tloc, exponentialForm, decimals));
        } else {
            tickLabels.push_back(formatTick(textFormat, pow(10.0, tloc), true));
        }
    }
}
//=============================================================================
void
formatAxisTickLabelsWithExponent(TEXT_INTERPRETER_FORMAT textFormat,
    const std::vector<double>& tickLocations, int exponent, wstringVector& tickLabels)
{
    tickLabels.clear();
    const double scale = std::pow(10.0, exponent);
    double largest = 0.0;
    for (double tickLocation : tickLocations) {
        largest = std::max(largest, std::fabs(tickLocation / scale));
    }
    // Values are written in full up to six digits; from a million on, each label takes
    // its own power of ten.
    const bool ownPowers = largest >= 1e6 && textFormat == TEXT_INTERPRETER_FORMAT::TEX_MARKUP;
    std::vector<double> scaled;
    scaled.reserve(tickLocations.size());
    for (double tickLocation : tickLocations) {
        scaled.push_back(tickLocation / scale);
    }
    const int decimals = tickLabelDecimals(scaled);
    for (double tickLocation : tickLocations) {
        const double value = tickLocation / scale;
        if (!ownPowers) {
            tickLabels.push_back(formatTick(textFormat, value, largest >= 1e6, decimals));
            continue;
        }
        int power = 0;
        double mantissa = 0.0;
        if (value != 0.0) {
            power = static_cast<int>(std::floor(std::log10(std::fabs(value)) + 1e-9));
            mantissa = value / std::pow(10.0, power);
        }
        std::wstring digits = stripTrailingZeros(fmt::format(L"{:.4f}", mantissa));
        tickLabels.push_back(digits + L"\\times10^{" + std::to_wstring(power) + L"}");
    }
}
//=============================================================================
void
formatAxisTickLabels(TEXT_INTERPRETER_FORMAT textFormat, const std::vector<double>& tickLocations,
    bool isLogarithmic, wstringVector& tickLabels)
{
    tickLabels.clear();
    if (isLogarithmic) {
        // Sub-decade log axes carry linear tick values labelled plainly.
        bool decadeTicks = !tickLocations.empty();
        for (double tickLocation : tickLocations) {
            double d = std::log10(tickLocation);
            if (!std::isfinite(d) || std::fabs(d - std::round(d)) > 1e-9) {
                decadeTicks = false;
                break;
            }
        }
        isLogarithmic = decadeTicks;
    }
    int commonExponent = tickLabelCommonExponent(tickLocations, isLogarithmic);
    double commonScale = commonExponent != 0 ? std::pow(10.0, commonExponent) : 1.0;
    if (commonExponent != 0) {
        std::vector<double> scaled;
        scaled.reserve(tickLocations.size());
        for (double tickLocation : tickLocations) {
            scaled.push_back(tickLocation / commonScale);
        }
        const int decimals = tickLabelDecimals(scaled);
        for (double value : scaled) {
            tickLabels.push_back(formatTick(textFormat, value, false, decimals));
        }
        return;
    }
    bool exponentialForm = false;
    if (!isLogarithmic) {
        // A tick that is a negligible fraction of the axis span counts as zero in the
        // exponential-form test, so a near-zero residue does not force scientific
        // notation.
        double tickMin = std::numeric_limits<double>::infinity();
        double tickMax = -std::numeric_limits<double>::infinity();
        for (double tickLocation : tickLocations) {
            tickMin = std::min(tickMin, tickLocation);
            tickMax = std::max(tickMax, tickLocation);
        }
        double nearZeroTol = (std::isfinite(tickMax - tickMin) && (tickMax - tickMin) > 0.0)
            ? 1e-9 * (tickMax - tickMin)
            : 0.0;
        // Large values without a common exponent are written in full (18000); only a
        // tick far under one, out of step with the others, takes the exponential form.
        for (double tickLocation : tickLocations) {
            if (tickLocation != 0.0 && fabs(tickLocation) > nearZeroTol) {
                exponentialForm |= (log10(fabs(tickLocation)) <= -4.0);
            }
        }
    }
    const int decimals = isLogarithmic ? 6 : tickLabelDecimals(tickLocations);
    for (double tickLocation : tickLocations) {
        tickLabels.push_back(
            formatTick(textFormat, tickLocation, isLogarithmic || exponentialForm, decimals));
    }
}
//=============================================================================
// Chooses a "nice" tick step of 1/2/5 x 10^k for tick-aligned automatic limits.
// Keeps the steps whose outward-snapped limits [floor(amin/step)*step,
// ceil(amax/step)*step] span at most maxIntervals intervals, then picks the one
// that adds the least padding beyond the data. Ties go to the finest step, so a
// data maximum already on a step multiple keeps the limit tight.
static double
niceStep(double amin, double amax, int maxIntervals)
{
    double range = std::fabs(amax - amin);
    if (!std::isfinite(range) || range <= 0) {
        return 1.0;
    }
    if (maxIntervals < 1) {
        maxIntervals = 1;
    }
    double rawStep = range / static_cast<double>(maxIntervals);
    if (!std::isfinite(rawStep) || rawStep <= 0) {
        return 1.0;
    }
    int loDecade = static_cast<int>(std::floor(std::log10(rawStep))) - 1;
    int hiDecade = static_cast<int>(std::ceil(std::log10(range))) + 1;
    static const double multipliers[] = { 1.0, 2.0, 5.0 };
    double bestStep = 0.0;
    double bestPadding = std::numeric_limits<double>::infinity();
    const double paddingTol = 1e-9 * std::max(1.0, range);
    // Snap an endpoint that is a few ULP off a step multiple so it does not round out by a whole
    // step.
    const double snapTol = 1e-9;
    for (int decade = loDecade; decade <= hiDecade; ++decade) {
        double scale = std::pow(10.0, decade);
        for (double multiplier : multipliers) {
            double step = multiplier * scale;
            if (!std::isfinite(step) || step <= 0) {
                continue;
            }
            double loIndex = stepIndexFloor(amin, step, snapTol);
            double hiIndex = stepIndexCeil(amax, step, snapTol);
            double intervals = hiIndex - loIndex;
            if (!(intervals >= 1) || intervals > maxIntervals) {
                continue;
            }
            double padding = (amin - loIndex * step) + (hiIndex * step - amax);
            // Steps are in ascending order: replace only on strictly smaller padding, so
            // the first minimal one (the finest) wins.
            if (padding < bestPadding - paddingTol) {
                bestPadding = padding;
                bestStep = step;
            }
        }
    }
    if (bestStep <= 0.0) {
        return niceTickStep(amin, amax, maxIntervals + 1, maxIntervals);
    }
    return bestStep;
}
//=============================================================================
std::list<double>
getTicksOuter(double amin, double amax, bool isLog, int requestedCounts)
{
    if (!std::isfinite(amin) || !std::isfinite(amax)) {
        return {};
    }
    if (amax < amin) {
        std::swap(amin, amax);
    }
    // Tick-aligned automatic limits use an interval budget from the requested tick
    // count, capped at 10 intervals / 11 ticks. The count is used directly (not
    // count - 1), so N ticks may land on the slightly denser step that keeps the
    // limit tight.
    int maxIntervals = std::min(10, std::max(1, requestedCounts));
    double astep = isLog ? 1.0 : niceStep(amin, amax, maxIntervals);
    if (isLog && requestedCounts > 1 && std::fabs(amax - amin) > requestedCounts) {
        astep = std::ceil(std::fabs(amax - amin) / static_cast<double>(requestedCounts - 1));
    }
    return buildTicks(amin, amax, astep, true);
}
//=============================================================================
void
formatAxisAuto(TEXT_INTERPRETER_FORMAT textFormat, double tMin, double tMax, int tickcount,
    bool isLogarithmic, double& tStart, double& tStop, std::vector<double>& tickLocations,
    wstringVector& tlabels)
{
    formatAxisAuto(textFormat, tMin, tMax, tickcount, isLogarithmic,
        GO_PROPERTY_VALUE_TICKALIGNED_STR, tStart, tStop, tickLocations, tlabels);
}
//=============================================================================
void
formatAxisAuto(TEXT_INTERPRETER_FORMAT textFormat, double tMin, double tMax, int tickcount,
    bool isLogarithmic, const std::wstring& limitMethod, double& tStart, double& tStop,
    std::vector<double>& tickLocations, wstringVector& tlabels)
{
    tickLocations.clear();
    tlabels.clear();
    if (!std::isfinite(tMin) || !std::isfinite(tMax)) {
        return;
    }
    if (tMax < tMin) {
        std::swap(tMin, tMax);
    }
    if (tMax == tMin) {
        double delta = std::fabs(tMax) > 1 ? std::fabs(tMax) * 0.1 : 1.0;
        tMin -= delta;
        tMax += delta;
    }
    std::wstring method = limitMethod;
    if (method != GO_PROPERTY_VALUE_TIGHT_STR && method != GO_PROPERTY_VALUE_PADDED_STR) {
        method = GO_PROPERTY_VALUE_TICKALIGNED_STR;
    }
    if (method == GO_PROPERTY_VALUE_PADDED_STR) {
        double padding = (tMax - tMin) * 0.07;
        tMin -= padding;
        tMax += padding;
    }
    bool exponentialForm = false;
    int maxIntervals = std::max(1, tickcount - 1);
    std::list<double> tick_locations = method == GO_PROPERTY_VALUE_TICKALIGNED_STR
        ? getTicksOuter(tMin, tMax, isLogarithmic, tickcount)
        : getTicksInner(tMin, tMax, isLogarithmic, tickcount, maxIntervals);
    if (tick_locations.empty()) {
        tStart = tMin;
        tStop = tMax;
        return;
    }
    if (method == GO_PROPERTY_VALUE_TICKALIGNED_STR) {
        tStart = tick_locations.front();
        tStop = tick_locations.back();
    } else {
        tStart = tMin;
        tStop = tMax;
    }
    size_t tCount = tick_locations.size();
    // A tick that is a negligible fraction of the axis span counts as zero in the
    // exponential-form test, so a near-zero residue does not force scientific
    // notation.
    double nearZeroTol = (!isLogarithmic && std::isfinite(tStop - tStart) && (tStop - tStart) > 0.0)
        ? 1e-9 * (tStop - tStart)
        : 0.0;
    for (size_t i = 0; i < tCount; i++) {
        auto l_front = tick_locations.begin();
        std::advance(l_front, i);
        double tloc = *l_front;
        if (!isLogarithmic) {
            tickLocations.push_back(tloc);
        } else {
            tickLocations.push_back(pow(10.0, tloc));
        }
        if (tloc != 0.0 && fabs(tloc) > nearZeroTol) {
            exponentialForm |= (fabs(log10(fabs(tloc))) >= 4.0);
        }
    }
    const int decimals = isLogarithmic ? 6 : tickLabelDecimals(tickLocations);
    for (size_t i = 0; i < tCount; i++) {
        auto l_front = tick_locations.begin();
        std::advance(l_front, i);
        double tloc = *l_front;
        if (!isLogarithmic) {
            tlabels.push_back(formatTick(textFormat, tloc, exponentialForm, decimals));
        } else {
            tlabels.push_back(formatTick(textFormat, pow(10.0, tloc), true));
        }
    }
}
//=============================================================================
std::vector<double>
getMinorTicks(
    const std::vector<double>& tickLocations, double limMin, double limMax, bool isLogarithmic)
{
    std::vector<double> minorTicks;
    if (tickLocations.size() < 2) {
        return minorTicks;
    }
    if (limMax < limMin) {
        std::swap(limMin, limMax);
    }
    constexpr size_t MAX_MINOR_TICKS = 1000;
    for (size_t i = 0; i + 1 < tickLocations.size() && minorTicks.size() < MAX_MINOR_TICKS; ++i) {
        double t1 = tickLocations[i];
        double t2 = tickLocations[i + 1];
        if (!std::isfinite(t1) || !std::isfinite(t2) || t2 <= t1) {
            continue;
        }
        if (isLogarithmic && t1 > 0) {
            // The decade span between major ticks decides the minor subdivision. One
            // decade apart, the minors are the 2..9 multiples. When the stride skips
            // decades, the minors go on every intervening integer decade: 2..9 multiples
            // there would crowd into the first decade above each major and paint a solid
            // block of marks.
            double e1 = std::log10(t1);
            double e2 = std::log10(t2);
            long long d1 = std::llround(e1);
            long long d2 = std::llround(e2);
            if (d2 - d1 > 1) {
                for (long long d = d1 + 1; d < d2 && minorTicks.size() < MAX_MINOR_TICKS; ++d) {
                    double value = std::pow(10.0, static_cast<double>(d));
                    if (tickGreaterEqual(value, limMin, t2 - t1)
                        && tickLessEqual(value, limMax, t2 - t1)) {
                        minorTicks.push_back(value);
                    }
                }
            } else {
                for (int n = 2; n <= 9 && minorTicks.size() < MAX_MINOR_TICKS; ++n) {
                    double value = t1 * n;
                    if (value >= t2) {
                        break;
                    }
                    if (tickGreaterEqual(value, limMin, t2 - t1)
                        && tickLessEqual(value, limMax, t2 - t1)) {
                        minorTicks.push_back(value);
                    }
                }
            }
        } else {
            const double step = (t2 - t1) / linearMinorParts(t2 - t1);
            double previous = t1;
            for (double value = t1 + step;
                value < t2 - step / 2. && minorTicks.size() < MAX_MINOR_TICKS; value += step) {
                // a step under the spacing of doubles stops the sum
                if (!(value > previous)) {
                    break;
                }
                previous = value;
                if (tickGreaterEqual(value, limMin, step) && tickLessEqual(value, limMax, step)) {
                    minorTicks.push_back(value);
                }
            }
        }
    }
    if (!isLogarithmic) {
        // the minor ticks run on past the outer major ticks, up to the limits
        const double first = tickLocations.front();
        const double last = tickLocations.back();
        const double lowStep
            = (tickLocations[1] - first) / linearMinorParts(tickLocations[1] - first);
        const double highStep = (last - tickLocations[tickLocations.size() - 2])
            / linearMinorParts(last - tickLocations[tickLocations.size() - 2]);
        std::vector<double> below;
        // a step under the spacing of doubles rounds to the same value: kept once
        if (lowStep > 0 && std::isfinite(lowStep)) {
            double previous = first;
            for (size_t n = 1; n <= MAX_MINOR_TICKS; ++n) {
                const double value = first - static_cast<double>(n) * lowStep;
                if (!tickGreaterEqual(value, limMin, lowStep)) {
                    break;
                }
                if (value < previous) {
                    below.push_back(value);
                    previous = value;
                }
            }
        }
        minorTicks.insert(minorTicks.begin(), below.rbegin(), below.rend());
        if (highStep > 0 && std::isfinite(highStep)) {
            double previous = last;
            for (size_t n = 1; n <= MAX_MINOR_TICKS && minorTicks.size() < MAX_MINOR_TICKS; ++n) {
                const double value = last + static_cast<double>(n) * highStep;
                if (!tickLessEqual(value, limMax, highStep)) {
                    break;
                }
                if (value > previous) {
                    minorTicks.push_back(value);
                    previous = value;
                }
            }
        }
    }
    return minorTicks;
}
//=============================================================================
double
linearMinorParts(double majorStep)
{
    // a major step whose leading digits form a whole number from 2 to 4 is cut in steps of
    // half that unit, from 5 to 9 in steps of the unit; any other step is cut in five
    if (!(majorStep > 0) || !std::isfinite(majorStep)) {
        return 5.;
    }
    const double mantissa = majorStep / std::pow(10.0, std::floor(std::log10(majorStep)));
    const double digit = std::round(mantissa);
    if (std::fabs(mantissa - digit) > 1e-6 || digit < 2.) {
        return 5.;
    }
    return digit < 5. ? 2. * digit : digit;
}
//=============================================================================
void
minMaxVector(double* vals, int len, double& vmin, double& vmax)
{
    vmin = std::nan("");
    vmax = std::nan("");
    if (vals && len > 0) {
        vmin = vals[0];
        vmax = vals[0];
        for (int i = 0; i < len; i++) {
            vmin = std::min(vals[i], vmin);
            vmax = std::max(vals[i], vmax);
        }
    }
}
//=============================================================================
void
rescale(double& amin, double& amax, double& ascale)
{
    double amean = (amin + amax) / 2.0;
    amin = amean - ascale * (amean - amin);
    amax = amean + ascale * (amax - amean);
}
//=============================================================================
void
rerange(double& amin, double& amax, double arange)
{
    double amean = (amin + amax) / 2.0;
    amin = amean - arange / 2.0;
    amax = amean + arange / 2.0;
    // a limit the centring leaves a few rounding errors off zero is zero
    const double noise = 4.0 * std::numeric_limits<double>::epsilon() * std::fabs(arange);
    if (std::fabs(amin) <= noise) {
        amin = 0.0;
    }
    if (std::fabs(amax) <= noise) {
        amax = 0.0;
    }
}
//=============================================================================
// Automatic tick generation.
// Density: maxCount = min(11, floor(px/gap)+1); gap 45 px for horizontal-label
// axes (X), 28 px for stacked-label axes (Y). Preference order: smallest
// {1,2,5}x10^k step aligned to both limits that fits; both-aligned step
// exceeding by exactly one tick (trailing snapped tick dropped); smallest
// lower-aligned step; smallest step, both subject to a coverage rule
// (span/step - intervals <= 1.4). Values accumulate from the first tick so
// floating-point results are reproducible.
//=============================================================================
// Gaps scale with the axes font size (calibrated at the 10 pt default).
// Along an axis whose screen direction makes angle theta with the horizontal,
// labels do not collide when EITHER the horizontal or the vertical clearance
// is satisfied: gap(theta) = min(gapX/|cos|, gapY/|sin|).
static constexpr double REF_TICK_GAP_HORIZONTAL_PER_PT = 4.35;
static constexpr double REF_TICK_GAP_STACKED_PER_PT = 2.58;
// Projected edge of a 3-D box: gaps along and across the text, and the room the
// labels of both ends add to the edge, measured on the reference.
static constexpr double REF_TICK_PROJECTED_GAP_HORIZONTAL_PER_PT = 5.0;
static constexpr double REF_TICK_PROJECTED_GAP_STACKED_PER_PT = 2.8;
static constexpr double REF_TICK_PROJECTED_PAD_PER_PT = 0.5;
// Room left past the end ticks, in steps, for a grid that is not aligned on the limits.
static constexpr double REF_TICK_END_MARGIN = 0.7;
static constexpr double REF_TICK_PROJECTED_END_MARGIN = 1.0;
// A projected edge keeps at least three ticks, however short it is.
static constexpr int REF_TICK_PROJECTED_MIN_COUNT = 3;
static constexpr int REF_TICK_HARD_MAX = 11;
// Screen angle, in degrees, above which the projected ruler of a 3D view is upright, and
// share of the upward room its labels need under that angle.
static constexpr double REF_PROJECTED_UPRIGHT_ANGLE = 42.0;
static constexpr double REF_PROJECTED_UPRIGHT_SHARE = 2.0 / 3.0;
// An automatic limit is pushed to the next tick when that pads the data by this share of
// its span at most (25 % is accepted, 25.1 % is not).
static constexpr double REF_LIMIT_MAX_PADDING = 0.25;
// Relative distance, in steps, under which a data end is on a tick.
static constexpr double REF_DATA_ON_TICK_TOL = 1e-14;
// Rounding errors of the data, in units of its last bit, under which an upper limit summed
// from the lower one is the data (one is accepted, two are not).
static constexpr double REF_LIMIT_ROUNDING_ULPS = 1.5;
static constexpr double REF_TICK_ALIGN_TOL = 1e-9;
//=============================================================================
static double
refTickGap(double labelAngleDeg, double fontSizePoints, bool projectedEdge = false)
{
    double theta = labelAngleDeg * M_PI / 180.0;
    double c = std::fabs(std::cos(theta));
    double s = std::fabs(std::sin(theta));
    if (projectedEdge) {
        // the gap turns with the edge, from the horizontal one to the stacked one
        double gapAlong = REF_TICK_PROJECTED_GAP_HORIZONTAL_PER_PT * fontSizePoints;
        double gapAcross = REF_TICK_PROJECTED_GAP_STACKED_PER_PT * fontSizePoints;
        return 1.0 / std::hypot(c / gapAlong, s / gapAcross);
    }
    double gapX = REF_TICK_GAP_HORIZONTAL_PER_PT * fontSizePoints;
    double gapY = REF_TICK_GAP_STACKED_PER_PT * fontSizePoints;
    double byWidth = c > 1e-9 ? gapX / c : std::numeric_limits<double>::infinity();
    double byHeight = s > 1e-9 ? gapY / s : std::numeric_limits<double>::infinity();
    return std::min(byWidth, byHeight);
}
//=============================================================================
struct RefTickCandidate
{
    double step = 0;
    long long k0 = 0;
    long long k1 = 0;
    bool dropLast = false;
    bool valid = false;
};
//=============================================================================
// Alignment tolerance in steps: relative to the index, yet well under one step for a huge index.
static double
refIndexTolerance(double index)
{
    double relative = std::min(REF_TICK_ALIGN_TOL * std::max(1.0, std::fabs(index)), 1e-4);
    return stepIndexTolerance(index, relative);
}
//=============================================================================
static bool
refAligned(double product, double limit, double step)
{
    return std::fabs(product - limit) <= refIndexTolerance(limit / step) * step;
}
//=============================================================================
static std::vector<double>
refGenerateTicks(double lo, double hi, const RefTickCandidate& c)
{
    long long n = c.k1 - c.k0 + 1 - (c.dropLast ? 1 : 0);
    double first = static_cast<double>(c.k0) * c.step;
    bool loAligned = refAligned(first, lo, c.step);
    if (loAligned) {
        first = lo;
    }
    std::vector<double> ticks;
    ticks.reserve(static_cast<size_t>(n));
    ticks.push_back(first);
    double delta = 0.0;
    for (long long i = 1; i < n; ++i) {
        delta += c.step;
        ticks.push_back(first + delta);
    }
    if (!c.dropLast && refAligned(static_cast<double>(c.k1) * c.step, hi, c.step)) {
        ticks.back() = hi;
    }
    return ticks;
}
//=============================================================================
// True when n ticks fit a ruler of this length and screen angle: its labels clear each other
// sideways or upwards (a 3D ruler: upwards only, or by two thirds of it under 42 degrees).
static bool
refTicksFit(double axisLengthPx, double labelAngleDeg, long long n, const TickSpacing& spacing)
{
    if (n <= 3) {
        return true;
    }
    if (n > REF_TICK_HARD_MAX) {
        return false;
    }
    const double theta = labelAngleDeg * M_PI / 180.0;
    const double flat = axisLengthPx * std::fabs(std::cos(theta));
    const double upright = axisLengthPx * std::fabs(std::sin(theta));
    const double intervals = static_cast<double>(n - 1);
    if (spacing.byProjectedLength) {
        if (std::atan2(upright, flat) * 180.0 / M_PI > REF_PROJECTED_UPRIGHT_ANGLE) {
            return intervals * spacing.upright <= upright + 1e-9;
        }
        return intervals * spacing.flat <= flat + 1e-9
            || intervals * spacing.upright * REF_PROJECTED_UPRIGHT_SHARE <= upright + 1e-9;
    }
    return intervals * spacing.flat <= flat + 1e-9
        || intervals * spacing.upright <= upright - spacing.uprightLengthTrim + 1e-9;
}
//=============================================================================
// lo + count * step - hi, without the rounding of the product and of the sums.
static double
refTickPastLimit(double lo, double count, double step, double hi)
{
    auto twoSum = [](double a, double b, double& error) {
        const double sum = a + b;
        const double bPart = sum - a;
        error = (a - (sum - bPart)) + (b - bPart);
        return sum;
    };
    const double product = count * step;
    const double productError = std::fma(count, step, -product);
    double firstError = 0.0;
    double secondError = 0.0;
    const double offset = twoSum(lo, -hi, firstError);
    const double total = twoSum(offset, product, secondError);
    return total + (firstError + secondError + productError);
}
//=============================================================================
static std::vector<double>
refLinearAutoTicks(double lo, double hi, double axisLengthPx, double labelAngleDeg, int forcedMax,
    double fontSizePoints, const TickSpacing& spacing, bool oneTooMany = true)
{
    double span = hi - lo;
    if (!std::isfinite(span) || span <= 0) {
        return {};
    }
    // n ticks fit, or they are one more than what fits.
    auto fits = [&](long long n) {
        return forcedMax > 0 ? n <= forcedMax
                             : refTicksFit(axisLengthPx, labelAngleDeg, n, spacing);
    };
    auto justOver = [&](long long n) { return !fits(n) && fits(n - 1); };
    // Under the length that shows four ticks, a step of 2 only gives two ticks.
    const bool shortRuler = forcedMax <= 0 && !fits(4);
    // best: the step whose fitting ticks span the most of the ruler; over / anyOver: the
    // finest step with one tick too many, with / without a tick on the upper limit.
    RefTickCandidate best, over, anyOver, bothTwo, loTwo, anyTwo, lastResort;
    // finerThree: the coarsest step with three ticks or more under the step of anyTwo.
    RefTickCandidate finerThree;
    bool anyTwoOnLimit = false;
    bool overSeen = false;
    auto tickSpan
        = [](const RefTickCandidate& c) { return static_cast<double>(c.k1 - c.k0) * c.step; };
    int kStart = static_cast<int>(std::floor(std::log10(span))) - 3;
    static const double mantissas[3] = { 1.0, 2.0, 5.0 };
    for (int kk = kStart; kk < kStart + 8; ++kk) {
        for (double m : mantissas) {
            double s = m * std::pow(10.0, kk);
            double q0 = lo / s;
            double q1 = hi / s;
            if (std::fabs(q0) > 4e15 || std::fabs(q1) > 4e15 || stepUnderResolution(lo, hi, s)) {
                continue;
            }
            long long k0 = static_cast<long long>(std::ceil(q0 - refIndexTolerance(q0)));
            long long k1 = static_cast<long long>(std::floor(q1 + refIndexTolerance(q1)));
            long long n = k1 - k0 + 1;
            if (n < 2) {
                continue;
            }
            bool loAl = refAligned(static_cast<double>(k0) * s, lo, s);
            bool hiAl = refAligned(static_cast<double>(k1) * s, hi, s);
            RefTickCandidate cand;
            cand.step = s;
            cand.k0 = k0;
            cand.k1 = k1;
            cand.valid = true;
            if (n >= 3 && !anyTwo.valid) {
                finerThree = cand;
            }
            if (shortRuler && m == 2.0 && n >= 3) {
                // kept for a ruler no other step gives two ticks to
                if (!lastResort.valid && n <= 4) {
                    lastResort = cand;
                }
                continue;
            }
            bool shortOfLimit = false;
            if (hiAl && n >= 3 && justOver(n) && !overSeen) {
                overSeen = true;
                // The last tick, counted exactly from the lower limit (from zero when it is off a
                // tick), is on the upper limit or past it and dropped; short of it, the step is not
                // kept.
                const double past = loAl ? refTickPastLimit(lo, static_cast<double>(n - 1), s, hi)
                                         : refTickPastLimit(0.0, static_cast<double>(k1), s, hi);
                if (past == 0.0 || past > std::numeric_limits<double>::epsilon() * s) {
                    cand.dropLast = past != 0.0;
                    over = cand;
                    cand.dropLast = false;
                } else {
                    shortOfLimit = true;
                }
            }
            if (n >= 3 && justOver(n) && !shortRuler && !shortOfLimit && !anyOver.valid) {
                anyOver = cand;
            }
            if (!fits(n)) {
                continue;
            }
            if (n >= 3) {
                if (!best.valid || tickSpan(cand) > tickSpan(best) + REF_TICK_ALIGN_TOL * s) {
                    best = cand;
                }
                continue;
            }
            if (loAl && hiAl && !bothTwo.valid) {
                bothTwo = cand;
            }
            if (loAl && !loTwo.valid) {
                loTwo = cand;
            }
            if (!anyTwo.valid) {
                anyTwo = cand;
                anyTwoOnLimit = loAl || hiAl;
            }
        }
    }
    // Two ticks with no end on a limit give way to the next finer step with three ticks or
    // more, even when those do not fit, when they cover half of the limits or less, or when
    // they hold 0: [2 14] on a short ruler shows 2:2:14, not 5 10; [3 12] keeps 5 10.
    if (anyTwo.valid && !anyTwoOnLimit && finerThree.valid
        && (tickSpan(anyTwo) <= 0.5 * span * (1.0 + REF_TICK_ALIGN_TOL)
            || (anyTwo.k0 <= 0 && anyTwo.k1 >= 0))) {
        anyTwo = finerThree;
    }
    // One tick more than what fits is shown when its ticks span one step more, at least,
    // than the ticks of the step that fits.
    if (over.valid && best.valid
        && tickSpan(over) < tickSpan(best) + over.step * (1.0 - REF_TICK_ALIGN_TOL)) {
        over.valid = false;
    }
    // Without a tick on the upper limit, one tick too many is shown when the steps that fit
    // have two ticks only, and none of them puts its two ticks on both ends.
    if (!oneTooMany || best.valid || bothTwo.valid) {
        anyOver.valid = false;
    }
    for (const RefTickCandidate* c :
        { &over, &best, &anyOver, &loTwo, &bothTwo, &anyTwo, &lastResort }) {
        if (c->valid) {
            return refGenerateTicks(lo, hi, *c);
        }
    }
    return {};
}
//=============================================================================
void
projectedReferenceRulers(double azimuthDeg, double elevationDeg, double widthPx, double heightPx,
    double lengthPx[3], double angleDeg[3], const double* plotBoxAspect)
{
    const double az = azimuthDeg * M_PI / 180.0;
    const double el = elevationDeg * M_PI / 180.0;
    const double side[3] = { plotBoxAspect ? plotBoxAspect[0] : 1.0,
        plotBoxAspect ? plotBoxAspect[1] : 1.0, plotBoxAspect ? plotBoxAspect[2] : 1.0 };
    // screen directions of the x, y and z edges of the box seen from this view
    const double sideways[3]
        = { std::fabs(std::cos(az)) * side[0], std::fabs(std::sin(az)) * side[1], 0.0 };
    const double upwards[3] = { std::fabs(std::sin(el) * std::sin(az)) * side[0],
        std::fabs(std::sin(el) * std::cos(az)) * side[1], std::fabs(std::cos(el)) * side[2] };
    const double boxWidth = sideways[0] + sideways[1];
    const double boxHeight = upwards[0] + upwards[1] + upwards[2];
    // a unit cube stretches to fill the plot box; a given aspect keeps its shape and fits in it
    double scaleX = boxWidth > 0 ? widthPx / boxWidth : 0.0;
    double scaleY = boxHeight > 0 ? heightPx / boxHeight : 0.0;
    if (plotBoxAspect) {
        const double fit
            = boxWidth > 0 && boxHeight > 0 ? std::min(scaleX, scaleY) : std::max(scaleX, scaleY);
        scaleX = fit;
        scaleY = fit;
    }
    for (int k = 0; k < 3; ++k) {
        const double dx = scaleX * sideways[k];
        const double dy = scaleY * upwards[k];
        lengthPx[k] = std::hypot(dx, dy);
        angleDeg[k] = lengthPx[k] > 0 ? std::atan2(dy, dx) * 180.0 / M_PI : 0.0;
    }
}
//=============================================================================
bool
rolledReferenceRulers(const double toward[3], const double up[3], double widthPx, double heightPx,
    double lengthPx[3], double angleDeg[3], const double* plotBoxAspect)
{
    const double towardNorm
        = std::sqrt(toward[0] * toward[0] + toward[1] * toward[1] + toward[2] * toward[2]);
    if (!(towardNorm > 0) || !std::isfinite(towardNorm)) {
        return false;
    }
    const double t[3] = { toward[0] / towardNorm, toward[1] / towardNorm, toward[2] / towardNorm };
    // the screen axes: right is up crossed with the line of sight, up the rest of the frame
    double right[3]
        = { up[1] * t[2] - up[2] * t[1], up[2] * t[0] - up[0] * t[2], up[0] * t[1] - up[1] * t[0] };
    const double rightNorm
        = std::sqrt(right[0] * right[0] + right[1] * right[1] + right[2] * right[2]);
    if (!(rightNorm > 1e-12) || !std::isfinite(rightNorm)) {
        return false;
    }
    for (double& value : right) {
        value /= rightNorm;
    }
    const double screenUp[3] = { t[1] * right[2] - t[2] * right[1],
        t[2] * right[0] - t[0] * right[2], t[0] * right[1] - t[1] * right[0] };
    const double side[3] = { plotBoxAspect ? plotBoxAspect[0] : 1.0,
        plotBoxAspect ? plotBoxAspect[1] : 1.0, plotBoxAspect ? plotBoxAspect[2] : 1.0 };
    double sideways[3];
    double upwards[3];
    for (int k = 0; k < 3; ++k) {
        sideways[k] = std::fabs(right[k]) * side[k];
        upwards[k] = std::fabs(screenUp[k]) * side[k];
    }
    const double boxWidth = sideways[0] + sideways[1] + sideways[2];
    const double boxHeight = upwards[0] + upwards[1] + upwards[2];
    double scaleX = boxWidth > 0 ? widthPx / boxWidth : 0.0;
    double scaleY = boxHeight > 0 ? heightPx / boxHeight : 0.0;
    if (plotBoxAspect) {
        const double fit
            = boxWidth > 0 && boxHeight > 0 ? std::min(scaleX, scaleY) : std::max(scaleX, scaleY);
        scaleX = fit;
        scaleY = fit;
    }
    for (int k = 0; k < 3; ++k) {
        const double dx = scaleX * sideways[k];
        const double dy = scaleY * upwards[k];
        lengthPx[k] = std::hypot(dx, dy);
        angleDeg[k] = lengthPx[k] > 0 ? std::atan2(dy, dx) * 180.0 / M_PI : 0.0;
    }
    return true;
}
//=============================================================================
void
perspectiveReferenceRulers(double azimuthDeg, double elevationDeg, double widthPx, double heightPx,
    double distance, double lengthPx[3], double angleDeg[3])
{
    const double az = azimuthDeg * M_PI / 180.0;
    const double el = elevationDeg * M_PI / 180.0;
    // towards the camera, then the screen axes
    const double toward[3]
        = { std::sin(az) * std::cos(el), -std::cos(az) * std::cos(el), std::sin(el) };
    double right[3] = { -toward[1], toward[0], 0.0 };
    double rightNorm = std::hypot(right[0], right[1]);
    if (!(rightNorm > 1e-12)) {
        right[0] = 1.0;
        right[1] = 0.0;
        rightNorm = 1.0;
    }
    right[0] /= rightNorm;
    right[1] /= rightNorm;
    const double up[3] = { toward[1] * right[2] - toward[2] * right[1],
        toward[2] * right[0] - toward[0] * right[2], toward[0] * right[1] - toward[1] * right[0] };
    auto project = [&](const double p[3], double& u, double& v, double& depth) {
        u = p[0] * right[0] + p[1] * right[1] + p[2] * right[2];
        v = p[0] * up[0] + p[1] * up[1] + p[2] * up[2];
        depth = p[0] * toward[0] + p[1] * toward[1] + p[2] * toward[2];
    };
    double uMin = 0, uMax = 0, vMin = 0, vMax = 0, uReach = 0, vReach = 0;
    for (int corner = 0; corner < 8; ++corner) {
        const double p[3]
            = { (corner & 1) ? 0.5 : -0.5, (corner & 2) ? 0.5 : -0.5, (corner & 4) ? 0.5 : -0.5 };
        double u, v, depth;
        project(p, u, v, depth);
        uMin = corner == 0 ? u : std::min(uMin, u);
        uMax = corner == 0 ? u : std::max(uMax, u);
        vMin = corner == 0 ? v : std::min(vMin, v);
        vMax = corner == 0 ? v : std::max(vMax, v);
        const double grow = distance / (distance - depth);
        uReach = std::max(uReach, std::fabs(u) * grow);
        vReach = std::max(vReach, std::fabs(v) * grow);
    }
    const double wide = uMax - uMin;
    const double tall = vMax - vMin;
    // pixels per unit at the target plane: the angle spans one side of the box, the other
    // side keeps the ratio of the box seen orthographically
    double scaleX = 0.0;
    double scaleY = 0.0;
    if (wide * heightPx >= tall * widthPx * (1.0 - 5e-3)) {
        scaleX = uReach > 0 ? widthPx / (2.0 * uReach) : 0.0;
        scaleY = wide > 0 ? heightPx * wide / (2.0 * uReach * tall) : 0.0;
    } else {
        scaleY = vReach > 0 ? heightPx / (2.0 * vReach) : 0.0;
        scaleX = wide > 0 ? widthPx * tall / (2.0 * vReach * wide) : 0.0;
    }
    // the edges from the corner of the lower limits
    const double edges[3][2][3] = { { { -0.5, -0.5, -0.5 }, { 0.5, -0.5, -0.5 } },
        { { -0.5, -0.5, -0.5 }, { -0.5, 0.5, -0.5 } },
        { { -0.5, -0.5, -0.5 }, { -0.5, -0.5, 0.5 } } };
    for (int k = 0; k < 3; ++k) {
        double ua, va, da, ub, vb, db;
        project(edges[k][0], ua, va, da);
        project(edges[k][1], ub, vb, db);
        const double dx
            = scaleX * (ub * distance / (distance - db) - ua * distance / (distance - da));
        const double dy
            = scaleY * (vb * distance / (distance - db) - va * distance / (distance - da));
        lengthPx[k] = std::hypot(dx, dy);
        angleDeg[k]
            = lengthPx[k] > 0 ? std::atan2(std::fabs(dy), std::fabs(dx)) * 180.0 / M_PI : 0.0;
    }
}
//=============================================================================
bool
shortRulerLimits(double dataMin, double dataMax, double& lo, double& hi)
{
    lo = dataMin;
    hi = dataMax;
    const double span = dataMax - dataMin;
    if (!std::isfinite(dataMin) || !std::isfinite(dataMax) || !(span > 0)) {
        return false;
    }
    const double mostPadding = REF_LIMIT_MAX_PADDING * span * (1.0 + 1e-9);
    bool found = false;
    int bestOnTicks = 0;
    double bestPadding = 0.0;
    const int kStart = static_cast<int>(std::floor(std::log10(span))) - 3;
    static const double mantissas[3] = { 1.0, 2.0, 5.0 };
    for (int kk = kStart; kk < kStart + 8; ++kk) {
        for (double m : mantissas) {
            const double s = m * std::pow(10.0, kk);
            const double q0 = dataMin / s;
            const double q1 = dataMax / s;
            if (std::fabs(q0) > 4e15 || std::fabs(q1) > 4e15
                || stepUnderResolution(dataMin, dataMax, s)) {
                continue;
            }
            const double tol0 = REF_DATA_ON_TICK_TOL * std::fabs(q0);
            const double tol1 = REF_DATA_ON_TICK_TOL * std::fabs(q1);
            const long long down = static_cast<long long>(std::floor(q0 + tol0));
            const long long up = static_cast<long long>(std::ceil(q1 - tol1));
            const bool loOnTick = static_cast<long long>(std::ceil(q0 - tol0)) == down;
            const bool hiOnTick = static_cast<long long>(std::floor(q1 + tol1)) == up;
            for (int pushes = 0; pushes < 4; ++pushes) {
                const bool pushLo = pushes == 0 || pushes == 1;
                const bool pushHi = pushes == 0 || pushes == 2;
                if ((pushLo && loOnTick) || (pushHi && hiOnTick)) {
                    continue;
                }
                const double padLo = pushLo ? dataMin - static_cast<double>(down) * s : 0.0;
                const double padHi = pushHi ? static_cast<double>(up) * s - dataMax : 0.0;
                if (padLo > mostPadding || padHi > mostPadding) {
                    continue;
                }
                const bool loOff = !pushLo && !loOnTick;
                const bool hiOff = !pushHi && !hiOnTick;
                const long long first = loOff ? static_cast<long long>(std::ceil(q0 - tol0)) : down;
                const long long last = hiOff ? static_cast<long long>(std::floor(q1 + tol1)) : up;
                const long long n = last - first + 1;
                // two ticks at least, and three places at most for the ticks and the ends
                // left off them
                if (n < 2 || n + (loOff ? 1 : 0) + (hiOff ? 1 : 0) > 3) {
                    continue;
                }
                // a step of 1 or 2 has a round half: a lower end on or under the half tick
                // below the first tick would show it
                if (loOff && m != 5.0
                    && static_cast<double>(first) * s - dataMin >= 0.5 * s * (1.0 - 1e-9)) {
                    continue;
                }
                const int onTicks = (loOff ? 0 : 1) + (hiOff ? 0 : 1);
                const double padding = padLo + padHi;
                if (found
                    && (onTicks < bestOnTicks
                        || (onTicks == bestOnTicks && padding >= bestPadding - 1e-12 * span))) {
                    continue;
                }
                found = true;
                bestOnTicks = onTicks;
                bestPadding = padding;
                lo = pushLo ? static_cast<double>(down) * s : dataMin;
                hi = pushHi ? static_cast<double>(up) * s : dataMax;
            }
        }
    }
    return true;
}
//=============================================================================
static bool
alignedLimitsForLength(double dataMin, double dataMax, double axisLengthPx, double shownLengthPx,
    double labelAngleDeg, const TickSpacing& spacing, double& lo, double& hi,
    std::vector<double>& ticks)
{
    ticks.clear();
    double span = dataMax - dataMin;
    if (!std::isfinite(dataMin) || !std::isfinite(dataMax) || !(span > 0) || !(axisLengthPx > 0)) {
        return false;
    }
    auto fits = [&](long long n) { return refTicksFit(axisLengthPx, labelAngleDeg, n, spacing); };
    // Under the length that shows four ticks, a step of 2 gives two ticks, or three with
    // both ends of the data on a tick.
    const bool shortRuler = !fits(4);
    struct Limits
    {
        double lo = 0;
        double hi = 0;
        bool valid = false;
        double padding = 0;
        // ticks first * step ... last * step
        double step = 0;
        long long first = 0;
        long long last = 0;
    };
    // In order of preference: both ends on a tick, one end on a tick, none.
    Limits bothEnds, oneEnd, tight, twoTicks;
    const double mostPadding = REF_LIMIT_MAX_PADDING * span * (1.0 + 1e-9);
    int kStart = static_cast<int>(std::floor(std::log10(span))) - 3;
    static const double mantissas[3] = { 1.0, 2.0, 5.0 };
    for (int kk = kStart; kk < kStart + 8; ++kk) {
        for (double m : mantissas) {
            double s = m * std::pow(10.0, kk);
            double q0 = dataMin / s;
            double q1 = dataMax / s;
            if (std::fabs(q0) > 4e15 || std::fabs(q1) > 4e15
                || stepUnderResolution(dataMin, dataMax, s)) {
                continue;
            }
            // Ticks inside the data, and the ticks that enclose it. An end is on a tick
            // to a rounding error only; nearer than that, it goes to the tick.
            const double onTick0 = REF_DATA_ON_TICK_TOL * std::fabs(q0);
            long long i0 = static_cast<long long>(std::ceil(q0 - onTick0));
            long long k0 = static_cast<long long>(std::floor(q0 + onTick0));
            const bool loOnTick = i0 == k0;
            // The upper end counts its steps from the lower tick and between the enclosing ticks,
            // the lower count kept: data a rounding error above a tick go on (0.1 * 3 gives [0
            // 0.35]).
            const double lowerTick = loOnTick ? dataMin : static_cast<double>(k0) * s;
            const double stepsUp
                = std::min(std::ceil((dataMax - lowerTick) / s), std::ceil(q1) - std::floor(q0));
            const double upperTick = lowerTick + stepsUp * s;
            // The upper tick is the data when one rounding error apart.
            const bool hiOnTick = upperTick - dataMax <= REF_LIMIT_ROUNDING_ULPS
                    * std::numeric_limits<double>::epsilon()
                    * std::max(std::fabs(dataMin), std::fabs(dataMax));
            long long k1 = k0 + static_cast<long long>(stepsUp);
            long long i1 = hiOnTick ? k1 : k1 - 1;
            const double padLo = loOnTick ? 0.0 : dataMin - lowerTick;
            const double padHi = hiOnTick ? 0.0 : upperTick - dataMax;
            // With the lower end on the data, an upper limit summed from the lower tick that misses
            // the last multiple of the step by a rounding error is not kept.
            const bool upperTickLost
                = !loOnTick && !hiOnTick && static_cast<double>(k1) * s > upperTick;
            // An end goes to the next tick when that pads the data by a quarter of its span
            // at most; else it stays on the data.
            const bool pushLo = padLo <= mostPadding;
            const bool pushHi = padHi <= mostPadding;
            // limits with the lower and the upper end on a tick or not: kept when they
            // pad the data less than the ones kept so far (the finest step among equals)
            auto consider = [&](bool lowerOnTick, bool upperOnTick, Limits& kept) {
                const long long first = lowerOnTick ? k0 : i0;
                const long long last = upperOnTick ? k1 : i1;
                const long long n = last - first + 1;
                const bool onData = loOnTick && hiOnTick;
                // An end left on the data, off the ticks, counts for the tick that encloses it
                // on a 2D ruler, not on the projected ruler of a 3D view.
                const bool offTicks = !spacing.byProjectedLength
                    && ((!lowerOnTick && !loOnTick) || (!upperOnTick && !hiOnTick));
                // four ticks on the data are always shown, but with a step of 2; on a projected
                // ruler, the upper end of the data on a tick is enough
                const bool dataOnTick = onData || (spacing.byProjectedLength && hiOnTick);
                bool shown = fits(offTicks ? n + 1 : n) || (n == 4 && dataOnTick && m != 2.0);
                // on a short projected ruler, a step of 2 shows three ticks between limits both
                // on a tick, and two ticks from a lower end pushed to a tick
                const bool projectedStepOfTwo = spacing.byProjectedLength && lowerOnTick
                    && ((n == 3 && upperOnTick) || (n == 2 && !loOnTick && !upperOnTick));
                if (shortRuler && m == 2.0 && (n >= 4 || !onData) && !projectedStepOfTwo) {
                    shown = false;
                }
                const double padding = (lowerOnTick ? padLo : 0.0) + (upperOnTick ? padHi : 0.0);
                const long long fewest = shortRuler && m == 2.0 && projectedStepOfTwo ? 2 : 3;
                if (n < fewest || n > REF_TICK_HARD_MAX || !shown
                    || (!lowerOnTick && upperOnTick && upperTickLost)
                    || (kept.valid && padding >= kept.padding - 1e-12 * span)) {
                    return false;
                }
                kept.lo = lowerOnTick && !loOnTick ? lowerTick : dataMin;
                kept.hi = upperOnTick && !hiOnTick ? upperTick : dataMax;
                kept.valid = true;
                kept.padding = padding;
                kept.step = s;
                kept.first = first;
                kept.last = last;
                return true;
            };
            // An end already on a tick is not pushed: alone, it leaves the limits on the data.
            // A short projected ruler whose ticks do not show with both ends pushed pushes its
            // lower end, else its upper one.
            const bool bothShown = pushLo && pushHi && consider(true, true, bothEnds);
            if (pushLo && pushHi && !bothShown && spacing.byProjectedLength && shortRuler) {
                if (loOnTick || !consider(true, false, oneEnd)) {
                    if (!hiOnTick) {
                        consider(false, true, oneEnd);
                    }
                }
            } else if (!(pushLo && pushHi) && pushLo && !loOnTick) {
                consider(true, false, oneEnd);
            } else if (!(pushLo && pushHi) && pushHi && !hiOnTick) {
                consider(false, true, oneEnd);
            }
            const long long inner = i1 - i0 + 1;
            // four ticks on the data of a projected ruler always show, but with a step of 2, and
            // not from a lower end of the data on a tick with the upper end off its tick
            const bool innerShown = fits(inner)
                || (spacing.byProjectedLength && inner == 4 && m != 2.0 && (hiOnTick || !loOnTick));
            if (inner >= 2 && innerShown && !(shortRuler && m == 2.0 && inner >= 3)
                && !tight.valid) {
                tight.lo = dataMin;
                tight.hi = dataMax;
                tight.valid = true;
                tight.step = s;
                tight.first = i0;
                tight.last = i1;
            }
            if (k1 - k0 + 1 == 2 && !twoTicks.valid) {
                twoTicks.lo = lowerTick;
                twoTicks.hi = hiOnTick ? dataMax : upperTick;
                twoTicks.step = s;
                twoTicks.first = k0;
                twoTicks.last = k1;
                twoTicks.valid = true;
            }
        }
    }
    for (const Limits* c : { &bothEnds, &oneEnd, &tight, &twoTicks }) {
        if (c->valid) {
            lo = c->lo;
            hi = c->hi;
            // A shorter ruler than the one the limits were chosen for takes its own ticks.
            if (shownLengthPx < axisLengthPx - 0.05) {
                return true;
            }
            double step = c->step;
            long long first = c->first;
            long long last = c->last;
            // The ticks are those of the step kept, or of its half while that is a round
            // step whose ticks fit: 2 gives 1, 1 gives 0.5.
            for (int halving = 0; halving < 2; ++halving) {
                const double mantissa = step / std::pow(10.0, std::floor(std::log10(step) + 1e-9));
                if (std::fabs(mantissa - 5.0) < 1e-6) {
                    break;
                }
                const double half = step / 2.0;
                const double h0 = lo / half;
                const double h1 = hi / half;
                const long long halfFirst
                    = static_cast<long long>(std::ceil(h0 - refIndexTolerance(h0)));
                const long long halfLast
                    = static_cast<long long>(std::floor(h1 + refIndexTolerance(h1)));
                const long long n = halfLast - halfFirst + 1;
                if (n > REF_TICK_HARD_MAX || !fits(n)) {
                    break;
                }
                step = half;
                first = halfFirst;
                last = halfLast;
            }
            for (long long k = first; k <= last; ++k) {
                double tick = static_cast<double>(k) * step;
                // a tick on a limit is that limit, without the rounding of the product
                if (refAligned(tick, lo, step)) {
                    tick = lo;
                } else if (refAligned(tick, hi, step)) {
                    tick = hi;
                }
                ticks.push_back(k == 0 ? 0.0 : tick);
            }
            return true;
        }
    }
    return false;
}
//=============================================================================
bool
computeReferenceAlignedLimits(double dataMin, double dataMax, double axisLengthPx,
    double shownLengthPx, double labelAngleDeg, const TickSpacing& spacing, double& lo, double& hi,
    std::vector<double>& ticks)
{
    const bool chosen = alignedLimitsForLength(
        dataMin, dataMax, axisLengthPx, shownLengthPx, labelAngleDeg, spacing, lo, hi, ticks);
    // A 2D ruler too short for four ticks, or the depth ruler that takes the limits of a view
    // from the top, has the limits of a short ruler; its ticks follow them when they move.
    const bool shortRule = !spacing.byProjectedLength || spacing.shortRulerWhenShort;
    if (!shortRule || !(axisLengthPx > 0) || refTicksFit(axisLengthPx, labelAngleDeg, 4, spacing)) {
        return chosen;
    }
    double shortLo = dataMin;
    double shortHi = dataMax;
    if (!shortRulerLimits(dataMin, dataMax, shortLo, shortHi)) {
        return chosen;
    }
    if (!chosen || shortLo != lo || shortHi != hi) {
        lo = shortLo;
        hi = shortHi;
        ticks.clear();
    }
    return true;
}
//=============================================================================
// Decade labels need one and a half times the room of the labels of a linear ruler.
static constexpr double REF_DECADE_SPACING = 1.5;
// Tolerance, in decades, on an end that is on a decade and on a span of one decade.
static constexpr double REF_DECADE_TOL = 1e-9;
//=============================================================================
// Decade ticks of a log ruler for one stride: limits, in decades, with each end pushed to
// the next tick when the rule allows it, and the ticks first * stride ... last * stride.
struct RefDecadeLayout
{
    double lo = 0;
    double hi = 0;
    bool loPushed = false;
    bool hiPushed = false;
    long long first = 0;
    long long last = -1;
};
//=============================================================================
static RefDecadeLayout
refDecadeLayout(double e0, double e1, long long stride, bool pushEnds)
{
    const double span = e1 - e0;
    const double step = static_cast<double>(stride);
    const double q0 = e0 / step;
    const double q1 = e1 / step;
    const long long i0 = static_cast<long long>(std::ceil(q0 - REF_DECADE_TOL));
    const long long i1 = static_cast<long long>(std::floor(q1 + REF_DECADE_TOL));
    const long long k0 = static_cast<long long>(std::floor(q0 + REF_DECADE_TOL));
    const long long k1 = static_cast<long long>(std::ceil(q1 - REF_DECADE_TOL));
    RefDecadeLayout layout;
    layout.lo = e0;
    layout.hi = e1;
    layout.first = i0;
    layout.last = i1;
    if (!pushEnds) {
        return layout;
    }
    // An end goes to the next tick when that pads the data by a quarter of its span at
    // most, counted in decades.
    const double mostPadding = REF_LIMIT_MAX_PADDING * span * (1.0 + 1e-9);
    bool pushLo = i0 != k0 && e0 - static_cast<double>(k0) * step <= mostPadding;
    bool pushHi = i1 != k1 && static_cast<double>(k1) * step - e1 <= mostPadding;
    if (span < 1.0 - REF_DECADE_TOL) {
        // Under one decade an end only goes toward 10^0: [0.1 0.9] opens to [0.1 1],
        // [1 9] keeps its limits.
        pushLo = pushLo && k0 >= 0;
        pushHi = pushHi && k1 <= 0;
    } else if (std::ceil(e0 - REF_DECADE_TOL) == 0. && std::floor(e1 + REF_DECADE_TOL) == 0.) {
        // 10^0 the only decade inside the data: the limits stay on the data.
        pushLo = false;
        pushHi = false;
    }
    if (pushLo) {
        layout.lo = static_cast<double>(k0) * step;
        layout.first = k0;
        layout.loPushed = true;
    }
    if (pushHi) {
        layout.hi = static_cast<double>(k1) * step;
        layout.last = k1;
        layout.hiPushed = true;
    }
    return layout;
}
//=============================================================================
// Finest stride, in decades, whose ticks fit the ruler; false when the ruler takes the
// ticks of a linear ruler instead (less than one decade, and less than two decade ticks).
static bool
refDecadeStride(double e0, double e1, double axisLengthPx, double labelAngleDeg,
    const TickSpacing& spacing, bool pushEnds, long long& stride, RefDecadeLayout& layout)
{
    TickSpacing decadeSpacing = spacing;
    decadeSpacing.flat *= REF_DECADE_SPACING;
    decadeSpacing.upright *= REF_DECADE_SPACING;
    // Ticks of a stride inside the limits of a candidate.
    auto ticksInside = [](long long step, const RefDecadeLayout& candidate) {
        const double width = static_cast<double>(step);
        const long long first
            = static_cast<long long>(std::ceil(candidate.lo / width - REF_DECADE_TOL));
        const long long last
            = static_cast<long long>(std::floor(candidate.hi / width + REF_DECADE_TOL));
        return last - first + 1;
    };
    // One more tick counts for each end off a tick, except with both ends off when the stride
    // five times coarser has no tick on the ruler and the one twice coarser has two.
    auto fits = [&](long long step, bool finest, const RefDecadeLayout& candidate) {
        long long count = candidate.last - candidate.first + 1;
        const bool loOff
            = static_cast<double>(candidate.first * step) > candidate.lo + REF_DECADE_TOL;
        const bool hiOff
            = static_cast<double>(candidate.last * step) < candidate.hi - REF_DECADE_TOL;
        const bool ticksOnly = finest && loOff && hiOff && ticksInside(5 * step, candidate) < 1
            && ticksInside(2 * step, candidate) >= 2;
        if (!ticksOnly) {
            count += (loOff ? 1 : 0) + (hiOff ? 1 : 0);
        }
        return refTicksFit(axisLengthPx, labelAngleDeg, count, decadeSpacing);
    };
    stride = 1;
    layout = refDecadeLayout(e0, e1, 1, pushEnds);
    if (e1 - e0 < 1.0 - REF_DECADE_TOL && layout.last - layout.first + 1 < 2) {
        return false;
    }
    // A stride that fits with an end off its ticks gives way to a coarser one that fits with
    // both ends on ticks: [1 1e5] shows 1 and 1e5 rather than 1, 100 and 1e4.
    auto bothEndsOnTicks = [](long long step, const RefDecadeLayout& candidate) {
        return std::fabs(static_cast<double>(candidate.first * step) - candidate.lo)
            <= REF_DECADE_TOL
            && std::fabs(static_cast<double>(candidate.last * step) - candidate.hi)
            <= REF_DECADE_TOL;
    };
    bool fitted = false;
    long long fittedStride = 1;
    RefDecadeLayout fittedLayout;
    static const long long mantissas[3] = { 1, 2, 5 };
    for (long long scale = 1; scale <= 100000000; scale *= 10) {
        for (long long m : mantissas) {
            const RefDecadeLayout candidate = refDecadeLayout(e0, e1, m * scale, pushEnds);
            const long long n = candidate.last - candidate.first + 1;
            if (n < 1) {
                // no tick of this stride inside: the previous one is kept
                if (fitted) {
                    stride = fittedStride;
                    layout = fittedLayout;
                }
                return true;
            }
            stride = m * scale;
            layout = candidate;
            if (n == 1 || fits(m * scale, m == 1, candidate)) {
                if (bothEndsOnTicks(m * scale, candidate)) {
                    return true;
                }
                if (!fitted) {
                    fitted = true;
                    fittedStride = stride;
                    fittedLayout = layout;
                }
            }
        }
    }
    if (fitted) {
        stride = fittedStride;
        layout = fittedLayout;
    }
    return true;
}
//=============================================================================
// Ticks of the log ruler of a 2D axes, for its limits.
static std::vector<double>
refLogRulerTicks(double lo, double hi, double axisLengthPx, double labelAngleDeg,
    double fontSizePoints, const TickSpacing& spacing)
{
    const double e0 = std::log10(lo);
    const double e1 = std::log10(hi);
    long long stride = 1;
    RefDecadeLayout layout;
    if (!refDecadeStride(e0, e1, axisLengthPx, labelAngleDeg, spacing, false, stride, layout)) {
        // the ticks of a linear ruler; one tick too many is only shown here with a tick
        // on the upper limit
        return refLinearAutoTicks(
            lo, hi, axisLengthPx, labelAngleDeg, 0, fontSizePoints, spacing, false);
    }
    std::vector<double> ticks;
    for (long long k = layout.first; k <= layout.last; ++k) {
        ticks.push_back(std::pow(10.0, static_cast<double>(k * stride)));
    }
    return ticks;
}
//=============================================================================
bool
computeReferenceLogLimits(double dataMin, double dataMax, double axisLengthPx, double labelAngleDeg,
    const TickSpacing& spacing, double& lo, double& hi)
{
    if (!(dataMin > 0) || !(dataMax > dataMin) || !std::isfinite(dataMin) || !std::isfinite(dataMax)
        || !(axisLengthPx > 0)) {
        return false;
    }
    lo = dataMin;
    hi = dataMax;
    long long stride = 1;
    RefDecadeLayout layout;
    if (!refDecadeStride(std::log10(dataMin), std::log10(dataMax), axisLengthPx, labelAngleDeg,
            spacing, true, stride, layout)) {
        return true;
    }
    if (layout.loPushed) {
        lo = std::pow(10.0, layout.lo);
    }
    if (layout.hiPushed) {
        hi = std::pow(10.0, layout.hi);
    }
    return true;
}
//=============================================================================
static std::vector<double>
refLogAutoTicks(double lo, double hi, double axisLengthPx, double labelAngleDeg,
    double fontSizePoints, const TickSpacing& spacing)
{
    if (!(lo > 0) || !(hi > lo) || !std::isfinite(lo) || !std::isfinite(hi)) {
        return {};
    }
    // a ruler of a 3D view takes the ticks of a 2D one
    return refLogRulerTicks(lo, hi, axisLengthPx, labelAngleDeg, fontSizePoints, spacing);
}
//=============================================================================
static long long
floorToMultiple(long long v, long long s)
{
    return (v >= 0) ? (v / s) * s : -(((-v) + s - 1) / s) * s;
}
//=============================================================================
static long long
ceilToMultiple(long long v, long long s)
{
    return (v >= 0) ? ((v + s - 1) / s) * s : -((-v) / s) * s;
}
//=============================================================================
// Outward tick-aligned exponent limits for an automatic log axis whose data
// spans [dataMin, dataMax] (linear, > 0). The enclosing integer decades are
// snapped outward to a {1,2,5}x10^k decade stride chosen from the same
// pixel/font gap model as computeReferenceAutoTicks, so the limit and the ticks
// regenerated from it share one decade grid. A data maximum already on a decade
// keeps the limit tight; only a fractional excess pushes it to the next aligned
// decade.
bool
computeLogAxisAlignedLimits(double dataMin, double dataMax, double axisLengthPx,
    double labelAngleDeg, double fontSizePoints, double& loExponent, double& hiExponent)
{
    if (!(dataMin > 0) || !(dataMax > dataMin) || !std::isfinite(dataMin)
        || !std::isfinite(dataMax)) {
        return false;
    }
    double lmin = std::log10(dataMin);
    double lmax = std::log10(dataMax);
    long long eLo = static_cast<long long>(std::floor(lmin + 1e-9));
    long long eHi = static_cast<long long>(std::ceil(lmax - 1e-9));
    if (eHi <= eLo) {
        eHi = eLo + 1;
    }
    double gap = refTickGap(labelAngleDeg, fontSizePoints > 0 ? fontSizePoints : 10.0);
    int maxCount = std::max(
        2, std::min(REF_TICK_HARD_MAX, static_cast<int>(std::floor(axisLengthPx / gap)) + 1));
    static const long long strideMantissas[3] = { 1, 2, 5 };
    for (long long scale = 1; scale <= 10000000; scale *= 10) {
        for (long long m : strideMantissas) {
            long long s = m * scale;
            long long a0 = floorToMultiple(eLo, s);
            long long a1 = ceilToMultiple(eHi, s);
            long long n = (a1 - a0) / s + 1;
            if (n >= 2 && n <= maxCount) {
                loExponent = static_cast<double>(a0);
                hiExponent = static_cast<double>(a1);
                return true;
            }
        }
    }
    loExponent = static_cast<double>(eLo);
    hiExponent = static_cast<double>(eHi);
    return true;
}
//=============================================================================
// Ticks of an oblique edge of a 3-D box with a locked aspect ratio: the gap turns with the
// edge, the edge keeps three ticks at least and grids not aligned on a limit keep a full step.
static std::vector<double>
refProjectedEdgeAutoTicks(double lo, double hi, double axisLengthPx, double labelAngleDeg,
    int forcedMax, double fontSizePoints)
{
    const bool projectedEdge = true;
    double span = hi - lo;
    if (!std::isfinite(span) || span <= 0) {
        return {};
    }
    if (!(fontSizePoints > 0)) {
        fontSizePoints = 10.0;
    }
    int maxCount;
    // the edge is too short for its minimum count: no extra tick on top of it
    bool atMinimum = false;
    if (forcedMax > 0) {
        maxCount = forcedMax;
    } else {
        double gap = refTickGap(labelAngleDeg, fontSizePoints, projectedEdge);
        double length
            = axisLengthPx + (projectedEdge ? REF_TICK_PROJECTED_PAD_PER_PT * fontSizePoints : 0.0);
        const int byLength = static_cast<int>(std::floor(length / gap)) + 1;
        const int minCount = projectedEdge ? REF_TICK_PROJECTED_MIN_COUNT : 2;
        atMinimum = projectedEdge && byLength < minCount;
        maxCount = std::max(minCount, std::min(REF_TICK_HARD_MAX, byLength));
    }
    RefTickCandidate bothFit, bothOver, bothTwo, loFit, anyFit, anyLoose, coarsestThree;
    int kStart = static_cast<int>(std::floor(std::log10(span))) - 3;
    static const double mantissas[3] = { 1.0, 2.0, 5.0 };
    for (int kk = kStart; kk < kStart + 8; ++kk) {
        for (double m : mantissas) {
            double s = m * std::pow(10.0, kk);
            double q0 = lo / s;
            double q1 = hi / s;
            if (std::fabs(q0) > 4e15 || std::fabs(q1) > 4e15 || stepUnderResolution(lo, hi, s)) {
                continue;
            }
            long long k0 = static_cast<long long>(std::ceil(q0 - refIndexTolerance(q0)));
            long long k1 = static_cast<long long>(std::floor(q1 + refIndexTolerance(q1)));
            long long n = k1 - k0 + 1;
            if (n < 2) {
                continue;
            }
            bool loAl = refAligned(static_cast<double>(k0) * s, lo, s);
            bool hiAl = refAligned(static_cast<double>(k1) * s, hi, s);
            double marginLo = static_cast<double>(k0) * s - lo;
            double marginHi = hi - static_cast<double>(k1) * s;
            const double endMargin
                = projectedEdge ? REF_TICK_PROJECTED_END_MARGIN : REF_TICK_END_MARGIN;
            bool marginOk = n > 5 || std::max(marginLo, marginHi) <= endMargin * s + 1e-12 * s;
            RefTickCandidate cand;
            cand.step = s;
            cand.k0 = k0;
            cand.k1 = k1;
            cand.valid = true;
            if (loAl && hiAl && n >= 3 && n <= maxCount && !bothFit.valid) {
                bothFit = cand;
            }
            if (loAl && hiAl && n == 2 && !bothTwo.valid) {
                bothTwo = cand;
            }
            if (!atMinimum && loAl && hiAl && n == maxCount + 1 && !bothOver.valid) {
                double first = loAl ? lo : static_cast<double>(k0) * s;
                double delta = 0.0;
                for (long long i = 1; i < n; ++i) {
                    delta += s;
                }
                cand.dropLast = ((first + delta) != hi);
                bothOver = cand;
                cand.dropLast = false;
            }
            if (loAl && n <= maxCount && !loFit.valid) {
                loFit = cand;
            }
            // a projected edge shows two ticks only when the grid starts on its lower limit
            const bool enoughTicks = !projectedEdge || n >= 3;
            if (n <= maxCount && marginOk && enoughTicks && !anyFit.valid) {
                anyFit = cand;
            }
            if (n <= maxCount && enoughTicks && !anyLoose.valid) {
                anyLoose = cand;
            }
            if (projectedEdge && n >= 3) {
                // steps grow: the last one is the coarsest grid of three ticks or more
                coarsestThree = cand;
            }
        }
    }
    // A two-tick both-aligned candidate beats a saturated lower-aligned one
    // (n == maxCount): only clearly fitting lower-aligned candidates win.
    if (bothTwo.valid && loFit.valid && (loFit.k1 - loFit.k0 + 1) == maxCount) {
        loFit.valid = false;
    }
    for (const RefTickCandidate* c :
        { &bothFit, &bothOver, &loFit, &bothTwo, &anyFit, &anyLoose, &coarsestThree }) {
        if (c->valid) {
            return refGenerateTicks(lo, hi, *c);
        }
    }
    return {};
}
//=============================================================================
std::vector<double>
computeReferenceAutoTicks(double lo, double hi, double axisLengthPx, double labelAngleDeg,
    bool isLog, int forcedMaxCount, double fontSizePoints, const TickSpacing& spacing,
    bool projectedEdge)
{
    if (isLog) {
        return refLogAutoTicks(lo, hi, axisLengthPx, labelAngleDeg, fontSizePoints, spacing);
    }
    std::vector<double> ticks = refLinearAutoTicks(
        lo, hi, axisLengthPx, labelAngleDeg, forcedMaxCount, fontSizePoints, spacing);
    if (projectedEdge && ticks.size() < static_cast<size_t>(REF_TICK_PROJECTED_MIN_COUNT)) {
        // an edge of a locked 3-D box keeps three ticks at least, as its projection allows
        return refProjectedEdgeAutoTicks(
            lo, hi, axisLengthPx, labelAngleDeg, forcedMaxCount, fontSizePoints);
    }
    return ticks;
}
//=============================================================================
// Decimals of the labels of linear ticks: four at least, one more than the span of the ticks
// needs (a span of 1e-8 takes nine), and no more than fifteen significant digits allow.
static int
tickLabelDecimals(const std::vector<double>& values)
{
    constexpr int LEAST_DECIMALS = 4;
    constexpr int SIGNIFICANT_DIGITS = 15;
    double low = std::numeric_limits<double>::infinity();
    double high = -std::numeric_limits<double>::infinity();
    double largest = 0.0;
    for (double value : values) {
        if (!std::isfinite(value)) {
            continue;
        }
        low = std::min(low, value);
        high = std::max(high, value);
        largest = std::max(largest, std::fabs(value));
    }
    int decimals = LEAST_DECIMALS;
    const double span = high - low;
    if (std::isfinite(span) && span > 0.0) {
        decimals = std::max(decimals, static_cast<int>(std::ceil(-std::log10(span))) + 1);
    }
    if (largest > 0.0) {
        const int leading = static_cast<int>(std::floor(std::log10(largest)));
        decimals = std::min(decimals, std::max(0, SIGNIFICANT_DIGITS - 1 - leading));
    }
    return decimals;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
