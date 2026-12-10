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
#include <string>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
// A datetime ruler keeps serial day numbers (day 1 is January 1 of year 0): its
// ticks fall on calendar boundaries, a whole number of seconds, minutes, hours,
// days, months or years apart.
struct DatetimeTickStep
{
    enum Unit
    {
        SECOND,
        MINUTE,
        HOUR,
        DAY,
        MONTH,
        YEAR
    };
    Unit unit;
    double count;
    // length of the step in days, months and years taken at their mean length
    double
    days() const;
};
//=============================================================================
// A step a datetime ruler takes on its own, finest first: the most intervals of a
// fixed step, or calendar months of a month or year step, it may span, the span in
// days under which automatic limits reach out to its ticks, and whether it may give
// way to twice its length when its labels would overlap.
struct DatetimeBaseStep
{
    DatetimeTickStep step;
    double maxCount;
    double snapSpanDays;
    bool doubles;
};
const std::vector<DatetimeBaseStep>&
datetimeBaseSteps();
//=============================================================================
// True when [low, high] stays within the span a base step may cover.
bool
datetimeStepCovers(const DatetimeBaseStep& base, double low, double high);
//=============================================================================
// Index in datetimeBaseSteps() of the finest base step covering [low, high].
size_t
datetimeBaseStepIndex(double low, double high);
//=============================================================================
// Automatic limits reach out to the ticks around [low, high] of the finest base step
// whose snap span exceeds it, unless that step is under a second or a year or more.
void
datetimeSnapLimits(double& low, double& high);
//=============================================================================
// Twice a step: 30 seconds give a minute, 30 minutes an hour, 12 hours a day.
DatetimeTickStep
datetimeDoubledStep(const DatetimeTickStep& step);
//=============================================================================
// False for the steps (under a second, a year or more) whose automatic limits stay
// on the data instead of reaching out to the ticks around it.
bool
datetimeStepSnapsLimits(const DatetimeTickStep& step);
//=============================================================================
// The ticks of a step within [low, high], in serial days: day steps count from the day
// dayOrigin, shorter steps from midnight, month and year steps from year 0.
std::vector<double>
datetimeTicksForStep(const DatetimeTickStep& step, double low, double high, double dayOrigin);
//=============================================================================
// Format of the tick labels, and of the date written once beside them, that a step
// over a span of days calls for; day labels carry the year when the span crosses one.
std::wstring
datetimeAutoFormat(const DatetimeTickStep& step, double spanDays, bool crossesYear = false);
// The display format of the data in place of the automatic tick label format when it
// shows the same fields without the date written beside the labels: a day and month
// for day ticks, a time of day at the same precision for time ticks, a year for year
// ticks.
std::wstring
datetimeDataTickFormat(const std::wstring& dataFormat, const std::wstring& autoFormat);
std::wstring
datetimeAutoSecondaryFormat(
    const DatetimeTickStep& step, double spanDays, bool crossesYear = false);
//=============================================================================
// Whether serial days low and high fall in different years.
bool
datetimeCrossesYear(double low, double high);
//=============================================================================
// Text of a serial day number in a date format of letter fields: u, uuuu, yyyy, yy
// (year), MMMM, MMM, MM, M (month), dd, d (day), eeee, eee (weekday), HH, H, hh, h
// (hour), mm, m (minute), ss, s (second), S... (fraction of a second), a (AM or PM);
// text between single quotes is copied.
std::wstring
formatDatetimeText(double serialDays, const std::wstring& format);
//=============================================================================
// Serial day number of a civil date.
double
datetimeSerialDay(int year, int month, int day);
//=============================================================================
} // namespace Nelson
//=============================================================================
