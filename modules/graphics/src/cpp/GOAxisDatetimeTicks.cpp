//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include "GOAxisDatetimeTicks.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static constexpr double SECONDS_PER_DAY = 86400.;
static constexpr double DAYS_PER_MONTH = 30.436875;
static constexpr double DAYS_PER_YEAR = 365.2425;
// serial day number of 1970-01-01
static constexpr double SERIAL_DAY_EPOCH = 719529.;
//=============================================================================
struct CivilTime
{
    long long year;
    int month;
    int day;
    int hour;
    int minute;
    int second;
    // fraction of the second, in [0, 1)
    double fraction;
    // 0 for Sunday
    int weekday;
};
//=============================================================================
static long long
daysFromCivil(long long year, int month, int day);
static void
civilFromDays(long long days, long long& year, int& month, int& day);
static CivilTime
civilTime(double serialDays);
static double
floorToStep(double value, double step);
//=============================================================================
double
DatetimeTickStep::days() const
{
    switch (unit) {
    case SECOND:
        return count / SECONDS_PER_DAY;
    case MINUTE:
        return count / 1440.;
    case HOUR:
        return count / 24.;
    case DAY:
        return count;
    case MONTH:
        return count * DAYS_PER_MONTH;
    case YEAR:
    default:
        return count * DAYS_PER_YEAR;
    }
}
//=============================================================================
const std::vector<DatetimeBaseStep>&
datetimeBaseSteps()
{
    static const std::vector<DatetimeBaseStep> steps = [] {
        std::vector<DatetimeBaseStep> list;
        for (double count : { 0.001, 0.002, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.5 }) {
            // limits stay on the data
            list.push_back({ { DatetimeTickStep::SECOND, count }, 10.,
                10. * (1. + 1e-6) * count / SECONDS_PER_DAY, false });
        }
        const struct
        {
            DatetimeTickStep::Unit unit;
            double count;
            double maxCount;
        } fixedSteps[]
            = { { DatetimeTickStep::SECOND, 1., 9. }, { DatetimeTickStep::SECOND, 2., 14. },
                  { DatetimeTickStep::SECOND, 10., 5. }, { DatetimeTickStep::SECOND, 15., 7. },
                  { DatetimeTickStep::SECOND, 30., 9. }, { DatetimeTickStep::MINUTE, 1., 9. },
                  { DatetimeTickStep::MINUTE, 2., 14. }, { DatetimeTickStep::MINUTE, 10., 5. },
                  { DatetimeTickStep::MINUTE, 15., 7. }, { DatetimeTickStep::MINUTE, 30., 11. },
                  { DatetimeTickStep::HOUR, 1., 11. }, { DatetimeTickStep::HOUR, 2., 11. },
                  { DatetimeTickStep::HOUR, 6., 7. }, { DatetimeTickStep::HOUR, 12., 11. },
                  { DatetimeTickStep::DAY, 1., 12. }, { DatetimeTickStep::DAY, 3., 10. },
                  { DatetimeTickStep::DAY, 7., 8. }, { DatetimeTickStep::DAY, 14., 6. } };
        for (const auto& fixed : fixedSteps) {
            const DatetimeTickStep step { fixed.unit, fixed.count };
            // limits reach out to the ticks up to one interval past the steps' own span,
            // up to the longest one, two and three months for 3, 7 and 14 days
            double snapSpan = (fixed.maxCount + 1.) * step.days();
            if (fixed.unit == DatetimeTickStep::DAY && fixed.count > 1.) {
                snapSpan = fixed.count == 3. ? 31. : (fixed.count == 7. ? 62. : 92.);
            }
            list.push_back({ step, fixed.maxCount, snapSpan, true });
        }
        // calendar steps count months: eleven months of months, two years of quarters,
        // five years of half years, ten steps and a year of years; limits reach out to
        // their ticks up to twelve, 24 and 60 months of 30.5 days
        list.push_back({ { DatetimeTickStep::MONTH, 1. }, 11., 12. * 30.5, true });
        list.push_back({ { DatetimeTickStep::MONTH, 3. }, 24., 24. * 30.5, true });
        list.push_back({ { DatetimeTickStep::MONTH, 6. }, 60., 60. * 30.5, false });
        for (double power = 1.; power <= 1e6; power *= 10.) {
            for (double factor : { 1., 2., 5. }) {
                const double years = factor * power;
                // limits stay on the data
                list.push_back({ { DatetimeTickStep::YEAR, years }, (10. * years + 1.) * 12.,
                    (10. * years + 1.) * DAYS_PER_YEAR, false });
            }
        }
        return list;
    }();
    return steps;
}
//=============================================================================
bool
datetimeStepCovers(const DatetimeBaseStep& base, double low, double high)
{
    const DatetimeTickStep& step = base.step;
    if (step.unit != DatetimeTickStep::MONTH && step.unit != DatetimeTickStep::YEAR) {
        // a serial day number holds about ten microseconds
        return (high - low) / step.days() <= base.maxCount + 1e-3;
    }
    // the same day and time of day, maxCount calendar months after low
    const CivilTime start = civilTime(low);
    const long long months
        = start.year * 12 + (start.month - 1) + static_cast<long long>(base.maxCount);
    const long long year = months >= 0 ? months / 12 : -((-months + 11) / 12);
    const int month = static_cast<int>(months - year * 12) + 1;
    if (year > 200000 || year < -200000) {
        return true;
    }
    const double limit = datetimeSerialDay(static_cast<int>(year), month, 1) + (start.day - 1)
        + (low - std::floor(low));
    return high <= limit + 1e-6;
}
//=============================================================================
size_t
datetimeBaseStepIndex(double low, double high)
{
    const std::vector<DatetimeBaseStep>& bases = datetimeBaseSteps();
    size_t index = 0;
    while (index + 1 < bases.size() && !datetimeStepCovers(bases[index], low, high)) {
        ++index;
    }
    return index;
}
//=============================================================================
void
datetimeSnapLimits(double& low, double& high)
{
    if (!std::isfinite(low) || !std::isfinite(high) || !(high > low)) {
        return;
    }
    const std::vector<DatetimeBaseStep>& bases = datetimeBaseSteps();
    const double span = high - low;
    size_t index = 0;
    while (index + 1 < bases.size() && !(span < bases[index].snapSpanDays - 1e-9)) {
        ++index;
    }
    const DatetimeTickStep step = bases[index].step;
    if (!datetimeStepSnapsLimits(step)) {
        return;
    }
    // day steps count from the day the data starts in
    const double stepDays = step.days();
    const double tolerance = span * 1e-9;
    const double origin = std::floor(low);
    const std::vector<double> around
        = datetimeTicksForStep(step, origin - 1.5 * stepDays, high + 1.5 * stepDays, origin);
    double snappedLow = low;
    double snappedHigh = high;
    for (double value : around) {
        if (value <= low + tolerance) {
            snappedLow = value;
        }
    }
    for (auto it = around.rbegin(); it != around.rend(); ++it) {
        if (*it >= high - tolerance) {
            snappedHigh = *it;
        }
    }
    low = snappedLow;
    high = snappedHigh;
}
//=============================================================================
DatetimeTickStep
datetimeDoubledStep(const DatetimeTickStep& step)
{
    if (step.unit == DatetimeTickStep::SECOND && step.count == 30.) {
        return { DatetimeTickStep::MINUTE, 1. };
    }
    if (step.unit == DatetimeTickStep::MINUTE && step.count == 30.) {
        return { DatetimeTickStep::HOUR, 1. };
    }
    if (step.unit == DatetimeTickStep::HOUR && step.count == 12.) {
        return { DatetimeTickStep::DAY, 1. };
    }
    return { step.unit, 2. * step.count };
}
//=============================================================================
bool
datetimeStepSnapsLimits(const DatetimeTickStep& step)
{
    return !(step.unit == DatetimeTickStep::YEAR
        || (step.unit == DatetimeTickStep::SECOND && step.count < 1.));
}
//=============================================================================
std::vector<double>
datetimeTicksForStep(const DatetimeTickStep& step, double low, double high, double dayOrigin)
{
    std::vector<double> ticks;
    if (!std::isfinite(low) || !std::isfinite(high) || !(high > low)) {
        return ticks;
    }
    constexpr size_t MAX_TICKS = 1000;
    const double tolerance = (high - low) * 1e-9;
    if (step.unit == DatetimeTickStep::MONTH || step.unit == DatetimeTickStep::YEAR) {
        // months counted from January of year 0, years from year 0
        const CivilTime start = civilTime(low);
        const long long months = step.unit == DatetimeTickStep::MONTH
            ? static_cast<long long>(step.count)
            : static_cast<long long>(step.count) * 12;
        long long index = start.year * 12 + (start.month - 1);
        index -= ((index % months) + months) % months;
        for (; ticks.size() < MAX_TICKS; index += months) {
            const long long year = index >= 0 ? index / 12 : -((-index + 11) / 12);
            const int month = static_cast<int>(index - year * 12) + 1;
            const double value = datetimeSerialDay(static_cast<int>(year), month, 1);
            if (value > high + tolerance) {
                break;
            }
            if (value >= low - tolerance) {
                ticks.push_back(value);
            }
        }
        return ticks;
    }
    if (step.unit == DatetimeTickStep::DAY) {
        const double origin = std::isfinite(dayOrigin) ? std::floor(dayOrigin) : std::floor(low);
        double value = origin + step.count * std::floor((low - origin) / step.count);
        for (; value <= high + tolerance && ticks.size() < MAX_TICKS; value += step.count) {
            if (value >= low - tolerance) {
                ticks.push_back(value);
            }
        }
        return ticks;
    }
    // a fixed length in seconds, counted from midnight
    const double stepDays = step.days();
    const double midnight = std::floor(low);
    const double firstIndex = std::round(floorToStep(low - midnight, stepDays) / stepDays);
    for (long long k = 0; ticks.size() < MAX_TICKS; ++k) {
        const double value = midnight + (firstIndex + static_cast<double>(k)) * stepDays;
        if (value > high + tolerance) {
            break;
        }
        if (value >= low - tolerance) {
            ticks.push_back(value);
        }
    }
    return ticks;
}
//=============================================================================
std::wstring
datetimeAutoFormat(const DatetimeTickStep& step, double spanDays, bool crossesYear)
{
    switch (step.unit) {
    case DatetimeTickStep::SECOND:
        // a fraction of three digits down to hundredths, four for thousandths
        if (step.count < 0.01) {
            return L"HH:mm:ss.SSSS";
        }
        return step.count < 1. ? L"HH:mm:ss.SSS" : L"HH:mm:ss";
    case DatetimeTickStep::MINUTE:
        return L"HH:mm";
    case DatetimeTickStep::HOUR:
        return spanDays <= 1. + 1e-9 ? L"HH:mm" : L"MMM dd, HH:mm";
    case DatetimeTickStep::DAY:
        return crossesYear ? L"MMM dd, u" : L"MMM dd";
    case DatetimeTickStep::MONTH:
        return spanDays <= 366. ? L"MMM" : L"MMM u";
    case DatetimeTickStep::YEAR:
    default:
        return L"u";
    }
}
//=============================================================================
namespace {
    struct FormatFields
    {
        bool year = false;
        bool month = false;
        bool day = false;
        bool otherDate = false;
        bool hour = false;
        bool minute = false;
        bool second = false;
    };
}
//=============================================================================
// The fields a datetime format shows, quoted text left out.
static FormatFields
datetimeFormatFields(const std::wstring& format)
{
    FormatFields fields;
    bool quoted = false;
    for (wchar_t c : format) {
        if (c == L'\'') {
            quoted = !quoted;
            continue;
        }
        if (quoted) {
            continue;
        }
        switch (c) {
        case L'y':
        case L'u':
            fields.year = true;
            break;
        case L'M':
        case L'L':
            fields.month = true;
            break;
        case L'd':
            fields.day = true;
            break;
        case L'D':
        case L'e':
        case L'E':
        case L'Q':
        case L'q':
        case L'w':
        case L'W':
        case L'G':
            fields.otherDate = true;
            break;
        case L'H':
        case L'h':
        case L'k':
        case L'K':
            fields.hour = true;
            break;
        case L'm':
            fields.minute = true;
            break;
        case L's':
        case L'S':
            fields.second = true;
            break;
        default:
            break;
        }
    }
    return fields;
}
//=============================================================================
std::wstring
datetimeDataTickFormat(const std::wstring& dataFormat, const std::wstring& autoFormat)
{
    if (dataFormat.empty()) {
        return autoFormat;
    }
    const FormatFields data = datetimeFormatFields(dataFormat);
    const FormatFields ticks = datetimeFormatFields(autoFormat);
    const bool dataDate = data.year || data.month || data.day || data.otherDate;
    const bool dataTime = data.hour || data.minute || data.second;
    const bool ticksDate = ticks.year || ticks.month || ticks.day;
    const bool ticksTime = ticks.hour || ticks.minute || ticks.second;
    bool suits = false;
    if (ticksTime && !ticksDate) {
        suits
            = data.hour && !dataDate && data.second == ticks.second && data.minute == ticks.minute;
    } else if (ticksDate && !ticksTime && !ticks.year) {
        suits = !dataTime && !data.year && data.month && data.day == ticks.day;
    } else if (ticks.year && !ticks.month && !ticks.day && !ticksTime) {
        suits = data.year && !data.month && !data.day && !data.otherDate && !dataTime;
    }
    return suits ? dataFormat : autoFormat;
}
//=============================================================================
std::wstring
datetimeAutoSecondaryFormat(const DatetimeTickStep& step, double spanDays, bool crossesYear)
{
    switch (step.unit) {
    case DatetimeTickStep::SECOND:
    case DatetimeTickStep::MINUTE:
        return L"MMM dd, u";
    case DatetimeTickStep::HOUR:
        return spanDays <= 1. + 1e-9 ? L"MMM dd, u" : L"u";
    case DatetimeTickStep::DAY:
        return crossesYear ? L"" : L"u";
    case DatetimeTickStep::MONTH:
        return spanDays <= 366. ? L"u" : L"";
    case DatetimeTickStep::YEAR:
    default:
        return L"";
    }
}
//=============================================================================
bool
datetimeCrossesYear(double low, double high)
{
    if (!std::isfinite(low) || !std::isfinite(high)) {
        return false;
    }
    return civilTime(low).year != civilTime(high).year;
}
//=============================================================================
std::wstring
formatDatetimeText(double serialDays, const std::wstring& format)
{
    if (!std::isfinite(serialDays)) {
        return L"NaT";
    }
    static const wchar_t* const monthNames[12] = { L"January", L"February", L"March", L"April",
        L"May", L"June", L"July", L"August", L"September", L"October", L"November", L"December" };
    static const wchar_t* const dayNames[7]
        = { L"Sunday", L"Monday", L"Tuesday", L"Wednesday", L"Thursday", L"Friday", L"Saturday" };
    const CivilTime t = civilTime(serialDays);
    auto padded = [](long long value, size_t width) {
        std::wstring text = std::to_wstring(value < 0 ? -value : value);
        while (text.size() < width) {
            text.insert(text.begin(), L'0');
        }
        return value < 0 ? L"-" + text : text;
    };
    std::wstring text;
    size_t i = 0;
    while (i < format.size()) {
        const wchar_t c = format[i];
        if (c == L'\'') {
            size_t end = format.find(L'\'', i + 1);
            if (end == std::wstring::npos) {
                end = format.size();
            }
            text += format.substr(i + 1, end - i - 1);
            i = end + 1;
            continue;
        }
        size_t run = 1;
        while (i + run < format.size() && format[i + run] == c) {
            ++run;
        }
        switch (c) {
        case L'u':
        case L'y':
            text += run == 2 ? padded(((t.year % 100) + 100) % 100, 2)
                             : padded(t.year, std::max<size_t>(run, 1));
            break;
        case L'M':
            if (run >= 4) {
                text += monthNames[t.month - 1];
            } else if (run == 3) {
                text += std::wstring(monthNames[t.month - 1]).substr(0, 3);
            } else {
                text += padded(t.month, run);
            }
            break;
        case L'd':
            text += padded(t.day, run);
            break;
        case L'e':
        case L'E':
            text += run >= 4 ? std::wstring(dayNames[t.weekday])
                             : std::wstring(dayNames[t.weekday]).substr(0, 3);
            break;
        case L'H':
            text += padded(t.hour, run);
            break;
        case L'h':
            text += padded(t.hour % 12 == 0 ? 12 : t.hour % 12, run);
            break;
        case L'm':
            text += padded(t.minute, run);
            break;
        case L's':
            text += padded(t.second, run);
            break;
        case L'S': {
            const double scaled = std::floor(t.fraction * std::pow(10., static_cast<double>(run)));
            text += padded(static_cast<long long>(scaled), run);
        } break;
        case L'a':
            text += t.hour < 12 ? L"AM" : L"PM";
            break;
        default:
            text += std::wstring(run, c);
            break;
        }
        i += run;
    }
    return text;
}
//=============================================================================
double
datetimeSerialDay(int year, int month, int day)
{
    return static_cast<double>(daysFromCivil(year, month, day)) + SERIAL_DAY_EPOCH;
}
//=============================================================================
static long long
daysFromCivil(long long year, int month, int day)
{
    // days since 1970-01-01 of a proleptic Gregorian date
    year -= month <= 2 ? 1 : 0;
    const long long era = (year >= 0 ? year : year - 399) / 400;
    const long long yearOfEra = year - era * 400;
    const long long dayOfYear = (153 * (month + (month > 2 ? -3 : 9)) + 2) / 5 + day - 1;
    const long long dayOfEra = yearOfEra * 365 + yearOfEra / 4 - yearOfEra / 100 + dayOfYear;
    return era * 146097 + dayOfEra - 719468;
}
//=============================================================================
static void
civilFromDays(long long days, long long& year, int& month, int& day)
{
    days += 719468;
    const long long era = (days >= 0 ? days : days - 146096) / 146097;
    const long long dayOfEra = days - era * 146097;
    const long long yearOfEra
        = (dayOfEra - dayOfEra / 1460 + dayOfEra / 36524 - dayOfEra / 146096) / 365;
    const long long dayOfYear = dayOfEra - (365 * yearOfEra + yearOfEra / 4 - yearOfEra / 100);
    const long long monthIndex = (5 * dayOfYear + 2) / 153;
    day = static_cast<int>(dayOfYear - (153 * monthIndex + 2) / 5 + 1);
    month = static_cast<int>(monthIndex < 10 ? monthIndex + 3 : monthIndex - 9);
    year = yearOfEra + era * 400 + (month <= 2 ? 1 : 0);
}
//=============================================================================
static CivilTime
civilTime(double serialDays)
{
    CivilTime t {};
    // the time of day rounded to the millisecond (a serial day number holds about ten
    // millisseconds), so that a tick on a boundary does not read a second early
    const double dayMillis = SECONDS_PER_DAY * 1e3;
    double days = std::floor(serialDays);
    double millis = std::round((serialDays - days) * dayMillis);
    if (millis >= dayMillis) {
        days += 1.;
        millis -= dayMillis;
    }
    days -= SERIAL_DAY_EPOCH;
    civilFromDays(static_cast<long long>(days), t.year, t.month, t.day);
    const long long seconds = static_cast<long long>(std::floor(millis / 1e3));
    t.fraction = (millis - static_cast<double>(seconds) * 1e3) / 1e3;
    t.hour = static_cast<int>(seconds / 3600);
    t.minute = static_cast<int>((seconds / 60) % 60);
    t.second = static_cast<int>(seconds % 60);
    const long long weekday = (static_cast<long long>(days) + 4) % 7;
    t.weekday = static_cast<int>(weekday < 0 ? weekday + 7 : weekday);
    return t;
}
//=============================================================================
static double
floorToStep(double value, double step)
{
    // a value a hair below a multiple of the step counts as that multiple
    const double ratio = value / step;
    const double nearest = std::round(ratio);
    if (std::fabs(ratio - nearest) < 1e-7) {
        return nearest * step;
    }
    return std::floor(ratio) * step;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
