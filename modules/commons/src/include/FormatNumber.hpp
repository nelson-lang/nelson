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
#include <cctype>
#include <cmath>
#include <string>
#ifndef FMT_HEADER_ONLY
#define FMT_HEADER_ONLY
#endif
#include <fmt/printf.h>
//=============================================================================
namespace Nelson {
//=============================================================================
// Formats one number with a user format: flags, width, precision and one of
// diuxXofFeEgG. Returns false for any other format. "%%" is a percent sign.
inline bool
formatNumberWithUserFormat(const std::string& format, double value, std::string& out)
{
    const std::string flags = "-+ #0";
    const std::string lengthModifiers = "hl";
    const std::string conversions = "diuxXofFeEgG";
    // Width and precision are limited to keep the output small
    const size_t maxDigits = 3;
    auto isDigit = [](char c) { return std::isdigit(static_cast<unsigned char>(c)) != 0; };

    std::string checked;
    size_t conversionAt = std::string::npos;
    for (size_t i = 0; i < format.size(); ++i) {
        if (format[i] != '%') {
            checked.push_back(format[i]);
            continue;
        }
        if (i + 1 < format.size() && format[i + 1] == '%') {
            checked.append("%%");
            ++i;
            continue;
        }
        if (conversionAt != std::string::npos) {
            return false;
        }
        size_t j = i + 1;
        while (j < format.size() && flags.find(format[j]) != std::string::npos) {
            ++j;
        }
        size_t start = j;
        while (j < format.size() && isDigit(format[j])) {
            ++j;
        }
        if (j - start > maxDigits) {
            return false;
        }
        if (j < format.size() && format[j] == '.') {
            start = ++j;
            while (j < format.size() && isDigit(format[j])) {
                ++j;
            }
            if (j - start > maxDigits) {
                return false;
            }
        }
        checked.append(format, i, j - i);
        // Length modifiers are dropped: the argument type is chosen below
        while (j < format.size() && lengthModifiers.find(format[j]) != std::string::npos) {
            ++j;
        }
        if (j >= format.size() || conversions.find(format[j]) == std::string::npos) {
            return false;
        }
        conversionAt = checked.size();
        checked.push_back(format[j]);
        i = j;
    }
    if (conversionAt == std::string::npos) {
        return false;
    }
    const char conversion = checked[conversionAt];
    const bool isUnsigned
        = conversion == 'u' || conversion == 'x' || conversion == 'X' || conversion == 'o';
    if (conversion == 'd' || conversion == 'i' || isUnsigned) {
        const long long iv
            = std::isfinite(value) ? static_cast<long long>(std::llround(value)) : 0LL;
        // A negative value has no unsigned form: print it as a signed integer
        if (isUnsigned && iv < 0) {
            checked[conversionAt] = 'd';
        }
        checked.insert(conversionAt, "ll");
        if (isUnsigned && iv >= 0) {
            out = fmt::sprintf(checked, static_cast<unsigned long long>(iv));
        } else {
            out = fmt::sprintf(checked, iv);
        }
    } else {
        out = fmt::sprintf(checked, value);
    }
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
