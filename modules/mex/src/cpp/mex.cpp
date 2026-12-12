//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cstdarg>
#include <cstdio>
#include <string>
#include <vector>
#include "mex.h"
#include "NelsonPrint.hpp"
#include "characters_encoding.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "Warning.hpp"
//=============================================================================
static std::string currentMexFunctionName;
//=============================================================================
static std::string
formatMexMessage(const char* format, va_list args);
//=============================================================================
int
mexPrintf(const char* format, ...)
{
    if (format == nullptr) {
        return 0;
    }
    va_list ap;
    va_start(ap, format);
    std::string text = formatMexMessage(format, ap);
    va_end(ap);
    std::wstring wstr = Nelson::utf8_to_wstring(text);
    NelsonPrint(wstr.c_str());
    return (int)text.size();
}
//=============================================================================
void
mexErrMsgTxt(const char* error_msg)
{
    Nelson::Error("Nelson:MEX:errMsgTxt", error_msg);
}
//=============================================================================
void
mexErrMsgIdAndTxt(const char* identifier, const char* err_msg, ...)
{
    va_list ap;
    va_start(ap, err_msg);
    std::string text = formatMexMessage(err_msg, ap);
    va_end(ap);
    Nelson::RaiseError(text, identifier);
}
//=============================================================================
void
mexWarnMsgTxt(const char* warn_msg)
{
    Nelson::RaiseWarning("Nelson:mex:warning", warn_msg);
}
//=============================================================================
void
mexWarnMsgIdAndTxt(const char* warningid, const char* warningmsg, ...)
{
    va_list ap;
    va_start(ap, warningmsg);
    std::string text = formatMexMessage(warningmsg, ap);
    va_end(ap);
    Nelson::RaiseWarning(warningid, text);
}
//=============================================================================
static std::string
formatMexMessage(const char* format, va_list args)
{
    if (format == nullptr) {
        return {};
    }
    // The size is measured on a copy: a va_list cannot be read twice.
    va_list measure;
    va_copy(measure, args);
    const int length = vsnprintf(nullptr, 0, format, measure);
    va_end(measure);
    if (length <= 0) {
        return {};
    }
    std::vector<char> buffer(static_cast<size_t>(length) + 1);
    vsnprintf(buffer.data(), buffer.size(), format, args);
    return std::string(buffer.data(), static_cast<size_t>(length));
}
//=============================================================================
