//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _CRT_SECURE_NO_WARNINGS
#include "SimEngineTypes.hpp"
#include "SimEngineStrings.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include <algorithm>
#include <cctype>
#include <cerrno>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <limits>
#include <string>
#include <vector>
#include "string_blocks.hpp"
//=============================================================================
// String blocks. A string signal element is an interned id (SimEngineStrings);
// every handler works on scalar signals.
//
//   stringConstant    : 0 -> 1, the String parameter.
//   stringCompare     : 2 strings -> boolean (1 when equal). CaseSensitive
//                       (default true); NumCharacters > 0 compares only the
//                       first N characters.
//   stringConcatenate : Inputs (default 2) strings -> their concatenation.
//   stringLength      : string -> int32 number of characters (bytes).
//   toString          : number -> string, Format (default "%g").
//   stringToDouble    : string -> double (NaN when the text is not a number).
//=============================================================================
namespace Nelson {
namespace NFlow {
    //=============================================================================
    namespace {
        //=============================================================================
        void
        failBlock(SimCtx& ctx, const Block& b, const std::string& code, const std::string& msg)
        {
            if (!ctx.diag) {
                return;
            }
            SimDiagnostic d;
            d.code = code;
            d.blockId = b.id;
            d.message = msg;
            d.time = ctx.t;
            d.fatal = true;
            ctx.diag->fail(d);
        }
        //=============================================================================
        // Connected inputs [first, last) must carry string signals.
        bool
        checkStringInputs(SimCtx& ctx, const Block& b, int first, int last)
        {
            for (int p = first; p < last; ++p) {
                SigView u = getInputSig(ctx, b.nid, p);
                if (u.width > 0 && !sigTypeIsString(u.type)) {
                    failBlock(ctx, b, "string_input_type",
                        "block '" + b.id + "' (" + b.type + "): input " + std::to_string(p + 1)
                            + " needs a string signal, not " + sigTypeName(u.type));
                    return false;
                }
            }
            return true;
        }
        //=============================================================================
        std::string
        inputText(SimCtx& ctx, const Block& b, int port)
        {
            SigView u = getInputSig(ctx, b.nid, port);
            if (u.width <= 0) {
                return std::string();
            }
            return stringOf(sigAt(u, 0));
        }
        //=============================================================================
        std::string
        lowerText(std::string s)
        {
            std::transform(s.begin(), s.end(), s.begin(),
                [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
            return s;
        }
        //=============================================================================
        bool
        emitScalar(SimCtx& ctx, const Block& b, double v)
        {
            return emitElementwise(ctx, b.nid, [&](int) { return v; });
        }
        //=============================================================================
        bool
        paramFlag(const Block& b, const char* key, bool fallback)
        {
            const auto& params = asJson(b.params);
            if (!params.contains(key)) {
                return fallback;
            }
            const auto& v = params[key];
            if (v.is_boolean()) {
                return v.get<bool>();
            }
            if (v.is_number()) {
                return v.get<double>() != 0.0;
            }
            if (v.is_string()) {
                const std::string s = lowerText(v.get<std::string>());
                if (s == "on" || s == "true" || s == "1") {
                    return true;
                }
                if (s == "off" || s == "false" || s == "0") {
                    return false;
                }
            }
            return fallback;
        }
        //=============================================================================
    } // namespace
    //=============================================================================
    bool
    formatNumber(const std::string& format, double value, std::string& out)
    {
        // Exactly one conversion; "%%" is a literal percent sign.
        size_t convAt = std::string::npos;
        char conv = 0;
        for (size_t i = 0; i < format.size(); ++i) {
            if (format[i] != '%') {
                continue;
            }
            if (i + 1 < format.size() && format[i + 1] == '%') {
                ++i;
                continue;
            }
            if (convAt != std::string::npos) {
                return false;
            }
            size_t j = i + 1;
            while (j < format.size() && std::string("-+ #0").find(format[j]) != std::string::npos) {
                ++j;
            }
            while (j < format.size() && std::isdigit(static_cast<unsigned char>(format[j]))) {
                ++j;
            }
            if (j < format.size() && format[j] == '.') {
                ++j;
                while (j < format.size() && std::isdigit(static_cast<unsigned char>(format[j]))) {
                    ++j;
                }
            }
            if (j >= format.size()
                || std::string("diuxXofFeEgG").find(format[j]) == std::string::npos) {
                return false;
            }
            convAt = i;
            conv = format[j];
            i = j;
        }
        if (convAt == std::string::npos) {
            return false;
        }
        // Two-pass formatting: measure, then write.
        auto print = [&](const std::string& f, auto arg) -> bool {
            const int len = std::snprintf(nullptr, 0, f.c_str(), arg);
            if (len < 0) {
                return false;
            }
            std::vector<char> buf(static_cast<size_t>(len) + 1);
            std::snprintf(buf.data(), buf.size(), f.c_str(), arg);
            out.assign(buf.data(), static_cast<size_t>(len));
            return true;
        };
        if (conv == 'd' || conv == 'i') {
            const long long iv
                = std::isfinite(value) ? static_cast<long long>(std::llround(value)) : 0LL;
            std::string f = format;
            f.insert(f.find(conv, convAt), "ll");
            return print(f, iv);
        }
        if (conv == 'u' || conv == 'x' || conv == 'X' || conv == 'o') {
            const unsigned long long uv = (std::isfinite(value) && value > 0.0)
                ? static_cast<unsigned long long>(std::llround(value))
                : 0ULL;
            std::string f = format;
            f.insert(f.find(conv, convAt), "ll");
            return print(f, uv);
        }
        return print(format, value);
    }
    //=============================================================================
    bool
    handleStringConstant(SimCtx& ctx, const Block& b, Phase phase)
    {
        if (phase != Phase::OUTPUT) {
            return false;
        }
        nflow::BlockDescriptor bd(b, ctx.variables);
        std::string text = bd.paramStr("String", "");
        // A quoted literal ("abc" or 'abc') stands for its content.
        if (text.size() >= 2
            && ((text.front() == '"' && text.back() == '"')
                || (text.front() == '\'' && text.back() == '\''))) {
            text = text.substr(1, text.size() - 2);
        }
        setOutput(ctx, b.nid, internString(text));
        return false;
    }
    //=============================================================================
    bool
    handleStringCompare(SimCtx& ctx, const Block& b, Phase phase)
    {
        if (phase == Phase::INIT) {
            checkStringInputs(ctx, b, 0, b.inputs);
            return false;
        }
        if (phase != Phase::ALGEBRAIC) {
            return false;
        }
        std::string a = inputText(ctx, b, 0);
        std::string c = inputText(ctx, b, 1);
        if (!paramFlag(b, "CaseSensitive", true)) {
            a = lowerText(a);
            c = lowerText(c);
        }
        nflow::BlockDescriptor bd(b, ctx.variables);
        const double nChars = bd.paramDouble("NumCharacters", 0.0);
        bool equal;
        if (nChars >= 1.0) {
            const size_t n = static_cast<size_t>(nChars);
            equal = a.substr(0, n) == c.substr(0, n);
        } else {
            equal = (a == c);
        }
        return emitScalar(ctx, b, equal ? 1.0 : 0.0);
    }
    //=============================================================================
    bool
    handleStringConcatenate(SimCtx& ctx, const Block& b, Phase phase)
    {
        if (phase == Phase::INIT) {
            checkStringInputs(ctx, b, 0, b.inputs);
            return false;
        }
        if (phase != Phase::ALGEBRAIC) {
            return false;
        }
        std::string text;
        for (int p = 0; p < b.inputs; ++p) {
            text += inputText(ctx, b, p);
        }
        return emitScalar(ctx, b, internString(text));
    }
    //=============================================================================
    bool
    handleStringLength(SimCtx& ctx, const Block& b, Phase phase)
    {
        if (phase == Phase::INIT) {
            checkStringInputs(ctx, b, 0, b.inputs);
            return false;
        }
        if (phase != Phase::ALGEBRAIC) {
            return false;
        }
        return emitScalar(ctx, b, static_cast<double>(inputText(ctx, b, 0).size()));
    }
    //=============================================================================
    bool
    handleToString(SimCtx& ctx, const Block& b, Phase phase)
    {
        nflow::BlockDescriptor bd(b, ctx.variables);
        const std::string format = bd.paramStr("Format", "%g");
        if (phase == Phase::INIT) {
            std::string probe;
            if (!formatNumber(format, 0.0, probe)) {
                failBlock(ctx, b, "string_format",
                    "block '" + b.id + "' (toString): Format '" + format
                        + "' must hold exactly one numeric conversion (for example %g or %.3f)");
            }
            return false;
        }
        if (phase != Phase::ALGEBRAIC) {
            return false;
        }
        SigView u = getInputSig(ctx, b.nid, 0);
        const double v = (u.width > 0) ? sigAt(u, 0) : 0.0;
        std::string text;
        if (u.type == SigType::Boolean) {
            text = (v != 0.0) ? "true" : "false";
        } else if (!formatNumber(format, v, text)) {
            text.clear();
        }
        return emitScalar(ctx, b, internString(text));
    }
    //=============================================================================
    bool
    handleStringToDouble(SimCtx& ctx, const Block& b, Phase phase)
    {
        if (phase == Phase::INIT) {
            checkStringInputs(ctx, b, 0, b.inputs);
            return false;
        }
        if (phase != Phase::ALGEBRAIC) {
            return false;
        }
        const std::string text = inputText(ctx, b, 0);
        size_t first = 0;
        size_t last = text.size();
        while (first < last && std::isspace(static_cast<unsigned char>(text[first]))) {
            ++first;
        }
        while (last > first && std::isspace(static_cast<unsigned char>(text[last - 1]))) {
            --last;
        }
        double v = std::numeric_limits<double>::quiet_NaN();
        if (last > first) {
            const std::string t = text.substr(first, last - first);
            const std::string lt = lowerText(t);
            if (lt == "inf" || lt == "+inf") {
                v = std::numeric_limits<double>::infinity();
            } else if (lt == "-inf") {
                v = -std::numeric_limits<double>::infinity();
            } else if (lt != "nan") {
                char* end = nullptr;
                errno = 0;
                const double r = std::strtod(t.c_str(), &end);
                if (end != nullptr && *end == '\0' && end != t.c_str()) {
                    v = r;
                }
            }
        }
        return emitScalar(ctx, b, v);
    }
    //=============================================================================
} // namespace NFlow
} // namespace Nelson
//=============================================================================
