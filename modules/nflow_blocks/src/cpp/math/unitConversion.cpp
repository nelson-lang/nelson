//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Unit Conversion block: y = u expressed in OutputUnit when u is in InputUnit.
// The units are resolved against a built-in table of SI units, prefixes and
// common derived and non-SI units; compound units use '.', '*' and '/', with
// integer exponents ("m/s2", "kg.m2/s2", "km/h", "N*m", "s^-1").
//=============================================================================
#include "SimEngineTypes.hpp"
#include "BlockRegistry.hpp"
#include "FieldNames.hpp"
#include "NFlowBlockDescriptor.hpp"
#include "NFlowCodegenTyped.hpp"
#include "math_blocks.hpp"
#include "NFlowUnits.hpp"
#include <cctype>
#include <cmath>
#include <cstring>
#include <string>
#include <unordered_map>
//=============================================================================
namespace Nelson::NFlow {
//=============================================================================
namespace {
    //=============================================================================
    // Exponents of kg, m, s, A, K, mol, cd, rad.
    constexpr int kDims = 8;
    struct UnitValue
    {
        double factor = 1.0;
        double offset = 0.0;
        int exps[kDims] = { 0, 0, 0, 0, 0, 0, 0, 0 };
        bool affine = false;
    };
    //=============================================================================
    struct UnitSymbol
    {
        const char* name;
        double factor;
        double offset;
        int exps[kDims];
        bool prefixable;
    };
    //=============================================================================
    constexpr double kPi = 3.14159265358979323846;
    //=============================================================================
    const UnitSymbol kSymbols[] = {
        // name, factor, offset, {kg, m, s, A, K, mol, cd, rad}, prefixable
        { "1", 1.0, 0.0, { 0, 0, 0, 0, 0, 0, 0, 0 }, false },
        { "%", 0.01, 0.0, { 0, 0, 0, 0, 0, 0, 0, 0 }, false },
        { "g", 1e-3, 0.0, { 1, 0, 0, 0, 0, 0, 0, 0 }, true },
        { "t", 1e3, 0.0, { 1, 0, 0, 0, 0, 0, 0, 0 }, false },
        { "lb", 0.45359237, 0.0, { 1, 0, 0, 0, 0, 0, 0, 0 }, false },
        { "m", 1.0, 0.0, { 0, 1, 0, 0, 0, 0, 0, 0 }, true },
        { "in", 0.0254, 0.0, { 0, 1, 0, 0, 0, 0, 0, 0 }, false },
        { "ft", 0.3048, 0.0, { 0, 1, 0, 0, 0, 0, 0, 0 }, false },
        { "mi", 1609.344, 0.0, { 0, 1, 0, 0, 0, 0, 0, 0 }, false },
        { "s", 1.0, 0.0, { 0, 0, 1, 0, 0, 0, 0, 0 }, true },
        { "min", 60.0, 0.0, { 0, 0, 1, 0, 0, 0, 0, 0 }, false },
        { "h", 3600.0, 0.0, { 0, 0, 1, 0, 0, 0, 0, 0 }, false },
        { "d", 86400.0, 0.0, { 0, 0, 1, 0, 0, 0, 0, 0 }, false },
        { "A", 1.0, 0.0, { 0, 0, 0, 1, 0, 0, 0, 0 }, true },
        { "K", 1.0, 0.0, { 0, 0, 0, 0, 1, 0, 0, 0 }, true },
        { "degC", 1.0, 273.15, { 0, 0, 0, 0, 1, 0, 0, 0 }, false },
        { "degF", 5.0 / 9.0, 459.67 * 5.0 / 9.0, { 0, 0, 0, 0, 1, 0, 0, 0 }, false },
        { "degR", 5.0 / 9.0, 0.0, { 0, 0, 0, 0, 1, 0, 0, 0 }, false },
        { "mol", 1.0, 0.0, { 0, 0, 0, 0, 0, 1, 0, 0 }, true },
        { "cd", 1.0, 0.0, { 0, 0, 0, 0, 0, 0, 1, 0 }, true },
        { "rad", 1.0, 0.0, { 0, 0, 0, 0, 0, 0, 0, 1 }, true },
        { "sr", 1.0, 0.0, { 0, 0, 0, 0, 0, 0, 0, 2 }, true },
        { "deg", kPi / 180.0, 0.0, { 0, 0, 0, 0, 0, 0, 0, 1 }, false },
        { "rev", 2.0 * kPi, 0.0, { 0, 0, 0, 0, 0, 0, 0, 1 }, false },
        { "rpm", 2.0 * kPi / 60.0, 0.0, { 0, 0, -1, 0, 0, 0, 0, 1 }, false },
        { "Hz", 1.0, 0.0, { 0, 0, -1, 0, 0, 0, 0, 0 }, true },
        { "N", 1.0, 0.0, { 1, 1, -2, 0, 0, 0, 0, 0 }, true },
        { "lbf", 4.4482216152605, 0.0, { 1, 1, -2, 0, 0, 0, 0, 0 }, false },
        { "Pa", 1.0, 0.0, { 1, -1, -2, 0, 0, 0, 0, 0 }, true },
        { "bar", 1e5, 0.0, { 1, -1, -2, 0, 0, 0, 0, 0 }, true },
        { "atm", 101325.0, 0.0, { 1, -1, -2, 0, 0, 0, 0, 0 }, false },
        { "psi", 6894.757293168361, 0.0, { 1, -1, -2, 0, 0, 0, 0, 0 }, false },
        { "J", 1.0, 0.0, { 1, 2, -2, 0, 0, 0, 0, 0 }, true },
        { "Wh", 3600.0, 0.0, { 1, 2, -2, 0, 0, 0, 0, 0 }, true },
        { "eV", 1.602176634e-19, 0.0, { 1, 2, -2, 0, 0, 0, 0, 0 }, true },
        { "W", 1.0, 0.0, { 1, 2, -3, 0, 0, 0, 0, 0 }, true },
        { "C", 1.0, 0.0, { 0, 0, 1, 1, 0, 0, 0, 0 }, true },
        { "V", 1.0, 0.0, { 1, 2, -3, -1, 0, 0, 0, 0 }, true },
        { "F", 1.0, 0.0, { -1, -2, 4, 2, 0, 0, 0, 0 }, true },
        { "Ohm", 1.0, 0.0, { 1, 2, -3, -2, 0, 0, 0, 0 }, true },
        { "S", 1.0, 0.0, { -1, -2, 3, 2, 0, 0, 0, 0 }, true },
        { "Wb", 1.0, 0.0, { 1, 2, -2, -1, 0, 0, 0, 0 }, true },
        { "T", 1.0, 0.0, { 1, 0, -2, -1, 0, 0, 0, 0 }, true },
        { "H", 1.0, 0.0, { 1, 2, -2, -2, 0, 0, 0, 0 }, true },
        { "l", 1e-3, 0.0, { 0, 3, 0, 0, 0, 0, 0, 0 }, true },
        { "L", 1e-3, 0.0, { 0, 3, 0, 0, 0, 0, 0, 0 }, true },
    };
    //=============================================================================
    struct UnitPrefix
    {
        const char* name;
        double factor;
    };
    //=============================================================================
    const UnitPrefix kPrefixes[]
        = { { "da", 1e1 }, { "Y", 1e24 }, { "Z", 1e21 }, { "E", 1e18 }, { "P", 1e15 },
              { "T", 1e12 }, { "G", 1e9 }, { "M", 1e6 }, { "k", 1e3 }, { "h", 1e2 }, { "d", 1e-1 },
              { "c", 1e-2 }, { "m", 1e-3 }, { "u", 1e-6 }, { "\xC2\xB5", 1e-6 }, { "n", 1e-9 },
              { "p", 1e-12 }, { "f", 1e-15 }, { "a", 1e-18 }, { "z", 1e-21 }, { "y", 1e-24 } };
    //=============================================================================
    const UnitSymbol*
    findSymbol(const std::string& name)
    {
        for (const auto& s : kSymbols) {
            if (name == s.name) {
                return &s;
            }
        }
        return nullptr;
    }
    //=============================================================================
    // One factor of a compound unit: [prefix]symbol[^][-]digits.
    bool
    parseFactor(const std::string& token, int sign, UnitValue& u, bool& affineOk)
    {
        size_t end = token.size();
        size_t k = end;
        while (k > 0 && std::isdigit(static_cast<unsigned char>(token[k - 1]))) {
            k--;
        }
        int exponent = 1;
        std::string sym = token;
        if (k < end && k > 0) {
            size_t start = k;
            if (start > 0 && token[start - 1] == '-') {
                start--;
            }
            if (start > 0 && token[start - 1] == '^') {
                start--;
            }
            std::string expText = token.substr(start);
            if (!expText.empty() && expText[0] == '^') {
                expText = expText.substr(1);
            }
            sym = token.substr(0, start);
            if (sym.empty()) {
                // A plain number such as "1".
                sym = token;
                exponent = 1;
            } else {
                exponent = std::stoi(expText);
            }
        }
        if (exponent != 1 || sign != 1) {
            affineOk = false;
        }
        const UnitSymbol* s = findSymbol(sym);
        double prefix = 1.0;
        if (s == nullptr) {
            for (const auto& p : kPrefixes) {
                const size_t n = std::strlen(p.name);
                if (sym.size() > n && sym.compare(0, n, p.name) == 0) {
                    const UnitSymbol* base = findSymbol(sym.substr(n));
                    if (base != nullptr && base->prefixable) {
                        s = base;
                        prefix = p.factor;
                        break;
                    }
                }
            }
        }
        if (s == nullptr) {
            return false;
        }
        const int e = exponent * sign;
        u.factor *= std::pow(prefix * s->factor, e);
        for (int i = 0; i < kDims; i++) {
            u.exps[i] += s->exps[i] * e;
        }
        if (s->offset != 0.0) {
            u.offset = s->offset;
            u.affine = true;
        }
        return true;
    }
    //=============================================================================
    bool
    parseUnit(const std::string& text, UnitValue& u)
    {
        u = UnitValue();
        std::string t;
        for (char c : text) {
            if (c != ' ') {
                t.push_back(c);
            }
        }
        if (t.empty()) {
            return true;
        }
        int sign = 1;
        int nFactors = 0;
        bool affineOk = true;
        std::string token;
        auto flush = [&]() -> bool {
            if (token.empty()) {
                return true;
            }
            nFactors++;
            const bool ok = parseFactor(token, sign, u, affineOk);
            token.clear();
            return ok;
        };
        for (char c : t) {
            if (c == '.' || c == '*' || c == '/') {
                if (!flush()) {
                    return false;
                }
                if (c == '/') {
                    sign = -1;
                }
            } else {
                token.push_back(c);
            }
        }
        if (!flush()) {
            return false;
        }
        if (u.affine && (nFactors > 1 || !affineOk)) {
            // An offset only applies to an absolute temperature on its own.
            u.offset = 0.0;
            u.affine = false;
        }
        return true;
    }
    //=============================================================================
    struct Conversion
    {
        bool ok = false;
        std::string message;
        double gain = 1.0;
        double bias = 0.0;
    };
    //=============================================================================
    Conversion
    resolveConversion(const std::string& from, const std::string& to)
    {
        thread_local std::unordered_map<std::string, Conversion> cache;
        const std::string key = from + "\x1f" + to;
        auto it = cache.find(key);
        if (it != cache.end()) {
            return it->second;
        }
        Conversion c;
        UnitValue a, b;
        if (!parseUnit(from, a)) {
            c.message = "unknown unit '" + from + "'";
        } else if (!parseUnit(to, b)) {
            c.message = "unknown unit '" + to + "'";
        } else {
            bool same = true;
            for (int i = 0; i < kDims; i++) {
                same = same && (a.exps[i] == b.exps[i]);
            }
            if (!same) {
                c.message = "units '" + from + "' and '" + to + "' are not compatible";
            } else {
                // SI value = factor * v + offset.
                c.ok = true;
                c.gain = a.factor / b.factor;
                c.bias = (a.offset - b.offset) / b.factor;
            }
        }
        cache[key] = c;
        return c;
    }
    //=============================================================================
} // namespace
//=============================================================================
bool
unitConversionFactors(const std::string& from, const std::string& to, double& gain, double& bias,
    std::string& message)
{
    const Conversion c = resolveConversion(from, to);
    gain = c.gain;
    bias = c.bias;
    message = c.message;
    return c.ok;
}
//=============================================================================
bool
handleUnitConversion(SimCtx& ctx, const Block& b, Phase phase)
{
    nflow::BlockDescriptor bd(b, ctx.variables);
    const std::string from = bd.paramStr("InputUnit", "");
    const std::string to = bd.paramStr("OutputUnit", "");
    const Conversion c = resolveConversion(from, to);
    if (phase == Phase::INIT) {
        if (!c.ok && ctx.diag) {
            SimDiagnostic d;
            d.code = "unit_conversion_invalid";
            d.blockId = b.id;
            d.message = std::string("block '") + b.id + "' (UnitConversion): " + c.message + ".";
            d.time = ctx.t;
            ctx.diag->fail(d);
        }
        return false;
    }
    if (phase != Phase::ALGEBRAIC || !c.ok) {
        return false;
    }
    if (!hasInput(ctx, b.nid, 0)) {
        return false;
    }
    SigView u = getInputSig(ctx, b.nid, 0);
    const double gain = c.gain;
    const double bias = c.bias;
    return emitElementwise(ctx, b.nid, [&](int i) { return gain * sigAt(u, i) + bias; });
}
//=============================================================================
} // namespace Nelson::NFlow
//=============================================================================
