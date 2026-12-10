//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <array>
#include <cmath>
#include <cwctype>
#include <regex>
#include <unordered_map>
#include <vector>
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include "TexToUnicode.hpp"
#include "StringHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::wstring
replaceTexSpecialCharacters(const std::wstring& text);
static std::wstring
removeTexModifiers(const std::wstring& text);
//=============================================================================
wstringVector
texToUnicode(const wstringVector& strs)
{
    wstringVector results;
    results.resize(strs.size());
    OMP_PARALLEL_FOR_LOOP(strs.size())
    for (ompIndexType k = 0; k < (ompIndexType)strs.size(); ++k) {
        results[k] = texToUnicode(strs[k]);
    }
    return results;
}
//=============================================================================
static std::wstring
replaceSubScript(const std::wstring& str)
{
    // Some characters have no Unicode 4.0 equivalent. Only the available ones are listed.
    std::unordered_map<std::wstring, std::wstring> subscript;
    subscript[L"0"] = L"\u2080";
    subscript[L"1"] = L"\u2081";
    subscript[L"2"] = L"\u2082";
    subscript[L"3"] = L"\u2083";
    subscript[L"4"] = L"\u2084";
    subscript[L"5"] = L"\u2085";
    subscript[L"6"] = L"\u2086";
    subscript[L"7"] = L"\u2087";
    subscript[L"8"] = L"\u2088";
    subscript[L"9"] = L"\u2089";
    subscript[L"a"] = L"\u2090";
    subscript[L"e"] = L"\u2091";
    subscript[L"h"] = L"\u2095";
    subscript[L"i"] = L"\u1d62";
    subscript[L"j"] = L"\u2c7c";
    subscript[L"k"] = L"\u2096";
    subscript[L"l"] = L"\u2097";
    subscript[L"m"] = L"\u2098";
    subscript[L"n"] = L"\u2099";
    subscript[L"o"] = L"\u2092";
    subscript[L"p"] = L"\u209a";
    subscript[L"r"] = L"\u1d63";
    subscript[L"s"] = L"\u209b";
    subscript[L"t"] = L"\u209c";
    subscript[L"u"] = L"\u1d64";
    subscript[L"v"] = L"\u1d65";
    subscript[L"x"] = L"\u2093";
    subscript[L"+"] = L"\u208A";
    subscript[L"-"] = L"\u208B";
    subscript[L"="] = L"\u208C";
    subscript[L"("] = L"\u208D";
    subscript[L")"] = L"\u208E";
    subscript[L"β"] = L"\u1d66";
    subscript[L"ψ"] = L"\u1d69";
    subscript[L"χ"] = L"\u1d6a";

    std::wstring result = str;
    if (StringHelpers::contains(result, L"_{")) {
        std::wstring exp = L"(.*)_\\{(.*)\\}";
        try {
            std::wregex r(exp, std::regex::ECMAScript);
            std::wstring s = result;
            std::wsmatch match;
            if (std::regex_match(s, match, r)) {
                if (match.size() == 3) {
                    std::wstring exponent = match[2];
                    for (size_t k = 0; k < exponent.size(); ++k) {
                        std::wstring search = std::wstring(1, exponent[k]);
                        if (subscript.count(search) > 0) {
                            StringHelpers::replace_all(exponent, search, subscript[search]);
                        }
                    }
                    result = match[1].str() + exponent;
                }
            }
        } catch (const std::regex_error&) {
        }
    }
    return result;
}
//=============================================================================
static std::wstring
replaceSuperScript(const std::wstring& str)
{
    // Some characters have no Unicode 4.0 equivalent. Only the available ones are listed.
    std::unordered_map<std::wstring, std::wstring> superscript;
    superscript[L"0"] = L"\u2070";
    superscript[L"1"] = L"\u00B9";
    superscript[L"2"] = L"\u00B2";
    superscript[L"3"] = L"\u00B3";
    superscript[L"4"] = L"\u2074";
    superscript[L"5"] = L"\u2075";
    superscript[L"6"] = L"\u2076";
    superscript[L"7"] = L"\u2077";
    superscript[L"8"] = L"\u2078";
    superscript[L"9"] = L"\u2079";
    superscript[L"a"] = L"\u1d43";
    superscript[L"b"] = L"\u1d47";
    superscript[L"c"] = L"\u1d9c";
    superscript[L"d"] = L"\u1d48";
    superscript[L"e"] = L"\u1d49";
    superscript[L"f"] = L"\u1da0";
    superscript[L"g"] = L"\u1d4d";
    superscript[L"h"] = L"\u02b0";
    superscript[L"i"] = L"\u2071";
    superscript[L"j"] = L"\u02b2";
    superscript[L"k"] = L"\u1d4f";
    superscript[L"l"] = L"\u02e1";
    superscript[L"m"] = L"\u1d50";
    superscript[L"n"] = L"\u207f";
    superscript[L"o"] = L"\u1d52";
    superscript[L"p"] = L"\u1d56";
    superscript[L"r"] = L"\u02b3";
    superscript[L"s"] = L"\u02e2";
    superscript[L"t"] = L"\u1d57";
    superscript[L"u"] = L"\u1d58";
    superscript[L"v"] = L"\u1d5b";
    superscript[L"w"] = L"\u02b7";
    superscript[L"x"] = L"\u02e3";
    superscript[L"y"] = L"\u02b8";
    superscript[L"z"] = L"\u1DBB";
    superscript[L"A"] = L"\u1d2c";
    superscript[L"B"] = L"\u1d2e";
    superscript[L"D"] = L"\u1d30";
    superscript[L"E"] = L"\u1d31";
    superscript[L"G"] = L"\u1d33";
    superscript[L"H"] = L"\u1d34";
    superscript[L"I"] = L"\u1d35";
    superscript[L"J"] = L"\u1d36";
    superscript[L"K"] = L"\u1d37";
    superscript[L"L"] = L"\u1d38";
    superscript[L"M"] = L"\u1d39";
    superscript[L"N"] = L"\u1d3a";
    superscript[L"O"] = L"\u1d3c";
    superscript[L"P"] = L"\u1d3e";
    superscript[L"R"] = L"\u1d3f";
    superscript[L"T"] = L"\u1d40";
    superscript[L"U"] = L"\u1d41";
    superscript[L"V"] = L"\u2c7d";
    superscript[L"W"] = L"\u1d42";
    // superscript[L"X"] = "?";
    // superscript[L"Y"] = "?";
    // superscript[L"Z"] = "?";
    superscript[L"+"] = L"\u207A";
    superscript[L"-"] = L"\u207B";
    superscript[L"="] = L"\u207C";
    superscript[L"("] = L"\u207D";
    superscript[L")"] = L"\u207E";
    superscript[L"α"] = L"\u1d45";
    superscript[L"β"] = L"\u1d5d";
    superscript[L"γ"] = L"\u1d5e";
    superscript[L"δ"] = L"\u1d5f";
    superscript[L"ϵ"] = L"\u1d4b";
    superscript[L"θ"] = L"\u1dbf";
    superscript[L"ι"] = L"\u1da5";
    // superscript[L"\\pho"] = L"?";
    superscript[L"ϕ"] = L"\u1db2";
    superscript[L"ψ"] = L"\u1d60";
    superscript[L"χ"] = L"\u1d61";
    std::wstring result = str;
    if (StringHelpers::contains(result, L"^{")) {
        std::wstring exp = L"(.*)\\^\\{(.*)\\}";
        try {
            std::wregex r(exp, std::regex::ECMAScript);
            std::wstring s = result;
            std::wsmatch match;
            if (std::regex_match(s, match, r)) {
                if (match.size() == 3) {
                    std::wstring exponent = match[2];
                    for (size_t k = 0; k < exponent.size(); ++k) {
                        std::wstring search = std::wstring(1, exponent[k]);
                        if (superscript.count(search) > 0) {
                            StringHelpers::replace_all(exponent, search, superscript[search]);
                        }
                    }
                    result = match[1].str() + exponent;
                }
            }
        } catch (const std::regex_error&) {
        }
    }
    return result;
}
//=============================================================================
// Index of the brace closing the group opened at 'open', or s.size() when it is unclosed.
// Escaped braces (\{ and \}) do not count.
static size_t
matchingTexBrace(const std::wstring& s, size_t open)
{
    int depth = 1;
    for (size_t k = open + 1; k < s.size(); ++k) {
        if (s[k] == L'\\' && k + 1 < s.size() && (s[k + 1] == L'{' || s[k + 1] == L'}')) {
            ++k;
        } else if (s[k] == L'{') {
            ++depth;
        } else if (s[k] == L'}' && --depth == 0) {
            return k;
        }
    }
    return s.size();
}
//=============================================================================
// A bare brace only groups: it is not drawn. \{ and \} draw a literal brace.
static std::wstring
removeTexGroupBraces(const std::wstring& s)
{
    std::wstring result;
    result.reserve(s.size());
    for (size_t k = 0; k < s.size(); ++k) {
        const wchar_t c = s[k];
        if (c == L'\\' && k + 1 < s.size() && (s[k + 1] == L'{' || s[k + 1] == L'}')) {
            result.push_back(s[++k]);
        } else if (c != L'{' && c != L'}') {
            result.push_back(c);
        }
    }
    return result;
}
//=============================================================================
std::wstring
texToUnicode(const std::wstring& str)
{
    // a string the interpreter cannot read is drawn as it is
    std::vector<TexRun> runs;
    if (!texIsMarkup(str) || !texParseRuns(str, runs)) {
        return str;
    }
    std::wstring result = replaceTexSpecialCharacters(removeTexModifiers(str));
    result = replaceSuperScript(result);
    return removeTexGroupBraces(replaceSubScript(result));
}
//=============================================================================
namespace {
    //=============================================================================
    struct TexSymbol
    {
        std::wstring name;
        std::wstring glyph;
        TexAtomClass atomClass;
        bool italic;
        double advanceEm;
    };
    //=============================================================================
    // The symbols of the 'tex' interpreter, longest names first: a command takes the longest
    // name that starts after its backslash (\int is an integral, \inx an element sign then x).
    // Each one has the advance, in em, that the reference gives it whatever font draws it.
    // Binary operators, relations, \int and \ldots keep the math spacing of their class, and
    // the lowercase Greek letters are drawn in italics.
    const std::vector<TexSymbol>&
    texSymbols()
    {
        static const std::vector<TexSymbol> symbols = [] {
            std::vector<TexSymbol> table = {
                { L"alpha", L"α", TexAtomClass::Ord, true, 0.570 },
                { L"upsilon", L"υ", TexAtomClass::Ord, true, 0.549 },
                { L"Upsilon", L"ϒ", TexAtomClass::Ord, false, 0.667 },
                { L"sim", L"∼", TexAtomClass::Rel, false, 0.684 },
                { L"angle", L"∠", TexAtomClass::Ord, false, 0.684 },
                { L"phi", L"ϕ", TexAtomClass::Ord, true, 0.605 },
                { L"leq", L"≤", TexAtomClass::Rel, false, 0.548 },
                { L"ast", L"∗", TexAtomClass::Bin, false, 0.522 },
                { L"chi", L"χ", TexAtomClass::Ord, true, 0.694 },
                { L"infty", L"∞", TexAtomClass::Ord, false, 0.712 },
                { L"beta", L"β", TexAtomClass::Ord, true, 0.620 },
                { L"psi", L"ψ", TexAtomClass::Ord, true, 0.817 },
                { L"clubsuit", L"♣", TexAtomClass::Rel, false, 0.655 },
                { L"gamma", L"γ", TexAtomClass::Ord, true, 0.549 },
                { L"omega", L"ω", TexAtomClass::Ord, true, 0.779 },
                { L"diamondsuit", L"♦", TexAtomClass::Rel, false, 0.509 },
                { L"delta", L"δ", TexAtomClass::Ord, true, 0.605 },
                { L"Gamma", L"Γ", TexAtomClass::Ord, false, 0.550 },
                { L"heartsuit", L"♥", TexAtomClass::Rel, false, 0.592 },
                { L"epsilon", L"ϵ", TexAtomClass::Ord, true, 0.441 },
                { L"Delta", L"Δ", TexAtomClass::Ord, false, 0.667 },
                { L"spadesuit", L"♠", TexAtomClass::Rel, false, 0.530 },
                { L"zeta", L"ζ", TexAtomClass::Ord, true, 0.562 },
                { L"Theta", L"Θ", TexAtomClass::Ord, false, 0.777 },
                { L"leftrightarrow", L"↔", TexAtomClass::Rel, false, 0.999 },
                { L"eta", L"η", TexAtomClass::Ord, true, 0.555 },
                { L"Lambda", L"Λ", TexAtomClass::Ord, false, 0.667 },
                { L"leftarrow", L"←", TexAtomClass::Rel, false, 0.999 },
                { L"theta", L"θ", TexAtomClass::Ord, true, 0.591 },
                { L"Xi", L"Ξ", TexAtomClass::Ord, false, 0.649 },
                { L"Leftarrow", L"⇐", TexAtomClass::Rel, false, 0.925 },
                { L"vartheta", L"ϑ", TexAtomClass::Ord, true, 0.579 },
                { L"Pi", L"Π", TexAtomClass::Ord, false, 0.722 },
                { L"uparrow", L"↑", TexAtomClass::Rel, false, 0.499 },
                { L"iota", L"ι", TexAtomClass::Ord, true, 0.222 },
                { L"Sigma", L"Σ", TexAtomClass::Ord, false, 0.617 },
                { L"rightarrow", L"→", TexAtomClass::Rel, false, 0.999 },
                { L"kappa", L"κ", TexAtomClass::Ord, true, 0.549 },
                { L"Rightarrow", L"⇒", TexAtomClass::Rel, false, 0.925 },
                { L"lambda", L"λ", TexAtomClass::Ord, true, 0.541 },
                { L"Phi", L"Φ", TexAtomClass::Ord, false, 0.797 },
                { L"downarrow", L"↓", TexAtomClass::Rel, false, 0.499 },
                { L"mu", L"μ", TexAtomClass::Ord, true, 0.597 },
                { L"Psi", L"Ψ", TexAtomClass::Ord, false, 0.835 },
                { L"circ", L"°", TexAtomClass::Ord, false, 0.399 },
                { L"nu", L"ν", TexAtomClass::Ord, true, 0.499 },
                { L"Omega", L"Ω", TexAtomClass::Ord, false, 0.747 },
                { L"pm", L"±", TexAtomClass::Bin, false, 0.548 },
                { L"xi", L"ξ", TexAtomClass::Ord, true, 0.496 },
                { L"forall", L"∀", TexAtomClass::Ord, false, 0.559 },
                { L"geq", L"≥", TexAtomClass::Rel, false, 0.548 },
                { L"pi", L"π", TexAtomClass::Ord, true, 0.769 },
                { L"exists", L"∃", TexAtomClass::Ord, false, 0.559 },
                { L"propto", L"∝", TexAtomClass::Rel, false, 0.684 },
                { L"rho", L"ρ", TexAtomClass::Ord, true, 0.622 },
                { L"ni", L"∋", TexAtomClass::Rel, false, 0.684 },
                { L"partial", L"∂", TexAtomClass::Ord, false, 0.494 },
                { L"sigma", L"σ", TexAtomClass::Ord, true, 0.652 },
                { L"cong", L"≅", TexAtomClass::Rel, false, 0.684 },
                { L"bullet", L"•", TexAtomClass::Bin, false, 0.349 },
                { L"varsigma", L"ς", TexAtomClass::Ord, true, 0.549 },
                { L"approx", L"≈", TexAtomClass::Rel, false, 0.548 },
                { L"div", L"÷", TexAtomClass::Bin, false, 0.548 },
                { L"tau", L"τ", TexAtomClass::Ord, true, 0.373 },
                { L"Re", L"ℜ", TexAtomClass::Ord, false, 0.873 },
                { L"neq", L"≠", TexAtomClass::Rel, false, 0.548 },
                { L"equiv", L"≡", TexAtomClass::Rel, false, 0.582 },
                { L"oplus", L"⊕", TexAtomClass::Bin, false, 0.841 },
                { L"aleph", L"ℵ", TexAtomClass::Ord, false, 0.681 },
                { L"Im", L"ℑ", TexAtomClass::Ord, false, 0.761 },
                { L"cup", L"∪", TexAtomClass::Bin, false, 0.619 },
                { L"wp", L"℘", TexAtomClass::Ord, false, 0.825 },
                { L"otimes", L"⊗", TexAtomClass::Bin, false, 0.841 },
                { L"subseteq", L"⊆", TexAtomClass::Rel, false, 0.684 },
                { L"oslash", L"⊘", TexAtomClass::Bin, false, 0.841 },
                { L"cap", L"∩", TexAtomClass::Bin, false, 0.718 },
                { L"in", L"∈", TexAtomClass::Rel, false, 0.684 },
                { L"supseteq", L"⊇", TexAtomClass::Rel, false, 0.684 },
                { L"supset", L"⊃", TexAtomClass::Rel, false, 0.684 },
                { L"lceil", L"⌈", TexAtomClass::Ord, false, 0.469 },
                { L"subset", L"⊂", TexAtomClass::Rel, false, 0.684 },
                { L"int", L"∫", TexAtomClass::Op, false, 0.526 },
                { L"cdot", L"·", TexAtomClass::Bin, false, 0.285 },
                { L"o", L"ø", TexAtomClass::Ord, false, 0.610 },
                { L"rfloor", L"⌋", TexAtomClass::Ord, false, 0.469 },
                { L"neg", L"¬", TexAtomClass::Ord, false, 0.584 },
                { L"nabla", L"∇", TexAtomClass::Ord, false, 0.730 },
                { L"lfloor", L"⌊", TexAtomClass::Ord, false, 0.469 },
                { L"times", L"×", TexAtomClass::Bin, false, 0.583 },
                { L"ldots", L"…", TexAtomClass::Inner, false, 0.999 },
                { L"perp", L"⊥", TexAtomClass::Rel, false, 0.684 },
                { L"surd", L"√", TexAtomClass::Ord, false, 0.548 },
                { L"prime", L"′", TexAtomClass::Ord, false, 0.187 },
                { L"wedge", L"∧", TexAtomClass::Bin, false, 0.619 },
                { L"varpi", L"ϖ", TexAtomClass::Ord, true, 0.878 },
                { L"0", L"∅", TexAtomClass::Ord, false, 0.761 },
                { L"rceil", L"⌉", TexAtomClass::Ord, false, 0.469 },
                { L"rangle", L"⟩", TexAtomClass::Ord, false, 0.400 },
                { L"mid", L"|", TexAtomClass::Rel, false, 0.259 },
                { L"vee", L"∨", TexAtomClass::Bin, false, 0.619 },
                { L"langle", L"⟨", TexAtomClass::Ord, false, 0.400 },
                { L"copyright", L"©", TexAtomClass::Ord, false, 0.736 },
            };
            std::stable_sort(
                table.begin(), table.end(), [](const TexSymbol& a, const TexSymbol& b) {
                    return a.name.size() > b.name.size();
                });
            return table;
        }();
        return symbols;
    }
    //=============================================================================
    enum class TexModifier
    {
        None,
        Bold,
        Italic,
        Roman,
        FontName,
        FontSize,
        Color
    };
    //=============================================================================
    struct TexCommand
    {
        size_t length = 0;
        const TexSymbol* symbol = nullptr;
        TexModifier modifier = TexModifier::None;
    };
    //=============================================================================
    // The command whose name starts at 'pos' (after the backslash), longest name first.
    TexCommand
    matchTexCommand(const std::wstring& s, size_t pos)
    {
        static const std::vector<std::pair<std::wstring, TexModifier>> modifiers
            = { { L"fontname", TexModifier::FontName }, { L"fontsize", TexModifier::FontSize },
                  { L"color", TexModifier::Color }, { L"bf", TexModifier::Bold },
                  { L"it", TexModifier::Italic }, { L"sl", TexModifier::Italic },
                  { L"rm", TexModifier::Roman } };
        TexCommand best;
        for (const auto& [name, modifier] : modifiers) {
            if (name.size() > best.length && s.compare(pos, name.size(), name) == 0) {
                best.length = name.size();
                best.modifier = modifier;
                best.symbol = nullptr;
            }
        }
        for (const TexSymbol& symbol : texSymbols()) {
            if (symbol.name.size() <= best.length) {
                break;
            }
            if (s.compare(pos, symbol.name.size(), symbol.name) == 0) {
                best.length = symbol.name.size();
                best.symbol = &symbol;
                best.modifier = TexModifier::None;
                break;
            }
        }
        return best;
    }
    //=============================================================================
    // Named colors of \color{...}, case ignored.
    bool
    texNamedColor(const std::wstring& name, double rgb[3])
    {
        static const std::vector<std::pair<std::wstring, std::array<double, 3>>> colors = {
            { L"red", { 1., 0., 0. } },
            { L"green", { 0., 1., 0. } },
            { L"blue", { 0., 0., 1. } },
            { L"yellow", { 1., 1., 0. } },
            { L"magenta", { 1., 0., 1. } },
            { L"cyan", { 0., 1., 1. } },
            { L"black", { 0., 0., 0. } },
            { L"white", { 1., 1., 1. } },
            { L"gray", { 0.5, 0.5, 0.5 } },
            { L"darkgreen", { 107. / 255., 150. / 255., 61. / 255. } },
            { L"orange", { 1., 0.5, 0. } },
            { L"lightblue", { 96. / 255., 188. / 255., 252. / 255. } },
        };
        std::wstring lower(name);
        std::transform(lower.begin(), lower.end(), lower.begin(), ::towlower);
        for (const auto& [key, value] : colors) {
            if (key == lower) {
                rgb[0] = value[0];
                rgb[1] = value[1];
                rgb[2] = value[2];
                return true;
            }
        }
        return false;
    }
    //=============================================================================
    // Numbers separated by commas or spaces.
    bool
    parseTexNumbers(const std::wstring& text, std::vector<double>& values)
    {
        values.clear();
        std::wstring token;
        auto flush = [&]() -> bool {
            if (token.empty()) {
                return true;
            }
            wchar_t* endPtr = nullptr;
            const double value = std::wcstod(token.c_str(), &endPtr);
            if (endPtr == token.c_str() || *endPtr != L'\0' || !std::isfinite(value)) {
                return false;
            }
            values.push_back(value);
            token.clear();
            return true;
        };
        for (wchar_t c : text) {
            if (c == L',' || std::iswspace(c)) {
                if (!flush()) {
                    return false;
                }
            } else {
                token.push_back(c);
            }
        }
        return flush();
    }
    //=============================================================================
    struct TexStyle
    {
        int bold = -1;
        int italic = -1;
        std::wstring fontName;
        double fontSize = 0.;
        bool hasColor = false;
        double color[3] = { 0., 0., 0. };
    };
    //=============================================================================
    // Inter-atom spacing of TeX in math units (1/18 em). Medium and thick spaces, and the
    // thin spaces next to inner atoms, are dropped in super and subscripts.
    int
    texAtomSpacing(TexAtomClass left, TexAtomClass right, bool script)
    {
        enum
        {
            O,
            P,
            B,
            R,
            I
        };
        auto index = [](TexAtomClass c) {
            switch (c) {
            case TexAtomClass::Op:
                return 1;
            case TexAtomClass::Bin:
                return 2;
            case TexAtomClass::Rel:
                return 3;
            case TexAtomClass::Inner:
                return 4;
            default:
                return 0;
            }
        };
        // negative entries are the spaces dropped in scripts
        static const int table[5][5] = {
            { 0, 3, -4, -5, -3 },
            { 3, 3, 0, -5, -3 },
            { -4, -4, 0, -5, -4 },
            { -5, -5, 0, 0, -5 },
            { -3, 3, -4, -5, -3 },
        };
        const int value = table[index(left)][index(right)];
        if (value < 0) {
            return script ? 0 : -value;
        }
        return value;
    }
    //=============================================================================
    class TexParser
    {
    public:
        TexParser(const std::wstring& source, std::vector<TexRun>& output) : s(source), runs(output)
        {
        }
        //=============================================================================
        bool
        parse()
        {
            runs.clear();
            const size_t list = newList(false);
            size_t i = 0;
            parseRange(i, s.size(), 0, TexStyle(), list);
            if (failed) {
                runs.clear();
                return false;
            }
            for (size_t k = 0; k < lists.size(); ++k) {
                spaceList(k);
            }
            return true;
        }

    private:
        struct ListEntry
        {
            size_t run;
            bool breakBefore;
        };
        const std::wstring& s;
        std::vector<TexRun>& runs;
        std::vector<std::vector<ListEntry>> lists;
        std::vector<bool> scriptLists;
        std::vector<int> listParents;
        std::vector<int> listStacks;
        std::vector<int> listLimits;
        std::vector<int> lastScripts;
        std::vector<int> lastScriptSigns;
        std::vector<bool> stackedSubscripts;
        std::vector<bool> pendingBreaks;
        std::vector<bool> mergeable;
        bool failed = false;
        //=============================================================================
        size_t
        newList(bool script, int parent = -1, int stack = -1, int limits = 0)
        {
            lists.emplace_back();
            scriptLists.push_back(script);
            listParents.push_back(parent);
            listStacks.push_back(stack);
            listLimits.push_back(limits != 0 || parent < 0 ? limits : listLimits[parent]);
            lastScripts.push_back(-1);
            lastScriptSigns.push_back(0);
            stackedSubscripts.push_back(parent >= 0 && stackedSubscripts[parent]);
            pendingBreaks.push_back(false);
            return lists.size() - 1;
        }
        //=============================================================================
        static void
        applyStyle(TexRun& run, const TexStyle& style)
        {
            run.bold = style.bold;
            run.italic = style.italic;
            run.fontName = style.fontName;
            run.fontSize = style.fontSize;
            run.hasColor = style.hasColor;
            run.color[0] = style.color[0];
            run.color[1] = style.color[1];
            run.color[2] = style.color[2];
        }
        //=============================================================================
        void
        pushAtom(const std::wstring& text, TexAtomClass atomClass, int level, const TexStyle& style,
            size_t list, bool canMerge)
        {
            lastScripts[list] = -1;
            if (canMerge && !pendingBreaks[list] && !lists[list].empty()) {
                const size_t last = lists[list].back().run;
                // characters join the run before them only when a group did not change its style
                TexRun styled;
                applyStyle(styled, style);
                const TexRun& previous = runs[last];
                const bool sameStyle = previous.bold == styled.bold
                    && previous.italic == styled.italic && previous.fontName == styled.fontName
                    && previous.fontSize == styled.fontSize && previous.hasColor == styled.hasColor
                    && std::equal(previous.color, previous.color + 3, styled.color);
                if (last == runs.size() - 1 && mergeable[last] && sameStyle) {
                    runs[last].text += text;
                    return;
                }
            }
            TexRun run;
            run.text = text;
            run.level = level;
            run.atomClass = atomClass;
            run.list = static_cast<int>(list);
            run.parentList = listParents[list];
            run.stackList = listStacks[list];
            run.limits = listLimits[list];
            run.stackedSubscript = stackedSubscripts[list];
            applyStyle(run, style);
            runs.push_back(run);
            mergeable.push_back(canMerge);
            lists[list].push_back({ runs.size() - 1, pendingBreaks[list] });
            pendingBreaks[list] = false;
        }
        //=============================================================================
        // The subscript of an atom that also has a superscript, and the runs already in it.
        void
        markStackedSubscript(size_t list)
        {
            stackedSubscripts[list] = true;
            for (TexRun& run : runs) {
                for (int l = run.list; l >= 0; l = listParents[l]) {
                    if (l == static_cast<int>(list)) {
                        run.stackedSubscript = true;
                        break;
                    }
                }
            }
        }
        //=============================================================================
        // The text between braces at 'open', with 'i' moved past the closing brace.
        bool
        braceArgument(size_t& i, size_t end, std::wstring& argument)
        {
            if (i >= end || s[i] != L'{') {
                return false;
            }
            const size_t close = matchingTexBrace(s, i);
            if (close >= end) {
                return false;
            }
            argument = s.substr(i + 1, close - i - 1);
            i = close + 1;
            return true;
        }
        //=============================================================================
        bool
        applyModifier(TexModifier modifier, size_t& i, size_t end, TexStyle& style)
        {
            std::wstring argument;
            std::vector<double> values;
            switch (modifier) {
            case TexModifier::Bold:
                style.bold = 1;
                return true;
            case TexModifier::Italic:
                style.italic = 1;
                return true;
            case TexModifier::Roman:
                style.bold = 0;
                style.italic = 0;
                return true;
            case TexModifier::FontName:
                if (!braceArgument(i, end, argument)) {
                    return false;
                }
                style.fontName = argument;
                return true;
            case TexModifier::FontSize:
                if (!braceArgument(i, end, argument) || !parseTexNumbers(argument, values)
                    || values.size() != 1 || values[0] <= 0.) {
                    return false;
                }
                style.fontSize = values[0];
                return true;
            case TexModifier::Color: {
                const std::wstring rgbTag = L"[rgb]";
                if (s.compare(i, rgbTag.size(), rgbTag) == 0) {
                    i += rgbTag.size();
                    if (!braceArgument(i, end, argument) || !parseTexNumbers(argument, values)
                        || values.size() != 3) {
                        return false;
                    }
                    for (size_t k = 0; k < 3; ++k) {
                        style.color[k] = std::min(1., std::max(0., values[k]));
                    }
                } else if (!braceArgument(i, end, argument)
                    || !texNamedColor(argument, style.color)) {
                    return false;
                }
                style.hasColor = true;
                return true;
            }
            default:
                return false;
            }
        }
        //=============================================================================
        // Length of the token starting at 'i' that a ^ or _ takes when it has no braces.
        size_t
        scriptTokenLength(size_t i, size_t end)
        {
            if (s[i] != L'\\' || i + 1 >= end) {
                return 1;
            }
            const wchar_t next = s[i + 1];
            if (next == L'{' || next == L'}' || next == L'_' || next == L'^') {
                return 2;
            }
            const TexCommand command = matchTexCommand(s, i + 1);
            return command.length > 0 ? command.length + 1 : 1;
        }
        //=============================================================================
        void
        parseRange(size_t& i, size_t end, int level, TexStyle style, size_t list)
        {
            while (i < end && !failed) {
                const wchar_t c = s[i];
                if (c == L'}') {
                    failed = true;
                    return;
                }
                if (c == L'{') {
                    const size_t close = matchingTexBrace(s, i);
                    if (close >= end) {
                        failed = true;
                        return;
                    }
                    if (close == i + 1) {
                        // an empty group is an ordinary atom that draws nothing
                        pushAtom(L"", TexAtomClass::Ord, level, style, list, false);
                    } else {
                        size_t inner = i + 1;
                        parseRange(inner, close, level, style, list);
                    }
                    i = close + 1;
                } else if (c == L'\\') {
                    if (i + 1 >= end) {
                        failed = true;
                        return;
                    }
                    const wchar_t next = s[i + 1];
                    if (next == L'{' || next == L'}' || next == L'_' || next == L'^') {
                        pushAtom(
                            std::wstring(1, next), TexAtomClass::Ord, level, style, list, true);
                        i += 2;
                        continue;
                    }
                    const TexCommand command = matchTexCommand(s, i + 1);
                    if (command.length == 0) {
                        failed = true;
                        return;
                    }
                    i += command.length + 1;
                    if (command.symbol) {
                        TexStyle symbolStyle(style);
                        if (command.symbol->italic) {
                            symbolStyle.italic = 1;
                        }
                        pushAtom(command.symbol->glyph, command.symbol->atomClass, level,
                            symbolStyle, list, false);
                        runs.back().advanceEm = command.symbol->advanceEm;
                    } else {
                        if (!applyModifier(command.modifier, i, end, style)) {
                            failed = true;
                            return;
                        }
                        pendingBreaks[list] = true;
                    }
                } else if ((c == L'^' || c == L'_') && i + 1 < end) {
                    const int sign = c == L'^' ? 1 : -1;
                    const int childLevel = level + sign;
                    // the scripts of an operator go further up and down, and a subscript and a
                    // superscript of the same atom are stacked
                    const bool onOperator = !lists[list].empty()
                        && runs[lists[list].back().run].atomClass == TexAtomClass::Op;
                    const int stack = lastScripts[list] >= 0 && lastScriptSigns[list] != sign
                        ? lastScripts[list]
                        : -1;
                    const size_t script
                        = newList(true, static_cast<int>(list), stack, onOperator ? sign : 0);
                    lastScripts[list] = stack >= 0 ? -1 : static_cast<int>(script);
                    lastScriptSigns[list] = sign;
                    if (stack >= 0) {
                        markStackedSubscript(sign < 0 ? script : static_cast<size_t>(stack));
                    }
                    size_t j = i + 1;
                    if (s[j] == L'{') {
                        const size_t close = matchingTexBrace(s, j);
                        if (close >= end) {
                            failed = true;
                            return;
                        }
                        size_t inner = j + 1;
                        parseRange(inner, close, childLevel, style, script);
                        i = close + 1;
                    } else {
                        const size_t tokenEnd = j + scriptTokenLength(j, end);
                        parseRange(j, tokenEnd, childLevel, style, script);
                        i = tokenEnd;
                    }
                } else if (c == L' ') {
                    pushAtom(L" ", TexAtomClass::Space, level, style, list, false);
                    ++i;
                } else {
                    pushAtom(std::wstring(1, c), TexAtomClass::Ord, level, style, list, true);
                    ++i;
                }
            }
        }
        //=============================================================================
        // Math spacing between the atoms of one list: a binary operator with no operand
        // before it is an ordinary atom; nothing goes before a space,
        // a space counts as an ordinary atom after it, and a modifier starts the list again.
        void
        spaceList(size_t list)
        {
            const std::vector<ListEntry>& entries = lists[list];
            const bool script = scriptLists[list];
            std::vector<TexAtomClass> classes(entries.size());
            for (size_t k = 0; k < entries.size(); ++k) {
                classes[k] = runs[entries[k].run].atomClass;
            }
            bool hasPrevious = false;
            TexAtomClass previous = TexAtomClass::Ord;
            for (size_t k = 0; k < entries.size(); ++k) {
                if (entries[k].breakBefore) {
                    hasPrevious = false;
                }
                TexAtomClass current = classes[k];
                if (current == TexAtomClass::Bin
                    && (!hasPrevious || previous == TexAtomClass::Bin
                        || previous == TexAtomClass::Op || previous == TexAtomClass::Rel)) {
                    current = TexAtomClass::Ord;
                    classes[k] = current;
                }
                int spacing = 0;
                if (hasPrevious && current != TexAtomClass::Space) {
                    const TexAtomClass left
                        = previous == TexAtomClass::Space ? TexAtomClass::Ord : previous;
                    spacing = texAtomSpacing(left, current, script);
                }
                runs[entries[k].run].spaceBefore = spacing;
                previous = current;
                hasPrevious = true;
            }
        }
    };
    //=============================================================================
} // namespace
//=============================================================================
bool
texIsMarkup(const std::wstring& str)
{
    return str.find_first_of(L"\\{}^_") != std::wstring::npos;
}
//=============================================================================
bool
texParseRuns(const std::wstring& str, std::vector<TexRun>& runs)
{
    TexParser parser(str, runs);
    return parser.parse();
}
//=============================================================================
std::vector<TexRun>
texToRuns(const std::wstring& str)
{
    std::vector<TexRun> runs;
    if (!texParseRuns(str, runs)) {
        // a string the interpreter cannot read is drawn as it is
        TexRun raw;
        raw.text = str;
        runs.assign(1, raw);
    }
    return runs;
}
//=============================================================================
std::wstring
replaceTexSpecialCharacters(const std::wstring& text)
{
    std::wstring result;
    result.reserve(text.size());
    size_t i = 0;
    while (i < text.size()) {
        if (text[i] == L'\\') {
            const TexCommand command = matchTexCommand(text, i + 1);
            if (command.symbol) {
                result += command.symbol->glyph;
                i += command.length + 1;
                continue;
            }
        }
        result.push_back(text[i]);
        ++i;
    }
    return result;
}
//=============================================================================
// The string without its font, size and color commands, which a single line of Unicode
// text cannot show.
std::wstring
removeTexModifiers(const std::wstring& text)
{
    std::wstring result;
    result.reserve(text.size());
    size_t i = 0;
    while (i < text.size()) {
        if (text[i] == L'\\' && i + 1 < text.size()) {
            const TexCommand command = matchTexCommand(text, i + 1);
            if (command.modifier != TexModifier::None) {
                i += command.length + 1;
                if (command.modifier == TexModifier::Color && text.compare(i, 5, L"[rgb]") == 0) {
                    i += 5;
                }
                if ((command.modifier == TexModifier::FontName
                        || command.modifier == TexModifier::FontSize
                        || command.modifier == TexModifier::Color)
                    && i < text.size() && text[i] == L'{') {
                    const size_t close = matchingTexBrace(text, i);
                    i = close < text.size() ? close + 1 : text.size();
                }
                continue;
            }
            if (command.symbol) {
                result.append(text, i, command.length + 1);
                i += command.length + 1;
                continue;
            }
        }
        result.push_back(text[i]);
        ++i;
    }
    return result;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
