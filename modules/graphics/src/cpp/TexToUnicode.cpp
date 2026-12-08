//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <regex>
#include <unordered_map>
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include "TexToUnicode.hpp"
#include "StringHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// Not a TeX parser. Replaces common TeX sequences by their Unicode equivalent.
//=============================================================================
static std::wstring
replaceTexSpecialCharacters(const std::wstring& text);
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
    std::wstring result = replaceTexSpecialCharacters(str);
    result = replaceSuperScript(result);
    return removeTexGroupBraces(replaceSubScript(result));
}
//=============================================================================
bool
texHasScript(const std::wstring& str)
{
    // A '^' or '_' produces a run only when a character follows it. A trailing lone marker is
    // left literal by texToRuns, so it must not trigger the run-layout branch.
    for (size_t k = 0; k + 1 < str.size(); ++k) {
        if (str[k] == L'^' || str[k] == L'_') {
            return true;
        }
    }
    return false;
}
//=============================================================================
// Splits a symbol-resolved string, whose whole content sits at 'level', into left-to-right
// runs. A ^ or _ nests one level deeper and its group (braced or one character) is parsed
// recursively. 'level' is cumulative: 0 = baseline, +N = N superscripts, -N = N subscripts.
static void
splitTexRuns(const std::wstring& s, int level, std::vector<TexRun>& runs)
{
    std::wstring base;
    auto flushBase = [&]() {
        if (!base.empty()) {
            runs.push_back({ base, level });
            base.clear();
        }
    };
    const size_t n = s.size();
    size_t i = 0;
    while (i < n) {
        const wchar_t c = s[i];
        if (c == L'\\' && i + 1 < n && (s[i + 1] == L'{' || s[i + 1] == L'}')) {
            base.push_back(s[i + 1]);
            i += 2;
        } else if (c == L'{' || c == L'}') {
            // a bare group keeps its level and draws no brace
            if (c == L'{') {
                const size_t k = matchingTexBrace(s, i);
                flushBase();
                splitTexRuns(s.substr(i + 1, (k < n ? k : n) - (i + 1)), level, runs);
                i = (k < n) ? (k + 1) : n;
            } else {
                ++i;
            }
        } else if ((c == L'^' || c == L'_') && (i + 1 < n)) {
            const int childLevel = level + ((c == L'^') ? 1 : -1);
            const size_t j = i + 1;
            std::wstring group;
            if (s[j] == L'{') {
                const size_t k = matchingTexBrace(s, j);
                group = s.substr(j + 1, (k < n ? k : n) - (j + 1));
                i = (k < n) ? (k + 1) : n;
            } else {
                group = std::wstring(1, s[j]);
                i = j + 1;
            }
            if (!group.empty()) {
                flushBase();
                splitTexRuns(group, childLevel, runs);
            }
        } else {
            base.push_back(c);
            ++i;
        }
    }
    flushBase();
}
//=============================================================================
std::vector<TexRun>
texToRuns(const std::wstring& str)
{
    std::vector<TexRun> runs;
    splitTexRuns(replaceTexSpecialCharacters(str), 0, runs);
    return runs;
}
//=============================================================================
std::wstring
replaceTexSpecialCharacters(const std::wstring& text)
{
    std::wstring modifiedText(text);
    StringHelpers::replace_all(modifiedText, L"\\alpha", L"α");
    StringHelpers::replace_all(modifiedText, L"\\upsilon", L"υ");
    StringHelpers::replace_all(modifiedText, L"\\sim", L"~");
    StringHelpers::replace_all(modifiedText, L"\\angle", L"∠");
    StringHelpers::replace_all(modifiedText, L"\\phi", L"ϕ");
    StringHelpers::replace_all(modifiedText, L"\\leq", L"≤");
    StringHelpers::replace_all(modifiedText, L"\\ast", L"*");
    StringHelpers::replace_all(modifiedText, L"\\chi", L"χ");
    StringHelpers::replace_all(modifiedText, L"\\infty", L"∞");
    StringHelpers::replace_all(modifiedText, L"\\beta", L"β");
    StringHelpers::replace_all(modifiedText, L"\\psi", L"ψ");
    StringHelpers::replace_all(modifiedText, L"\\clubsuit", L"♣");
    StringHelpers::replace_all(modifiedText, L"\\gamma", L"γ");
    StringHelpers::replace_all(modifiedText, L"\\omega", L"ω");
    StringHelpers::replace_all(modifiedText, L"\\diamondsuit", L"♦");
    StringHelpers::replace_all(modifiedText, L"\\delta", L"δ");
    StringHelpers::replace_all(modifiedText, L"\\Gamma", L"Γ");
    StringHelpers::replace_all(modifiedText, L"\\heartsuit", L"♥");
    StringHelpers::replace_all(modifiedText, L"\\epsilon", L"ϵ");
    StringHelpers::replace_all(modifiedText, L"\\Delta", L"Δ");
    StringHelpers::replace_all(modifiedText, L"\\spadesuit", L"♠");
    StringHelpers::replace_all(modifiedText, L"\\zeta", L"ζ");
    StringHelpers::replace_all(modifiedText, L"\\Theta", L"Θ");
    StringHelpers::replace_all(modifiedText, L"\\leftrightarrow", L"↔");
    StringHelpers::replace_all(modifiedText, L"\\eta", L"η");
    StringHelpers::replace_all(modifiedText, L"\\Lambda", L"Λ");
    StringHelpers::replace_all(modifiedText, L"\\leftarrow", L"←");
    StringHelpers::replace_all(modifiedText, L"\\theta", L"θ");
    StringHelpers::replace_all(modifiedText, L"\\Xi", L"Ξ");
    StringHelpers::replace_all(modifiedText, L"\\Leftarrow", L"⇐");
    StringHelpers::replace_all(modifiedText, L"\\vartheta", L"ϑ");
    StringHelpers::replace_all(modifiedText, L"\\Pi", L"Π");
    StringHelpers::replace_all(modifiedText, L"\\uparrow", L"↑");
    StringHelpers::replace_all(modifiedText, L"\\iota", L"ι");
    StringHelpers::replace_all(modifiedText, L"\\Sigma", L"Σ");
    StringHelpers::replace_all(modifiedText, L"\\rightarrow", L"->");
    StringHelpers::replace_all(modifiedText, L"\\kappa", L"κ");
    StringHelpers::replace_all(modifiedText, L"\\upsilon", L"ϒ");
    StringHelpers::replace_all(modifiedText, L"\\Rightarrow", L"⇒");
    StringHelpers::replace_all(modifiedText, L"\\lambda", L"λ");
    StringHelpers::replace_all(modifiedText, L"\\Phi", L"Φ");
    StringHelpers::replace_all(modifiedText, L"\\downarrow", L"↓");
    StringHelpers::replace_all(modifiedText, L"\\mu", L"µ");
    StringHelpers::replace_all(modifiedText, L"\\Psi", L"Ψ");
    StringHelpers::replace_all(modifiedText, L"\\circ", L"º");
    StringHelpers::replace_all(modifiedText, L"\\nu", L"ν");
    StringHelpers::replace_all(modifiedText, L"\\Omega", L"Ω");
    StringHelpers::replace_all(modifiedText, L"\\pm", L"±");
    StringHelpers::replace_all(modifiedText, L"\\xi", L"ξ");
    StringHelpers::replace_all(modifiedText, L"\\forall", L"∀");
    StringHelpers::replace_all(modifiedText, L"\\geq", L"≥");
    StringHelpers::replace_all(modifiedText, L"\\pi", L"π");
    StringHelpers::replace_all(modifiedText, L"\\exists", L"∃");
    StringHelpers::replace_all(modifiedText, L"\\propto", L"∝");
    StringHelpers::replace_all(modifiedText, L"\\rho", L"ρ");
    StringHelpers::replace_all(modifiedText, L"\\ni", L"∍");
    StringHelpers::replace_all(modifiedText, L"\\partial", L"∂");
    StringHelpers::replace_all(modifiedText, L"\\sigma", L"σ");
    StringHelpers::replace_all(modifiedText, L"\\cong", L"≅");
    StringHelpers::replace_all(modifiedText, L"\\bullet", L"•");
    StringHelpers::replace_all(modifiedText, L"\\varsigma", L"ς");
    StringHelpers::replace_all(modifiedText, L"\\approx", L"≈");
    StringHelpers::replace_all(modifiedText, L"\\div", L"÷");
    StringHelpers::replace_all(modifiedText, L"\\tau", L"τ");
    StringHelpers::replace_all(modifiedText, L"\\Re", L"ℜ");
    StringHelpers::replace_all(modifiedText, L"\\neq", L"≠");
    StringHelpers::replace_all(modifiedText, L"\\equiv", L"≡");
    StringHelpers::replace_all(modifiedText, L"\\oplus", L"⊕");
    StringHelpers::replace_all(modifiedText, L"\\aleph", L"ℵ");
    StringHelpers::replace_all(modifiedText, L"\\Im", L"ℑ");
    StringHelpers::replace_all(modifiedText, L"\\cup", L"∪");
    StringHelpers::replace_all(modifiedText, L"\\wp", L"℘");
    StringHelpers::replace_all(modifiedText, L"\\otimes", L"⊗");
    StringHelpers::replace_all(modifiedText, L"\\subseteq", L"⊆");
    StringHelpers::replace_all(modifiedText, L"\\oslash", L"∅");
    StringHelpers::replace_all(modifiedText, L"\\cap", L"∩");
    StringHelpers::replace_all(modifiedText, L"\\in", L"∈");
    StringHelpers::replace_all(modifiedText, L"\\supseteq", L"⊇");
    StringHelpers::replace_all(modifiedText, L"\\supset", L"⊃");
    StringHelpers::replace_all(modifiedText, L"\\lceil", L"⌈");
    StringHelpers::replace_all(modifiedText, L"\\subset", L"⊂");
    StringHelpers::replace_all(modifiedText, L"\\int", L"∫");
    StringHelpers::replace_all(modifiedText, L"\\cdot", L"·");
    StringHelpers::replace_all(modifiedText, L"\\o", L"ο");
    StringHelpers::replace_all(modifiedText, L"\\rfloor", L"⌋");
    StringHelpers::replace_all(modifiedText, L"\\neg", L"¬");
    StringHelpers::replace_all(modifiedText, L"\\nabla", L"∇");
    StringHelpers::replace_all(modifiedText, L"\\lfloor", L"⌊");
    StringHelpers::replace_all(modifiedText, L"\\times", L"x");
    StringHelpers::replace_all(modifiedText, L"\\ldots", L"…");
    StringHelpers::replace_all(modifiedText, L"\\perp", L"⊥");
    StringHelpers::replace_all(modifiedText, L"\\surd", L"√");
    StringHelpers::replace_all(modifiedText, L"\\prime", L"´");
    StringHelpers::replace_all(modifiedText, L"\\wedge", L"∧");
    StringHelpers::replace_all(modifiedText, L"\\varpi", L"ϖ");
    StringHelpers::replace_all(modifiedText, L"\\0", L"∅");
    StringHelpers::replace_all(modifiedText, L"\\rceil", L"⌉");
    StringHelpers::replace_all(modifiedText, L"\\rangle", L"〉");
    StringHelpers::replace_all(modifiedText, L"\\mid", L"|");
    StringHelpers::replace_all(modifiedText, L"\\vee", L"∨");
    StringHelpers::replace_all(modifiedText, L"\\langle", L"〈");
    StringHelpers::replace_all(modifiedText, L"\\copyright", L"©");
    return modifiedText;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
