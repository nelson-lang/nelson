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
#include <cwctype>
#include <map>
#include <vector>
#include "GOUIHtmlLayout.hpp"
#include "GOFontSpecHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    // The style a tag gives the text inside it.
    struct HtmlStyle
    {
        bool bold = false;
        bool italic = false;
        bool hasColor = false;
        std::vector<double> color;
    };
    //=============================================================================
    std::wstring
    lowered(std::wstring text)
    {
        std::transform(text.begin(), text.end(), text.begin(),
            [](wchar_t c) { return static_cast<wchar_t>(std::towlower(c)); });
        return text;
    }
    //=============================================================================
    std::wstring
    trimmed(const std::wstring& text)
    {
        const size_t first = text.find_first_not_of(L" \t\r\n");
        if (first == std::wstring::npos) {
            return L"";
        }
        return text.substr(first, text.find_last_not_of(L" \t\r\n") - first + 1);
    }
    //=============================================================================
    int
    hexDigit(wchar_t c)
    {
        if (c >= L'0' && c <= L'9') {
            return c - L'0';
        }
        c = static_cast<wchar_t>(std::towlower(c));
        return c >= L'a' && c <= L'f' ? c - L'a' + 10 : -1;
    }
    //=============================================================================
    // A CSS color: #rgb, #rrggbb, rgb(r, g, b) or one of the basic names.
    bool
    parseColor(const std::wstring& value, std::vector<double>& color)
    {
        static const std::map<std::wstring, unsigned int> names
            = { { L"black", 0x000000 }, { L"white", 0xFFFFFF }, { L"red", 0xFF0000 },
                  { L"lime", 0x00FF00 }, { L"green", 0x008000 }, { L"blue", 0x0000FF },
                  { L"yellow", 0xFFFF00 }, { L"cyan", 0x00FFFF }, { L"aqua", 0x00FFFF },
                  { L"magenta", 0xFF00FF }, { L"fuchsia", 0xFF00FF }, { L"gray", 0x808080 },
                  { L"grey", 0x808080 }, { L"silver", 0xC0C0C0 }, { L"maroon", 0x800000 },
                  { L"olive", 0x808000 }, { L"navy", 0x000080 }, { L"purple", 0x800080 },
                  { L"teal", 0x008080 }, { L"orange", 0xFFA500 } };
        const std::wstring text = lowered(trimmed(value));
        unsigned int rgb = 0;
        if (!text.empty() && text[0] == L'#') {
            const std::wstring digits = text.substr(1);
            if (digits.size() != 3 && digits.size() != 6) {
                return false;
            }
            for (wchar_t c : digits) {
                const int digit = hexDigit(c);
                if (digit < 0) {
                    return false;
                }
                rgb = rgb * (digits.size() == 3 ? 256 : 16) + digit * (digits.size() == 3 ? 17 : 1);
            }
        } else if (text.rfind(L"rgb(", 0) == 0 && text.back() == L')') {
            std::wstring inside = text.substr(4, text.size() - 5);
            std::replace(inside.begin(), inside.end(), L',', L' ');
            std::vector<double> parts;
            size_t at = 0;
            while (at < inside.size()) {
                size_t used = 0;
                try {
                    parts.push_back(std::stod(inside.substr(at), &used));
                } catch (...) {
                    return false;
                }
                at += used;
                while (at < inside.size() && inside[at] == L' ') {
                    ++at;
                }
            }
            if (parts.size() != 3) {
                return false;
            }
            color.clear();
            for (double part : parts) {
                color.push_back(std::clamp(part / 255.0, 0.0, 1.0));
            }
            return true;
        } else {
            auto found = names.find(text);
            if (found == names.end()) {
                return false;
            }
            rgb = found->second;
        }
        color = { ((rgb >> 16) & 0xFF) / 255.0, ((rgb >> 8) & 0xFF) / 255.0, (rgb & 0xFF) / 255.0 };
        return true;
    }
    //=============================================================================
    // The value of an attribute of a tag, quoted or not, empty when the tag has none.
    std::wstring
    attributeValue(const std::wstring& tag, const std::wstring& name)
    {
        const std::wstring text = lowered(tag);
        size_t at = 0;
        while ((at = text.find(name, at)) != std::wstring::npos) {
            const bool starts = at > 0 && std::iswspace(text[at - 1]);
            size_t equal = at + name.size();
            while (equal < text.size() && std::iswspace(text[equal])) {
                ++equal;
            }
            if (!starts || equal >= text.size() || text[equal] != L'=') {
                at += name.size();
                continue;
            }
            size_t start = equal + 1;
            while (start < text.size() && std::iswspace(text[start])) {
                ++start;
            }
            if (start < text.size() && (text[start] == L'"' || text[start] == L'\'')) {
                const size_t end = tag.find(tag[start], start + 1);
                return tag.substr(
                    start + 1, (end == std::wstring::npos ? tag.size() : end) - start - 1);
            }
            size_t end = start;
            while (end < tag.size() && !std::iswspace(tag[end]) && tag[end] != L'>') {
                ++end;
            }
            return tag.substr(start, end - start);
        }
        return L"";
    }
    //=============================================================================
    // The character of an entity (&amp; &lt; &gt; &quot; &apos; &nbsp; &#n; &#xh;), 0 when
    // it is none of them.
    wchar_t
    entityCharacter(const std::wstring& name)
    {
        static const std::map<std::wstring, wchar_t> named = { { L"amp", L'&' }, { L"lt", L'<' },
            { L"gt", L'>' }, { L"quot", L'"' }, { L"apos", L'\'' }, { L"nbsp", L' ' } };
        if (name.size() > 1 && name[0] == L'#') {
            try {
                const bool hex = name[1] == L'x' || name[1] == L'X';
                return static_cast<wchar_t>(
                    std::stoul(name.substr(hex ? 2 : 1), nullptr, hex ? 16 : 10));
            } catch (...) {
                return 0;
            }
        }
        auto found = named.find(name);
        return found == named.end() ? 0 : found->second;
    }
    //=============================================================================
} // namespace
//=============================================================================
bool
buildUiHtmlLayout(const std::wstring& html, const FontSpec& font, TexBlockLayout& layout)
{
    // tags that break the line
    static const std::vector<std::wstring> blocks
        = { L"br", L"p", L"div", L"ul", L"ol", L"li", L"table", L"tr", L"td", L"th", L"h1", L"h2",
              L"h3", L"h4", L"h5", L"h6", L"hr", L"pre", L"blockquote" };
    struct Piece
    {
        std::wstring text;
        HtmlStyle style;
    };
    std::vector<Piece> pieces;
    std::vector<std::pair<std::wstring, HtmlStyle>> open;
    HtmlStyle current;
    bool skipping = false;
    // the text between two tags, with its spaces; only spaces is no text
    std::wstring node;
    auto flush = [&]() {
        if (!trimmed(node).empty()) {
            const bool sameStyle = !pieces.empty() && pieces.back().style.bold == current.bold
                && pieces.back().style.italic == current.italic
                && pieces.back().style.hasColor == current.hasColor
                && pieces.back().style.color == current.color;
            if (!sameStyle) {
                pieces.push_back({ L"", current });
            }
            pieces.back().text += node;
        }
        node.clear();
    };
    for (size_t at = 0; at < html.size();) {
        const wchar_t c = html[at];
        if (c == L'<') {
            flush();
            const size_t end = html.find(L'>', at);
            if (end == std::wstring::npos) {
                return false;
            }
            const std::wstring tag = html.substr(at + 1, end - at - 1);
            at = end + 1;
            if (tag.rfind(L"!--", 0) == 0) {
                const size_t close = html.find(L"-->", at - 1 - tag.size());
                at = close == std::wstring::npos ? html.size() : close + 3;
                continue;
            }
            const bool closing = !tag.empty() && tag[0] == L'/';
            size_t nameEnd = closing ? 1 : 0;
            while (nameEnd < tag.size() && std::iswalnum(tag[nameEnd])) {
                ++nameEnd;
            }
            const std::wstring name
                = lowered(tag.substr(closing ? 1 : 0, nameEnd - (closing ? 1 : 0)));
            if (std::find(blocks.begin(), blocks.end(), name) != blocks.end()) {
                // a block that opens or closes after some text starts a new line
                bool hasText = false;
                for (const Piece& piece : pieces) {
                    hasText = hasText || !trimmed(piece.text).empty();
                }
                if (hasText) {
                    return false;
                }
                continue;
            }
            if (name == L"script" || name == L"style") {
                skipping = !closing;
                continue;
            }
            if (closing) {
                for (size_t k = open.size(); k-- > 0;) {
                    if (open[k].first == name) {
                        current = open[k].second;
                        open.erase(open.begin() + k, open.end());
                        break;
                    }
                }
                continue;
            }
            if (!tag.empty() && tag.back() == L'/') {
                continue;
            }
            open.push_back({ name, current });
            if (name == L"b" || name == L"strong") {
                current.bold = true;
            } else if (name == L"i" || name == L"em") {
                current.italic = true;
            } else if (name == L"font") {
                std::vector<double> color;
                if (parseColor(attributeValue(tag, L"color"), color)) {
                    current.hasColor = true;
                    current.color = color;
                }
            }
            continue;
        }
        ++at;
        if (skipping) {
            continue;
        }
        wchar_t character = c;
        if (c == L'&') {
            const size_t end = html.find(L';', at);
            if (end != std::wstring::npos && end - at <= 10) {
                const wchar_t decoded = entityCharacter(html.substr(at, end - at));
                if (decoded != 0) {
                    character = decoded;
                    at = end + 1;
                }
            }
        } else if (c == L'\n' || c == L'\r' || c == L'\t') {
            character = L' ';
        }
        node += character;
    }
    flush();
    if (pieces.empty()) {
        return false;
    }
    layout = TexBlockLayout();
    double x = 0.0;
    for (const Piece& piece : pieces) {
        TexRunLayout run;
        run.text = piece.text;
        run.font = font;
        run.font.setWeight(
            piece.style.bold || font.bold ? FontSpec::WeightBold : FontSpec::WeightNormal);
        run.font.italic = piece.style.italic || font.italic;
        run.x = x;
        run.width = goLayoutTextWidth(piece.text, run.font);
        run.hasColor = piece.style.hasColor;
        run.color = piece.style.color;
        x += run.width;
        layout.topAbove = std::max(layout.topAbove, static_cast<double>(goFontAscent(run.font)));
        layout.botBelow = std::max(layout.botBelow, static_cast<double>(goFontDescent(run.font)));
        layout.runs.push_back(run);
    }
    layout.totalWidth = x;
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
