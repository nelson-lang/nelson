//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "FontMetrics.hpp"
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <cwctype>
#include <filesystem>
#include <fstream>
#include <map>
#include <mutex>
#include <unordered_map>
//=============================================================================
#define STBTT_STATIC
#define STB_TRUETYPE_IMPLEMENTATION
#include "stb_truetype.h"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace FontMetrics {
    //=============================================================================
    static std::vector<std::wstring>
    splitTextLines(const std::wstring& text);
    static std::vector<std::filesystem::path>
    fontFolders();
    static std::string
    environmentValue(const char* name);
    static void
    readFontFamilies(const std::filesystem::path& file, std::vector<std::wstring>& families);
    static std::wstring
    familyName(const std::vector<unsigned char>& table, uint32_t nameId = 1);
    struct FaceName
    {
        std::wstring family;
        std::wstring style;
        int index = 0;
    };
    static void
    readFaceNames(const std::filesystem::path& file, std::vector<FaceName>& faces);
    //=============================================================================
    // Widths come from bundled or installed TTF files when found, else from the core-font
    // advance tables (AFM units per 1000 em, ASCII 32..126): sans (Helvetica),
    // serif (Times) and monospace (Courier). The axes use them to place labels and
    // to decide how many ticks fit, so they must track Qt's default rendering. A Courier
    // family is a monospace one drawn with Courier New, the others with Consolas.
    enum class GenericFamily
    {
        Sans,
        Serif,
        Mono,
        Courier,
        Symbol
    };
    //=============================================================================
    static const short HELVETICA_ADVANCE[95] = {
        278, 278, 355, 556, 556, 889, 667, 191, 333, 333, 389, 584, 278, 333, 278, 278, // 32-47
        556, 556, 556, 556, 556, 556, 556, 556, 556, 556, // 0-9
        278, 278, 584, 584, 584, 556, 1015, // : ; < = > ? @
        667, 667, 722, 722, 667, 611, 778, 722, 278, 500, 667, 556, 833, 722, 778, 667, // A-P
        778, 722, 667, 611, 722, 667, 944, 667, 667, 611, // Q-Z
        278, 278, 278, 469, 556, 333, // [ \ ] ^ _ `
        556, 556, 500, 556, 556, 278, 556, 556, 222, 222, 500, 222, 833, 556, 556, 556, // a-p
        556, 333, 500, 278, 556, 500, 722, 500, 500, 500, // q-z
        334, 260, 334, 584 // { | } ~
    };
    //=============================================================================
    static const short TIMES_ADVANCE[95] = {
        250, 333, 408, 500, 500, 833, 778, 180, 333, 333, 500, 564, 250, 333, 250, 278, // 32-47
        500, 500, 500, 500, 500, 500, 500, 500, 500, 500, // 0-9
        278, 278, 564, 564, 564, 444, 921, // : ; < = > ? @
        722, 667, 667, 722, 611, 556, 722, 722, 333, 389, 722, 611, 889, 722, 722, 556, // A-P
        722, 667, 556, 611, 722, 722, 944, 722, 722, 611, // Q-Z
        333, 278, 333, 469, 500, 333, // [ \ ] ^ _ `
        444, 500, 444, 500, 444, 333, 500, 500, 278, 278, 500, 278, 778, 500, 500, 500, // a-p
        500, 333, 389, 278, 500, 500, 722, 500, 500, 444, // q-z
        480, 200, 480, 541 // { | } ~
    };
    //=============================================================================
    // TTF metric reader backed by stb_truetype. Advances are cached per codepoint
    // in em fractions. The AFM tables above are the fallback without a font file.
    class TtfFont
    {
    public:
        bool loaded = false;
        double ascent = 0.75; // em fractions
        double descent = 0.25;

        static const TtfFont*
        load(const std::filesystem::path& path, int faceIndex = 0)
        {
            static std::mutex mutex;
            static std::map<std::pair<std::filesystem::path, int>, TtfFont> cache;
            std::lock_guard<std::mutex> lock(mutex);
            const auto key = std::make_pair(path, faceIndex);
            auto found = cache.find(key);
            if (found != cache.end()) {
                return found->second.loaded ? &found->second : nullptr;
            }
            TtfFont& font = cache[key];
            font.parse(path, faceIndex);
            return font.loaded ? &font : nullptr;
        }

        const stbtt_fontinfo*
        fontInfo() const
        {
            return &m_info;
        }

        const std::vector<unsigned char>&
        bytes() const
        {
            return m_data;
        }

        // Glyph index 0 is .notdef, which stb_truetype would rasterize as a "tofu" box.
        bool
        hasGlyph(char32_t ch) const
        {
            return stbtt_FindGlyphIndex(&m_info, static_cast<int>(ch)) != 0;
        }

        double
        invUnitsPerEm() const
        {
            return m_invUnitsPerEm;
        }

        double
        advance(char32_t c) const
        {
            std::lock_guard<std::mutex> lock(m_advanceMutex);
            auto found = m_advances.find(static_cast<uint32_t>(c));
            if (found != m_advances.end()) {
                return found->second;
            }
            int adv = 0;
            int lsb = 0;
            stbtt_GetCodepointHMetrics(&m_info, static_cast<int>(c), &adv, &lsb);
            double emAdvance = adv * m_invUnitsPerEm;
            if (emAdvance <= 0.0) {
                emAdvance = m_defaultAdvance;
            }
            m_advances[static_cast<uint32_t>(c)] = emAdvance;
            return emAdvance;
        }

    private:
        std::vector<unsigned char> m_data; // must outlive m_info (stbtt keeps pointers)
        stbtt_fontinfo m_info {};
        double m_invUnitsPerEm = 1.0 / 1000.0;
        double m_defaultAdvance = 0.5;
        mutable std::mutex m_advanceMutex;
        mutable std::unordered_map<uint32_t, double> m_advances; // em fractions

        void
        parse(const std::filesystem::path& path, int faceIndex)
        {
            std::ifstream in(path, std::ios::binary);
            if (!in.is_open()) {
                return;
            }
            m_data.assign((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
            if (m_data.empty()) {
                return;
            }
            const int offset = stbtt_GetFontOffsetForIndex(m_data.data(), faceIndex);
            if (offset < 0 || !stbtt_InitFont(&m_info, m_data.data(), offset)) {
                return;
            }
            // ScaleForMappingEmToPixels(1.0) is 1/unitsPerEm.
            m_invUnitsPerEm = stbtt_ScaleForMappingEmToPixels(&m_info, 1.0f);
            int fontAscent = 0;
            int fontDescent = 0;
            int lineGap = 0;
            stbtt_GetFontVMetrics(&m_info, &fontAscent, &fontDescent, &lineGap);
            // the reference measures a line with the Windows ascent and descent of the font,
            // which some faces (Consolas) give taller than their horizontal header
            const stbtt_uint32 os2 = stbtt__find_table(m_info.data, m_info.fontstart, "OS/2");
            if (os2 != 0) {
                const int winAscent = ttUSHORT(m_info.data + os2 + 74);
                const int winDescent = ttUSHORT(m_info.data + os2 + 76);
                if (winAscent > 0) {
                    fontAscent = winAscent;
                    fontDescent = -winDescent;
                }
            }
            ascent = fontAscent * m_invUnitsPerEm;
            descent = -fontDescent * m_invUnitsPerEm;
            int adv = 0;
            int lsb = 0;
            stbtt_GetCodepointHMetrics(&m_info, 'x', &adv, &lsb);
            if (adv > 0) {
                m_defaultAdvance = adv * m_invUnitsPerEm;
            }
            loaded = true;
        }
    };
    //=============================================================================
    // Windows Fonts directory (honors %WINDIR%). On other platforms the prefix
    // never matches a file.
    static std::string
    windowsFontsDir()
    {
        std::string win = "C:/Windows/Fonts/";
#ifdef _MSC_VER
        char* windir = nullptr;
        size_t len = 0;
        if (_dupenv_s(&windir, &len, "WINDIR") == 0 && windir != nullptr) {
            win = std::string(windir) + "/Fonts/";
            free(windir);
        }
#else
        if (const char* windir = std::getenv("WINDIR")) {
            win = std::string(windir) + "/Fonts/";
        }
#endif
        return win;
    }
    //=============================================================================
    // The first candidate file that exists and parses wins; a missing bold/italic
    // variant falls back to the regular face.
    static const TtfFont*
    loadPlatformFont(GenericFamily family, bool bold, bool italic)
    {
        // The Nelson root is set before graphics starts. Prefer the exact release
        // shipped with Nelson on native platforms and in the WASM virtual file system.
        const std::string root = environmentValue("NELSON_ROOT_PATH");
        if (!root.empty() && family != GenericFamily::Symbol) {
            const char* kind = family == GenericFamily::Serif ? "Serif"
                : family == GenericFamily::Sans               ? "Sans"
                                                              : "Mono";
            const char* style
                = bold ? (italic ? "BoldItalic" : "Bold") : (italic ? "Italic" : "Regular");
            const std::filesystem::path bundled = std::filesystem::path(root) / "resources"
                / "fonts" / "liberation"
                / (std::string("Liberation") + kind + "-" + style + ".ttf");
            if (const TtfFont* font = TtfFont::load(bundled)) {
                return font;
            }
        }
        auto candidatesFor = [](GenericFamily f, bool b, bool i) -> std::vector<std::string> {
            std::string win = windowsFontsDir();
            // Variant name pieces: Windows suffix, DejaVu suffix, Liberation suffix.
            const char* winSfx = b ? (i ? "bi" : "bd") : (i ? "i" : "");
            const std::string dejaSfx = b ? (i ? "-BoldOblique" : "-Bold") : (i ? "-Oblique" : "");
            const std::string libSfx
                = b ? (i ? "-BoldItalic" : "-Bold") : (i ? "-Italic" : "-Regular");
            const std::string deja = "/usr/share/fonts/truetype/dejavu/DejaVu";
            // Liberation fonts share the advances of Arial, Times New Roman and Courier New, the
            // metrics the layout follows: on Linux they come before DejaVu, whose glyphs are wider.
            auto liberation = [&](const std::string& kind,
                                  const std::string& folder) -> std::vector<std::string> {
                const std::string file = "Liberation" + kind + libSfx + ".ttf";
                return { "/usr/share/fonts/truetype/liberation2/" + file,
                    "/usr/share/fonts/truetype/liberation/" + file,
                    "/usr/share/fonts/liberation/" + file,
                    "/usr/share/fonts/liberation-" + folder + "/" + file };
            };
            auto join = [](std::vector<std::string> first, const std::vector<std::string>& rest) {
                first.insert(first.end(), rest.begin(), rest.end());
                return first;
            };
            const std::string macSup = "/System/Library/Fonts/Supplemental/";
            auto macName = [&](const std::string& base) {
                return macSup + base + (b ? (i ? " Bold Italic" : " Bold") : (i ? " Italic" : ""))
                    + ".ttf";
            };
            // the symbol faces come before the sans-serif ones
            const std::vector<std::string> symbols = f == GenericFamily::Symbol
                ? std::vector<std::string> { win + "seguisym.ttf", win + "cambria.ttc",
                      "/System/Library/Fonts/Apple Symbols.ttf" }
                : std::vector<std::string> {};
            switch (f) {
            case GenericFamily::Courier:
                return join(
                    join({ win + "cour" + winSfx + ".ttf", macName("Courier New"),
                             win + "consola" + (b ? (i ? "z" : "b") : (i ? "i" : "")) + ".ttf",
                             "/System/Library/Fonts/Menlo.ttc" },
                        liberation("Mono", "mono")),
                    { deja + "SansMono" + dejaSfx + ".ttf" });
            case GenericFamily::Mono:
                return join(
                    join({ win + "consola" + (b ? (i ? "z" : "b") : (i ? "i" : "")) + ".ttf",
                             win + "cour" + winSfx + ".ttf", macName("Courier New"),
                             "/System/Library/Fonts/Menlo.ttc" },
                        liberation("Mono", "mono")),
                    { deja + "SansMono" + dejaSfx + ".ttf" });
            case GenericFamily::Serif:
                return join(join({ win + "times" + winSfx + ".ttf", macName("Times New Roman"),
                                     "/System/Library/Fonts/Times.ttc" },
                                liberation("Serif", "serif")),
                    { deja + "Serif" + dejaSfx + ".ttf" });
            case GenericFamily::Symbol:
            case GenericFamily::Sans:
            default:
                return join(symbols,
                    join(join({ win + "arial" + winSfx + ".ttf",
                                  win
                                      + (b ? (i ? "segoeuiz" : "segoeuib")
                                           : (i ? "segoeuii" : "segoeui"))
                                      + ".ttf",
                                  macName("Arial"), "/System/Library/Fonts/Helvetica.ttc" },
                             liberation("Sans", "sans")),
                        { deja + "Sans" + dejaSfx + ".ttf" }));
            }
        };
        for (const std::string& path : candidatesFor(family, bold, italic)) {
            const TtfFont* font = TtfFont::load(path);
            if (font != nullptr) {
                return font;
            }
        }
        if (bold || italic) {
            return loadPlatformFont(family, false, false); // regular fallback
        }
        return nullptr;
    }
    //=============================================================================
    static GenericFamily
    resolveFamily(const std::wstring& familyName)
    {
        std::wstring family = familyName;
        for (auto& c : family) {
            c = towlower(c);
        }
        auto has = [&family](
                       const wchar_t* needle) { return family.find(needle) != std::wstring::npos; };
        if (has(L"segoe ui symbol") || has(L"cambria math")) {
            return GenericFamily::Symbol;
        }
        // the reference has no face for this generic name and draws it with the serif one
        if (family == L"monospaced") {
            return GenericFamily::Serif;
        }
        // "sans-serif" contains "serif": check sans (and mono) before serif.
        if (has(L"sans")) {
            return GenericFamily::Sans;
        }
        if (has(L"courier")) {
            return GenericFamily::Courier;
        }
        if (has(L"mono") || has(L"consol") || has(L"fixedwidth")) {
            return GenericFamily::Mono;
        }
        if (has(L"times") || has(L"serif") || has(L"roman")) {
            return GenericFamily::Serif;
        }
        if (has(L"helvetica") || has(L"arial")) {
            return GenericFamily::Sans;
        }
        // the reference draws a name it does not know with its serif face
        return GenericFamily::Serif;
    }
    //=============================================================================
    // Names the generic faces stand for: they never look at the installed fonts.
    static bool
    isStandardFamilyName(const std::wstring& lower)
    {
        static const std::vector<std::wstring> names = { L"helvetica", L"arial", L"times",
            L"times new roman", L"courier", L"courier new", L"consolas", L"serif", L"sans-serif",
            L"sansserif", L"monospace", L"monospaced", L"fixedwidth", L"segoe ui symbol",
            L"cambria math", L"liberation sans", L"liberation serif", L"liberation mono" };
        return std::find(names.begin(), names.end(), lower) != names.end();
    }
    //=============================================================================
    // The first name of a list such as "Georgia, serif".
    static std::wstring
    firstFamily(const std::wstring& family)
    {
        const size_t comma = family.find(L',');
        return comma == std::wstring::npos ? family : family.substr(0, comma);
    }
    //=============================================================================
    static std::wstring
    lowerName(const std::wstring& name)
    {
        std::wstring lower = name;
        for (auto& c : lower) {
            c = towlower(c);
        }
        while (!lower.empty() && iswspace(lower.back())) {
            lower.pop_back();
        }
        while (!lower.empty() && iswspace(lower.front())) {
            lower.erase(lower.begin());
        }
        return lower;
    }
    //=============================================================================
    // The installed face of a family by its name, read once from the font folders: style 0
    // regular, 1 bold, 2 italic, 3 bold italic. A missing style falls back to the regular one.
    static const TtfFont*
    installedFace(const std::wstring& lower, bool bold, bool italic)
    {
        using FaceFiles = std::map<std::wstring, std::pair<std::filesystem::path, int>>;
        static FaceFiles faces;
        static std::once_flag once;
        std::call_once(once, [] {
            for (const std::filesystem::path& folder : fontFolders()) {
                std::error_code ec;
                std::filesystem::recursive_directory_iterator it(
                    folder, std::filesystem::directory_options::skip_permission_denied, ec);
                for (; !ec && it != std::filesystem::recursive_directory_iterator();
                    it.increment(ec)) {
                    const std::wstring extension = lowerName(it->path().extension().wstring());
                    if (extension != L".ttf" && extension != L".otf" && extension != L".ttc") {
                        continue;
                    }
                    std::vector<FaceName> names;
                    readFaceNames(it->path(), names);
                    for (const FaceName& face : names) {
                        const std::wstring style = lowerName(face.style);
                        int kind = -1;
                        if (style == L"regular" || style == L"normal" || style == L"roman") {
                            kind = 0;
                        } else if (style == L"bold") {
                            kind = 1;
                        } else if (style == L"italic" || style == L"oblique") {
                            kind = 2;
                        } else if (style == L"bold italic" || style == L"bold oblique") {
                            kind = 3;
                        }
                        if (kind >= 0) {
                            const std::wstring key
                                = lowerName(face.family) + L"|" + std::to_wstring(kind);
                            faces.emplace(key, std::make_pair(it->path(), face.index));
                        }
                    }
                }
            }
        });
        const int wanted = (bold ? 1 : 0) + (italic ? 2 : 0);
        for (int kind : { wanted, 0 }) {
            auto found = faces.find(lower + L"|" + std::to_wstring(kind));
            if (found != faces.end()) {
                const TtfFont* font = TtfFont::load(found->second.first, found->second.second);
                if (font != nullptr) {
                    return font;
                }
            }
        }
        return nullptr;
    }
    //=============================================================================
    // The face that draws a family: an installed face of that name when it is not one the
    // generic faces stand for, else the generic face the name resolves to.
    static const TtfFont*
    familyFace(const std::wstring& family, bool bold, bool italic)
    {
        const std::wstring lower = lowerName(firstFamily(family));
        if (!lower.empty() && !isStandardFamilyName(lower)) {
            const TtfFont* installed = installedFace(lower, bold, italic);
            if (installed != nullptr) {
                return installed;
            }
        }
        return loadPlatformFont(resolveFamily(family), bold, italic);
    }
    //=============================================================================
    static bool
    isInstalledFamily(const std::wstring& family)
    {
        const std::wstring lower = lowerName(firstFamily(family));
        return !lower.empty() && !isStandardFamilyName(lower)
            && installedFace(lower, false, false) != nullptr;
    }
    //=============================================================================
    // Fallback faces for codepoints the active family cannot draw. CJK-capable
    // faces come first, broad symbol/Unicode faces last. Missing files are skipped
    // by the loader.
    static const std::vector<std::string>&
    fallbackFontPaths()
    {
        static const std::vector<std::string> paths = []() {
            const std::string win = windowsFontsDir();
            return std::vector<std::string> { // Windows: Japanese / broad CJK first.
                win + "YuGothR.ttc", // Yu Gothic (Japanese)
                win + "YuGothM.ttc", win + "msgothic.ttc", // MS Gothic (Japanese)
                win + "malgun.ttf", // Malgun Gothic (Korean)
                win + "msyh.ttc", // Microsoft YaHei (Simplified Chinese)
                win + "simsun.ttc", // SimSun (Simplified Chinese)
                win + "msjh.ttc", // Microsoft JhengHei (Traditional Chinese)
                win + "Nirmala.ttc", // Indic scripts
                // Windows: broad symbol / Unicode coverage.
                win + "seguisym.ttf", // Segoe UI Symbol
                win + "arialuni.ttf", // Arial Unicode MS (when installed)
                win + "segoeui.ttf",
                // Linux: Noto CJK, then DejaVu for broad Latin/symbol coverage.
                "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc",
                "/usr/share/fonts/truetype/noto/NotoSansCJK-Regular.ttc",
                "/usr/share/fonts/noto-cjk/NotoSansCJK-Regular.ttc",
                "/usr/share/fonts/google-noto-cjk/NotoSansCJK-Regular.ttc",
                "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf",
                // macOS.
                "/System/Library/Fonts/Hiragino Sans GB.ttc", "/System/Library/Fonts/PingFang.ttc",
                "/System/Library/Fonts/Apple Symbols.ttf", "/Library/Fonts/Arial Unicode.ttf"
            };
        }();
        return paths;
    }
    //=============================================================================
    // First fallback face with an outline for the codepoint, or nullptr. The result
    // is cached per codepoint.
    static const TtfFont*
    fallbackGlyphFont(char32_t ch)
    {
        static std::mutex mutex;
        static std::unordered_map<uint32_t, const TtfFont*> cache;
        const uint32_t key = static_cast<uint32_t>(ch);
        {
            std::lock_guard<std::mutex> lock(mutex);
            auto found = cache.find(key);
            if (found != cache.end()) {
                return found->second;
            }
        }
        const TtfFont* resolved = nullptr;
        for (const std::string& path : fallbackFontPaths()) {
            const TtfFont* font = TtfFont::load(path);
            if (font != nullptr && font->hasGlyph(ch)) {
                resolved = font;
                break;
            }
        }
        std::lock_guard<std::mutex> lock(mutex);
        cache[key] = resolved;
        return resolved;
    }
    //=============================================================================
    static double
    tableAdvance(char32_t c, GenericFamily family)
    {
        if (family == GenericFamily::Mono || family == GenericFamily::Courier) {
            return 0.6; // Courier is fixed-pitch at 600/1000 em
        }
        if (c < 32 || c >= 127) {
            return family == GenericFamily::Serif ? 0.5 : 0.556; // average advance
        }
        const short* table = family == GenericFamily::Serif ? TIMES_ADVANCE : HELVETICA_ADVANCE;
        return table[c - 32] / 1000.0;
    }
    //=============================================================================
    // Ascent/descent in em fractions when no font file could be loaded.
    static void
    fallbackVerticals(GenericFamily family, double& ascent, double& descent)
    {
        ascent = 0.718;
        descent = 0.207;
        if (family == GenericFamily::Serif) {
            ascent = 0.683;
            descent = 0.217;
        } else if (family == GenericFamily::Mono || family == GenericFamily::Courier) {
            ascent = 0.629;
            descent = 0.157;
        }
    }
    //=============================================================================
    // TeX markup such as 10^{-1} is flattened to precomposed Unicode super/subscript
    // characters (e.g. U+207B SUPERSCRIPT MINUS). Many fonts carry only part of that
    // range: Arial has the superscript digits but not the minus, plus or
    // parentheses, nor the subscript block. A missing codepoint would be drawn as a
    // .notdef box, so the base character is drawn scaled down and shifted instead.
    static constexpr double SUPERSUB_SCALE = 0.58; // size relative to full glyph
    static constexpr double SUPERSCRIPT_RISE = 0.33; // em raised above the baseline
    static constexpr double SUBSCRIPT_DROP = 0.15; // em lowered below the baseline
    //=============================================================================
    // kind is +1 for a superscript, -1 for a subscript. Returns false when ch is
    // not a handled form.
    static bool
    superSubBase(wchar_t ch, wchar_t& base, int& kind)
    {
        switch (static_cast<char32_t>(ch)) {
        // Superscript digits (U+2070, U+00B9/B2/B3, U+2074..U+2079).
        case 0x2070:
            base = L'0';
            kind = 1;
            return true;
        case 0x00B9:
            base = L'1';
            kind = 1;
            return true;
        case 0x00B2:
            base = L'2';
            kind = 1;
            return true;
        case 0x00B3:
            base = L'3';
            kind = 1;
            return true;
        case 0x2074:
            base = L'4';
            kind = 1;
            return true;
        case 0x2075:
            base = L'5';
            kind = 1;
            return true;
        case 0x2076:
            base = L'6';
            kind = 1;
            return true;
        case 0x2077:
            base = L'7';
            kind = 1;
            return true;
        case 0x2078:
            base = L'8';
            kind = 1;
            return true;
        case 0x2079:
            base = L'9';
            kind = 1;
            return true;
        // Superscript operators / parentheses (U+207A..U+207E).
        case 0x207A:
            base = L'+';
            kind = 1;
            return true;
        case 0x207B:
            base = L'-';
            kind = 1;
            return true;
        case 0x207C:
            base = L'=';
            kind = 1;
            return true;
        case 0x207D:
            base = L'(';
            kind = 1;
            return true;
        case 0x207E:
            base = L')';
            kind = 1;
            return true;
        // Subscript digits (U+2080..U+2089).
        case 0x2080:
            base = L'0';
            kind = -1;
            return true;
        case 0x2081:
            base = L'1';
            kind = -1;
            return true;
        case 0x2082:
            base = L'2';
            kind = -1;
            return true;
        case 0x2083:
            base = L'3';
            kind = -1;
            return true;
        case 0x2084:
            base = L'4';
            kind = -1;
            return true;
        case 0x2085:
            base = L'5';
            kind = -1;
            return true;
        case 0x2086:
            base = L'6';
            kind = -1;
            return true;
        case 0x2087:
            base = L'7';
            kind = -1;
            return true;
        case 0x2088:
            base = L'8';
            kind = -1;
            return true;
        case 0x2089:
            base = L'9';
            kind = -1;
            return true;
        // Subscript operators / parentheses (U+208A..U+208E).
        case 0x208A:
            base = L'+';
            kind = -1;
            return true;
        case 0x208B:
            base = L'-';
            kind = -1;
            return true;
        case 0x208C:
            base = L'=';
            kind = -1;
            return true;
        case 0x208D:
            base = L'(';
            kind = -1;
            return true;
        case 0x208E:
            base = L')';
            kind = -1;
            return true;
        default:
            return false;
        }
    }
    //=============================================================================
    // Uses the same super/subscript synthesis as glyphBitmap, so measured widths
    // match what is drawn.
    static double
    charEmAdvance(const TtfFont* font, GenericFamily generic, char32_t ch)
    {
        if (font == nullptr) {
            return tableAdvance(ch, generic);
        }
        wchar_t base = 0;
        int kind = 0;
        if (!font->hasGlyph(ch)) {
            // Measure on the face that will render the glyph, so the reserved
            // advance matches the drawn one.
            if (ch <= 0xFFFF && superSubBase(static_cast<wchar_t>(ch), base, kind)) {
                return font->advance(base) * SUPERSUB_SCALE;
            }
            const TtfFont* fallback = fallbackGlyphFont(ch);
            if (fallback != nullptr) {
                return fallback->advance(ch);
            }
        }
        return font->advance(ch);
    }
    //=============================================================================
    std::string
    genericFamily(const std::wstring& family)
    {
        if (isInstalledFamily(family)) {
            // the installed face itself, with its kind after it
            std::string name;
            for (wchar_t c : firstFamily(family)) {
                if (c < 0x80 && c != L'"' && c != L'\\' && c != L';') {
                    name += static_cast<char>(c);
                }
            }
            const char* kind
                = resolveFamily(family) == GenericFamily::Sans ? "sans-serif" : "serif";
            return name + ", " + kind;
        }
        switch (resolveFamily(family)) {
        case GenericFamily::Serif:
            return "Liberation Serif, serif";
        case GenericFamily::Mono:
            return "Liberation Mono, monospace";
        case GenericFamily::Courier:
            return "Liberation Mono, monospace";
        case GenericFamily::Symbol:
            return "Segoe UI Symbol, Cambria Math, sans-serif";
        case GenericFamily::Sans:
        default:
            return "Liberation Sans, sans-serif";
        }
    }
    //=============================================================================
    bool
    isKnownFamily(const std::wstring& family)
    {
        const std::wstring lower = lowerName(firstFamily(family));
        if (lower.empty()) {
            return false;
        }
        if (isStandardFamilyName(lower) || installedFace(lower, false, false) != nullptr) {
            return true;
        }
        static const std::vector<std::wstring> keywords = { L"sans", L"courier", L"mono", L"consol",
            L"fixedwidth", L"times", L"serif", L"roman", L"helvetica", L"arial" };
        for (const std::wstring& keyword : keywords) {
            if (lower.find(keyword) != std::wstring::npos) {
                return true;
            }
        }
        return false;
    }
    //=============================================================================
    double
    textWidthPixels(const std::wstring& text, const std::wstring& family, double pixelSize,
        bool bold, bool italic)
    {
        if (text.find(L'\n') != std::wstring::npos) {
            // A multi-line string is as wide as its widest line.
            double widest = 0.0;
            for (const std::wstring& line : splitTextLines(text)) {
                widest = std::max(widest, textWidthPixels(line, family, pixelSize, bold, italic));
            }
            return widest;
        }
        const GenericFamily generic = resolveFamily(family);
        const TtfFont* font = familyFace(family, bold, italic);
        double advances = 0.0;
        for (size_t i = 0; i < text.size();) {
            advances += charEmAdvance(font, generic, nextCodepoint(text, i));
        }
        return advances * pixelSize;
    }
    //=============================================================================
    double
    textHeightPixels(const std::wstring& text, const std::wstring& family, double pixelSize,
        bool bold, bool italic)
    {
        if (text.find(L'\n') != std::wstring::npos) {
            // Ink top of the first line to ink bottom of the last: full line height
            // for every line but the last, tight height for the last.
            // whole pixel line step (the reference line spacing): each added line grows the
            // rounded block by the same amount on every platform
            const std::vector<std::wstring> lines = splitTextLines(text);
            return (lines.size() - 1)
                * std::round(lineHeightPixels(family, pixelSize, bold, italic))
                + textHeightPixels(lines.back(), family, pixelSize, bold, italic);
        }
        // Ascent plus the descender band only when the text has a descender.
        const GenericFamily generic = resolveFamily(family);
        double ascent;
        double descentBand;
        const TtfFont* font = familyFace(family, bold, italic);
        if (font != nullptr) {
            // hhea ascent covers accents; the ink cap band Qt reports is tighter.
            ascent = std::min(font->ascent, 0.9);
            descentBand = font->descent;
        } else {
            fallbackVerticals(generic, ascent, descentBand);
        }
        bool hasDescender = false;
        for (wchar_t c : text) {
            if (c == L'g' || c == L'j' || c == L'p' || c == L'q' || c == L'y' || c == L'Q'
                || c == L',' || c == L';') {
                hasDescender = true;
                break;
            }
        }
        return pixelSize * (ascent + (hasDescender ? descentBand : 0.0));
    }
    //=============================================================================
    double
    lineHeightPixels(const std::wstring& family, double pixelSize, bool bold, bool italic)
    {
        const GenericFamily generic = resolveFamily(family);
        const TtfFont* font = familyFace(family, bold, italic);
        double ascent;
        double descent;
        if (font != nullptr) {
            ascent = font->ascent; // raw hhea values, no ink clamp
            descent = font->descent;
        } else {
            fallbackVerticals(generic, ascent, descent);
        }
        return pixelSize * (ascent + descent);
    }
    //=============================================================================
    double
    ascentPixels(const std::wstring& family, double pixelSize, bool bold, bool italic)
    {
        const GenericFamily generic = resolveFamily(family);
        const TtfFont* font = familyFace(family, bold, italic);
        double ascent;
        double descent;
        if (font != nullptr) {
            ascent = std::min(font->ascent, 0.9);
        } else {
            fallbackVerticals(generic, ascent, descent);
        }
        return pixelSize * ascent;
    }
    //=============================================================================
    double
    descentPixels(const std::wstring& family, double pixelSize, bool bold, bool italic)
    {
        const GenericFamily generic = resolveFamily(family);
        const TtfFont* font = familyFace(family, bold, italic);
        if (font != nullptr) {
            return pixelSize * font->descent;
        }
        double ascent;
        double descent;
        fallbackVerticals(generic, ascent, descent);
        return pixelSize * descent;
    }
    //=============================================================================
    double
    glyphAdvancePixels(
        char32_t ch, const std::wstring& family, double pixelSize, bool bold, bool italic)
    {
        const GenericFamily generic = resolveFamily(family);
        const TtfFont* font = familyFace(family, bold, italic);
        return charEmAdvance(font, generic, ch) * pixelSize;
    }
    //=============================================================================
    bool
    glyphInkBox(char32_t ch, const std::wstring& family, bool bold, bool italic, double& x0,
        double& y0, double& x1, double& y1)
    {
        x0 = y0 = x1 = y1 = 0.0;
        const TtfFont* font = familyFace(family, bold, italic);
        if (font == nullptr) {
            return false;
        }
        // a glyph the family lacks is measured on the face that draws it
        if (!font->hasGlyph(ch)) {
            font = fallbackGlyphFont(ch);
            if (font == nullptr) {
                return false;
            }
        }
        int ix0 = 0, iy0 = 0, ix1 = 0, iy1 = 0;
        if (!stbtt_GetCodepointBox(
                font->fontInfo(), static_cast<int>(ch), &ix0, &iy0, &ix1, &iy1)) {
            return true; // a glyph without ink, such as a space
        }
        const double scale = font->invUnitsPerEm();
        x0 = ix0 * scale;
        y0 = iy0 * scale;
        x1 = ix1 * scale;
        y1 = iy1 * scale;
        return true;
    }
    //=============================================================================
    bool
    fontHasGlyph(char32_t ch, const std::wstring& family, bool bold, bool italic)
    {
        const TtfFont* font = familyFace(family, bold, italic);
        return font != nullptr && font->hasGlyph(ch);
    }
    //=============================================================================
    bool
    fontFaceFile(const std::wstring& family, bool bold, bool italic,
        const std::vector<unsigned char>*& bytes, int& faceOffset)
    {
        const TtfFont* font = familyFace(family, bold, italic);
        if (font == nullptr) {
            return false;
        }
        bytes = &font->bytes();
        faceOffset = font->fontInfo()->fontstart;
        return true;
    }
    //=============================================================================
    int
    fontGlyphIndex(char32_t ch, const std::wstring& family, bool bold, bool italic)
    {
        const TtfFont* font = familyFace(family, bold, italic);
        return font == nullptr ? 0 : stbtt_FindGlyphIndex(font->fontInfo(), static_cast<int>(ch));
    }
    //=============================================================================
    bool
    hasRealFont(const std::wstring& family, bool bold, bool italic)
    {
        return familyFace(family, bold, italic) != nullptr;
    }
    //=============================================================================
    bool
    glyphBitmap(wchar_t ch, const std::wstring& family, double pixelSize, bool bold, bool italic,
        GlyphBitmap& out)
    {
        const TtfFont* font = familyFace(family, bold, italic);
        if (font == nullptr) {
            return false;
        }
        wchar_t drawChar = ch;
        double riseEm = 0.0;
        double drawScale = 1.0;
        const TtfFont* glyphFont = font;
        wchar_t base = 0;
        int kind = 0;
        if (!font->hasGlyph(ch)) {
            if (superSubBase(ch, base, kind)) {
                drawChar = base;
                drawScale = SUPERSUB_SCALE;
                riseEm = (kind > 0) ? SUPERSCRIPT_RISE : -SUBSCRIPT_DROP;
            } else {
                // E.g. CJK in an Arial figure. The glyph is scaled by the fallback
                // face's own em, so it lands on the same baseline.
                const TtfFont* fallback = fallbackGlyphFont(ch);
                if (fallback != nullptr) {
                    glyphFont = fallback;
                }
            }
        }
        const float scale = static_cast<float>(glyphFont->invUnitsPerEm() * pixelSize * drawScale);
        int gw = 0, gh = 0, gx = 0, gy = 0;
        unsigned char* bitmap = stbtt_GetCodepointBitmap(
            glyphFont->fontInfo(), scale, scale, static_cast<int>(drawChar), &gw, &gh, &gx, &gy);
        if (bitmap == nullptr) {
            out = GlyphBitmap {};
            return true; // glyph with no ink (e.g. space); advance still applies
        }
        out.width = gw;
        out.height = gh;
        out.xoffset = gx;
        // yoffset is measured downward from the baseline: raising subtracts the rise.
        out.yoffset = gy - static_cast<int>(std::lround(riseEm * pixelSize));
        out.alpha.assign(bitmap, bitmap + static_cast<size_t>(gw) * gh);
        stbtt_FreeBitmap(bitmap, nullptr);
        return true;
    }
    //=============================================================================
    bool
    glyphOutline(char32_t ch, const std::wstring& family, bool bold, bool italic,
        std::vector<GlyphOutlineStep>& outline, double& advance)
    {
        outline.clear();
        advance = 0.0;
        const TtfFont* font = familyFace(family, bold, italic);
        if (font == nullptr || !font->hasGlyph(ch)) {
            font = fallbackGlyphFont(ch);
        }
        if (font == nullptr) {
            return false;
        }
        const double scale = font->invUnitsPerEm();
        int adv = 0;
        int lsb = 0;
        stbtt_GetCodepointHMetrics(font->fontInfo(), static_cast<int>(ch), &adv, &lsb);
        advance = adv * scale;
        stbtt_vertex* vertices = nullptr;
        const int count
            = stbtt_GetCodepointShape(font->fontInfo(), static_cast<int>(ch), &vertices);
        for (int k = 0; k < count; ++k) {
            const stbtt_vertex& v = vertices[k];
            GlyphOutlineStep step;
            step.op = v.type == STBTT_vmove ? 'M'
                : v.type == STBTT_vline     ? 'L'
                : v.type == STBTT_vcurve    ? 'Q'
                                            : 'C';
            step.x = v.x * scale;
            step.y = v.y * scale;
            step.cx = v.cx * scale;
            step.cy = v.cy * scale;
            step.cx1 = v.cx1 * scale;
            step.cy1 = v.cy1 * scale;
            outline.push_back(step);
        }
        if (vertices != nullptr) {
            stbtt_FreeShape(font->fontInfo(), vertices);
        }
        return true;
    }
    //=============================================================================
    // Split on '\n' only; a '\r' left by a CRLF source would show as a missing glyph.
    std::vector<std::wstring>
    splitTextLines(const std::wstring& text)
    {
        std::vector<std::wstring> lines;
        std::wstring::size_type start = 0;
        while (true) {
            std::wstring::size_type stop = text.find(L'\n', start);
            std::wstring line = text.substr(
                start, (stop == std::wstring::npos) ? std::wstring::npos : stop - start);
            if (!line.empty() && line.back() == L'\r') {
                line.pop_back();
            }
            lines.push_back(line);
            if (stop == std::wstring::npos) {
                break;
            }
            start = stop + 1;
        }
        return lines;
    }
    //=============================================================================
    const std::vector<std::wstring>&
    installedFontFamilies()
    {
        static std::vector<std::wstring> families;
        static std::once_flag once;
        std::call_once(once, [] {
            for (const std::filesystem::path& folder : fontFolders()) {
                std::error_code ec;
                std::filesystem::recursive_directory_iterator it(
                    folder, std::filesystem::directory_options::skip_permission_denied, ec);
                for (; !ec && it != std::filesystem::recursive_directory_iterator();
                    it.increment(ec)) {
                    std::wstring extension = it->path().extension().wstring();
                    for (auto& c : extension) {
                        c = towlower(c);
                    }
                    if (extension == L".ttf" || extension == L".otf" || extension == L".ttc") {
                        readFontFamilies(it->path(), families);
                    }
                }
            }
            std::sort(families.begin(), families.end());
            families.erase(std::unique(families.begin(), families.end()), families.end());
        });
        return families;
    }
    //=============================================================================
    static std::string
    environmentValue(const char* name)
    {
#ifdef _MSC_VER
        char* value = nullptr;
        size_t len = 0;
        std::string result;
        if (_dupenv_s(&value, &len, name) == 0 && value != nullptr) {
            result = value;
            free(value);
        }
        return result;
#else
        const char* value = std::getenv(name);
        return value != nullptr ? std::string(value) : std::string();
#endif
    }
    //=============================================================================
    std::vector<std::filesystem::path>
    fontFolders()
    {
        std::vector<std::filesystem::path> folders;
        const std::string root = environmentValue("NELSON_ROOT_PATH");
        if (!root.empty()) {
            folders.push_back(std::filesystem::path(root) / "resources" / "fonts" / "liberation");
        }
#ifdef _WIN32
        folders.emplace_back(windowsFontsDir());
        const std::string local = environmentValue("LOCALAPPDATA");
        if (!local.empty()) {
            folders.push_back(std::filesystem::path(local) / "Microsoft" / "Windows" / "Fonts");
        }
#else
        const std::string home = environmentValue("HOME");
#if defined(__APPLE__)
        folders.emplace_back("/System/Library/Fonts");
        folders.emplace_back("/Library/Fonts");
        if (!home.empty()) {
            folders.push_back(std::filesystem::path(home) / "Library" / "Fonts");
        }
#else
        folders.emplace_back("/usr/share/fonts");
        folders.emplace_back("/usr/local/share/fonts");
        if (!home.empty()) {
            folders.push_back(std::filesystem::path(home) / ".fonts");
            folders.push_back(std::filesystem::path(home) / ".local" / "share" / "fonts");
        }
#endif
#endif
        return folders;
    }
    //=============================================================================
    // Only the table directory and the name table are read, not the whole file.
    void
    readFontFamilies(const std::filesystem::path& file, std::vector<std::wstring>& families)
    {
        std::vector<FaceName> faces;
        readFaceNames(file, faces);
        for (const FaceName& face : faces) {
            if (!face.family.empty() && face.family[0] != L'.' && face.family[0] != L'@') {
                families.push_back(face.family);
            }
        }
    }
    //=============================================================================
    // Family (name 1) and style (name 2) of every face of a font file or collection.
    void
    readFaceNames(const std::filesystem::path& file, std::vector<FaceName>& faces)
    {
        std::ifstream in(file, std::ios::binary);
        auto readAt = [&in](uint32_t offset, size_t count, std::vector<unsigned char>& out) {
            out.assign(count, 0);
            in.clear();
            in.seekg(offset);
            in.read(reinterpret_cast<char*>(out.data()), static_cast<std::streamsize>(count));
            return static_cast<size_t>(in.gcount()) == count;
        };
        auto be16 = [](const std::vector<unsigned char>& d, size_t i) {
            return static_cast<uint32_t>((d[i] << 8) | d[i + 1]);
        };
        auto be32 = [&be16](const std::vector<unsigned char>& d, size_t i) {
            return (be16(d, i) << 16) | be16(d, i + 2);
        };
        std::vector<unsigned char> header;
        if (!in || !readAt(0, 12, header)) {
            return;
        }
        std::vector<uint32_t> offsets = { 0 };
        if (header[0] == 't' && header[1] == 't' && header[2] == 'c' && header[3] == 'f') {
            const uint32_t count = std::min<uint32_t>(be32(header, 8), 64);
            std::vector<unsigned char> list;
            if (!readAt(12, count * 4, list)) {
                return;
            }
            offsets.clear();
            for (uint32_t k = 0; k < count; ++k) {
                offsets.push_back(be32(list, k * 4));
            }
        }
        for (size_t faceIndex = 0; faceIndex < offsets.size(); ++faceIndex) {
            const uint32_t offset = offsets[faceIndex];
            std::vector<unsigned char> directory;
            if (!readAt(offset, 12, directory)) {
                continue;
            }
            const uint32_t tableCount = std::min<uint32_t>(be16(directory, 4), 512);
            if (!readAt(offset + 12, tableCount * 16, directory)) {
                continue;
            }
            for (uint32_t k = 0; k < tableCount; ++k) {
                const size_t entry = k * 16;
                if (directory[entry] != 'n' || directory[entry + 1] != 'a'
                    || directory[entry + 2] != 'm' || directory[entry + 3] != 'e') {
                    continue;
                }
                std::vector<unsigned char> table;
                const uint32_t length = std::min<uint32_t>(be32(directory, entry + 12), 1 << 20);
                if (readAt(be32(directory, entry + 8), length, table)) {
                    FaceName face;
                    face.family = familyName(table, 1);
                    face.style = familyName(table, 2);
                    face.index = static_cast<int>(faceIndex);
                    faces.push_back(face);
                }
                break;
            }
        }
    }
    //=============================================================================
    // A name (1 the family, 2 the style) in English from the Windows records (UTF-16, big endian),
    // else from the Macintosh ones (one byte per character).
    std::wstring
    familyName(const std::vector<unsigned char>& table, uint32_t wantedId)
    {
        auto be16
            = [&table](size_t i) { return static_cast<uint32_t>((table[i] << 8) | table[i + 1]); };
        if (table.size() < 6) {
            return {};
        }
        const size_t count = be16(2);
        const size_t storage = be16(4);
        std::wstring macName;
        for (size_t k = 0; k < count && 6 + k * 12 + 12 <= table.size(); ++k) {
            const size_t record = 6 + k * 12;
            const uint32_t platform = be16(record);
            const uint32_t language = be16(record + 4);
            const uint32_t nameId = be16(record + 6);
            const size_t length = be16(record + 8);
            const size_t start = storage + be16(record + 10);
            if (nameId != wantedId || start + length > table.size()) {
                continue;
            }
            if (platform == 3 && language == 0x409) {
                std::wstring name;
                for (size_t i = 0; i + 1 < length; i += 2) {
                    char32_t unit = be16(start + i);
                    if (unit >= 0xD800 && unit <= 0xDBFF && i + 3 < length) {
                        const char32_t low = be16(start + i + 2);
                        unit = 0x10000 + ((unit - 0xD800) << 10) + (low - 0xDC00);
                        i += 2;
                    }
                    if (sizeof(wchar_t) == 2 && unit > 0xFFFF) {
                        name += static_cast<wchar_t>(0xD800 + ((unit - 0x10000) >> 10));
                        name += static_cast<wchar_t>(0xDC00 + ((unit - 0x10000) & 0x3FF));
                    } else {
                        name += static_cast<wchar_t>(unit);
                    }
                }
                return name;
            }
            if (platform == 1 && language == 0 && macName.empty()) {
                for (size_t i = 0; i < length; ++i) {
                    macName += static_cast<wchar_t>(table[start + i]);
                }
            }
        }
        return macName;
    }
    //=============================================================================
} // namespace FontMetrics
//=============================================================================
} // namespace Nelson
//=============================================================================
