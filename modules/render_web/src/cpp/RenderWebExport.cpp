//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define _USE_MATH_DEFINES
#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#endif
#include "RenderWeb.hpp"
#include "RenderWebMarkerGeometry.hpp"
#include "RenderWebTrueTypeSubset.hpp"
#include "characters_encoding.hpp"
#include "FontMetrics.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <iomanip>
#include <map>
#include <set>
#include <sstream>
#include <tuple>
#include <vector>
#define FMT_HEADER_ONLY
#include <fmt/format.h>
#define STBI_ONLY_PNG
#define STB_IMAGE_STATIC
#define STB_IMAGE_IMPLEMENTATION
#include "stb_image.h"
#define STBI_WRITE_NO_STDIO
#define STB_IMAGE_WRITE_STATIC
#define STB_IMAGE_WRITE_IMPLEMENTATION
#include "stb_image_write.h"
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    struct RasterColor
    {
        unsigned char r = 0, g = 0, b = 0;
        double a = 1.0;
    };
    //=============================================================================
    RasterColor
    parseCssColor(const std::string& css)
    {
        RasterColor color;
        const size_t open = css.find('(');
        if (open == std::string::npos) {
            return color;
        }
        int r = 0, g = 0, b = 0;
        double a = 1.0;
#ifdef _MSC_VER
        sscanf_s(css.c_str() + open, "(%d,%d,%d,%lf", &r, &g, &b, &a);
#else
        sscanf(css.c_str() + open, "(%d,%d,%d,%lf", &r, &g, &b, &a);
#endif
        auto clamp255
            = [](int v) { return static_cast<unsigned char>(v < 0 ? 0 : (v > 255 ? 255 : v)); };
        color.r = clamp255(r);
        color.g = clamp255(g);
        color.b = clamp255(b);
        color.a = a < 0.0 ? 0.0 : (a > 1.0 ? 1.0 : a);
        return color;
    }
    //=============================================================================
    std::vector<unsigned char>
    base64Decode(const std::string& in)
    {
        static const std::string alphabet
            = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
        std::vector<unsigned char> out;
        unsigned int value = 0;
        int bits = -8;
        for (char c : in) {
            const size_t pos = alphabet.find(c);
            if (pos == std::string::npos) {
                if (c == '=') {
                    break;
                }
                continue;
            }
            value = (value << 6) | static_cast<unsigned int>(pos);
            bits += 6;
            if (bits >= 0) {
                out.push_back(static_cast<unsigned char>((value >> bits) & 0xFF));
                bits -= 8;
            }
        }
        return out;
    }
    //=============================================================================
    std::string
    base64Encode(const std::vector<unsigned char>& bytes)
    {
        static constexpr char alphabet[]
            = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
        std::string out;
        out.reserve((bytes.size() + 2) / 3 * 4);
        for (size_t i = 0; i < bytes.size(); i += 3) {
            const unsigned int value = (static_cast<unsigned int>(bytes[i]) << 16)
                | (i + 1 < bytes.size() ? static_cast<unsigned int>(bytes[i + 1]) << 8 : 0)
                | (i + 2 < bytes.size() ? static_cast<unsigned int>(bytes[i + 2]) : 0);
            out.push_back(alphabet[(value >> 18) & 63]);
            out.push_back(alphabet[(value >> 12) & 63]);
            out.push_back(i + 1 < bytes.size() ? alphabet[(value >> 6) & 63] : '=');
            out.push_back(i + 2 < bytes.size() ? alphabet[value & 63] : '=');
        }
        return out;
    }
    //=============================================================================
    std::string
    xmlEscape(const std::string& in)
    {
        std::string out;
        out.reserve(in.size());
        for (char c : in) {
            switch (c) {
            case '&':
                out += "&amp;";
                break;
            case '<':
                out += "&lt;";
                break;
            case '>':
                out += "&gt;";
                break;
            case '"':
                out += "&quot;";
                break;
            default:
                out += c;
                break;
            }
        }
        return out;
    }
    //=============================================================================
    // "rgba(r,g,b,a)" for the i-th packed colour, in the format of
    // RenderWeb::colorString.
    std::string
    batchColorCss(const std::vector<uint8_t>& rgba, size_t i)
    {
        return "rgba(" + std::to_string(static_cast<int>(rgba[i * 4])) + ","
            + std::to_string(static_cast<int>(rgba[i * 4 + 1])) + ","
            + std::to_string(static_cast<int>(rgba[i * 4 + 2])) + ","
            + std::to_string(rgba[i * 4 + 3] / 255.0) + ")";
    }
    //=============================================================================
    RasterColor
    batchRasterColor(const std::vector<uint8_t>& rgba, size_t i)
    {
        RasterColor color;
        color.r = rgba[i * 4];
        color.g = rgba[i * 4 + 1];
        color.b = rgba[i * 4 + 2];
        color.a = rgba[i * 4 + 3] / 255.0;
        return color;
    }
    //=============================================================================
    // One SVG element per marker of a "points" batch, with the geometry the page
    // draws (markerShapeGeometry). A face-less shape (plus, cross,
    // asterisk) is stroked in the outline colour, or in the face colour when only
    // that one was given.
    void
    appendSvgMarkers(std::ostringstream& svg, const WebDrawPrimitive& p)
    {
        const size_t pointCount = p.pointRadii.size();
        const bool hasFace = p.pointColors.size() == pointCount * 4;
        const bool hasEdge = p.pointEdgeColors.size() == pointCount * 4;
        if (!hasFace && !hasEdge) {
            return;
        }
        const double edgeWidth = std::max(1.0, p.pointEdgeWidth);
        std::vector<std::pair<double, double>> poly;
        std::vector<std::array<double, 4>> segs;
        for (size_t i = 0; i < pointCount; ++i) {
            const double cx = p.pointCenters[i * 2];
            const double cy = p.pointCenters[i * 2 + 1];
            const double r = p.pointRadii[i];
            const MarkerGeom geom = markerShapeGeometry(p.pointShape, cx, cy, r, poly, segs);
            if (geom == MarkerGeom::Strokes) {
                const std::string stroke
                    = batchColorCss(hasEdge ? p.pointEdgeColors : p.pointColors, i);
                for (const auto& s : segs) {
                    svg << "<line x1=\"" << s[0] << "\" y1=\"" << s[1] << "\" x2=\"" << s[2]
                        << "\" y2=\"" << s[3] << "\" stroke=\"" << stroke << "\" stroke-width=\""
                        << edgeWidth << "\"/>\n";
                }
                continue;
            }
            if (geom == MarkerGeom::Disc) {
                svg << "<circle cx=\"" << cx << "\" cy=\"" << cy << "\" r=\"" << r << "\"";
            } else {
                svg << "<polygon points=\"";
                for (const auto& pt : poly) {
                    svg << pt.first << "," << pt.second << " ";
                }
                svg << "\"";
            }
            svg << " fill=\"" << (hasFace ? batchColorCss(p.pointColors, i) : std::string("none"))
                << "\"";
            if (hasEdge) {
                svg << " stroke=\"" << batchColorCss(p.pointEdgeColors, i) << "\" stroke-width=\""
                    << edgeWidth << "\"";
            }
            svg << "/>\n";
        }
    }
    //=============================================================================
} // namespace
//=============================================================================
NLSRENDERWEB_IMPEXP bool
webPrimitivesToSvgFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename, double displayScale)
{
    // The viewBox carries the internal (export DPI) resolution so every coordinate
    // maps 1:1. The declared width/height are the logical figure size, so a viewer
    // shows the content at its intended size with the extra resolution kept as
    // sub-pixel detail. Both come from the same factor, so their ratio matches the
    // viewBox.
    const double declaredWidth = width * displayScale;
    const double declaredHeight = height * displayScale;
    std::ostringstream svg;
    svg << "<svg width=\"" << declaredWidth << "\" height=\"" << declaredHeight
        << "\" viewBox=\"0 0 " << width << " " << height
        << "\" xmlns=\"http://www.w3.org/2000/svg\">\n";
    // A standalone SVG must carry the faces it names. Only embed bundled
    // Liberation families and styles actually used by this figure.
    std::set<std::tuple<std::string, bool, bool>> usedFaces;
    for (const WebDrawPrimitive& p : primitives) {
        if (p.kind != "text") {
            continue;
        }
        for (const char* family : { "Liberation Sans", "Liberation Serif", "Liberation Mono" }) {
            if (p.fontFamily.rfind(family, 0) == 0) {
                usedFaces.emplace(family, p.fontBold, p.fontItalic);
                break;
            }
        }
    }
    if (!usedFaces.empty()) {
        svg << "<defs><style type=\"text/css\">\n";
        for (const auto& [family, bold, italic] : usedFaces) {
            const std::vector<unsigned char>* bytes = nullptr;
            int faceOffset = 0;
            if (!FontMetrics::fontFaceFile(utf8_to_wstring(family), bold, italic, bytes, faceOffset)
                || bytes == nullptr || faceOffset != 0) {
                continue;
            }
            svg << "@font-face{font-family:'" << family << "';font-weight:"
                << (bold ? "bold" : "normal") << ";font-style:"
                << (italic ? "italic" : "normal")
                << ";src:url(data:font/ttf;base64," << base64Encode(*bytes)
                << ") format('truetype')}\n";
        }
        svg << "</style></defs>\n";
    }
    svg << "<rect x=\"0\" y=\"0\" width=\"" << width << "\" height=\"" << height
        << "\" fill=\"#ffffff\"/>\n";
    auto dashAttr = [](const std::vector<double>& dash) {
        if (dash.empty()) {
            return std::string();
        }
        std::string out = " stroke-dasharray=\"";
        for (size_t i = 0; i < dash.size(); ++i) {
            if (i > 0) {
                out += ",";
            }
            out += std::to_string(dash[i]);
        }
        return out + "\"";
    };
    for (const WebDrawPrimitive& p : primitives) {
        if (p.kind == "rect") {
            svg << "<rect x=\"" << p.x << "\" y=\"" << p.y << "\" width=\"" << p.w << "\" height=\""
                << p.h << "\" fill=\"" << p.color << "\"/>\n";
        } else if (p.kind == "line") {
            svg << "<line x1=\"" << p.x1 << "\" y1=\"" << p.y1 << "\" x2=\"" << p.x2 << "\" y2=\""
                << p.y2 << "\" stroke=\"" << p.color << "\" stroke-width=\""
                << std::max(1.0, p.width) << "\"" << dashAttr(p.dash) << "/>\n";
        } else if (p.kind == "segments") {
            for (size_t index = 0; index + 1 < p.points.size(); index += 2) {
                svg << "<line x1=\"" << p.points[index].first << "\" y1=\""
                    << p.points[index].second << "\" x2=\"" << p.points[index + 1].first
                    << "\" y2=\"" << p.points[index + 1].second << "\" stroke=\"" << p.color
                    << "\" stroke-width=\"" << std::max(1.0, p.width) << "\"" << dashAttr(p.dash)
                    << "/>\n";
            }
        } else if (p.kind == "polyline" || p.kind == "polygon") {
            svg << "<" << p.kind << " points=\"";
            for (const auto& pt : p.points) {
                svg << pt.first << "," << pt.second << " ";
            }
            svg << "\"";
            if (p.kind == "polyline") {
                svg << " fill=\"none\" stroke=\"" << p.color << "\" stroke-width=\""
                    << std::max(1.0, p.width) << "\"" << dashAttr(p.dash);
            } else {
                // Even-odd, as the raster fills a self-intersecting face.
                svg << " fill=\"" << p.color << "\" fill-rule=\"evenodd\"";
                if (!p.stroke.empty()) {
                    svg << " stroke=\"" << p.stroke << "\" stroke-width=\""
                        << std::max(1.0, p.width) << "\"";
                }
            }
            svg << "/>\n";
        } else if (p.kind == "image") {
            // pixelated keeps a small CData raster (imagesc, heatmap cells) as crisp blocks.
            svg << "<image x=\"" << p.x << "\" y=\"" << p.y << "\" width=\"" << p.w
                << "\" height=\"" << p.h << "\" preserveAspectRatio=\"none\""
                << " image-rendering=\"pixelated\" href=\"" << p.image << "\"/>\n";
        } else if (p.kind == "text") {
            const char* anchor
                = p.align == "center" ? "middle" : (p.align == "right" ? "end" : "start");
            svg << "<text ";
            if (p.rotation != 0.0) {
                svg << "x=\"0\" y=\"0\" transform=\"translate(" << p.x << "," << p.y << ") rotate("
                    << -p.rotation << ")\"";
            } else {
                svg << "x=\"" << p.x << "\" y=\"" << p.y << "\"";
            }
            svg << " fill=\"" << p.color << "\" font-size=\"" << p.size << "\" font-family=\""
                << p.fontFamily << "\"";
            if (p.fontBold) {
                svg << " font-weight=\"bold\"";
            }
            if (p.fontItalic) {
                svg << " font-style=\"italic\"";
            }
            svg << " text-anchor=\"" << anchor << "\">" << xmlEscape(p.text) << "</text>\n";
        } else if (p.kind == "points") {
            appendSvgMarkers(svg, p);
        } else if (p.kind == "rects") {
            // Batched bar/histogram rectangles with one shared style: set once on a
            // <g>, then a bare <rect> per bar (keeps a dense histogram small).
            const size_t rectCount = p.rectXYWH.size() / 4;
            if (rectCount != 0 && (!p.color.empty() || !p.stroke.empty())) {
                svg << "<g fill=\"" << (p.color.empty() ? std::string("none") : p.color) << "\"";
                if (!p.stroke.empty()) {
                    svg << " stroke=\"" << p.stroke << "\" stroke-width=\""
                        << std::max(1.0, p.width) << "\"" << dashAttr(p.dash);
                }
                svg << ">\n";
                for (size_t i = 0; i < rectCount; ++i) {
                    svg << "<rect x=\"" << p.rectXYWH[i * 4] << "\" y=\"" << p.rectXYWH[i * 4 + 1]
                        << "\" width=\"" << p.rectXYWH[i * 4 + 2] << "\" height=\""
                        << p.rectXYWH[i * 4 + 3] << "\"/>\n";
                }
                svg << "</g>\n";
            }
        }
    }
    svg << "</svg>\n";
    std::ofstream out(std::filesystem::path(filename), std::ios::binary | std::ios::trunc);
    if (!out.is_open()) {
        return false;
    }
    const std::string markup = svg.str();
    out.write(markup.data(), static_cast<std::streamsize>(markup.size()));
    return out.good();
}
//=============================================================================
namespace {
    //=============================================================================
    struct PdfImage
    {
        int width = 0;
        int height = 0;
        std::vector<unsigned char> zrgb;
    };
    //=============================================================================
    // A font face embedded in a PDF file, and the glyphs its texts use.
    struct PdfFace
    {
        std::wstring family;
        bool bold = false;
        bool italic = false;
        const std::vector<unsigned char>* bytes = nullptr;
        int offset = 0;
        std::set<int> glyphs;
        // the character each glyph draws, for copying the text out of the file
        std::map<int, char32_t> characters;
    };
    //=============================================================================
    struct PdfScene
    {
        explicit PdfScene(double pageHeight) : height(pageHeight)
        {
            content << std::fixed << std::setprecision(4) << "0.75 0 0 0.75 0 0 cm\n";
        }
        double height;
        std::ostringstream content;
        std::vector<PdfImage> images;
        std::vector<std::string> fonts;
        // images drawn in gray levels
        bool grayImages = false;
        // texts drawn with the faces of the figure, embedded, instead of the standard fonts
        bool embedFonts = false;
        std::vector<PdfFace> faces;
    };
    //=============================================================================
    std::string
    pdfColor(const RasterColor& color, const char* operation)
    {
        std::ostringstream output;
        output << color.r / 255.0 << " " << color.g / 255.0 << " " << color.b / 255.0 << " "
               << operation << "\n";
        return output.str();
    }
    //=============================================================================
    // Sets the dash pattern of the next strokes; a solid pattern writes nothing.
    void
    appendPdfDash(std::ostream& output, const std::vector<double>& dash)
    {
        if (dash.empty()) {
            return;
        }
        output << "[";
        for (double distance : dash) {
            output << distance << " ";
        }
        output << "] 0 d\n";
    }
    //=============================================================================
    // Byte of a character in the WinAnsi encoding of the standard fonts, -1 when it has none.
    int
    winAnsiCode(wchar_t character)
    {
        if ((character >= 32 && character < 127) || (character >= 160 && character < 256)) {
            return static_cast<int>(character);
        }
        static const std::map<wchar_t, int> extra
            = { { 0x20AC, 0x80 }, { 0x201A, 0x82 }, { 0x0192, 0x83 }, { 0x201E, 0x84 },
                  { 0x2026, 0x85 }, { 0x2020, 0x86 }, { 0x2021, 0x87 }, { 0x02C6, 0x88 },
                  { 0x2030, 0x89 }, { 0x0160, 0x8A }, { 0x2039, 0x8B }, { 0x0152, 0x8C },
                  { 0x017D, 0x8E }, { 0x2018, 0x91 }, { 0x2019, 0x92 }, { 0x201C, 0x93 },
                  { 0x201D, 0x94 }, { 0x2022, 0x95 }, { 0x2013, 0x96 }, { 0x2014, 0x97 },
                  { 0x02DC, 0x98 }, { 0x2122, 0x99 }, { 0x0161, 0x9A }, { 0x203A, 0x9B },
                  { 0x0153, 0x9C }, { 0x017E, 0x9E }, { 0x0178, 0x9F } };
        auto found = extra.find(character);
        return found == extra.end() ? -1 : found->second;
    }
    //=============================================================================
    // Byte of a character in the standard Symbol font (Greek letters, operators, relations,
    // arrows), -1 when it has none.
    int
    symbolCode(wchar_t character)
    {
        // Greek letters in the order of the Symbol font: A to Z, then a to z
        static const wchar_t upper[] = L"\u0391\u0392\u03A7\u0394\u0395\u03A6\u0393\u0397\u0399"
                                       L"\u03D1\u039A\u039B\u039C\u039D\u039F\u03A0\u0398"
                                       L"\u03A1\u03A3\u03A4\u03A5\u03C2\u03A9\u039E\u03A8"
                                       L"\u0396";
        static const wchar_t lower[] = L"\u03B1\u03B2\u03C7\u03B4\u03B5\u03C6\u03B3\u03B7\u03B9"
                                       L"\u03D5\u03BA\u03BB\u03BC\u03BD\u03BF\u03C0\u03B8"
                                       L"\u03C1\u03C3\u03C4\u03C5\u03D6\u03C9\u03BE\u03C8"
                                       L"\u03B6";
        for (int k = 0; k < 26; ++k) {
            if (character == upper[k]) {
                return 0x41 + k;
            }
            if (character == lower[k]) {
                return 0x61 + k;
            }
        }
        static const std::map<wchar_t, int> symbols
            = { { 0x03F5, 0x65 }, { 0x2200, 0x22 }, { 0x2203, 0x24 }, { 0x220B, 0x27 },
                  { 0x2217, 0x2A }, { 0x2212, 0x2D }, { 0x2245, 0x40 }, { 0x2234, 0x5C },
                  { 0x22A5, 0x5E }, { 0x2223, 0x7C }, { 0x223C, 0x7E }, { 0x03D2, 0xA1 },
                  { 0x2032, 0xA2 }, { 0x2264, 0xA3 }, { 0x2044, 0xA4 }, { 0x221E, 0xA5 },
                  { 0x2663, 0xA7 }, { 0x2666, 0xA8 }, { 0x2665, 0xA9 }, { 0x2660, 0xAA },
                  { 0x2194, 0xAB }, { 0x2190, 0xAC }, { 0x2191, 0xAD }, { 0x2192, 0xAE },
                  { 0x2193, 0xAF }, { 0x2033, 0xB2 }, { 0x2265, 0xB3 }, { 0x221D, 0xB5 },
                  { 0x2202, 0xB6 }, { 0x2260, 0xB9 }, { 0x2261, 0xBA }, { 0x2248, 0xBB },
                  { 0x21B5, 0xBF }, { 0x2135, 0xC0 }, { 0x2111, 0xC1 }, { 0x211C, 0xC2 },
                  { 0x2118, 0xC3 }, { 0x2297, 0xC4 }, { 0x2295, 0xC5 }, { 0x2205, 0xC6 },
                  { 0x2229, 0xC7 }, { 0x222A, 0xC8 }, { 0x2283, 0xC9 }, { 0x2287, 0xCA },
                  { 0x2284, 0xCB }, { 0x2282, 0xCC }, { 0x2286, 0xCD }, { 0x2208, 0xCE },
                  { 0x2209, 0xCF }, { 0x2220, 0xD0 }, { 0x2207, 0xD1 }, { 0x220F, 0xD5 },
                  { 0x221A, 0xD6 }, { 0x22C5, 0xD7 }, { 0x2227, 0xD9 }, { 0x2228, 0xDA },
                  { 0x21D4, 0xDB }, { 0x21D0, 0xDC }, { 0x21D1, 0xDD }, { 0x21D2, 0xDE },
                  { 0x21D3, 0xDF }, { 0x25CA, 0xE0 }, { 0x2329, 0xE1 }, { 0x27E8, 0xE1 },
                  { 0x2211, 0xE5 }, { 0x232A, 0xF1 }, { 0x27E9, 0xF1 }, { 0x222B, 0xF2 } };
        auto found = symbols.find(character);
        return found == symbols.end() ? -1 : found->second;
    }
    //=============================================================================
    // Slant of an oblique font: tan(12 degrees).
    constexpr double ITALIC_SLANT = 0.2126;
    //=============================================================================
    // A piece of a text drawn with one font: the text font, or the Symbol font.
    struct PdfTextRun
    {
        bool symbol = false;
        std::string bytes;
    };
    //=============================================================================
    void
    appendPdfByte(std::string& output, int code)
    {
        if (code == '(' || code == ')' || code == '\\') {
            output += '\\';
            output += static_cast<char>(code);
        } else if (code >= 128) {
            // octal escape keeps the content stream plain ASCII; a code is one byte
            output += fmt::format("\\{:03o}", static_cast<unsigned int>(code) & 0xFFu);
        } else {
            output += static_cast<char>(code);
        }
    }
    //=============================================================================
    // Runs of a text: what the text font has, what the Symbol font has; '?' for the rest.
    std::vector<PdfTextRun>
    pdfTextRuns(const std::string& utf8)
    {
        std::vector<PdfTextRun> runs;
        for (wchar_t character : utf8_to_wstring(utf8)) {
            int code = winAnsiCode(character);
            bool symbol = false;
            if (code < 0) {
                code = symbolCode(character);
                symbol = code >= 0;
            }
            if (code < 0) {
                code = '?';
            }
            if (runs.empty() || runs.back().symbol != symbol) {
                runs.push_back({ symbol, std::string() });
            }
            appendPdfByte(runs.back().bytes, code);
        }
        return runs;
    }
    //=============================================================================
    size_t
    pdfFontIndex(PdfScene& scene, const std::string& name)
    {
        auto found = std::find(scene.fonts.begin(), scene.fonts.end(), name);
        if (found != scene.fonts.end()) {
            return static_cast<size_t>(found - scene.fonts.begin()) + 1;
        }
        scene.fonts.push_back(name);
        return scene.fonts.size();
    }
    //=============================================================================
    size_t
    pdfFont(PdfScene& scene, const WebDrawPrimitive& primitive)
    {
        const bool bold = primitive.fontBold;
        const bool italic = primitive.fontItalic;
        std::string name;
        if (primitive.fontFamily == "serif"
            || primitive.fontFamily.rfind("Liberation Serif", 0) == 0) {
            name = bold ? (italic ? "Times-BoldItalic" : "Times-Bold")
                        : (italic ? "Times-Italic" : "Times-Roman");
        } else if (primitive.fontFamily == "monospace"
            || primitive.fontFamily.rfind("Liberation Mono", 0) == 0
            || primitive.fontFamily.find("Courier") != std::string::npos) {
            name = bold ? (italic ? "Courier-BoldOblique" : "Courier-Bold")
                        : (italic ? "Courier-Oblique" : "Courier");
        } else {
            name = bold ? (italic ? "Helvetica-BoldOblique" : "Helvetica-Bold")
                        : (italic ? "Helvetica-Oblique" : "Helvetica");
        }
        return pdfFontIndex(scene, name);
    }
    //=============================================================================
    bool
    appendPdfPath(PdfScene& scene, const WebDrawPrimitive& primitive)
    {
        auto& output = scene.content;
        if (primitive.kind == "rect") {
            output << pdfColor(parseCssColor(primitive.color), "rg") << primitive.x << " "
                   << scene.height - primitive.y - primitive.h << " " << primitive.w << " "
                   << primitive.h << " re f\n";
            return true;
        }
        if (primitive.kind == "rects") {
            // Batched bar/histogram rectangles: the shared colour/line state is set
            // once, then one `re` per bar with the paint operator (fill, stroke or both).
            const size_t rectCount = primitive.rectXYWH.size() / 4;
            const bool hasFill = !primitive.color.empty();
            const bool hasStroke = !primitive.stroke.empty();
            if (rectCount == 0 || (!hasFill && !hasStroke)) {
                return true;
            }
            if (hasFill) {
                output << pdfColor(parseCssColor(primitive.color), "rg");
            }
            if (hasStroke) {
                output << pdfColor(parseCssColor(primitive.stroke), "RG")
                       << std::max(0.25, primitive.width) << " w\n";
                appendPdfDash(output, primitive.dash);
            }
            const char* op = (hasFill && hasStroke) ? "B" : (hasFill ? "f" : "S");
            for (size_t i = 0; i < rectCount; ++i) {
                const double x = primitive.rectXYWH[i * 4];
                const double y = primitive.rectXYWH[i * 4 + 1];
                const double w = primitive.rectXYWH[i * 4 + 2];
                const double h = primitive.rectXYWH[i * 4 + 3];
                output << x << " " << scene.height - y - h << " " << w << " " << h << " re " << op
                       << "\n";
            }
            if (hasStroke && !primitive.dash.empty()) {
                output << "[] 0 d\n";
            }
            return true;
        }
        if (primitive.kind == "polygon") {
            if (primitive.points.size() < 3) {
                return true;
            }
            output << pdfColor(parseCssColor(primitive.color), "rg");
            const bool stroked = !primitive.stroke.empty();
            if (stroked) {
                output << pdfColor(parseCssColor(primitive.stroke), "RG")
                       << std::max(0.25, primitive.width) << " w\n";
            }
            output << primitive.points[0].first << " " << scene.height - primitive.points[0].second
                   << " m\n";
            for (size_t index = 1; index < primitive.points.size(); ++index) {
                output << primitive.points[index].first << " "
                       << scene.height - primitive.points[index].second << " l\n";
            }
            output << "h " << (stroked ? "B*" : "f*") << "\n";
            return true;
        }
        if (primitive.kind != "line" && primitive.kind != "segments"
            && primitive.kind != "polyline") {
            return false;
        }
        output << pdfColor(parseCssColor(primitive.color), "RG") << std::max(0.25, primitive.width)
               << " w\n";
        appendPdfDash(output, primitive.dash);
        if (primitive.kind == "line") {
            output << primitive.x1 << " " << scene.height - primitive.y1 << " m " << primitive.x2
                   << " " << scene.height - primitive.y2 << " l S\n";
        } else if (primitive.kind == "segments") {
            for (size_t index = 0; index + 1 < primitive.points.size(); index += 2) {
                output << primitive.points[index].first << " "
                       << scene.height - primitive.points[index].second << " m "
                       << primitive.points[index + 1].first << " "
                       << scene.height - primitive.points[index + 1].second << " l S\n";
            }
        } else if (!primitive.points.empty()) {
            output << primitive.points[0].first << " " << scene.height - primitive.points[0].second
                   << " m\n";
            for (size_t index = 1; index < primitive.points.size(); ++index) {
                output << primitive.points[index].first << " "
                       << scene.height - primitive.points[index].second << " l\n";
            }
            output << "S\n";
        }
        if (!primitive.dash.empty()) {
            output << "[] 0 d\n";
        }
        return true;
    }
    //=============================================================================
    // One path per marker of a "points" batch, with the same geometry as the
    // raster and the SVG writer. The geometry is built in screen space (y down)
    // and every y is flipped into PDF space; a disc is four cubic Bezier arcs.
    void
    appendPdfMarkers(PdfScene& scene, const WebDrawPrimitive& p)
    {
        const size_t pointCount = p.pointRadii.size();
        const bool hasFace = p.pointColors.size() == pointCount * 4;
        const bool hasEdge = p.pointEdgeColors.size() == pointCount * 4;
        if (!hasFace && !hasEdge) {
            return;
        }
        auto& output = scene.content;
        const double H = scene.height;
        output << std::max(0.25, p.pointEdgeWidth) << " w\n";
        const char* paint = hasFace ? (hasEdge ? "B" : "f") : "S";
        std::vector<std::pair<double, double>> poly;
        std::vector<std::array<double, 4>> segs;
        for (size_t i = 0; i < pointCount; ++i) {
            const double cx = p.pointCenters[i * 2];
            const double cy = p.pointCenters[i * 2 + 1];
            const double r = p.pointRadii[i];
            const MarkerGeom geom = markerShapeGeometry(p.pointShape, cx, cy, r, poly, segs);
            if (geom == MarkerGeom::Strokes) {
                output << pdfColor(
                    batchRasterColor(hasEdge ? p.pointEdgeColors : p.pointColors, i), "RG");
                for (const auto& s : segs) {
                    output << s[0] << " " << H - s[1] << " m " << s[2] << " " << H - s[3]
                           << " l S\n";
                }
                continue;
            }
            if (hasFace) {
                output << pdfColor(batchRasterColor(p.pointColors, i), "rg");
            }
            if (hasEdge) {
                output << pdfColor(batchRasterColor(p.pointEdgeColors, i), "RG");
            }
            if (geom == MarkerGeom::Disc) {
                const double k = 0.5523 * r;
                const double y = H - cy;
                output << cx + r << " " << y << " m\n"
                       << cx + r << " " << y + k << " " << cx + k << " " << y + r << " " << cx
                       << " " << y + r << " c\n"
                       << cx - k << " " << y + r << " " << cx - r << " " << y + k << " " << cx - r
                       << " " << y << " c\n"
                       << cx - r << " " << y - k << " " << cx - k << " " << y - r << " " << cx
                       << " " << y - r << " c\n"
                       << cx + k << " " << y - r << " " << cx + r << " " << y - k << " " << cx + r
                       << " " << y << " c\n";
            } else {
                output << poly[0].first << " " << H - poly[0].second << " m\n";
                for (size_t index = 1; index < poly.size(); ++index) {
                    output << poly[index].first << " " << H - poly[index].second << " l\n";
                }
            }
            output << "h " << paint << "\n";
        }
    }
    //=============================================================================
    void
    appendPdfImage(PdfScene& scene, const WebDrawPrimitive& primitive)
    {
        const size_t position = primitive.image.find("base64,");
        if (position == std::string::npos) {
            return;
        }
        const std::vector<unsigned char> bytes = base64Decode(primitive.image.substr(position + 7));
        int width = 0;
        int height = 0;
        int channels = 0;
        unsigned char* pixels = bytes.empty()
            ? nullptr
            : stbi_load_from_memory(
                  bytes.data(), static_cast<int>(bytes.size()), &width, &height, &channels, 3);
        if (!pixels) {
            return;
        }
        if (scene.grayImages) {
            for (size_t index = 0; index < static_cast<size_t>(width) * height; ++index) {
                unsigned char* rgb = pixels + index * 3;
                const auto level = static_cast<unsigned char>(
                    std::lround(0.2989 * rgb[0] + 0.587 * rgb[1] + 0.114 * rgb[2]));
                rgb[0] = rgb[1] = rgb[2] = level;
            }
        }
        int compressedSize = 0;
        unsigned char* compressed
            = stbi_zlib_compress(pixels, width * height * 3, &compressedSize, 8);
        stbi_image_free(pixels);
        if (!compressed) {
            return;
        }
        PdfImage image;
        image.width = width;
        image.height = height;
        image.zrgb.assign(compressed, compressed + compressedSize);
        STBIW_FREE(compressed);
        scene.images.push_back(std::move(image));
        scene.content << "q " << primitive.w << " 0 0 " << primitive.h << " " << primitive.x << " "
                      << scene.height - primitive.y - primitive.h << " cm /Im"
                      << scene.images.size() << " Do Q\n";
    }
    //=============================================================================
    void
    appendPdfGlyphOutline(std::ostringstream& output,
        const std::vector<FontMetrics::GlyphOutlineStep>& outline, double size, double c, double s,
        double x, double y)
    {
        if (outline.empty()) {
            return;
        }
        output << "q " << c << " " << s << " " << -s << " " << c << " " << x << " " << y << " cm\n";
        double penX = 0.;
        double penY = 0.;
        for (const FontMetrics::GlyphOutlineStep& step : outline) {
            const double px = step.x * size;
            const double py = step.y * size;
            if (step.op == 'M') {
                output << px << " " << py << " m\n";
            } else if (step.op == 'L') {
                output << px << " " << py << " l\n";
            } else if (step.op == 'Q') {
                // the quadratic curve of the font as the cubic one of the page
                const double qx = step.cx * size;
                const double qy = step.cy * size;
                output << penX + 2. / 3. * (qx - penX) << " " << penY + 2. / 3. * (qy - penY) << " "
                       << px + 2. / 3. * (qx - px) << " " << py + 2. / 3. * (qy - py) << " " << px
                       << " " << py << " c\n";
            } else {
                output << step.cx * size << " " << step.cy * size << " " << step.cx1 * size << " "
                       << step.cy1 * size << " " << px << " " << py << " c\n";
            }
            penX = px;
            penY = py;
        }
        output << "f Q\n";
    }
    //=============================================================================
    // Pieces of a text: what the standard fonts draw, and each character they lack.
    struct PdfTextPiece
    {
        std::wstring text;
        bool missing = false;
    };
    //=============================================================================
    std::vector<PdfTextPiece>
    pdfTextPieces(const std::wstring& text)
    {
        std::vector<PdfTextPiece> pieces;
        for (size_t i = 0; i < text.size();) {
            const size_t start = i;
            const char32_t character = FontMetrics::nextCodepoint(text, i);
            const std::wstring piece = text.substr(start, i - start);
            const bool missing = character > 0xFFFF
                || (winAnsiCode(static_cast<wchar_t>(character)) < 0
                    && symbolCode(static_cast<wchar_t>(character)) < 0);
            if (missing || pieces.empty() || pieces.back().missing) {
                pieces.push_back({ piece, missing });
            } else {
                pieces.back().text += piece;
            }
        }
        return pieces;
    }
    //=============================================================================
    // Number of the embedded face of a family and style, 0 when no font file can be embedded.
    size_t
    pdfFaceIndex(PdfScene& scene, const std::wstring& family, bool bold, bool italic)
    {
        for (size_t index = 0; index < scene.faces.size(); ++index) {
            const PdfFace& face = scene.faces[index];
            if (face.family == family && face.bold == bold && face.italic == italic) {
                return face.bytes ? index + 1 : 0;
            }
        }
        PdfFace face;
        face.family = family;
        face.bold = bold;
        face.italic = italic;
        const std::vector<unsigned char>* bytes = nullptr;
        int offset = 0;
        TrueTypeSubset probe;
        if (FontMetrics::fontFaceFile(family, bold, italic, bytes, offset)
            && subsetTrueType(*bytes, offset, {}, probe)) {
            face.bytes = bytes;
            face.offset = offset;
        }
        scene.faces.push_back(face);
        return face.bytes ? scene.faces.size() : 0;
    }
    //=============================================================================
    // Pieces of a text for an embedded face: what the face draws, and each character it lacks.
    std::vector<PdfTextPiece>
    pdfFaceTextPieces(const std::wstring& text, const std::wstring& family, bool bold, bool italic)
    {
        std::vector<PdfTextPiece> pieces;
        for (size_t i = 0; i < text.size();) {
            const size_t start = i;
            const char32_t character = FontMetrics::nextCodepoint(text, i);
            const std::wstring piece = text.substr(start, i - start);
            const bool missing = FontMetrics::fontGlyphIndex(character, family, bold, italic) == 0;
            if (missing || pieces.empty() || pieces.back().missing) {
                pieces.push_back({ piece, missing });
            } else {
                pieces.back().text += piece;
            }
        }
        return pieces;
    }
    //=============================================================================
    // The glyph numbers of a text in an embedded face, as a hexadecimal string.
    std::string
    pdfFaceGlyphs(PdfFace& face, const std::wstring& text)
    {
        std::string hex = "<";
        for (size_t i = 0; i < text.size();) {
            const char32_t character = FontMetrics::nextCodepoint(text, i);
            const int glyph
                = FontMetrics::fontGlyphIndex(character, face.family, face.bold, face.italic);
            face.glyphs.insert(glyph);
            face.characters.emplace(glyph, character);
            hex += fmt::format("{:04X}", glyph & 0xFFFF);
        }
        return hex + ">";
    }
    //=============================================================================
    void
    appendPdfText(PdfScene& scene, const WebDrawPrimitive& primitive)
    {
        if (primitive.text.empty()) {
            return;
        }
        const std::wstring text = utf8_to_wstring(primitive.text);
        const std::wstring family = utf8_to_wstring(primitive.fontFamily);
        scene.content << pdfColor(parseCssColor(primitive.color), "rg");
        const double radians = primitive.rotation * M_PI / 180.0;
        const double c = std::cos(radians);
        const double s = std::sin(radians);
        // the anchor of a centered or right aligned text: back by part of its width
        double shift = 0.;
        if (primitive.align == "center" || primitive.align == "right") {
            const double width = FontMetrics::textWidthPixels(
                text, family, primitive.size, primitive.fontBold, primitive.fontItalic);
            shift = primitive.align == "center" ? -width / 2. : -width;
        }
        // a character the font lacks is the outline of its glyph, the text around it goes on
        // after its advance; with no font file to embed, the standard fonts draw the text
        const size_t face = scene.embedFonts
            ? pdfFaceIndex(scene, family, primitive.fontBold, primitive.fontItalic)
            : 0;
        const std::vector<PdfTextPiece> pieces = face != 0
            ? pdfFaceTextPieces(text, family, primitive.fontBold, primitive.fontItalic)
            : pdfTextPieces(text);
        double pen = 0.;
        for (const PdfTextPiece& piece : pieces) {
            const double x = primitive.x + (shift + pen) * c;
            const double y = scene.height - primitive.y + (shift + pen) * s;
            if (piece.missing) {
                std::vector<FontMetrics::GlyphOutlineStep> outline;
                double advance = 0.;
                size_t first = 0;
                if (FontMetrics::glyphOutline(FontMetrics::nextCodepoint(piece.text, first), family,
                        primitive.fontBold, primitive.fontItalic, outline, advance)) {
                    appendPdfGlyphOutline(scene.content, outline, primitive.size, c, s, x, y);
                    pen += advance * primitive.size;
                    continue;
                }
            }
            if (face != 0) {
                scene.content << "BT\n"
                              << c << " " << s << " " << -s << " " << c << " " << x << " " << y
                              << " Tm\n/E" << face << " " << primitive.size << " Tf "
                              << pdfFaceGlyphs(scene.faces[face - 1], piece.text) << " Tj\nET\n";
                pen += FontMetrics::textWidthPixels(
                    piece.text, family, primitive.size, primitive.fontBold, primitive.fontItalic);
                continue;
            }
            const std::vector<PdfTextRun> runs = pdfTextRuns(wstring_to_utf8(piece.text));
            // the Symbol font has no italic: an italic Greek letter is slanted
            const bool slanted = primitive.fontItalic
                && std::all_of(
                    runs.begin(), runs.end(), [](const PdfTextRun& run) { return run.symbol; });
            const double slant = slanted ? ITALIC_SLANT : 0.;
            scene.content << "BT\n"
                          << c << " " << s << " " << slant * c - s << " " << slant * s + c << " "
                          << x << " " << y << " Tm\n";
            // each run goes on from where the one before ends
            for (const PdfTextRun& run : runs) {
                const size_t font
                    = run.symbol ? pdfFontIndex(scene, "Symbol") : pdfFont(scene, primitive);
                scene.content << "/F" << font << " " << primitive.size << " Tf (" << run.bytes
                              << ") Tj\n";
            }
            scene.content << "ET\n";
            if (pieces.size() > 1) {
                pen += FontMetrics::textWidthPixels(
                    piece.text, family, primitive.size, primitive.fontBold, primitive.fontItalic);
            }
        }
    }
    //=============================================================================
    PdfScene
    buildPdfScene(const std::vector<WebDrawPrimitive>& primitives, int height,
        bool grayImages = false, bool embedFonts = false)
    {
        PdfScene scene(height);
        scene.grayImages = grayImages;
        scene.embedFonts = embedFonts;
        for (const WebDrawPrimitive& primitive : primitives) {
            if (appendPdfPath(scene, primitive)) {
                continue;
            }
            if (primitive.kind == "image") {
                appendPdfImage(scene, primitive);
            } else if (primitive.kind == "text") {
                appendPdfText(scene, primitive);
            } else if (primitive.kind == "points") {
                appendPdfMarkers(scene, primitive);
            }
        }
        return scene;
    }
    //=============================================================================
    // The map from the glyph numbers of a face to the characters they draw, in UTF-16.
    std::string
    pdfToUnicode(const PdfFace& face)
    {
        std::string cmap = "/CIDInit /ProcSet findresource begin\n12 dict begin\nbegincmap\n"
                           "/CIDSystemInfo << /Registry (Adobe) /Ordering (UCS) /Supplement 0 >> "
                           "def\n/CMapName /Adobe-Identity-UCS def\n/CMapType 2 def\n"
                           "1 begincodespacerange\n<0000> <FFFF>\nendcodespacerange\n";
        std::vector<std::pair<int, char32_t>> entries(
            face.characters.begin(), face.characters.end());
        // at most a hundred entries per block
        for (size_t start = 0; start < entries.size(); start += 100) {
            const size_t end = std::min(entries.size(), start + 100);
            cmap += fmt::format("{} beginbfchar\n", end - start);
            for (size_t k = start; k < end; ++k) {
                const char32_t character = entries[k].second;
                std::string utf16;
                if (character > 0xFFFF) {
                    const char32_t value = character - 0x10000;
                    utf16 = fmt::format(
                        "{:04X}{:04X}", 0xD800 + (value >> 10), 0xDC00 + (value & 0x3FF));
                } else {
                    utf16 = fmt::format("{:04X}", static_cast<unsigned int>(character));
                }
                cmap += fmt::format("<{:04X}> <{}>\n", entries[k].first & 0xFFFF, utf16);
            }
            cmap += "endbfchar\n";
        }
        return cmap + "endcmap\nCMapName currentdict /CMap defineresource pop\nend\nend\n";
    }
    //=============================================================================
    // A face as the reference embeds it: a composite font of glyph numbers over a TrueType
    // font cut down to the glyphs used, with the characters they draw.
    template <typename BeginObject>
    void
    appendPdfFace(std::ostringstream& pdf, const PdfFace& face, size_t first, size_t rank,
        BeginObject& beginObject)
    {
        TrueTypeSubset subset;
        subsetTrueType(*face.bytes, face.offset, face.glyphs, subset);
        const double scale = 1000. / subset.unitsPerEm;
        // a subset is named after six capital letters
        std::string tag = "NLSAAA";
        tag[5] = static_cast<char>('A' + rank % 26);
        tag[4] = static_cast<char>('A' + (rank / 26) % 26);
        const std::string name = tag + "+"
            + (subset.postScriptName.empty() ? std::string("NelsonFont") : subset.postScriptName);
        beginObject(first);
        pdf << "<< /Type /Font /Subtype /Type0 /BaseFont /" << name
            << " /Encoding /Identity-H /DescendantFonts [" << first + 1 << " 0 R] /ToUnicode "
            << first + 4 << " 0 R >>\nendobj\n";
        beginObject(first + 1);
        pdf << "<< /Type /Font /Subtype /CIDFontType2 /BaseFont /" << name
            << " /CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >>"
            << " /FontDescriptor " << first + 2 << " 0 R /CIDToGIDMap /Identity /W [";
        for (const auto& [glyph, advance] : subset.advances) {
            pdf << glyph << " [" << std::lround(advance * scale) << "] ";
        }
        pdf << "] >>\nendobj\n";
        beginObject(first + 2);
        const int flags = 4 | (subset.fixedPitch ? 1 : 0) | (subset.italicAngle != 0. ? 64 : 0);
        pdf << "<< /Type /FontDescriptor /FontName /" << name << " /Flags " << flags
            << " /FontBBox [" << std::lround(subset.box[0] * scale) << " "
            << std::lround(subset.box[1] * scale) << " " << std::lround(subset.box[2] * scale)
            << " " << std::lround(subset.box[3] * scale) << "] /ItalicAngle " << subset.italicAngle
            << " /Ascent " << std::lround(subset.ascent * scale) << " /Descent "
            << std::lround(subset.descent * scale) << " /CapHeight "
            << std::lround(subset.capHeight * scale) << " /StemV 80 /FontFile2 " << first + 3
            << " 0 R >>\nendobj\n";
        int compressedSize = 0;
        unsigned char* compressed = stbi_zlib_compress(
            subset.file.data(), static_cast<int>(subset.file.size()), &compressedSize, 8);
        beginObject(first + 3);
        if (compressed) {
            pdf << "<< /Length " << compressedSize << " /Length1 " << subset.file.size()
                << " /Filter /FlateDecode >>\nstream\n";
            pdf.write(reinterpret_cast<const char*>(compressed), compressedSize);
            STBIW_FREE(compressed);
        } else {
            pdf << "<< /Length " << subset.file.size() << " /Length1 " << subset.file.size()
                << " >>\nstream\n";
            pdf.write(reinterpret_cast<const char*>(subset.file.data()),
                static_cast<std::streamsize>(subset.file.size()));
        }
        pdf << "\nendstream\nendobj\n";
        const std::string toUnicode = pdfToUnicode(face);
        beginObject(first + 4);
        pdf << "<< /Length " << toUnicode.size() << " >>\nstream\n"
            << toUnicode << "endstream\nendobj\n";
    }
    //=============================================================================
    std::string
    assemblePdf(PdfScene& scene, int width, int height)
    {
        const std::string content = scene.content.str();
        std::ostringstream pdf;
        std::vector<size_t> offsets;
        auto beginObject = [&](size_t number) {
            offsets.resize(std::max(offsets.size(), number));
            offsets[number - 1] = static_cast<size_t>(pdf.tellp());
            pdf << number << " 0 obj\n";
        };
        pdf << "%PDF-1.4\n";
        beginObject(1);
        pdf << "<< /Type /Catalog /Pages 2 0 R >>\nendobj\n";
        beginObject(2);
        pdf << "<< /Type /Pages /Kids [3 0 R] /Count 1 >>\nendobj\n";
        const size_t firstFont = 5;
        const size_t firstImage = firstFont + scene.fonts.size();
        // five objects per embedded face, for the faces some text uses
        const size_t firstFace = firstImage + scene.images.size();
        std::vector<size_t> usedFaces;
        for (size_t index = 0; index < scene.faces.size(); ++index) {
            if (scene.faces[index].bytes && !scene.faces[index].glyphs.empty()) {
                usedFaces.push_back(index);
            }
        }
        beginObject(3);
        pdf << "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 " << width * 0.75 << " "
            << height * 0.75 << "] /Contents 4 0 R /Resources <<";
        if (!scene.fonts.empty() || !usedFaces.empty()) {
            pdf << " /Font <<";
            for (size_t index = 0; index < scene.fonts.size(); ++index) {
                pdf << " /F" << index + 1 << " " << firstFont + index << " 0 R";
            }
            for (size_t k = 0; k < usedFaces.size(); ++k) {
                pdf << " /E" << usedFaces[k] + 1 << " " << firstFace + 5 * k << " 0 R";
            }
            pdf << " >>";
        }
        if (!scene.images.empty()) {
            pdf << " /XObject <<";
            for (size_t index = 0; index < scene.images.size(); ++index) {
                pdf << " /Im" << index + 1 << " " << firstImage + index << " 0 R";
            }
            pdf << " >>";
        }
        pdf << " >> >>\nendobj\n";
        beginObject(4);
        pdf << "<< /Length " << content.size() << " >>\nstream\n"
            << content << "endstream\nendobj\n";
        for (size_t index = 0; index < scene.fonts.size(); ++index) {
            beginObject(firstFont + index);
            // the Symbol font keeps its own encoding
            pdf << "<< /Type /Font /Subtype /Type1 /BaseFont /" << scene.fonts[index]
                << (scene.fonts[index] == "Symbol" ? "" : " /Encoding /WinAnsiEncoding")
                << " >>\nendobj\n";
        }
        for (size_t index = 0; index < scene.images.size(); ++index) {
            beginObject(firstImage + index);
            const PdfImage& image = scene.images[index];
            pdf << "<< /Type /XObject /Subtype /Image /Width " << image.width << " /Height "
                << image.height
                << " /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /FlateDecode /Length "
                << image.zrgb.size() << " >>\nstream\n";
            pdf.write(reinterpret_cast<const char*>(image.zrgb.data()),
                static_cast<std::streamsize>(image.zrgb.size()));
            pdf << "\nendstream\nendobj\n";
        }
        for (size_t k = 0; k < usedFaces.size(); ++k) {
            appendPdfFace(pdf, scene.faces[usedFaces[k]], firstFace + 5 * k, k, beginObject);
        }
        const size_t xref = static_cast<size_t>(pdf.tellp());
        pdf << "xref\n0 " << offsets.size() + 1 << "\n0000000000 65535 f \n";
        for (size_t offset : offsets) {
            pdf << fmt::format("{:010} 00000 n \n", offset);
        }
        pdf << "trailer\n<< /Size " << offsets.size() + 1 << " /Root 1 0 R >>\nstartxref\n"
            << xref << "\n%%EOF\n";
        return pdf.str();
    }
    //=============================================================================
} // namespace
//=============================================================================
NLSRENDERWEB_IMPEXP bool
webPrimitivesToPdfFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename)
{
    if (width <= 0 || height <= 0) {
        return false;
    }
    PdfScene scene = buildPdfScene(primitives, height, false, true);
    const std::string bytes = assemblePdf(scene, width, height);
    std::ofstream output(std::filesystem::path(filename), std::ios::binary | std::ios::trunc);
    if (!output) {
        return false;
    }
    output.write(bytes.data(), static_cast<std::streamsize>(bytes.size()));
    return output.good();
}
//=============================================================================
namespace {
    //=============================================================================
    // PostScript procedures named after the operators of the PDF content stream, so the
    // content of a PDF page reads as the body of the EPS file. ColorMode 0 keeps the
    // colors, 1 turns them to gray levels, 2 draws lines and texts in black.
    const char* const epsProcedures
        = R"PS(/lum { 0.11 mul exch 0.59 mul add exch 0.3 mul add } bind def
/FillColor [0 0 0] def
/StrokeColor [0 0 0] def
/TextMatrix [1 0 0 1 0 0] def
/TextX 0 def
/TextSize 10 def
/paint { aload pop ColorMode 0 eq { setrgbcolor } { lum setgray } ifelse } bind def
/ink { ColorMode 2 eq { aload pop lum 0.999 gt { 1 } { 0 } ifelse setgray } { paint } ifelse } bind def
/rg { 3 array astore /FillColor exch def } bind def
/RG { 3 array astore /StrokeColor exch def } bind def
/w { setlinewidth } bind def
/d { setdash } bind def
/m { moveto } bind def
/l { lineto } bind def
/c { curveto } bind def
/h { closepath } bind def
/re { 4 2 roll moveto 1 index 0 rlineto 0 exch rlineto neg 0 rlineto closepath } bind def
/f { FillColor paint fill } bind def
/f* { FillColor paint eofill } bind def
/S { StrokeColor ink stroke } bind def
/B { gsave FillColor paint fill grestore S } bind def
/B* { gsave FillColor paint eofill grestore S } bind def
/q { gsave } bind def
/Q { grestore } bind def
/cm { 6 array astore concat } bind def
/BT { /TextX 0 def } bind def
/ET { } bind def
/Tm { 6 array astore /TextMatrix exch def /TextX 0 def } bind def
/Tf { /TextSize exch def /TextFont exch def } bind def
/Tj { gsave TextMatrix concat TextX 0 moveto TextFont load exec TextSize scalefont setfont
  FillColor ink show currentpoint pop /TextX exch def grestore } bind def
/WinAnsiEncoding ISOLatin1Encoding 256 array copy def
WinAnsiEncoding 39 /quotesingle put
WinAnsiEncoding 96 /grave put
[ 128 /Euro 129 /.notdef 130 /quotesinglbase 131 /florin 132 /quotedblbase 133 /ellipsis
  134 /dagger 135 /daggerdbl 136 /circumflex 137 /perthousand 138 /Scaron 139 /guilsinglleft
  140 /OE 141 /.notdef 142 /Zcaron 143 /.notdef 144 /.notdef 145 /quoteleft 146 /quoteright
  147 /quotedblleft 148 /quotedblright 149 /bullet 150 /endash 151 /emdash 152 /tilde
  153 /trademark 154 /scaron 155 /guilsinglright 156 /oe 157 /.notdef 158 /zcaron
  159 /Ydieresis ] aload length 2 idiv { WinAnsiEncoding 3 1 roll put } repeat
/reencode { findfont dup length dict begin { 1 index /FID ne { def } { pop pop } ifelse } forall
  /Encoding WinAnsiEncoding def currentdict end definefont pop } bind def
)PS";
    //=============================================================================
    // An image of the content, drawn from its compressed rows written in hexadecimal after
    // the procedure that reads them; the procedure reads up to the end mark, so what follows
    // is content again.
    void
    appendEpsImage(std::string& output, const PdfImage& image)
    {
        output += fmt::format(
            "{{ /ImageData currentfile /ASCIIHexDecode filter def /DeviceRGB setcolorspace\n"
            "<< /ImageType 1 /Width {0} /Height {1} /BitsPerComponent 8 /Decode [0 1 0 1 0 1]\n"
            "/ImageMatrix [{0} 0 0 -{1} 0 {1}] /DataSource ImageData /FlateDecode filter >> "
            "image\nImageData flushfile }} exec\n",
            image.width, image.height);
        static const char digits[] = "0123456789abcdef";
        for (size_t index = 0; index < image.zrgb.size(); ++index) {
            output += digits[image.zrgb[index] >> 4];
            output += digits[image.zrgb[index] & 0x0F];
            if (index % 64 == 63) {
                output += '\n';
            }
        }
        output += ">\n";
    }
    //=============================================================================
    // The content of a PDF page with each image drawn in place.
    std::string
    epsBody(const std::string& content, const std::vector<PdfImage>& images)
    {
        std::string body;
        body.reserve(content.size());
        size_t start = 0;
        while (start < content.size()) {
            const size_t found = content.find("/Im", start);
            const size_t end
                = found == std::string::npos ? std::string::npos : content.find(" Do", found);
            if (end == std::string::npos) {
                body.append(content, start, std::string::npos);
                break;
            }
            body.append(content, start, found - start);
            const size_t index = static_cast<size_t>(
                std::strtoul(content.substr(found + 3, end - found - 3).c_str(), nullptr, 10));
            if (index >= 1 && index <= images.size()) {
                body += '\n';
                appendEpsImage(body, images[index - 1]);
            }
            start = end + 3;
        }
        return body;
    }
    //=============================================================================
#ifdef _WIN32
    COLORREF
    gdiColor(const RasterColor& color) { return RGB(color.r, color.g, color.b); }
    //=============================================================================
    // Logical units of the metafile per internal pixel: sixteen, for strokes and texts
    // placed between whole pixels.
    constexpr double EMF_UNITS = 16.;
    //=============================================================================
    int
    emfUnits(double value)
    {
        return static_cast<int>(std::lround(value * EMF_UNITS));
    }
    //=============================================================================
    POINT
    emfPoint(double x, double y) { return { emfUnits(x), emfUnits(y) }; }
    //=============================================================================
    // A pen of the width and dash pattern of a primitive, butt ends and mitered joins.
    HPEN
    emfPen(const RasterColor& color, double width, const std::vector<double>& dash)
    {
        LOGBRUSH brush { BS_SOLID, gdiColor(color), 0 };
        std::vector<DWORD> pattern;
        for (double distance : dash) {
            pattern.push_back(static_cast<DWORD>(std::max(1, emfUnits(distance))));
        }
        const DWORD style = PS_GEOMETRIC | (pattern.empty() ? PS_SOLID : PS_USERSTYLE)
            | PS_ENDCAP_FLAT | PS_JOIN_MITER;
        return ExtCreatePen(style, static_cast<DWORD>(std::max(1, emfUnits(width))), &brush,
            static_cast<DWORD>(pattern.size()), pattern.empty() ? nullptr : pattern.data());
    }
    //=============================================================================
    // Selects a pen and a brush (null objects for none), draws, then frees them.
    template <typename Draw>
    void
    emfWith(HDC dc, HPEN pen, HBRUSH brush, Draw draw)
    {
        HGDIOBJ oldPen = SelectObject(dc, pen ? pen : GetStockObject(NULL_PEN));
        HGDIOBJ oldBrush = SelectObject(dc, brush ? brush : GetStockObject(NULL_BRUSH));
        draw();
        SelectObject(dc, oldPen);
        SelectObject(dc, oldBrush);
        if (pen) {
            DeleteObject(pen);
        }
        if (brush) {
            DeleteObject(brush);
        }
    }
    //=============================================================================
    void
    emfPolyline(HDC dc, const std::vector<std::pair<double, double>>& points, bool closed, HPEN pen,
        HBRUSH brush)
    {
        std::vector<POINT> vertices;
        for (const auto& point : points) {
            vertices.push_back(emfPoint(point.first, point.second));
        }
        emfWith(dc, pen, brush, [&]() {
            if (closed) {
                Polygon(dc, vertices.data(), static_cast<int>(vertices.size()));
            } else {
                Polyline(dc, vertices.data(), static_cast<int>(vertices.size()));
            }
        });
    }
    //=============================================================================
    void
    emfRectangle(HDC dc, double x, double y, double w, double h, HPEN pen, HBRUSH brush)
    {
        emfWith(dc, pen, brush, [&]() {
            // without a pen the right and bottom edges are left out: one unit more
            const int extra = pen ? 0 : 1;
            Rectangle(
                dc, emfUnits(x), emfUnits(y), emfUnits(x + w) + extra, emfUnits(y + h) + extra);
        });
    }
    //=============================================================================
    void
    emfPath(HDC dc, const WebDrawPrimitive& p)
    {
        if (p.kind == "rect") {
            emfRectangle(dc, p.x, p.y, p.w, p.h, nullptr,
                CreateSolidBrush(gdiColor(parseCssColor(p.color))));
        } else if (p.kind == "rects") {
            const bool hasFill = !p.color.empty();
            const bool hasStroke = !p.stroke.empty();
            for (size_t i = 0; i + 3 < p.rectXYWH.size() && (hasFill || hasStroke); i += 4) {
                emfRectangle(dc, p.rectXYWH[i], p.rectXYWH[i + 1], p.rectXYWH[i + 2],
                    p.rectXYWH[i + 3],
                    hasStroke ? emfPen(parseCssColor(p.stroke), std::max(0.25, p.width), p.dash)
                              : nullptr,
                    hasFill ? CreateSolidBrush(gdiColor(parseCssColor(p.color))) : nullptr);
            }
        } else if (p.kind == "polygon" && p.points.size() >= 3) {
            emfPolyline(dc, p.points, true,
                p.stroke.empty() ? nullptr
                                 : emfPen(parseCssColor(p.stroke), std::max(0.25, p.width), {}),
                CreateSolidBrush(gdiColor(parseCssColor(p.color))));
        } else if (p.kind == "line") {
            emfPolyline(dc, { { p.x1, p.y1 }, { p.x2, p.y2 } }, false,
                emfPen(parseCssColor(p.color), std::max(0.25, p.width), p.dash), nullptr);
        } else if (p.kind == "segments") {
            for (size_t index = 0; index + 1 < p.points.size(); index += 2) {
                emfPolyline(dc, { p.points[index], p.points[index + 1] }, false,
                    emfPen(parseCssColor(p.color), std::max(0.25, p.width), p.dash), nullptr);
            }
        } else if (p.kind == "polyline" && p.points.size() >= 2) {
            emfPolyline(dc, p.points, false,
                emfPen(parseCssColor(p.color), std::max(0.25, p.width), p.dash), nullptr);
        }
    }
    //=============================================================================
    void
    emfMarkers(HDC dc, const WebDrawPrimitive& p)
    {
        const size_t pointCount = p.pointRadii.size();
        const bool hasFace = p.pointColors.size() == pointCount * 4;
        const bool hasEdge = p.pointEdgeColors.size() == pointCount * 4;
        const double edgeWidth = std::max(0.25, p.pointEdgeWidth);
        std::vector<std::pair<double, double>> poly;
        std::vector<std::array<double, 4>> segs;
        for (size_t i = 0; i < pointCount && (hasFace || hasEdge); ++i) {
            const double cx = p.pointCenters[i * 2];
            const double cy = p.pointCenters[i * 2 + 1];
            const double r = p.pointRadii[i];
            const MarkerGeom geom = markerShapeGeometry(p.pointShape, cx, cy, r, poly, segs);
            if (geom == MarkerGeom::Strokes) {
                const RasterColor color
                    = batchRasterColor(hasEdge ? p.pointEdgeColors : p.pointColors, i);
                for (const auto& s : segs) {
                    emfPolyline(dc, { { s[0], s[1] }, { s[2], s[3] } }, false,
                        emfPen(color, edgeWidth, {}), nullptr);
                }
                continue;
            }
            HPEN pen
                = hasEdge ? emfPen(batchRasterColor(p.pointEdgeColors, i), edgeWidth, {}) : nullptr;
            HBRUSH brush = hasFace ? CreateSolidBrush(gdiColor(batchRasterColor(p.pointColors, i)))
                                   : nullptr;
            if (geom == MarkerGeom::Disc) {
                emfWith(dc, pen, brush, [&]() {
                    Ellipse(
                        dc, emfUnits(cx - r), emfUnits(cy - r), emfUnits(cx + r), emfUnits(cy + r));
                });
            } else {
                emfPolyline(dc, poly, true, pen, brush);
            }
        }
    }
    //=============================================================================
    void
    emfImage(HDC dc, const WebDrawPrimitive& p)
    {
        const size_t position = p.image.find("base64,");
        if (position == std::string::npos) {
            return;
        }
        const std::vector<unsigned char> bytes = base64Decode(p.image.substr(position + 7));
        int width = 0;
        int height = 0;
        int channels = 0;
        unsigned char* pixels = bytes.empty()
            ? nullptr
            : stbi_load_from_memory(
                  bytes.data(), static_cast<int>(bytes.size()), &width, &height, &channels, 4);
        if (!pixels) {
            return;
        }
        // rows from the top, blue green red
        for (size_t index = 0; index < static_cast<size_t>(width) * height; ++index) {
            std::swap(pixels[index * 4], pixels[index * 4 + 2]);
        }
        BITMAPINFO info {};
        info.bmiHeader.biSize = sizeof(BITMAPINFOHEADER);
        info.bmiHeader.biWidth = width;
        info.bmiHeader.biHeight = -height;
        info.bmiHeader.biPlanes = 1;
        info.bmiHeader.biBitCount = 32;
        info.bmiHeader.biCompression = BI_RGB;
        StretchDIBits(dc, emfUnits(p.x), emfUnits(p.y), emfUnits(p.w), emfUnits(p.h), 0, 0, width,
            height, pixels, &info, DIB_RGB_COLORS, SRCCOPY);
        stbi_image_free(pixels);
    }
    //=============================================================================
    std::wstring
    emfFaceName(const std::string& family)
    {
        if (family == "serif") {
            return L"Times New Roman";
        }
        if (family == "monospace") {
            return L"Courier New";
        }
        if (family.empty() || family == "sans-serif") {
            return L"Arial";
        }
        // an installed face comes first in its list: "Georgia, serif"
        return utf8_to_wstring(family.substr(0, family.find(',')));
    }
    //=============================================================================
    // A text anchored on its baseline at its point, turned counterclockwise by its rotation.
    void
    emfText(HDC dc, const WebDrawPrimitive& p)
    {
        if (p.text.empty()) {
            return;
        }
        const std::wstring text = utf8_to_wstring(p.text);
        const int angle = static_cast<int>(std::lround(p.rotation * 10.));
        HFONT font = CreateFontW(-emfUnits(p.size), 0, angle, angle,
            p.fontBold ? FW_BOLD : FW_NORMAL, p.fontItalic ? TRUE : FALSE, FALSE, FALSE,
            DEFAULT_CHARSET, OUT_TT_PRECIS, CLIP_DEFAULT_PRECIS, ANTIALIASED_QUALITY, DEFAULT_PITCH,
            emfFaceName(p.fontFamily).c_str());
        HGDIOBJ oldFont = SelectObject(dc, font);
        SetTextColor(dc, gdiColor(parseCssColor(p.color)));
        UINT align = TA_BASELINE | TA_NOUPDATECP;
        align |= p.align == "center" ? TA_CENTER : (p.align == "right" ? TA_RIGHT : TA_LEFT);
        SetTextAlign(dc, align);
        ExtTextOutW(dc, emfUnits(p.x), emfUnits(p.y), 0, nullptr, text.c_str(),
            static_cast<UINT>(text.size()), nullptr);
        SelectObject(dc, oldFont);
        DeleteObject(font);
    }
#endif
    //=============================================================================
} // namespace
//=============================================================================
NLSRENDERWEB_IMPEXP bool
webPrimitivesToEpsFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename, double displayScale, EpsColorMode colorMode)
{
    if (width <= 0 || height <= 0 || !(displayScale > 0)) {
        return false;
    }
    PdfScene scene = buildPdfScene(primitives, height, colorMode != EpsColorMode::Rgb);
    std::string content = scene.content.str();
    // the scale of the PDF page is set below, from the figure pixels
    const size_t firstLine = content.find('\n');
    content.erase(0, firstLine == std::string::npos ? content.size() : firstLine + 1);
    const double scale = 0.75 / displayScale;
    const double pageWidth = width * scale;
    const double pageHeight = height * scale;
    const int boxWidth = static_cast<int>(std::ceil(pageWidth - 1e-6));
    const int boxHeight = static_cast<int>(std::ceil(pageHeight - 1e-6));
    std::string eps = "%!PS-Adobe-3.0 EPSF-3.0\n%%Creator: Nelson\n";
    eps += fmt::format("%%BoundingBox: 0 0 {} {}\n%%HiResBoundingBox: 0 0 {:.4f} {:.4f}\n",
        boxWidth, boxHeight, pageWidth, pageHeight);
    eps += "%%LanguageLevel: 3\n%%Pages: 1\n";
    if (!scene.fonts.empty()) {
        eps += "%%DocumentNeededResources:";
        for (const std::string& font : scene.fonts) {
            eps += " font " + font;
        }
        eps += "\n";
    }
    eps += "%%EndComments\n%%BeginProlog\n/NelsonDict 96 dict def\nNelsonDict begin\n";
    eps += fmt::format("/ColorMode {} def\n", static_cast<int>(colorMode));
    eps += epsProcedures;
    for (size_t index = 0; index < scene.fonts.size(); ++index) {
        const std::string& font = scene.fonts[index];
        if (font == "Symbol") {
            eps += fmt::format("/F{} {{ /Symbol findfont }} bind def\n", index + 1);
        } else {
            eps += fmt::format("/Nelson-{0} /{0} reencode\n/F{1} {{ /Nelson-{0} findfont }} bind "
                               "def\n",
                font, index + 1);
        }
    }
    eps += "end\n%%EndProlog\n";
    eps += fmt::format("%%Page: 1 1\n%%PageBoundingBox: 0 0 {} {}\n", boxWidth, boxHeight);
    eps += fmt::format("NelsonDict begin\ngsave\nnewpath 0 0 moveto {0:.4f} 0 lineto {0:.4f} "
                       "{1:.4f} lineto 0 {1:.4f} lineto closepath clip newpath\n",
        pageWidth, pageHeight);
    eps += fmt::format("{0:.6f} 0 0 {0:.6f} 0 0 cm\n", scale);
    eps += epsBody(content, scene.images);
    eps += "grestore\nend\nshowpage\n%%Trailer\n%%EOF\n";
    std::ofstream output(std::filesystem::path(filename), std::ios::binary | std::ios::trunc);
    if (!output) {
        return false;
    }
    output.write(eps.data(), static_cast<std::streamsize>(eps.size()));
    return output.good();
}
//=============================================================================
NLSRENDERWEB_IMPEXP bool
webPrimitivesToEmfFile(const std::vector<WebDrawPrimitive>& primitives, int width, int height,
    const std::wstring& filename, double displayScale)
{
#ifdef _WIN32
    if (width <= 0 || height <= 0 || !(displayScale > 0)) {
        return false;
    }
    // the frame, in hundredths of millimeters, is the figure at 96 pixels per inch; its
    // right and bottom edges are the last pixels
    const double hundredthsPerPixel = 2540. / 96.;
    RECT frame { 0, 0,
        static_cast<LONG>(std::lround((width / displayScale - 1.) * hundredthsPerPixel)),
        static_cast<LONG>(std::lround((height / displayScale - 1.) * hundredthsPerPixel)) };
    HDC reference = GetDC(nullptr);
    HDC dc = CreateEnhMetaFileW(reference, filename.c_str(), &frame, L"Nelson\0Figure\0\0");
    if (!dc) {
        ReleaseDC(nullptr, reference);
        return false;
    }
    // the logical units fill the frame on the reference device
    const double devicePerHundredthX
        = GetDeviceCaps(reference, HORZRES) / (100. * GetDeviceCaps(reference, HORZSIZE));
    const double devicePerHundredthY
        = GetDeviceCaps(reference, VERTRES) / (100. * GetDeviceCaps(reference, VERTSIZE));
    ReleaseDC(nullptr, reference);
    SetGraphicsMode(dc, GM_ADVANCED);
    SetMapMode(dc, MM_ANISOTROPIC);
    SetWindowExtEx(dc, emfUnits(width), emfUnits(height), nullptr);
    SetViewportExtEx(dc,
        static_cast<int>(
            std::lround(width / displayScale * hundredthsPerPixel * devicePerHundredthX)),
        static_cast<int>(
            std::lround(height / displayScale * hundredthsPerPixel * devicePerHundredthY)),
        nullptr);
    SetBkMode(dc, TRANSPARENT);
    SetPolyFillMode(dc, ALTERNATE);
    SetMiterLimit(dc, 10.f, nullptr);
    for (const WebDrawPrimitive& primitive : primitives) {
        if (primitive.kind == "image") {
            emfImage(dc, primitive);
        } else if (primitive.kind == "text") {
            emfText(dc, primitive);
        } else if (primitive.kind == "points") {
            emfMarkers(dc, primitive);
        } else {
            emfPath(dc, primitive);
        }
    }
    HENHMETAFILE metafile = CloseEnhMetaFile(dc);
    if (!metafile) {
        return false;
    }
    DeleteEnhMetaFile(metafile);
    return true;
#else
    return false;
#endif
}
//=============================================================================
// Every control is recorded in logical pixels: pixel-unit ones from the figure
// Position, the others converted against the logical canvas. All of them are
// lifted by the same factor as the primitives around them.
NLSRENDERWEB_IMPEXP std::vector<WebUIControl>
scaleControlsToSurface(const std::vector<WebUIControl>& controls, double scale)
{
    std::vector<WebUIControl> out(controls);
    for (WebUIControl& control : out) {
        control.x *= scale;
        control.y *= scale;
        control.w *= scale;
        control.h *= scale;
        control.fontSize *= scale;
    }
    return out;
}
//=============================================================================
// The figure is recorded at its logical size, so layout, text measurement and
// geometry use the same units as the interactive render: the export DPI never
// moves ticks, labels or margins. The whole display list is then scaled by the
// surface ratio (export DPI or device pixel ratio): positions, font sizes, line
// widths, marker radii and dash lengths together, so every anchor stays centered.
// The scale stays out of RenderWeb so that renderer remains device-independent
// (always 1.0); the on-screen webview records at 1.0 and never calls this.
NLSRENDERWEB_IMPEXP std::vector<WebDrawPrimitive>
scalePrimitivesToSurface(const std::vector<WebDrawPrimitive>& primitives, double scale)
{
    std::vector<WebDrawPrimitive> out(primitives);
    for (WebDrawPrimitive& primitive : out) {
        primitive.x *= scale;
        primitive.y *= scale;
        primitive.w *= scale;
        primitive.h *= scale;
        primitive.x1 *= scale;
        primitive.y1 *= scale;
        primitive.x2 *= scale;
        primitive.y2 *= scale;
        for (std::pair<double, double>& point : primitive.points) {
            point.first *= scale;
            point.second *= scale;
        }
        for (double& dashValue : primitive.dash) {
            dashValue *= scale;
        }
        primitive.width *= scale;
        primitive.size *= scale;
        // "points" batch: centers and radii scale with the export DPI like the
        // other coordinates, or a scatter would stay at the logical size.
        for (float& center : primitive.pointCenters) {
            center *= static_cast<float>(scale);
        }
        for (float& radius : primitive.pointRadii) {
            radius *= static_cast<float>(scale);
        }
        primitive.pointEdgeWidth *= scale;
        for (float& value : primitive.rectXYWH) {
            value *= static_cast<float>(scale);
        }
    }
    return out;
}
//=============================================================================
bool
decodeWebImageBase64(
    const std::string& base64, std::vector<unsigned char>& rgba, int& width, int& height)
{
    const std::vector<unsigned char> bytes = base64Decode(base64);
    if (bytes.empty()) {
        return false;
    }
    int channels = 0;
    unsigned char* pixels = stbi_load_from_memory(
        bytes.data(), static_cast<int>(bytes.size()), &width, &height, &channels, 4);
    if (pixels == nullptr) {
        return false;
    }
    rgba.assign(pixels, pixels + static_cast<size_t>(width) * static_cast<size_t>(height) * 4);
    stbi_image_free(pixels);
    return true;
}
//=============================================================================
} // namespace Nelson
//=============================================================================
