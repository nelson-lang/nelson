//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#define FMT_HEADER_ONLY
#include <fmt/format.h>
#include <fmt/xchar.h>
#include <cmath>
#include "GuiDialogs.hpp"
#include "GuiDialogProvider.hpp"
#include "GuiDialogsHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static std::wstring
rgbToHex(double r, double g, double b)
{
    auto clamp255 = [](double value) {
        long i = std::lround(value * 255.0);
        if (i < 0) {
            i = 0;
        }
        if (i > 255) {
            i = 255;
        }
        return (int)i;
    };
    return fmt::format(L"#{:02x}{:02x}{:02x}", clamp255(r), clamp255(g), clamp255(b));
}
//=============================================================================
static bool
hexToRgb(const std::wstring& hex, double& r, double& g, double& b)
{
    std::wstring s = hex;
    if (!s.empty() && s[0] == L'#') {
        s = s.substr(1);
    }
    if (s.size() != 6) {
        return false;
    }
    try {
        int ri = std::stoi(s.substr(0, 2), nullptr, 16);
        int gi = std::stoi(s.substr(2, 2), nullptr, 16);
        int bi = std::stoi(s.substr(4, 2), nullptr, 16);
        r = ri / 255.0;
        g = gi / 255.0;
        b = bi / 255.0;
        return true;
    } catch (...) {
        return false;
    }
}
//=============================================================================
ArrayOf
UiSetColor(const ArrayOfVector& argIn)
{
    double ir = 1.0;
    double ig = 1.0;
    double ib = 1.0;
    if (!argIn.empty() && argIn[0].isNumeric() && argIn[0].elementCount() >= 3) {
        ir = GuiDialogHelpers::numericElement(argIn[0], 0, 1);
        ig = GuiDialogHelpers::numericElement(argIn[0], 1, 1);
        ib = GuiDialogHelpers::numericElement(argIn[0], 2, 1);
    }
    std::wstring title;
    if (argIn.size() > 1) {
        title = argIn[1].asWideString();
    }
    if (hasGuiDialogProvider()) {
        GuiDialogRequest request;
        request.kind = L"color";
        request.title = title.empty() ? _W("Select a color") : title;
        request.defaultPath = rgbToHex(ir, ig, ib);
        GuiDialogResponse response;
        if (runGuiDialog(request, response)) {
            if (!response.ok || response.path.empty()) {
                return ArrayOf::doubleScalar(0);
            }
            double r = 0.0;
            double g = 0.0;
            double b = 0.0;
            if (!hexToRgb(response.path, r, g, b)) {
                return ArrayOf::doubleScalar(0);
            }
            return ArrayOf::doubleRowVector({ r, g, b });
        }
    }
    Error(L"Nelson:uisetcolor:noDisplay",
        L"uisetcolor requires a graphical desktop, which is not available.");
    return ArrayOf::doubleScalar(0);
}
//=============================================================================
ArrayOf
UiSetFont(const ArrayOfVector& argIn)
{
    std::wstring family;
    double size = 0.0;
    if (!argIn.empty() && argIn[0].isStruct() && argIn[0].isScalar()) {
        if (argIn[0].isField("FontName")) {
            family = argIn[0].field("FontName").asWideString();
        }
        if (argIn[0].isField("FontSize")) {
            size = argIn[0].field("FontSize").asDoubleScalar();
        }
    }
    std::wstring title;
    if (argIn.size() > 1) {
        title = argIn[1].asWideString();
    }
    if (hasGuiDialogProvider()) {
        GuiDialogRequest request;
        request.kind = L"font";
        request.title = title.empty() ? _W("Select a font") : title;
        request.fontFamily = family;
        request.fontSize = size > 0 ? size : 10.0;
        request.fontBold = false;
        request.fontItalic = false;
        GuiDialogResponse response;
        if (runGuiDialog(request, response)) {
            if (!response.ok || response.values.size() < 2) {
                return ArrayOf::doubleScalar(0);
            }
            double sz = 10.0;
            try {
                sz = std::stod(response.values[1]);
            } catch (...) {
            }
            ArrayOfVector fields;
            fields << ArrayOf::characterArray(response.values[0]);
            fields << ArrayOf::doubleScalar(sz);
            fields << ArrayOf::characterArray(
                response.values.size() > 2 ? response.values[2] : L"normal");
            fields << ArrayOf::characterArray(
                response.values.size() > 3 ? response.values[3] : L"normal");
            fields << ArrayOf::characterArray(L"points");
            return ArrayOf::structScalar(
                { "FontName", "FontSize", "FontWeight", "FontAngle", "FontUnits" }, fields);
        }
    }
    Error(L"Nelson:uisetfont:noDisplay",
        L"uisetfont requires a graphical desktop, which is not available.");
    return ArrayOf::doubleScalar(0);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
