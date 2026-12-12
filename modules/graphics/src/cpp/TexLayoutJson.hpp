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
#include <algorithm>
#include <cmath>
#include <fmt/format.h>
#include <nlohmann/json.hpp>
#include "GOTexLayout.hpp"
#include "FontMetrics.hpp"
#include "characters_encoding.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// A laid-out TeX or LaTeX block as the web frontend draws it: each run at x from the block
// origin (its middle when centered) and y up from the baseline, with its color when it has
// its own, each rule as four corners.
inline nlohmann::json
texBlockLayoutJson(const TexBlockLayout& layout)
{
    nlohmann::json runs = nlohmann::json::array();
    for (const TexRunLayout& run : layout.runs) {
        runs.push_back({ { "t", wstring_to_utf8(run.text) },
            { "x", run.x + (run.centered ? run.width / 2.0 : 0.0) }, { "y", run.baselineShift },
            { "size", fontSpecPixelSize(run.font) },
            { "family", FontMetrics::genericFamily(run.font.family) }, { "bold", run.font.bold },
            { "italic", run.font.italic }, { "centered", run.centered } });
        if (run.hasColor && run.color.size() >= 3) {
            const auto channel = [&](size_t k) {
                return static_cast<int>(std::lround(std::clamp(run.color[k], 0.0, 1.0) * 255.0));
            };
            runs.back()["color"]
                = fmt::format("#{:02x}{:02x}{:02x}", channel(0), channel(1), channel(2));
        }
    }
    nlohmann::json rules = nlohmann::json::array();
    for (const TexRuleLayout& rule : layout.rules) {
        rules.push_back({ rule.x[0], rule.y[0], rule.x[1], rule.y[1], rule.x[2], rule.y[2],
            rule.x[3], rule.y[3] });
    }
    return { { "width", layout.totalWidth }, { "ascent", layout.topAbove },
        { "descent", layout.botBelow }, { "runs", runs }, { "rules", rules } };
}
//=============================================================================
} // namespace Nelson
//=============================================================================
