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
#include <cmath>
#include <cstring>
#include <list>
#include <memory>
#include <utility>
#include "GOPickIndex.hpp"
#include "GOAxis.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "RenderInterface.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// series below this many items are scanned whole
static constexpr size_t GRID_THRESHOLD = 20000;
// grid cell side in pixels
static constexpr double CELL = 8.0;
// an item spanning more cells is a candidate everywhere
static constexpr size_t WIDE_CELLS = 256;
// series kept, the most recently picked first
static constexpr size_t KEPT = 4;
//=============================================================================
static std::list<std::pair<int64, std::unique_ptr<GOPickIndex>>>&
keptIndexes()
{
    static std::list<std::pair<int64, std::unique_ptr<GOPickIndex>>> kept;
    return kept;
}
//=============================================================================
GOPickIndex*
GOPickIndex::find(int64 handle, const std::vector<ArrayOf>& data, const std::vector<double>& view)
{
    auto& kept = keptIndexes();
    for (auto it = kept.begin(); it != kept.end(); ++it) {
        if (it->first != handle) {
            continue;
        }
        if (!it->second->matches(data, view)) {
            kept.erase(it);
            return nullptr;
        }
        kept.splice(kept.begin(), kept, it);
        return kept.front().second.get();
    }
    return nullptr;
}
//=============================================================================
GOPickIndex&
GOPickIndex::create(int64 handle, const std::vector<ArrayOf>& data, const std::vector<double>& view)
{
    auto& kept = keptIndexes();
    kept.remove_if([handle](const auto& entry) { return entry.first == handle; });
    auto index = std::make_unique<GOPickIndex>();
    index->m_data = data;
    index->m_view = view;
    kept.emplace_front(handle, std::move(index));
    while (kept.size() > KEPT) {
        kept.pop_back();
    }
    return *kept.front().second;
}
//=============================================================================
bool
GOPickIndex::matches(const std::vector<ArrayOf>& data, const std::vector<double>& view) const
{
    if (data.size() != m_data.size() || view != m_view) {
        return false;
    }
    for (size_t k = 0; k < data.size(); ++k) {
        if (data[k].dataPointer() != m_data[k].dataPointer()
            || data[k].dataClass() != m_data[k].dataClass()
            || !(data[k].dimensions().equals(m_data[k].dimensions()))) {
            return false;
        }
    }
    return true;
}
//=============================================================================
std::vector<double>
GOPickIndex::viewSignature(GOAxis* axis, RenderInterface& gc)
{
    static const wchar_t* const lims[3]
        = { GO_X_LIM_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR };
    static const wchar_t* const scales[3] = { GO_X_SCALE_PROPERTY_NAME_STR,
        GO_Y_SCALE_PROPERTY_NAME_STR, GO_Z_SCALE_PROPERTY_NAME_STR };
    static const wchar_t* const dirs[3]
        = { GO_X_DIR_PROPERTY_NAME_STR, GO_Y_DIR_PROPERTY_NAME_STR, GO_Z_DIR_PROPERTY_NAME_STR };
    std::vector<double> view
        = { static_cast<double>(gc.width()), static_cast<double>(gc.height()) };
    for (int k = 0; k < 3; ++k) {
        const std::vector<double> lim = axis->findVectorDoubleProperty(lims[k]);
        view.insert(view.end(), lim.begin(), lim.end());
        view.push_back(axis->stringCheck(scales[k], GO_PROPERTY_VALUE_LOG_STR) ? 1. : 0.);
        view.push_back(axis->stringCheck(dirs[k], GO_PROPERTY_VALUE_REVERSE_STR) ? 1. : 0.);
    }
    const double probes[4][3] = { { 0., 0., 0. }, { 1., 0., 0. }, { 0., 1., 0. }, { 0., 0., 1. } };
    for (const auto& probe : probes) {
        double a = 0., b = 0., c = 0.;
        bool clipped = false;
        gc.toPixels(probe[0], probe[1], probe[2], a, b, c, clipped);
        view.insert(view.end(), { a, b, c });
    }
    return view;
}
//=============================================================================
void
GOPickIndex::fingerprint(const std::vector<double>& values, std::vector<double>& signature)
{
    // four independent lanes: a large series is hashed without one long chain of products
    uint64_t lanes[4] = { 1469598103934665603ULL, 1099511628211ULL, 14695981039346656037ULL,
        7809847782465536322ULL };
    const size_t count = values.size();
    for (size_t i = 0; i < count; ++i) {
        uint64_t bits = 0;
        std::memcpy(&bits, &values[i], sizeof(bits));
        uint64_t& lane = lanes[i & 3];
        lane = (lane ^ bits) * 1099511628211ULL;
        lane ^= lane >> 29;
    }
    uint64_t hash = 1469598103934665603ULL;
    for (uint64_t lane : lanes) {
        hash = (hash ^ lane) * 1099511628211ULL;
        hash ^= hash >> 29;
    }
    // two exact halves: a double made of the raw bits could be a NaN
    signature.push_back(static_cast<double>(values.size()));
    signature.push_back(static_cast<double>(hash >> 32));
    signature.push_back(static_cast<double>(hash & 0xffffffffULL));
}
//=============================================================================
void
GOPickIndex::project(RenderInterface& gc, const std::vector<double>& mx,
    const std::vector<double>& my, const std::vector<double>& mz)
{
    const size_t n = mx.size();
    u.assign(n, 0.);
    v.assign(n, 0.);
    depth.assign(n, 0.);
    clipped.assign(n, 0);
    for (size_t i = 0; i < n; ++i) {
        bool out = false;
        gc.toPixels(mx[i], my[i], mz[i], u[i], v[i], depth[i], out);
        clipped[i] = out ? 1 : 0;
    }
}
//=============================================================================
void
GOPickIndex::index(
    size_t count, double width, double height, std::function<bool(size_t, double*)> itemBox)
{
    m_count = count;
    m_width = width;
    m_height = height;
    m_itemBox = std::move(itemBox);
    m_gridded = false;
    m_firstQuery = true;
    m_pending = count >= GRID_THRESHOLD && width > 0 && height > 0;
    m_offsets.clear();
    m_items.clear();
    m_wide.clear();
}
//=============================================================================
void
GOPickIndex::buildGrid()
{
    m_pending = false;
    m_gridded = true;
    const size_t count = m_count;
    const double width = m_width;
    const double height = m_height;
    const std::function<bool(size_t, double*)>& itemBox = m_itemBox;
    m_gridColumns = static_cast<int>(std::ceil(width / CELL)) + 1;
    m_gridRows = static_cast<int>(std::ceil(height / CELL)) + 1;
    const size_t cells = static_cast<size_t>(m_gridColumns) * static_cast<size_t>(m_gridRows);
    // cell ranges of the items; -1 marks an item that is never hit
    std::vector<int> spans(count * 4, -1);
    auto cellOf = [](double value, int last) {
        const double cell = std::floor(value / CELL);
        return static_cast<int>(std::clamp(cell, 0., static_cast<double>(last)));
    };
    std::vector<uint32_t> counts(cells + 1, 0);
    for (size_t i = 0; i < count; ++i) {
        double box[4] = { 0., 0., 0., 0. };
        if (!itemBox(i, box) || !std::isfinite(box[0]) || !std::isfinite(box[1])
            || !std::isfinite(box[2]) || !std::isfinite(box[3])) {
            continue;
        }
        const int c0 = cellOf(box[0], m_gridColumns - 1);
        const int c1 = cellOf(box[1], m_gridColumns - 1);
        const int r0 = cellOf(box[2], m_gridRows - 1);
        const int r1 = cellOf(box[3], m_gridRows - 1);
        const size_t spanned = static_cast<size_t>(c1 - c0 + 1) * static_cast<size_t>(r1 - r0 + 1);
        if (spanned > WIDE_CELLS) {
            m_wide.push_back(static_cast<uint32_t>(i));
            continue;
        }
        int* span = &spans[i * 4];
        span[0] = c0;
        span[1] = c1;
        span[2] = r0;
        span[3] = r1;
        for (int r = r0; r <= r1; ++r) {
            for (int c = c0; c <= c1; ++c) {
                ++counts[static_cast<size_t>(r) * m_gridColumns + c + 1];
            }
        }
    }
    for (size_t k = 1; k <= cells; ++k) {
        counts[k] += counts[k - 1];
    }
    m_offsets = counts;
    m_items.assign(counts[cells], 0);
    std::vector<uint32_t> next(counts.begin(), counts.end() - 1);
    for (size_t i = 0; i < count; ++i) {
        const int* span = &spans[i * 4];
        if (span[0] < 0) {
            continue;
        }
        for (int r = span[2]; r <= span[3]; ++r) {
            for (int c = span[0]; c <= span[1]; ++c) {
                m_items[next[static_cast<size_t>(r) * m_gridColumns + c]++]
                    = static_cast<uint32_t>(i);
            }
        }
    }
}
//=============================================================================
void
GOPickIndex::candidates(double x, double y, double radius, std::vector<uint32_t>& items)
{
    items.clear();
    if (m_pending && !m_firstQuery) {
        buildGrid();
    }
    m_firstQuery = false;
    if (!m_gridded) {
        items.resize(m_count);
        for (size_t i = 0; i < m_count; ++i) {
            items[i] = static_cast<uint32_t>(i);
        }
        return;
    }
    items = m_wide;
    if (!std::isfinite(x) || !std::isfinite(y)) {
        return;
    }
    auto cellOf = [](double value, int last) {
        return static_cast<int>(
            std::clamp(std::floor(value / CELL), 0., static_cast<double>(last)));
    };
    const int c0 = cellOf(x - radius, m_gridColumns - 1);
    const int c1 = cellOf(x + radius, m_gridColumns - 1);
    const int r0 = cellOf(y - radius, m_gridRows - 1);
    const int r1 = cellOf(y + radius, m_gridRows - 1);
    for (int r = r0; r <= r1; ++r) {
        for (int c = c0; c <= c1; ++c) {
            const size_t cell = static_cast<size_t>(r) * m_gridColumns + c;
            items.insert(items.end(), m_items.begin() + m_offsets[cell],
                m_items.begin() + m_offsets[cell + 1]);
        }
    }
    std::sort(items.begin(), items.end());
    items.erase(std::unique(items.begin(), items.end()), items.end());
}
//=============================================================================
} // namespace Nelson
//=============================================================================
