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
#include <cstdint>
#include <functional>
#include <vector>
#include "ArrayOf.hpp"
//=============================================================================
class RenderInterface;
//=============================================================================
namespace Nelson {
//=============================================================================
class GOAxis;
//=============================================================================
// The pixel positions of the vertices of a series and a grid of its items (segments,
// points or faces) over the figure. A pick keeps them for the next one while the data
// arrays of the series and the view stay the same: holding the arrays keeps their
// buffers alive, and new or changed data comes in another buffer.
class GOPickIndex
{
public:
    std::vector<double> u;
    std::vector<double> v;
    std::vector<double> depth;
    std::vector<char> clipped;
    // per vertex reach in pixels (scatter markers), and the grid shape of a surface
    std::vector<double> reach;
    size_t rows = 0;
    size_t columns = 0;
    // The index of a series kept for this data and view, null when it must be built.
    static GOPickIndex*
    find(int64 handle, const std::vector<ArrayOf>& data, const std::vector<double>& view);
    // A new index for a series, replacing the one kept for it.
    static GOPickIndex&
    create(int64 handle, const std::vector<ArrayOf>& data, const std::vector<double>& view);
    // What a pick reads the view from: the figure size, the axes limits, scales and
    // directions, and probe points through the projection of the renderer.
    static std::vector<double>
    viewSignature(GOAxis* axis, RenderInterface& gc);
    // Appends the size and a hash of values to a signature.
    static void
    fingerprint(const std::vector<double>& values, std::vector<double>& signature);
    // Projects mapped vertices to pixels.
    void
    project(RenderInterface& gc, const std::vector<double>& mx, const std::vector<double>& my,
        const std::vector<double>& mz);
    // Files count items by their pixel box [low u, high u, low v, high v] (itemBox reads the
    // index, not the caller's locals); an item with no box can never be hit. A large series
    // is filed at its second pick, so a single click costs no more than a scan; a small one
    // is never filed: every item is a candidate.
    void
    index(size_t count, double width, double height, std::function<bool(size_t, double*)> itemBox);
    // The items whose box comes within radius of (x, y).
    void
    candidates(double x, double y, double radius, std::vector<uint32_t>& items);

private:
    std::vector<ArrayOf> m_data;
    std::vector<double> m_view;
    size_t m_count = 0;
    bool m_gridded = false;
    bool m_pending = false;
    bool m_firstQuery = true;
    double m_width = 0.;
    double m_height = 0.;
    std::function<bool(size_t, double*)> m_itemBox;
    int m_gridColumns = 0;
    int m_gridRows = 0;
    std::vector<uint32_t> m_offsets;
    std::vector<uint32_t> m_items;
    std::vector<uint32_t> m_wide;
    bool
    matches(const std::vector<ArrayOf>& data, const std::vector<double>& view) const;
    void
    buildGrid();
};
//=============================================================================
} // namespace Nelson
//=============================================================================
