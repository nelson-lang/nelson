//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "dmpermBuiltin.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "SparsityPattern.hpp"
#include <algorithm>
//=============================================================================
using namespace Nelson;
//=============================================================================
namespace {
//=============================================================================
using Index = signedIndexType;
using Pattern = std::vector<std::vector<Index>>;
//=============================================================================
// Vectors are 0-based; block limits hold one more element than the number of blocks.
struct DulmageMendelsohn
{
    std::vector<Index> rowOrder;
    std::vector<Index> columnOrder;
    std::vector<Index> rowBlocks;
    std::vector<Index> columnBlocks;
    std::vector<Index> coarseRows;
    std::vector<Index> coarseColumns;
};
//=============================================================================
Pattern
transposePattern(const Pattern& pattern, size_t nbColumns)
{
    Pattern result(nbColumns);
    for (size_t row = 0; row < pattern.size(); ++row) {
        for (Index column : pattern[row]) {
            result[static_cast<size_t>(column)].push_back(static_cast<Index>(row));
        }
    }
    return result;
}
//=============================================================================
// Matches the vertex 'start' if an augmenting path exists. 'match' gives the vertex of
// 'neighbors' matched to each target, 'cheap' the first target not yet tried directly.
void
augment(size_t start, const Pattern& neighbors, std::vector<Index>& match,
    std::vector<size_t>& cheap, std::vector<Index>& visited)
{
    std::vector<size_t> vertices { start };
    std::vector<size_t> positions { 0 };
    std::vector<Index> targets { -1 };
    const auto stamp = static_cast<Index>(start);
    while (!vertices.empty()) {
        const size_t vertex = vertices.back();
        const std::vector<Index>& candidates = neighbors[vertex];
        if (visited[vertex] != stamp) {
            visited[vertex] = stamp;
            size_t& next = cheap[vertex];
            while (next < candidates.size()) {
                const Index target = candidates[next++];
                if (match[static_cast<size_t>(target)] == -1) {
                    targets.back() = target;
                    for (size_t k = 0; k < vertices.size(); ++k) {
                        match[static_cast<size_t>(targets[k])] = static_cast<Index>(vertices[k]);
                    }
                    return;
                }
            }
        }
        bool isDeeper = false;
        for (size_t& k = positions.back(); k < candidates.size();) {
            const Index target = candidates[k++];
            const auto matched = static_cast<size_t>(match[static_cast<size_t>(target)]);
            if (visited[matched] != stamp) {
                targets.back() = target;
                vertices.push_back(matched);
                positions.push_back(0);
                targets.push_back(-1);
                isDeeper = true;
                break;
            }
        }
        if (!isDeeper) {
            vertices.pop_back();
            positions.pop_back();
            targets.pop_back();
        }
    }
}
//=============================================================================
std::vector<Index>
invertMatching(const std::vector<Index>& match, size_t size)
{
    std::vector<Index> inverse(size, -1);
    for (size_t k = 0; k < match.size(); ++k) {
        if (match[k] >= 0) {
            inverse[static_cast<size_t>(match[k])] = static_cast<Index>(k);
        }
    }
    return inverse;
}
//=============================================================================
// Row matched to each column, -1 if there is none.
std::vector<Index>
maximumMatching(const Pattern& rows, const Pattern& columns)
{
    auto isUsed = [](const std::vector<Index>& indices) { return !indices.empty(); };
    const bool byRows = std::count_if(rows.begin(), rows.end(), isUsed)
        < std::count_if(columns.begin(), columns.end(), isUsed);
    const Pattern& neighbors = byRows ? rows : columns;
    const size_t nbTargets = byRows ? columns.size() : rows.size();
    std::vector<Index> match(nbTargets, -1);
    std::vector<size_t> cheap(neighbors.size(), 0);
    std::vector<Index> visited(neighbors.size(), -1);
    for (size_t k = 0; k < neighbors.size(); ++k) {
        augment(k, neighbors, match, cheap, visited);
    }
    return byRows ? match : invertMatching(match, columns.size());
}
//=============================================================================
// Marks what is reachable from the unmatched vertices by alternating paths.
void
markReachable(const Pattern& neighbors, const std::vector<Index>& match,
    const std::vector<Index>& targetMatch, std::vector<Index>& marks,
    std::vector<Index>& targetMarks, Index mark)
{
    std::vector<size_t> queue;
    for (size_t k = 0; k < match.size(); ++k) {
        if (match[k] == -1) {
            marks[k] = 0;
            queue.push_back(k);
        }
    }
    for (size_t head = 0; head < queue.size(); ++head) {
        for (Index target : neighbors[queue[head]]) {
            if (targetMarks[static_cast<size_t>(target)] != -1) {
                continue;
            }
            targetMarks[static_cast<size_t>(target)] = mark;
            const auto next = static_cast<size_t>(targetMatch[static_cast<size_t>(target)]);
            if (marks[next] == -1) {
                marks[next] = mark;
                queue.push_back(next);
            }
        }
    }
}
//=============================================================================
// Depth-first search; vertices are appended to 'finished' when they are left.
void
visitDepthFirst(
    size_t start, const Pattern& edges, std::vector<char>& visited, std::vector<size_t>& finished)
{
    std::vector<std::pair<size_t, size_t>> stack { { start, 0 } };
    visited[start] = 1;
    while (!stack.empty()) {
        const size_t vertex = stack.back().first;
        if (stack.back().second == edges[vertex].size()) {
            finished.push_back(vertex);
            stack.pop_back();
            continue;
        }
        const auto next = static_cast<size_t>(edges[vertex][stack.back().second++]);
        if (visited[next] == 0) {
            visited[next] = 1;
            stack.emplace_back(next, 0);
        }
    }
}
//=============================================================================
// Strongly connected components, ordered so that the permuted matrix is block upper triangular.
std::vector<std::vector<size_t>>
strongComponents(const Pattern& columns)
{
    const size_t n = columns.size();
    std::vector<char> visited(n, 0);
    std::vector<size_t> finished;
    for (size_t k = 0; k < n; ++k) {
        if (visited[k] == 0) {
            visitDepthFirst(k, columns, visited, finished);
        }
    }
    const Pattern rows = transposePattern(columns, n);
    std::fill(visited.begin(), visited.end(), static_cast<char>(0));
    std::vector<std::vector<size_t>> components;
    for (auto it = finished.rbegin(); it != finished.rend(); ++it) {
        if (visited[*it] == 0) {
            std::vector<size_t> component;
            visitDepthFirst(*it, rows, visited, component);
            std::sort(component.begin(), component.end());
            components.push_back(std::move(component));
        }
    }
    std::reverse(components.begin(), components.end());
    return components;
}
//=============================================================================
DulmageMendelsohn
decompose(const Pattern& rows, const Pattern& columns, const std::vector<Index>& rowOfColumn)
{
    const size_t m = rows.size();
    const size_t n = columns.size();
    const std::vector<Index> columnOfRow = invertMatching(rowOfColumn, m);
    std::vector<Index> rowMarks(m, -1);
    std::vector<Index> columnMarks(n, -1);
    // Marks: 0 unmatched, 1 underdetermined part, -1 square part, 3 overdetermined part.
    markReachable(columns, rowOfColumn, columnOfRow, columnMarks, rowMarks, 1);
    markReachable(rows, columnOfRow, rowOfColumn, rowMarks, columnMarks, 3);

    DulmageMendelsohn dm;
    dm.coarseRows.push_back(0);
    dm.coarseColumns.push_back(0);
    for (size_t j = 0; j < n; ++j) {
        if (columnMarks[j] == 0) {
            dm.columnOrder.push_back(static_cast<Index>(j));
        }
    }
    dm.coarseColumns.push_back(static_cast<Index>(dm.columnOrder.size()));
    for (Index mark : { 1, -1, 3 }) {
        for (size_t j = 0; j < n; ++j) {
            if (columnMarks[j] == mark) {
                dm.rowOrder.push_back(rowOfColumn[j]);
                dm.columnOrder.push_back(static_cast<Index>(j));
            }
        }
        dm.coarseRows.push_back(static_cast<Index>(dm.rowOrder.size()));
        dm.coarseColumns.push_back(static_cast<Index>(dm.columnOrder.size()));
    }
    for (size_t i = 0; i < m; ++i) {
        if (rowMarks[i] == 0) {
            dm.rowOrder.push_back(static_cast<Index>(i));
        }
    }
    dm.coarseRows.push_back(static_cast<Index>(m));

    // The square part is a graph whose vertices are the matched pairs.
    const auto firstRow = static_cast<size_t>(dm.coarseRows[1]);
    const auto firstColumn = static_cast<size_t>(dm.coarseColumns[2]);
    const size_t squareSize = static_cast<size_t>(dm.coarseColumns[3]) - firstColumn;
    std::vector<Index> pairOfRow(m, -1);
    for (size_t k = 0; k < squareSize; ++k) {
        pairOfRow[static_cast<size_t>(dm.rowOrder[firstRow + k])] = static_cast<Index>(k);
    }
    Pattern edges(squareSize);
    for (size_t k = 0; k < squareSize; ++k) {
        for (Index row : columns[static_cast<size_t>(dm.columnOrder[firstColumn + k])]) {
            if (pairOfRow[static_cast<size_t>(row)] != -1) {
                edges[k].push_back(pairOfRow[static_cast<size_t>(row)]);
            }
        }
    }
    if (firstColumn > 0) {
        dm.rowBlocks.push_back(0);
        dm.columnBlocks.push_back(0);
    }
    const std::vector<Index> coarseRowOrder = dm.rowOrder;
    const std::vector<Index> coarseColumnOrder = dm.columnOrder;
    size_t position = 0;
    for (const std::vector<size_t>& component : strongComponents(edges)) {
        dm.rowBlocks.push_back(static_cast<Index>(firstRow + position));
        dm.columnBlocks.push_back(static_cast<Index>(firstColumn + position));
        for (size_t pair : component) {
            dm.rowOrder[firstRow + position] = coarseRowOrder[firstRow + pair];
            dm.columnOrder[firstColumn + position] = coarseColumnOrder[firstColumn + pair];
            ++position;
        }
    }
    if (static_cast<size_t>(dm.coarseRows[2]) < m) {
        dm.rowBlocks.push_back(dm.coarseRows[2]);
        dm.columnBlocks.push_back(dm.coarseColumns[3]);
    }
    dm.rowBlocks.push_back(static_cast<Index>(m));
    dm.columnBlocks.push_back(static_cast<Index>(n));
    return dm;
}
//=============================================================================
ArrayOf
toOneBasedRowVector(const std::vector<Index>& indices)
{
    auto* values = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, indices.size()));
    std::transform(indices.begin(), indices.end(), values,
        [](Index index) { return static_cast<double>(index + 1); });
    return ArrayOf(NLS_DOUBLE, Dimensions(1, indices.size()), values);
}
//=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
Nelson::SparseGateway::dmpermBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 6);
    const Pattern rows = sparsityPattern(argIn[0], "dmperm");
    const Pattern columns = transposePattern(rows, static_cast<size_t>(argIn[0].columns()));
    const std::vector<Index> rowOfColumn = maximumMatching(rows, columns);
    ArrayOfVector retval;
    if (nLhs < 2) {
        retval << toOneBasedRowVector(rowOfColumn);
        return retval;
    }
    const DulmageMendelsohn dm = decompose(rows, columns, rowOfColumn);
    for (const auto* indices : { &dm.rowOrder, &dm.columnOrder, &dm.rowBlocks, &dm.columnBlocks,
             &dm.coarseColumns, &dm.coarseRows }) {
        if (static_cast<int>(retval.size()) < nLhs) {
            retval << toOneBasedRowVector(*indices);
        }
    }
    return retval;
}
//=============================================================================
