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
#include <deque>
#include <limits>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
std::vector<std::pair<index_t, index_t>>
matchPairs(
    const std::vector<double>& cost, index_t m, index_t n, double costUnmatched, bool maximize)
{
    // Minimize sum of matched (C - 2 costUnmatched): an assignment of every row
    // to a column of C or to its own dummy column (cost 0). Works on the
    // transpose when there are more rows than columns.
    const bool transposed = m > n;
    const index_t rows = transposed ? n : m;
    const index_t cols = transposed ? m : n;
    const double inf = std::numeric_limits<double>::infinity();
    const index_t width = cols + rows;
    auto at = [&](index_t r, index_t c) -> double {
        if (c >= cols) {
            return (c - cols == r) ? 0.0 : inf;
        }
        index_t i = transposed ? c : r;
        index_t j = transposed ? r : c;
        double v = cost[i + j * m];
        if (std::isnan(v)) {
            return inf;
        }
        if (maximize) {
            v = -v;
        }
        double unmatched = maximize ? -costUnmatched : costUnmatched;
        double w = v - 2 * unmatched;
        return std::isinf(v) && v > 0 ? inf : w;
    };
    // shortest augmenting paths with potentials (rows 1..rows, columns 1..width)
    std::vector<double> u(rows + 1, 0.0), v(width + 1, 0.0);
    std::vector<index_t> p(width + 1, 0), way(width + 1, 0);
    for (index_t i = 1; i <= rows; ++i) {
        p[0] = i;
        index_t j0 = 0;
        std::vector<double> minv(width + 1, inf);
        std::vector<bool> used(width + 1, false);
        do {
            used[j0] = true;
            index_t i0 = p[j0];
            double delta = inf;
            index_t j1 = 0;
            for (index_t j = 1; j <= width; ++j) {
                if (used[j]) {
                    continue;
                }
                double a = at(i0 - 1, j - 1);
                if (a < inf) {
                    double cur = a - u[i0] - v[j];
                    if (cur < minv[j]) {
                        minv[j] = cur;
                        way[j] = j0;
                    }
                }
                if (minv[j] < delta) {
                    delta = minv[j];
                    j1 = j;
                }
            }
            for (index_t j = 0; j <= width; ++j) {
                if (used[j]) {
                    u[p[j]] += delta;
                    v[j] -= delta;
                } else if (minv[j] < inf) {
                    minv[j] -= delta;
                }
            }
            j0 = j1;
        } while (p[j0] != 0);
        do {
            index_t j1 = way[j0];
            p[j0] = p[j1];
            j0 = j1;
        } while (j0 != 0);
    }
    std::vector<std::pair<index_t, index_t>> pairs;
    for (index_t j = 1; j <= cols; ++j) {
        if (p[j] != 0) {
            index_t r = p[j] - 1;
            index_t c = j - 1;
            if (transposed) {
                pairs.push_back({ c, r });
            } else {
                pairs.push_back({ r, c });
            }
        }
    }
    // sorted by column
    std::sort(pairs.begin(), pairs.end(),
        [](const auto& a, const auto& b) { return a.second < b.second; });
    return pairs;
}
//=============================================================================
std::vector<index_t>
maximumMatching(const SparsePattern& A)
{
    // jmatch[j]: row matched to column j. Cheap assignment, then depth-first
    // augmenting paths from each unmatched column in increasing order.
    const index_t m = A.rows, n = A.cols;
    std::vector<index_t> jmatch(n, invalidIndex), imatch(m, invalidIndex);
    for (index_t j = 0; j < n; ++j) {
        for (index_t p = A.colPtr[j]; p < A.colPtr[j + 1]; ++p) {
            index_t i = A.rowInd[p];
            if (imatch[i] == invalidIndex) {
                imatch[i] = j;
                jmatch[j] = i;
                break;
            }
        }
    }
    std::vector<index_t> visited(n, invalidIndex);
    std::vector<index_t> next(n);
    std::vector<index_t> stack, rowStack;
    for (index_t k = 0; k < n; ++k) {
        if (jmatch[k] != invalidIndex) {
            continue;
        }
        stack.assign(1, k);
        rowStack.clear();
        visited[k] = k;
        next[k] = A.colPtr[k];
        bool found = false;
        while (!stack.empty() && !found) {
            index_t j = stack.back();
            if (next[j] >= A.colPtr[j + 1]) {
                stack.pop_back();
                if (!rowStack.empty()) {
                    rowStack.pop_back();
                }
                continue;
            }
            index_t i = A.rowInd[next[j]++];
            if (imatch[i] == invalidIndex) {
                rowStack.push_back(i);
                found = true;
                break;
            }
            index_t j2 = imatch[i];
            if (visited[j2] == k) {
                continue;
            }
            visited[j2] = k;
            next[j2] = A.colPtr[j2];
            rowStack.push_back(i);
            stack.push_back(j2);
        }
        if (found) {
            // stack[t] is matched to rowStack[t]
            for (index_t t = 0; t < stack.size(); ++t) {
                index_t j = stack[t];
                index_t i = rowStack[t];
                jmatch[j] = i;
                imatch[i] = j;
            }
        }
    }
    return jmatch;
}
//=============================================================================
DulmageMendelsohn
dulmageMendelsohn(const SparsePattern& A)
{
    const index_t m = A.rows, n = A.cols;
    DulmageMendelsohn dm;
    std::vector<index_t> jmatch = maximumMatching(A);
    std::vector<index_t> imatch(m, invalidIndex);
    for (index_t j = 0; j < n; ++j) {
        if (jmatch[j] != invalidIndex) {
            imatch[jmatch[j]] = j;
        }
    }
    // row lists for the transpose
    std::vector<index_t> rowPtr(m + 1, 0), colInd(A.rowInd.size());
    for (index_t i : A.rowInd) {
        ++rowPtr[i + 1];
    }
    for (index_t i = 0; i < m; ++i) {
        rowPtr[i + 1] += rowPtr[i];
    }
    {
        std::vector<index_t> fill(rowPtr.begin(), rowPtr.end() - 1);
        for (index_t j = 0; j < n; ++j) {
            for (index_t p = A.colPtr[j]; p < A.colPtr[j + 1]; ++p) {
                colInd[fill[A.rowInd[p]]++] = j;
            }
        }
    }
    // set of each row / column: 1 underdetermined, 3 overdetermined, 2 square
    std::vector<int> colSet(n, 2), rowSet(m, 2);
    {
        // from unmatched columns: column -> its rows -> their matched columns
        std::deque<index_t> queue;
        for (index_t j = 0; j < n; ++j) {
            if (jmatch[j] == invalidIndex) {
                colSet[j] = 1;
                queue.push_back(j);
            }
        }
        while (!queue.empty()) {
            index_t j = queue.front();
            queue.pop_front();
            for (index_t p = A.colPtr[j]; p < A.colPtr[j + 1]; ++p) {
                index_t i = A.rowInd[p];
                if (rowSet[i] != 2) {
                    continue;
                }
                rowSet[i] = 1;
                index_t j2 = imatch[i];
                if (j2 != invalidIndex && colSet[j2] == 2) {
                    colSet[j2] = 1;
                    queue.push_back(j2);
                }
            }
        }
        // from unmatched rows: row -> its columns -> their matched rows
        for (index_t i = 0; i < m; ++i) {
            if (imatch[i] == invalidIndex && rowSet[i] == 2) {
                rowSet[i] = 3;
                queue.push_back(i);
            }
        }
        while (!queue.empty()) {
            index_t i = queue.front();
            queue.pop_front();
            for (index_t p = rowPtr[i]; p < rowPtr[i + 1]; ++p) {
                index_t j = colInd[p];
                if (colSet[j] != 2) {
                    continue;
                }
                colSet[j] = 3;
                index_t i2 = jmatch[j];
                if (i2 != invalidIndex && rowSet[i2] == 2) {
                    rowSet[i2] = 3;
                    queue.push_back(i2);
                }
            }
        }
    }
    // coarse ordering. Columns: unmatched of set 1, matched of set 1, set 2,
    // set 3. Rows: matched of set 1 (with their columns), set 2, matched of
    // set 3, unmatched rows.
    std::vector<index_t> q, p;
    for (index_t j = 0; j < n; ++j) {
        if (colSet[j] == 1 && jmatch[j] == invalidIndex) {
            q.push_back(j);
        }
    }
    dm.cc[0] = 0;
    dm.rr[0] = 0;
    dm.cc[1] = q.size();
    for (index_t j = 0; j < n; ++j) {
        if (colSet[j] == 1 && jmatch[j] != invalidIndex) {
            q.push_back(j);
            p.push_back(jmatch[j]);
        }
    }
    dm.cc[2] = q.size();
    dm.rr[1] = p.size();
    // square part: strongly connected components of the matched submatrix
    std::vector<index_t> square;
    for (index_t j = 0; j < n; ++j) {
        if (colSet[j] == 2) {
            square.push_back(j);
        }
    }
    std::vector<index_t> local(n, invalidIndex);
    for (index_t k = 0; k < square.size(); ++k) {
        local[square[k]] = k;
    }
    std::vector<index_t> src, dst;
    for (index_t k = 0; k < square.size(); ++k) {
        index_t j = square[k];
        // column j depends on the columns matched to the rows of column j
        for (index_t pp = A.colPtr[j]; pp < A.colPtr[j + 1]; ++pp) {
            index_t i = A.rowInd[pp];
            if (rowSet[i] != 2) {
                continue;
            }
            index_t j2 = imatch[i];
            if (j2 != j) {
                // A(p,q) upper triangular: the block of j2 comes before the block of j
                src.push_back(local[j2]);
                dst.push_back(k);
            }
        }
    }
    Graph sq(square.size(), src, dst, true);
    index_t blocks = 0;
    std::vector<index_t> bins = strongComponents(sq, blocks);
    std::vector<std::vector<index_t>> members(blocks);
    for (index_t k = 0; k < square.size(); ++k) {
        members[bins[k]].push_back(square[k]);
    }
    std::vector<index_t> fineR, fineS;
    fineR.push_back(0);
    fineS.push_back(0);
    if (dm.rr[1] > 0 || dm.cc[2] > 0) {
        fineR.push_back(p.size());
        fineS.push_back(q.size());
    }
    for (index_t b = 0; b < blocks; ++b) {
        for (index_t j : members[b]) {
            q.push_back(j);
            p.push_back(jmatch[j]);
        }
        fineR.push_back(p.size());
        fineS.push_back(q.size());
    }
    dm.cc[3] = q.size();
    dm.rr[2] = p.size();
    for (index_t j = 0; j < n; ++j) {
        if (colSet[j] == 3) {
            q.push_back(j);
            p.push_back(jmatch[j]);
        }
    }
    dm.cc[4] = q.size();
    dm.rr[3] = p.size();
    for (index_t i = 0; i < m; ++i) {
        if (rowSet[i] == 3 && imatch[i] == invalidIndex) {
            p.push_back(i);
        }
    }
    // rows of set 1 that are unmatched cannot exist; rows of set 2 unmatched
    // cannot exist either. Remaining rows (none expected) keep their order.
    {
        std::vector<bool> placed(m, false);
        for (index_t i : p) {
            placed[i] = true;
        }
        for (index_t i = 0; i < m; ++i) {
            if (!placed[i]) {
                p.push_back(i);
            }
        }
    }
    dm.rr[4] = m;
    if (dm.rr[4] > dm.rr[2] || dm.cc[4] > dm.cc[3]) {
        fineR.push_back(m);
        fineS.push_back(n);
    }
    if (fineR.size() == 1) {
        fineR.push_back(m);
        fineS.push_back(n);
    }
    dm.p = p;
    dm.q = q;
    dm.r = fineR;
    dm.s = fineS;
    return dm;
}
//=============================================================================
std::vector<index_t>
eliminationTree(const SparsePattern& A, bool columnTree)
{
    // Liu's algorithm with path compression. Symmetric: uses entries i < j of
    // column j. Column tree: tree of A'A from the rows of A.
    const index_t n = A.cols;
    std::vector<index_t> parent(n, invalidIndex), ancestor(n, invalidIndex);
    std::vector<index_t> prev(columnTree ? A.rows : 0, invalidIndex);
    for (index_t k = 0; k < n; ++k) {
        for (index_t p = A.colPtr[k]; p < A.colPtr[k + 1]; ++p) {
            index_t i = A.rowInd[p];
            if (columnTree) {
                i = prev[A.rowInd[p]];
            }
            while (i != invalidIndex && i < k) {
                index_t next = ancestor[i];
                ancestor[i] = k;
                if (next == invalidIndex) {
                    parent[i] = k;
                    break;
                }
                i = next;
            }
            if (columnTree) {
                prev[A.rowInd[p]] = k;
            }
        }
    }
    return parent;
}
//=============================================================================
std::vector<index_t>
treePostorder(const std::vector<index_t>& parent)
{
    // children in increasing order, roots in increasing order
    const index_t n = parent.size();
    std::vector<index_t> head(n, invalidIndex), nextSibling(n, invalidIndex);
    for (index_t j = n; j-- > 0;) {
        if (parent[j] != invalidIndex) {
            nextSibling[j] = head[parent[j]];
            head[parent[j]] = j;
        }
    }
    std::vector<index_t> post;
    post.reserve(n);
    std::vector<index_t> stack;
    for (index_t r = 0; r < n; ++r) {
        if (parent[r] != invalidIndex) {
            continue;
        }
        stack.push_back(r);
        while (!stack.empty()) {
            index_t v = stack.back();
            index_t child = head[v];
            if (child == invalidIndex) {
                stack.pop_back();
                post.push_back(v);
            } else {
                head[v] = nextSibling[child];
                stack.push_back(child);
            }
        }
    }
    return post;
}
//=============================================================================
TreeLayout
treeLayout(const std::vector<index_t>& parent, const std::vector<index_t>& post)
{
    // Leaves evenly spaced in x in postorder, a node centered over its leaves;
    // y grows with the height above the leaves; coordinates in the unit square.
    const index_t n = parent.size();
    TreeLayout layout;
    layout.x.assign(n, 0.0);
    layout.y.assign(n, 0.0);
    std::vector<index_t> firstLeaf(n + 1, invalidIndex), lastLeaf(n + 1, 0);
    std::vector<index_t> height(n + 1, 0), children(n + 1, 0);
    std::vector<bool> leaf(n, true);
    for (index_t v = 0; v < n; ++v) {
        if (parent[v] != invalidIndex) {
            leaf[parent[v]] = false;
        }
    }
    index_t leaves = 0;
    for (index_t k = 0; k < post.size(); ++k) {
        index_t v = post[k];
        if (leaf[v]) {
            ++leaves;
            firstLeaf[v] = lastLeaf[v] = leaves;
        }
        index_t dad = parent[v] == invalidIndex ? n : parent[v]; // n: virtual root
        height[dad] = std::max(height[dad], height[v] + 1);
        firstLeaf[dad] = std::min(firstLeaf[dad], firstLeaf[v]);
        lastLeaf[dad] = std::max(lastLeaf[dad], lastLeaf[v]);
        ++children[dad];
    }
    const index_t treeHeight = height[n] > 0 ? height[n] - 1 : 0;
    const double dx = 1.0 / static_cast<double>(leaves + 1);
    const double dy = 1.0 / static_cast<double>(treeHeight + 2);
    for (index_t v = 0; v < n; ++v) {
        layout.x[v]
            = dx * (static_cast<double>(firstLeaf[v]) + static_cast<double>(lastLeaf[v])) / 2;
        layout.y[v] = dy * static_cast<double>(height[v] + 1);
    }
    layout.height = treeHeight;
    // top-level separator: from the root down to the first node that does not
    // have exactly one child (none for a forest of several trees)
    layout.separator = 0;
    if (children[n] == 1) {
        index_t v = invalidIndex;
        for (index_t k = 0; k < n; ++k) {
            if (parent[k] == invalidIndex) {
                v = k;
            }
        }
        std::vector<index_t> onlyChild(n, invalidIndex);
        for (index_t k = 0; k < n; ++k) {
            if (parent[k] != invalidIndex) {
                onlyChild[parent[k]] = k;
            }
        }
        while (v != invalidIndex) {
            ++layout.separator;
            v = children[v] == 1 ? onlyChild[v] : invalidIndex;
        }
    }
    return layout;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
