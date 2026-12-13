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
#include <cstddef>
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
namespace {
    //=============================================================================
    SparsePattern
    transposePattern(const SparsePattern& A)
    {
        // rows of A become columns, entries of each column in ascending order
        SparsePattern T;
        T.rows = A.cols;
        T.cols = A.rows;
        T.colPtr.assign(A.rows + 1, 0);
        T.rowInd.resize(A.rowInd.size());
        for (index_t i : A.rowInd) {
            ++T.colPtr[i + 1];
        }
        for (index_t i = 0; i < A.rows; ++i) {
            T.colPtr[i + 1] += T.colPtr[i];
        }
        std::vector<index_t> fill(T.colPtr.begin(), T.colPtr.end() - 1);
        for (index_t j = 0; j < A.cols; ++j) {
            for (index_t p = A.colPtr[j]; p < A.colPtr[j + 1]; ++p) {
                T.rowInd[fill[A.rowInd[p]]++] = j;
            }
        }
        return T;
    }
    //=============================================================================
    void
    augmentFrom(index_t k, const SparsePattern& C, std::vector<index_t>& rowMatch,
        std::vector<index_t>& cheap, std::vector<index_t>& mark, std::vector<index_t>& js,
        std::vector<index_t>& is, std::vector<index_t>& ps)
    {
        // augmenting path from column k: cheap assignment first, then depth-first
        // search through the matched rows; the path is flipped when found
        bool found = false;
        index_t i = invalidIndex;
        std::ptrdiff_t head = 0;
        js[0] = k;
        while (head >= 0) {
            const index_t j = js[head];
            if (mark[j] != k) {
                mark[j] = k;
                index_t p = cheap[j];
                for (; p < C.colPtr[j + 1] && !found; ++p) {
                    i = C.rowInd[p];
                    found = rowMatch[i] == invalidIndex;
                }
                cheap[j] = p;
                if (found) {
                    is[head] = i;
                    break;
                }
                ps[head] = C.colPtr[j];
            }
            index_t p = ps[head];
            for (; p < C.colPtr[j + 1]; ++p) {
                i = C.rowInd[p];
                if (rowMatch[i] == invalidIndex || mark[rowMatch[i]] == k) {
                    continue;
                }
                ps[head] = p + 1;
                is[head] = i;
                js[++head] = rowMatch[i];
                break;
            }
            if (p == C.colPtr[j + 1]) {
                --head;
            }
        }
        if (found) {
            for (; head >= 0; --head) {
                rowMatch[is[head]] = js[head];
            }
        }
    }
    //=============================================================================
    void
    maximumTransversal(
        const SparsePattern& A, std::vector<index_t>& rowMatch, std::vector<index_t>& colMatch)
    {
        // rowMatch[i]: column matched to row i, colMatch[j]: row matched to column j
        const index_t m = A.rows, n = A.cols;
        rowMatch.assign(m, invalidIndex);
        colMatch.assign(n, invalidIndex);
        index_t nonEmptyCols = 0, nonEmptyRows = 0, diagonal = 0;
        std::vector<bool> rowUsed(m, false);
        for (index_t j = 0; j < n; ++j) {
            nonEmptyCols += A.colPtr[j] < A.colPtr[j + 1] ? 1 : 0;
            for (index_t p = A.colPtr[j]; p < A.colPtr[j + 1]; ++p) {
                rowUsed[A.rowInd[p]] = true;
                diagonal += A.rowInd[p] == j ? 1 : 0;
            }
        }
        if (diagonal == std::min(m, n)) {
            // zero-free diagonal: matched to itself
            for (index_t k = 0; k < diagonal; ++k) {
                rowMatch[k] = k;
                colMatch[k] = k;
            }
            return;
        }
        for (index_t i = 0; i < m; ++i) {
            nonEmptyRows += rowUsed[i] ? 1 : 0;
        }
        // match the columns of the side with fewer nonempty lines
        const bool transposed = nonEmptyRows < nonEmptyCols;
        SparsePattern T;
        if (transposed) {
            T = transposePattern(A);
        }
        const SparsePattern& C = transposed ? T : A;
        std::vector<index_t>& cRowMatch = transposed ? colMatch : rowMatch;
        std::vector<index_t>& cColMatch = transposed ? rowMatch : colMatch;
        const index_t cn = C.cols;
        std::vector<index_t> cheap(C.colPtr.begin(), C.colPtr.end() - 1);
        std::vector<index_t> mark(cn, invalidIndex), js(cn), is(cn), ps(cn);
        for (index_t k = 0; k < cn; ++k) {
            augmentFrom(k, C, cRowMatch, cheap, mark, js, is, ps);
        }
        for (index_t i = 0; i < C.rows; ++i) {
            if (cRowMatch[i] != invalidIndex) {
                cColMatch[cRowMatch[i]] = i;
            }
        }
    }
    //=============================================================================
    void
    alternatingMarks(const SparsePattern& G, index_t count, std::vector<int>& wi,
        std::vector<int>& wj, const std::vector<index_t>& imatch,
        const std::vector<index_t>& jmatch, int mark)
    {
        // breadth-first search along alternating paths from the unmatched columns
        // of G: reached rows and their matched columns receive mark
        std::vector<index_t> queue;
        queue.reserve(count);
        for (index_t j = 0; j < count; ++j) {
            if (imatch[j] == invalidIndex) {
                wj[j] = 0;
                queue.push_back(j);
            }
        }
        for (index_t head = 0; head < queue.size(); ++head) {
            const index_t j = queue[head];
            for (index_t p = G.colPtr[j]; p < G.colPtr[j + 1]; ++p) {
                const index_t i = G.rowInd[p];
                if (wi[i] >= 0) {
                    continue;
                }
                wi[i] = mark;
                const index_t j2 = jmatch[i];
                if (j2 == invalidIndex || wj[j2] >= 0) {
                    continue;
                }
                wj[j2] = mark;
                queue.push_back(j2);
            }
        }
    }
    //=============================================================================
    index_t
    depthFirstFinish(index_t j, const SparsePattern& G, index_t top, std::vector<index_t>& xi,
        std::vector<index_t>& pstack, std::vector<bool>& marked)
    {
        // non-recursive depth-first search: xi[0..head] is the stack, finished
        // nodes are stored downwards from xi[top - 1]
        std::ptrdiff_t head = 0;
        xi[0] = j;
        while (head >= 0) {
            j = xi[head];
            if (!marked[j]) {
                marked[j] = true;
                pstack[head] = G.colPtr[j];
            }
            bool done = true;
            for (index_t p = pstack[head]; p < G.colPtr[j + 1]; ++p) {
                const index_t i = G.rowInd[p];
                if (marked[i]) {
                    continue;
                }
                pstack[head] = p;
                xi[++head] = i;
                done = false;
                break;
            }
            if (done) {
                --head;
                xi[--top] = j;
            }
        }
        return top;
    }
    //=============================================================================
    void
    strongBlocks(const SparsePattern& C, std::vector<index_t>& perm, std::vector<index_t>& blocks)
    {
        // strongly connected components (edge j -> i for each entry C(i, j)):
        // finish times on C, then searches on C' in decreasing finish time. The
        // blocks come out in reverse order; nodes of a block in natural order.
        const index_t n = C.cols;
        SparsePattern CT = transposePattern(C);
        std::vector<index_t> xi(n), pstack(n), p(n), r(n + 1, 0);
        std::vector<bool> marked(n, false), markedT(n, false);
        index_t top = n;
        for (index_t i = 0; i < n; ++i) {
            if (!marked[i]) {
                top = depthFirstFinish(i, C, top, xi, pstack, marked);
            }
        }
        top = n;
        index_t nb = n;
        for (index_t k = 0; k < n; ++k) {
            const index_t i = xi[k];
            if (markedT[i]) {
                continue;
            }
            r[nb--] = top;
            top = depthFirstFinish(i, CT, top, p, pstack, markedT);
        }
        r[nb] = 0;
        for (index_t k = nb; k <= n; ++k) {
            r[k - nb] = r[k];
        }
        nb = n - nb;
        r.resize(nb + 1);
        std::vector<index_t> blockOf(n);
        for (index_t b = 0; b < nb; ++b) {
            for (index_t k = r[b]; k < r[b + 1]; ++k) {
                blockOf[p[k]] = b;
            }
        }
        std::vector<index_t> next(r.begin(), r.end());
        for (index_t i = 0; i < n; ++i) {
            p[next[blockOf[i]]++] = i;
        }
        perm = p;
        blocks = r;
    }
    //=============================================================================
} // namespace
//=============================================================================
std::vector<index_t>
maximumMatching(const SparsePattern& A)
{
    std::vector<index_t> rowMatch, colMatch;
    maximumTransversal(A, rowMatch, colMatch);
    return colMatch;
}
//=============================================================================
DulmageMendelsohn
dulmageMendelsohn(const SparsePattern& A)
{
    const index_t m = A.rows, n = A.cols;
    DulmageMendelsohn dm;
    std::vector<index_t> rowMatch, colMatch;
    maximumTransversal(A, rowMatch, colMatch);
    // coarse decomposition: columns reached from the unmatched columns (set 1),
    // rows reached from the unmatched rows (set 3), the rest (set 2)
    std::vector<int> wi(m, -1), wj(n, -1);
    alternatingMarks(A, n, wi, wj, colMatch, rowMatch, 1);
    if (std::find(rowMatch.begin(), rowMatch.end(), invalidIndex) != rowMatch.end()) {
        alternatingMarks(transposePattern(A), m, wj, wi, rowMatch, colMatch, 3);
    }
    std::vector<index_t> p(m, 0), q(n, 0);
    index_t kc = 0, kr = 0;
    dm.cc[0] = 0;
    dm.rr[0] = 0;
    for (index_t j = 0; j < n; ++j) {
        if (wj[j] == 0) {
            q[kc++] = j;
        }
    }
    dm.cc[1] = kc;
    const int sets[3] = { 1, -1, 3 };
    for (int s = 0; s < 3; ++s) {
        for (index_t j = 0; j < n; ++j) {
            if (wj[j] == sets[s]) {
                p[kr++] = colMatch[j];
                q[kc++] = j;
            }
        }
        dm.cc[s + 2] = kc;
        dm.rr[s + 1] = kr;
    }
    for (index_t i = 0; i < m; ++i) {
        if (wi[i] == 0) {
            p[kr++] = i;
        }
    }
    dm.rr[4] = kr;
    // fine decomposition of the square part A(R2, C2)
    std::vector<index_t> pinv(m, 0);
    for (index_t k = 0; k < m; ++k) {
        pinv[p[k]] = k;
    }
    const index_t nc = dm.cc[3] - dm.cc[2];
    SparsePattern C;
    C.rows = nc;
    C.cols = nc;
    C.colPtr.assign(nc + 1, 0);
    for (index_t k = 0; k < nc; ++k) {
        const index_t j = q[dm.cc[2] + k];
        for (index_t pp = A.colPtr[j]; pp < A.colPtr[j + 1]; ++pp) {
            const index_t i = pinv[A.rowInd[pp]];
            if (i >= dm.rr[1] && i < dm.rr[2]) {
                C.rowInd.push_back(i - dm.rr[1]);
            }
        }
        C.colPtr[k + 1] = C.rowInd.size();
    }
    std::vector<index_t> ps, rs;
    strongBlocks(C, ps, rs);
    {
        std::vector<index_t> tmp(nc);
        for (index_t k = 0; k < nc; ++k) {
            tmp[k] = q[ps[k] + dm.cc[2]];
        }
        std::copy(tmp.begin(), tmp.end(), q.begin() + dm.cc[2]);
        for (index_t k = 0; k < nc; ++k) {
            tmp[k] = p[ps[k] + dm.rr[1]];
        }
        std::copy(tmp.begin(), tmp.end(), p.begin() + dm.rr[1]);
    }
    std::vector<index_t> r(1, 0), s(1, 0);
    if (dm.cc[2] > 0) {
        // leading coarse block A(R1, [C0 C1])
        r.push_back(0);
        s.push_back(0);
    }
    for (index_t k = 0; k + 1 < rs.size(); ++k) {
        r.back() = rs[k] + dm.rr[1];
        s.back() = rs[k] + dm.cc[2];
        r.push_back(0);
        s.push_back(0);
    }
    if (dm.rr[2] < m) {
        // trailing coarse block A([R3 R0], C3)
        r.back() = dm.rr[2];
        s.back() = dm.cc[3];
        r.push_back(0);
        s.push_back(0);
    }
    r.back() = m;
    s.back() = n;
    dm.p = p;
    dm.q = q;
    dm.r = r;
    dm.s = s;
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
    // a node met before any of its leaves (user postorder) keeps the bounds [n, 0]
    std::vector<index_t> firstLeaf(n + 1, n), lastLeaf(n + 1, 0);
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
