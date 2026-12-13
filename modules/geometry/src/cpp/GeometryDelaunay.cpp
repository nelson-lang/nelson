//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GeometryDelaunay.hpp"
#include "GeometryPredicates.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <numeric>
#include <random>
#include <utility>
#include <vector>
//=============================================================================
namespace Nelson::Geometry {
//=============================================================================
namespace {
    //=============================================================================
    // Bowyer-Watson insertion with an infinite vertex closing the convex hull. Point ids are
    // their lexicographic ranks, which order the symbolic perturbation of cospherical points.
    template <int D> class Triangulation
    {
    public:
        static constexpr int V = D + 1;
        Triangulation(const std::vector<double>& points, int pointCount);
        bool
        build(const std::vector<int>& order);
        std::vector<std::vector<int>>
        finiteCells() const;

    private:
        struct FacetLink
        {
            uint64_t key;
            int cell;
            int position;
        };
        const std::vector<double>& m_points;
        const int m_infinite;
        std::vector<int> m_vertices;
        std::vector<int> m_neighbors;
        std::vector<uint64_t> m_mark;
        std::vector<int> m_free;
        std::vector<int> m_stack;
        std::vector<int> m_cavity;
        std::vector<std::pair<int, int>> m_boundary;
        std::vector<FacetLink> m_links;
        uint64_t m_stamp = 0;
        int m_hint = 0;
        std::mt19937 m_random;

        const double*
        point(int vertex) const
        {
            return m_points.data() + static_cast<size_t>(vertex) * D;
        }
        bool
        initialize(const std::vector<int>& order, std::vector<char>& inserted);
        void
        insert(int q);
        int
        locate(int q);
        int
        scanForConflict(int q);
        bool
        conflicts(int cell, int q);
        bool
        conflictsFinite(int cell, int q);
        int
        orientationWith(int cell, int position, int q) const;
        int
        infinitePosition(int cell) const;
        int
        newCell();
        void
        linkFacets(std::vector<FacetLink>& links);
        uint64_t
        facetKey(int cell, int skipA, int skipB) const;
    };
    //=============================================================================
} // namespace
//=============================================================================
static std::vector<int>
insertionOrder(const std::vector<double>& points, size_t dimension, size_t count);
static bool
collinear3d(const double* a, const double* b, const double* c);
//=============================================================================
FacetResult
exactDelaunay(const QhullInput& input)
{
    validatePointInput(input);
    const size_t d = input.dimension;
    const size_t n = input.pointCount;
    const double* coordinates = input.coordinates.data();
    // lexicographic order; ties keep the lowest input index, which represents the duplicates
    std::vector<int> sorted(n);
    std::iota(sorted.begin(), sorted.end(), 0);
    auto lexicographicLess = [&](int a, int b) {
        for (size_t k = 0; k < d; ++k) {
            double u = coordinates[a * d + k];
            double v = coordinates[b * d + k];
            if (u != v) {
                return u < v;
            }
        }
        return false;
    };
    std::stable_sort(sorted.begin(), sorted.end(), lexicographicLess);
    std::vector<int> original;
    std::vector<double> points;
    original.reserve(n);
    points.reserve(n * d);
    for (size_t k = 0; k < n; ++k) {
        if (k > 0 && !lexicographicLess(sorted[k - 1], sorted[k])) {
            continue;
        }
        original.push_back(sorted[k]);
        points.insert(points.end(), coordinates + sorted[k] * d, coordinates + sorted[k] * d + d);
    }
    const size_t count = original.size();
    if (count < d + 1) {
        raiseDegenerateInputError(true);
    }
    // a power of two keeps every predicate exact and avoids overflow or underflow
    double largest = 0.;
    for (double v : points) {
        largest = std::max(largest, std::fabs(v));
    }
    int exponent = 0;
    std::frexp(largest, &exponent);
    if (exponent > 64 || exponent < -64) {
        for (double& v : points) {
            v = std::ldexp(v, -exponent);
        }
    }
    std::vector<int> order = insertionOrder(points, d, count);
    std::vector<std::vector<int>> cells;
    if (d == 2) {
        Triangulation<2> triangulation(points, static_cast<int>(count));
        if (!triangulation.build(order)) {
            raiseDegenerateInputError(true);
        }
        cells = triangulation.finiteCells();
    } else {
        Triangulation<3> triangulation(points, static_cast<int>(count));
        if (!triangulation.build(order)) {
            raiseDegenerateInputError(true);
        }
        cells = triangulation.finiteCells();
    }
    for (auto& cell : cells) {
        for (int& id : cell) {
            id = original[id] + 1;
        }
    }
    FacetResult result;
    result.facets = std::move(cells);
    return result;
}
//=============================================================================
std::vector<int>
insertionOrder(const std::vector<double>& points, size_t dimension, size_t count)
{
    // randomized rounds of doubling size, each sorted along a Morton curve
    std::vector<int> order(count);
    std::iota(order.begin(), order.end(), 0);
    std::mt19937 random(5489u);
    std::shuffle(order.begin(), order.end(), random);
    const int bits = dimension == 2 ? 31 : 21;
    const double cells = std::ldexp(1., bits) - 1.;
    std::vector<double> low(dimension, 0.);
    std::vector<double> scale(dimension, 0.);
    for (size_t k = 0; k < dimension; ++k) {
        double lo = points[k];
        double hi = points[k];
        for (size_t i = 0; i < count; ++i) {
            lo = std::min(lo, points[i * dimension + k]);
            hi = std::max(hi, points[i * dimension + k]);
        }
        low[k] = lo;
        scale[k] = hi > lo ? cells / (hi - lo) : 0.;
    }
    std::vector<uint64_t> code(count, 0);
    for (size_t i = 0; i < count; ++i) {
        uint64_t key = 0;
        for (size_t k = 0; k < dimension; ++k) {
            uint64_t q = static_cast<uint64_t>((points[i * dimension + k] - low[k]) * scale[k]);
            if (dimension == 2) {
                q &= 0x00000000FFFFFFFFull;
                q = (q | (q << 16)) & 0x0000FFFF0000FFFFull;
                q = (q | (q << 8)) & 0x00FF00FF00FF00FFull;
                q = (q | (q << 4)) & 0x0F0F0F0F0F0F0F0Full;
                q = (q | (q << 2)) & 0x3333333333333333ull;
                q = (q | (q << 1)) & 0x5555555555555555ull;
            } else {
                q &= 0x1FFFFFull;
                q = (q | (q << 32)) & 0x1F00000000FFFFull;
                q = (q | (q << 16)) & 0x1F0000FF0000FFull;
                q = (q | (q << 8)) & 0x100F00F00F00F00Full;
                q = (q | (q << 4)) & 0x10C30C30C30C30C3ull;
                q = (q | (q << 2)) & 0x1249249249249249ull;
            }
            key |= q << k;
        }
        code[i] = key;
    }
    size_t end = count;
    while (end > 0) {
        size_t begin = end / 2 < 64 ? 0 : end / 2;
        std::sort(order.begin() + begin, order.begin() + end,
            [&](int a, int b) { return code[a] < code[b]; });
        end = begin;
    }
    return order;
}
//=============================================================================
bool
collinear3d(const double* a, const double* b, const double* c)
{
    const int axes[3][2] = { { 0, 1 }, { 1, 2 }, { 0, 2 } };
    for (const auto& axis : axes) {
        double pa[2] = { a[axis[0]], a[axis[1]] };
        double pb[2] = { b[axis[0]], b[axis[1]] };
        double pc[2] = { c[axis[0]], c[axis[1]] };
        if (orientation2d(pa, pb, pc) != 0) {
            return false;
        }
    }
    return true;
}
//=============================================================================
namespace {
    //=============================================================================
    template <int D>
    Triangulation<D>::Triangulation(const std::vector<double>& points, int pointCount)
        : m_points(points), m_infinite(pointCount), m_random(5489u)
    {
        m_vertices.reserve(static_cast<size_t>(pointCount) * V * (D == 2 ? 2 : 7));
        m_neighbors.reserve(m_vertices.capacity());
    }
    //=============================================================================
    template <int D>
    bool
    Triangulation<D>::build(const std::vector<int>& order)
    {
        std::vector<char> inserted(static_cast<size_t>(m_infinite), 0);
        if (!initialize(order, inserted)) {
            return false;
        }
        for (int q : order) {
            if (!inserted[q]) {
                insert(q);
            }
        }
        return true;
    }
    //=============================================================================
    template <int D>
    std::vector<std::vector<int>>
    Triangulation<D>::finiteCells() const
    {
        std::vector<std::vector<int>> cells;
        const size_t cellCount = m_vertices.size() / V;
        cells.reserve(cellCount / 2);
        for (size_t c = 0; c < cellCount; ++c) {
            const int* v = &m_vertices[c * V];
            if (v[0] < 0 || infinitePosition(static_cast<int>(c)) >= 0) {
                continue;
            }
            cells.emplace_back(v, v + V);
        }
        return cells;
    }
    //=============================================================================
    template <int D>
    bool
    Triangulation<D>::initialize(const std::vector<int>& order, std::vector<char>& inserted)
    {
        const size_t n = order.size();
        std::array<int, V> simplex {};
        simplex[0] = order[0];
        simplex[1] = order[1];
        size_t k = 2;
        for (; k < n; ++k) {
            const double* c = point(order[k]);
            bool independent = D == 2 ? orientation2d(point(simplex[0]), point(simplex[1]), c) != 0
                                      : !collinear3d(point(simplex[0]), point(simplex[1]), c);
            if (independent) {
                simplex[2] = order[k];
                break;
            }
        }
        if (k == n) {
            return false;
        }
        if (D == 3) {
            size_t m = 2;
            for (; m < n; ++m) {
                if (orientation3d(
                        point(simplex[0]), point(simplex[1]), point(simplex[2]), point(order[m]))
                    != 0) {
                    simplex[V - 1] = order[m];
                    break;
                }
            }
            if (m == n) {
                return false;
            }
        }
        m_vertices.assign(V, 0);
        m_neighbors.assign(V, -1);
        m_mark.assign(1, 0);
        for (int i = 0; i < V; ++i) {
            m_vertices[i] = simplex[i];
        }
        if (orientationWith(0, 0, simplex[0]) < 0) {
            std::swap(m_vertices[0], m_vertices[1]);
        }
        std::array<int, V> positive {};
        std::copy(m_vertices.begin(), m_vertices.begin() + V, positive.begin());
        // replacing a vertex by the infinite one and swapping two others keeps the orientation
        for (int j = 0; j < V; ++j) {
            int c = newCell();
            for (int i = 0; i < V; ++i) {
                m_vertices[c * V + i] = positive[i];
            }
            m_vertices[c * V + j] = m_infinite;
            std::swap(m_vertices[c * V + (j + 1) % V], m_vertices[c * V + (j + 2) % V]);
        }
        // the first V + 1 cells share their facets pairwise
        for (int a = 0; a <= V; ++a) {
            for (int b = a + 1; b <= V; ++b) {
                int i = 0;
                while (
                    std::count(&m_vertices[b * V], &m_vertices[b * V] + V, m_vertices[a * V + i])) {
                    ++i;
                }
                int j = 0;
                while (
                    std::count(&m_vertices[a * V], &m_vertices[a * V] + V, m_vertices[b * V + j])) {
                    ++j;
                }
                m_neighbors[a * V + i] = b;
                m_neighbors[b * V + j] = a;
            }
        }
        for (int v : simplex) {
            inserted[v] = 1;
        }
        m_hint = 0;
        return true;
    }
    //=============================================================================
    template <int D>
    void
    Triangulation<D>::insert(int q)
    {
        int start = locate(q);
        m_stamp += 1;
        const uint64_t inside = 2 * m_stamp;
        const uint64_t outside = inside + 1;
        m_cavity.clear();
        m_boundary.clear();
        m_stack.clear();
        m_mark[start] = inside;
        m_stack.push_back(start);
        while (!m_stack.empty()) {
            int c = m_stack.back();
            m_stack.pop_back();
            m_cavity.push_back(c);
            for (int i = 0; i < V; ++i) {
                int nb = m_neighbors[c * V + i];
                if (m_mark[nb] == inside) {
                    continue;
                }
                if (m_mark[nb] != outside && conflicts(nb, q)) {
                    m_mark[nb] = inside;
                    m_stack.push_back(nb);
                    continue;
                }
                m_mark[nb] = outside;
                m_boundary.emplace_back(c, i);
            }
        }
        // each boundary facet joined to q gives a new cell with q in place of the removed vertex
        m_links.clear();
        int last = -1;
        for (const auto& facet : m_boundary) {
            int c = facet.first;
            int i = facet.second;
            int nb = m_neighbors[c * V + i];
            int created = newCell();
            for (int k = 0; k < V; ++k) {
                m_vertices[created * V + k] = m_vertices[c * V + k];
            }
            m_vertices[created * V + i] = q;
            m_neighbors[created * V + i] = nb;
            for (int k = 0; k < V; ++k) {
                if (m_neighbors[nb * V + k] == c) {
                    m_neighbors[nb * V + k] = created;
                    break;
                }
            }
            for (int k = 0; k < V; ++k) {
                if (k != i) {
                    m_links.push_back({ facetKey(created, i, k), created, k });
                }
            }
            last = created;
        }
        linkFacets(m_links);
        for (int c : m_cavity) {
            m_vertices[c * V] = -1;
            m_free.push_back(c);
        }
        m_hint = last;
    }
    //=============================================================================
    template <int D>
    int
    Triangulation<D>::locate(int q)
    {
        int c = m_hint;
        int position = infinitePosition(c);
        if (position >= 0) {
            c = m_neighbors[c * V + position];
        }
        int previous = -1;
        const size_t limit = 4 * m_vertices.size() / V + 64;
        for (size_t step = 0; step < limit; ++step) {
            int first = static_cast<int>(m_random() % V);
            int next = -1;
            for (int k = 0; k < V; ++k) {
                int i = (first + k) % V;
                int nb = m_neighbors[c * V + i];
                if (nb != previous && orientationWith(c, i, q) < 0) {
                    next = nb;
                    break;
                }
            }
            if (next < 0) {
                return c;
            }
            previous = c;
            c = next;
            if (infinitePosition(c) >= 0) {
                return c;
            }
        }
        return scanForConflict(q);
    }
    //=============================================================================
    template <int D>
    int
    Triangulation<D>::scanForConflict(int q)
    {
        const int cellCount = static_cast<int>(m_vertices.size() / V);
        for (int c = 0; c < cellCount; ++c) {
            if (m_vertices[c * V] >= 0 && conflicts(c, q)) {
                return c;
            }
        }
        return m_hint;
    }
    //=============================================================================
    template <int D>
    bool
    Triangulation<D>::conflicts(int cell, int q)
    {
        int position = infinitePosition(cell);
        if (position < 0) {
            return conflictsFinite(cell, q);
        }
        int side = orientationWith(cell, position, q);
        if (side != 0) {
            return side > 0;
        }
        // on the hull plane: the hull facet goes when q is inside its circle
        return conflictsFinite(m_neighbors[cell * V + position], q);
    }
    //=============================================================================
    template <int D>
    bool
    Triangulation<D>::conflictsFinite(int cell, int q)
    {
        const int* v = &m_vertices[cell * V];
        int side = D == 2
            ? inCircle(point(v[0]), point(v[1]), point(v[2]), point(q))
            : inSphere(point(v[0]), point(v[1]), point(v[2]), point(v[V - 1]), point(q));
        if (side != 0) {
            return side > 0;
        }
        // cospherical: each point is lifted by a weight dominated by the next one in
        // lexicographic order; the highest point with a nonzero cofactor decides
        std::array<int, V + 1> ranked {};
        std::copy(v, v + V, ranked.begin());
        ranked[V] = q;
        std::sort(ranked.begin(), ranked.end(), [](int a, int b) { return a > b; });
        for (int id : ranked) {
            if (id == q) {
                return false;
            }
            int position = static_cast<int>(std::find(v, v + V, id) - v);
            int cofactor = orientationWith(cell, position, q);
            if (cofactor != 0) {
                return cofactor > 0;
            }
        }
        return false;
    }
    //=============================================================================
    template <int D>
    int
    Triangulation<D>::orientationWith(int cell, int position, int q) const
    {
        const double* p[V];
        for (int k = 0; k < V; ++k) {
            p[k] = point(k == position ? q : m_vertices[cell * V + k]);
        }
        if constexpr (D == 2) {
            return orientation2d(p[0], p[1], p[2]);
        } else {
            return orientation3d(p[0], p[1], p[2], p[3]);
        }
    }
    //=============================================================================
    template <int D>
    int
    Triangulation<D>::infinitePosition(int cell) const
    {
        for (int k = 0; k < V; ++k) {
            if (m_vertices[cell * V + k] == m_infinite) {
                return k;
            }
        }
        return -1;
    }
    //=============================================================================
    template <int D>
    int
    Triangulation<D>::newCell()
    {
        if (!m_free.empty()) {
            int c = m_free.back();
            m_free.pop_back();
            return c;
        }
        int c = static_cast<int>(m_vertices.size() / V);
        m_vertices.resize(m_vertices.size() + V, -1);
        m_neighbors.resize(m_neighbors.size() + V, -1);
        m_mark.push_back(0);
        return c;
    }
    //=============================================================================
    template <int D>
    uint64_t
    Triangulation<D>::facetKey(int cell, int skipA, int skipB) const
    {
        std::array<uint64_t, V> ids {};
        int count = 0;
        for (int k = 0; k < V; ++k) {
            if (k != skipA && k != skipB) {
                ids[count++] = static_cast<uint64_t>(m_vertices[cell * V + k]);
            }
        }
        std::sort(ids.begin(), ids.begin() + count);
        const uint64_t base = static_cast<uint64_t>(m_infinite) + 1;
        uint64_t key = 0;
        for (int k = 0; k < count; ++k) {
            key = key * base + ids[k];
        }
        return key;
    }
    //=============================================================================
    template <int D>
    void
    Triangulation<D>::linkFacets(std::vector<FacetLink>& links)
    {
        std::sort(links.begin(), links.end(),
            [](const FacetLink& a, const FacetLink& b) { return a.key < b.key; });
        for (size_t k = 0; k + 1 < links.size(); k += 2) {
            const FacetLink& a = links[k];
            const FacetLink& b = links[k + 1];
            m_neighbors[a.cell * V + a.position] = b.cell;
            m_neighbors[b.cell * V + b.position] = a.cell;
        }
    }
    //=============================================================================
} // namespace
//=============================================================================
} // namespace Nelson::Geometry
//=============================================================================
