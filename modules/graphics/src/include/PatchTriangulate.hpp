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
#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <unordered_map>
#include <vector>
#include "RenderInterface.hpp"
//=============================================================================
// Triangulation of one patch face sub-path (a polygon boundary, possibly
// concave or self-intersecting). Header-only and Qt-free so every backend that
// fills a patch face from triangles (OpenGL, WebGL meshes, the software
// z-buffer rasters) shares one tessellation.
//
// The fill follows the even-odd rule: a point is inside when a ray from it
// crosses the boundary an odd number of times. A simple polygon (convex or not)
// is ear-clipped into n - 2 triangles over its own vertices. A self-intersecting
// one is cut into horizontal slabs between its vertices and edge crossings; the
// slab corners are new vertices placed on boundary edges.
//=============================================================================
// A vertex added on a boundary edge: from + t * (to - from), as face vertex
// indices. Attributes (color, normal) interpolate with the same t.
struct PatchSplitVertex
{
    std::size_t from;
    std::size_t to;
    double t;
};
//=============================================================================
namespace PatchTriangulateDetail {
//=============================================================================
struct Point2
{
    double x;
    double y;
};
//=============================================================================
inline double
cross2(const Point2& a, const Point2& b, const Point2& c)
{
    return (b.x - a.x) * (c.y - a.y) - (b.y - a.y) * (c.x - a.x);
}
//=============================================================================
inline int
orientation2(const Point2& a, const Point2& b, const Point2& c)
{
    const double value = cross2(a, b, c);
    return (value > 0) - (value < 0);
}
//=============================================================================
// Coordinate axis (0: x, 1: y, 2: z) dropped to project the sub-path onto the
// plane most aligned with it, or -1 when the vertices are collinear. The Newell
// normal decides; it vanishes when opposite lobes cancel (a bow tie), and the
// plane through the first vertex and the two points farthest from it decides
// then. Coordinates are taken relative to the first vertex for precision.
inline int
subPathProjectionAxis(const std::vector<point>& vertices, const std::vector<std::size_t>& subPath)
{
    const point& origin = vertices[subPath[0]];
    auto offset = [&](std::size_t index) {
        const point& v = vertices[index];
        return point(v.x - origin.x, v.y - origin.y, v.z - origin.z);
    };
    auto dominant = [](double nx, double ny, double nz) {
        const double ax = std::fabs(nx);
        const double ay = std::fabs(ny);
        const double az = std::fabs(nz);
        return (ax >= ay && ax >= az) ? 0 : (ay >= az ? 1 : 2);
    };
    double nx = 0;
    double ny = 0;
    double nz = 0;
    double extent = 0;
    for (std::size_t i = 0; i < subPath.size(); ++i) {
        const point a = offset(subPath[i]);
        const point b = offset(subPath[(i + 1) % subPath.size()]);
        nx += (a.y - b.y) * (a.z + b.z);
        ny += (a.z - b.z) * (a.x + b.x);
        nz += (a.x - b.x) * (a.y + b.y);
        extent = std::max({ extent, std::fabs(a.x), std::fabs(a.y), std::fabs(a.z) });
    }
    if (!(extent > 0) || !std::isfinite(extent) || !std::isfinite(nx + ny + nz)) {
        return -1;
    }
    const double planeTolerance = 1e-12 * extent * extent;
    if (std::max({ std::fabs(nx), std::fabs(ny), std::fabs(nz) }) > planeTolerance) {
        return dominant(nx, ny, nz);
    }
    point farthest;
    double farthestDistance = 0;
    for (std::size_t index : subPath) {
        const point p = offset(index);
        const double distance = p.x * p.x + p.y * p.y + p.z * p.z;
        if (distance > farthestDistance) {
            farthestDistance = distance;
            farthest = p;
        }
    }
    double best = 0;
    for (std::size_t index : subPath) {
        const point p = offset(index);
        const double cx = farthest.y * p.z - farthest.z * p.y;
        const double cy = farthest.z * p.x - farthest.x * p.z;
        const double cz = farthest.x * p.y - farthest.y * p.x;
        const double size = std::max({ std::fabs(cx), std::fabs(cy), std::fabs(cz) });
        if (size > best) {
            best = size;
            nx = cx;
            ny = cy;
            nz = cz;
        }
    }
    return best > planeTolerance ? dominant(nx, ny, nz) : -1;
}
//=============================================================================
// The sub-path projected onto the coordinate plane most aligned with its
// normal, consecutive duplicates and collinear vertices removed. Each kept
// point remembers its face vertex index.
struct ProjectedOutline
{
    std::vector<Point2> points;
    std::vector<std::size_t> sources;
    double collinearTolerance = 0;
};
//=============================================================================
inline bool
buildProjectedOutline(const std::vector<point>& vertices, const std::vector<std::size_t>& subPath,
    ProjectedOutline& outline)
{
    const int dropped = subPathProjectionAxis(vertices, subPath);
    if (dropped < 0) {
        return false;
    }
    const point& origin = vertices[subPath[0]];
    std::vector<Point2> points;
    std::vector<std::size_t> sources;
    points.reserve(subPath.size());
    sources.reserve(subPath.size());
    double extent = 0;
    for (std::size_t index : subPath) {
        const point& v = vertices[index];
        const double dx = v.x - origin.x;
        const double dy = v.y - origin.y;
        const double dz = v.z - origin.z;
        Point2 p = dropped == 0 ? Point2 { dy, dz }
                                : (dropped == 1 ? Point2 { dx, dz } : Point2 { dx, dy });
        extent = std::max(extent, std::max(std::fabs(p.x), std::fabs(p.y)));
        points.push_back(p);
        sources.push_back(index);
    }
    if (!(extent > 0) || !std::isfinite(extent)) {
        return false;
    }
    const double sameTolerance = 1e-13 * extent;
    outline.collinearTolerance = 1e-12 * extent * extent;
    auto same = [&](const Point2& a, const Point2& b) {
        return std::fabs(a.x - b.x) <= sameTolerance && std::fabs(a.y - b.y) <= sameTolerance;
    };
    // Circular doubly-linked list; a vertex is dropped when it repeats its
    // predecessor or lies on the line through its neighbours (a straight run
    // or a zero-width spike encloses no area).
    const std::size_t n = points.size();
    std::vector<std::size_t> prev(n);
    std::vector<std::size_t> next(n);
    for (std::size_t i = 0; i < n; ++i) {
        prev[i] = (i + n - 1) % n;
        next[i] = (i + 1) % n;
    }
    // Stops after one full turn without a removal.
    std::size_t remaining = n;
    std::size_t current = 0;
    std::size_t end = 0;
    bool removed = false;
    do {
        removed = false;
        const std::size_t a = prev[current];
        const std::size_t c = next[current];
        if (same(points[current], points[c])
            || std::fabs(cross2(points[a], points[current], points[c]))
                <= outline.collinearTolerance) {
            next[a] = c;
            prev[c] = a;
            --remaining;
            current = a;
            end = a;
            removed = true;
        } else {
            current = c;
        }
    } while (remaining >= 3 && (removed || current != end));
    if (remaining < 3) {
        return false;
    }
    outline.points.clear();
    outline.sources.clear();
    outline.points.reserve(remaining);
    outline.sources.reserve(remaining);
    std::size_t index = current;
    for (std::size_t k = 0; k < remaining; ++k) {
        outline.points.push_back(points[index]);
        outline.sources.push_back(sources[index]);
        index = next[index];
    }
    return true;
}
//=============================================================================
inline bool
pointOnSegment(const Point2& a, const Point2& b, const Point2& p)
{
    return p.x >= std::min(a.x, b.x) && p.x <= std::max(a.x, b.x) && p.y >= std::min(a.y, b.y)
        && p.y <= std::max(a.y, b.y);
}
//=============================================================================
// 0: disjoint, 1: proper crossing, 2: touching or overlapping.
inline int
segmentContact(const Point2& a, const Point2& b, const Point2& c, const Point2& d)
{
    const int o1 = orientation2(a, b, c);
    const int o2 = orientation2(a, b, d);
    const int o3 = orientation2(c, d, a);
    const int o4 = orientation2(c, d, b);
    if (o1 * o2 < 0 && o3 * o4 < 0) {
        return 1;
    }
    if ((o1 == 0 && pointOnSegment(a, b, c)) || (o2 == 0 && pointOnSegment(a, b, d))
        || (o3 == 0 && pointOnSegment(c, d, a)) || (o4 == 0 && pointOnSegment(c, d, b))) {
        return 2;
    }
    return 0;
}
//=============================================================================
// Number of times the outline reverses along x (alongX) or y.
inline std::size_t
directionReversals(const std::vector<Point2>& points, bool alongX)
{
    std::size_t reversals = 0;
    double first = 0;
    double last = 0;
    for (std::size_t i = 0; i < points.size(); ++i) {
        const Point2& a = points[i];
        const Point2& b = points[(i + 1) % points.size()];
        const double delta = alongX ? b.x - a.x : b.y - a.y;
        if (delta == 0) {
            continue;
        }
        if (last != 0 && (delta > 0) != (last > 0)) {
            ++reversals;
        }
        if (first == 0) {
            first = delta;
        }
        last = delta;
    }
    if (first != 0 && last != 0 && (first > 0) != (last > 0)) {
        ++reversals;
    }
    return reversals;
}
//=============================================================================
// Sweeps the edges along the axis the outline reverses along least (few edges
// overlap there). With stopAtFirstContact, returns true as soon as two
// non-adjacent edges meet (the outline is not simple). Otherwise collects the y
// of every proper crossing into crossingYs, up to maxCrossings.
inline bool
findEdgeContacts(const std::vector<Point2>& points, bool stopAtFirstContact,
    std::vector<double>* crossingYs, std::size_t maxCrossings)
{
    const bool sweepAlongX = directionReversals(points, true) <= directionReversals(points, false);
    struct EdgeBox
    {
        double xmin;
        double xmax;
        double ymin;
        double ymax;
        std::size_t edge;
    };
    const std::size_t n = points.size();
    std::vector<EdgeBox> boxes(n);
    for (std::size_t k = 0; k < n; ++k) {
        const Point2& a = points[k];
        const Point2& b = points[(k + 1) % n];
        if (sweepAlongX) {
            boxes[k] = { std::min(a.x, b.x), std::max(a.x, b.x), std::min(a.y, b.y),
                std::max(a.y, b.y), k };
        } else {
            boxes[k] = { std::min(a.y, b.y), std::max(a.y, b.y), std::min(a.x, b.x),
                std::max(a.x, b.x), k };
        }
    }
    std::sort(boxes.begin(), boxes.end(),
        [](const EdgeBox& l, const EdgeBox& r) { return l.xmin < r.xmin; });
    std::vector<const EdgeBox*> active;
    bool contact = false;
    for (const EdgeBox& box : boxes) {
        std::size_t kept = 0;
        for (const EdgeBox* other : active) {
            if (other->xmax >= box.xmin) {
                active[kept++] = other;
            }
        }
        active.resize(kept);
        for (const EdgeBox* other : active) {
            const std::size_t e = box.edge;
            const std::size_t f = other->edge;
            if ((e + 1) % n == f || (f + 1) % n == e || other->ymax < box.ymin
                || other->ymin > box.ymax) {
                continue;
            }
            const Point2& a = points[e];
            const Point2& b = points[(e + 1) % n];
            const Point2& c = points[f];
            const Point2& d = points[(f + 1) % n];
            const int kind = segmentContact(a, b, c, d);
            if (kind == 0) {
                continue;
            }
            contact = true;
            if (stopAtFirstContact) {
                return true;
            }
            if (kind == 1 && crossingYs != nullptr && crossingYs->size() < maxCrossings) {
                const double ca = cross2(c, d, a);
                const double cb = cross2(c, d, b);
                const double t = ca / (ca - cb);
                crossingYs->push_back(a.y + t * (b.y - a.y));
            }
        }
        active.push_back(&box);
    }
    return contact;
}
//=============================================================================
// Ear clipping of a simple outline. Only reflex vertices can lie inside a
// candidate ear, so they alone are tested, through a uniform grid. Returns
// false when no ear is found (numerically degenerate outline).
inline bool
earClipOutline(const ProjectedOutline& outline, std::vector<std::array<std::size_t, 3>>& triangles)
{
    const std::vector<Point2>& q = outline.points;
    const std::size_t n = q.size();
    double area = 0;
    for (std::size_t i = 0; i < n; ++i) {
        const Point2& a = q[i];
        const Point2& b = q[(i + 1) % n];
        area += a.x * b.y - b.x * a.y;
    }
    if (!(std::fabs(area) > 0)) {
        return true;
    }
    const double sign = area > 0 ? 1. : -1.;
    const double tolerance = outline.collinearTolerance;
    std::vector<std::size_t> prev(n);
    std::vector<std::size_t> next(n);
    std::vector<char> alive(n, 1);
    std::vector<char> reflex(n, 0);
    for (std::size_t i = 0; i < n; ++i) {
        prev[i] = (i + n - 1) % n;
        next[i] = (i + 1) % n;
    }
    auto turn = [&](std::size_t i) { return sign * cross2(q[prev[i]], q[i], q[next[i]]); };
    std::vector<std::size_t> reflexVertices;
    double xmin = q[0].x;
    double xmax = q[0].x;
    double ymin = q[0].y;
    double ymax = q[0].y;
    for (std::size_t i = 0; i < n; ++i) {
        xmin = std::min(xmin, q[i].x);
        xmax = std::max(xmax, q[i].x);
        ymin = std::min(ymin, q[i].y);
        ymax = std::max(ymax, q[i].y);
        if (turn(i) <= tolerance) {
            reflex[i] = 1;
            reflexVertices.push_back(i);
        }
    }
    // Grid of the initial reflex vertices (a convex vertex never turns reflex
    // as ears are cut, so the grid only loses entries).
    const std::size_t side = std::max<std::size_t>(1,
        static_cast<std::size_t>(std::ceil(std::sqrt(static_cast<double>(reflexVertices.size())))));
    const double cellWidth = (xmax - xmin) / static_cast<double>(side);
    const double cellHeight = (ymax - ymin) / static_cast<double>(side);
    auto cellOf = [&](double value, double origin, double size) -> std::size_t {
        if (!(size > 0)) {
            return 0;
        }
        const double cell = std::floor((value - origin) / size);
        if (cell <= 0) {
            return 0;
        }
        return std::min(side - 1, static_cast<std::size_t>(cell));
    };
    std::vector<std::size_t> cellStart(side * side + 1, 0);
    for (std::size_t i : reflexVertices) {
        ++cellStart[cellOf(q[i].y, ymin, cellHeight) * side + cellOf(q[i].x, xmin, cellWidth) + 1];
    }
    for (std::size_t c = 1; c < cellStart.size(); ++c) {
        cellStart[c] += cellStart[c - 1];
    }
    std::vector<std::size_t> cellItems(reflexVertices.size());
    {
        std::vector<std::size_t> fill(cellStart.begin(), cellStart.end() - 1);
        for (std::size_t i : reflexVertices) {
            cellItems[fill[cellOf(q[i].y, ymin, cellHeight) * side
                + cellOf(q[i].x, xmin, cellWidth)]++]
                = i;
        }
    }
    auto isEar = [&](std::size_t b) {
        const std::size_t a = prev[b];
        const std::size_t c = next[b];
        if (turn(b) <= tolerance) {
            return false;
        }
        const Point2& pa = q[a];
        const Point2& pb = q[b];
        const Point2& pc = q[c];
        const std::size_t cx0 = cellOf(std::min({ pa.x, pb.x, pc.x }), xmin, cellWidth);
        const std::size_t cx1 = cellOf(std::max({ pa.x, pb.x, pc.x }), xmin, cellWidth);
        const std::size_t cy0 = cellOf(std::min({ pa.y, pb.y, pc.y }), ymin, cellHeight);
        const std::size_t cy1 = cellOf(std::max({ pa.y, pb.y, pc.y }), ymin, cellHeight);
        for (std::size_t cy = cy0; cy <= cy1; ++cy) {
            for (std::size_t cx = cx0; cx <= cx1; ++cx) {
                const std::size_t cell = cy * side + cx;
                for (std::size_t k = cellStart[cell]; k < cellStart[cell + 1]; ++k) {
                    const std::size_t p = cellItems[k];
                    if (!alive[p] || !reflex[p] || p == a || p == b || p == c) {
                        continue;
                    }
                    const Point2& pp = q[p];
                    if (sign * cross2(pa, pb, pp) >= 0 && sign * cross2(pb, pc, pp) >= 0
                        && sign * cross2(pc, pa, pp) >= 0) {
                        return false;
                    }
                }
            }
        }
        return true;
    };
    auto unlink = [&](std::size_t b) {
        const std::size_t a = prev[b];
        const std::size_t c = next[b];
        next[a] = c;
        prev[c] = a;
        alive[b] = 0;
        reflex[a] = turn(a) <= tolerance ? 1 : 0;
        reflex[c] = turn(c) <= tolerance ? 1 : 0;
    };
    const std::size_t firstTriangle = triangles.size();
    std::size_t remaining = n;
    std::size_t ear = 0;
    std::size_t misses = 0;
    while (remaining > 3) {
        const std::size_t a = prev[ear];
        const std::size_t c = next[ear];
        if (std::fabs(cross2(q[a], q[ear], q[c])) <= tolerance) {
            // Straight after an earlier cut: drop it, it encloses nothing.
            unlink(ear);
            --remaining;
            ear = a;
            misses = 0;
            continue;
        }
        if (isEar(ear)) {
            triangles.push_back(
                { { outline.sources[a], outline.sources[ear], outline.sources[c] } });
            unlink(ear);
            --remaining;
            // Continue past the cut so the triangles spread instead of fanning.
            ear = next[c];
            misses = 0;
            continue;
        }
        ear = c;
        if (++misses > remaining) {
            triangles.resize(firstTriangle);
            return false;
        }
    }
    const std::size_t a = prev[ear];
    const std::size_t c = next[ear];
    if (std::fabs(cross2(q[a], q[ear], q[c])) > tolerance) {
        triangles.push_back({ { outline.sources[a], outline.sources[ear], outline.sources[c] } });
    }
    return true;
}
//=============================================================================
//=============================================================================
// Even-odd fill of any outline: slabs between the vertex and crossing
// ordinates, each cut into trapezoids between consecutive edge pairs. The slabs
// run across the axis the outline reverses along least, so few edges cross each
// one (an area under a curve is swept along x).
inline void
slabFillOutline(const ProjectedOutline& outline, std::size_t vertexCount,
    std::vector<std::array<std::size_t, 3>>& triangles,
    std::vector<PatchSplitVertex>& splitVertices)
{
    std::vector<Point2> q = outline.points;
    if (directionReversals(q, true) < directionReversals(q, false)) {
        for (Point2& p : q) {
            std::swap(p.x, p.y);
        }
    }
    const std::size_t n = q.size();
    std::vector<double> ys;
    ys.reserve(n * 2);
    for (const Point2& p : q) {
        ys.push_back(p.y);
    }
    // Bounded so a scribbled outline stays tractable; past the bound the slabs
    // keep their vertex ordinates only.
    const std::size_t maxCrossings = 200000;
    findEdgeContacts(q, false, &ys, n + maxCrossings);
    std::sort(ys.begin(), ys.end());
    ys.erase(std::unique(ys.begin(), ys.end()), ys.end());
    if (ys.size() < 2) {
        return;
    }

    struct SlabEdge
    {
        std::size_t start;
        double ylow;
        double yhigh;
    };
    std::vector<SlabEdge> edges;
    edges.reserve(n);
    for (std::size_t k = 0; k < n; ++k) {
        const Point2& a = q[k];
        const Point2& b = q[(k + 1) % n];
        if (a.y != b.y) {
            edges.push_back({ k, std::min(a.y, b.y), std::max(a.y, b.y) });
        }
    }
    std::sort(edges.begin(), edges.end(),
        [](const SlabEdge& l, const SlabEdge& r) { return l.ylow < r.ylow; });

    std::unordered_map<std::uint64_t, std::size_t> corners;
    auto cornerAt = [&](std::size_t edgeStart, std::size_t level) -> std::size_t {
        const std::size_t edgeEnd = (edgeStart + 1) % n;
        const Point2& a = q[edgeStart];
        const Point2& b = q[edgeEnd];
        const double y = ys[level];
        if (y == a.y) {
            return outline.sources[edgeStart];
        }
        if (y == b.y) {
            return outline.sources[edgeEnd];
        }
        const std::uint64_t key
            = static_cast<std::uint64_t>(edgeStart) * static_cast<std::uint64_t>(ys.size())
            + static_cast<std::uint64_t>(level);
        const auto found = corners.find(key);
        if (found != corners.end()) {
            return found->second;
        }
        const double t = std::min(1.0, std::max(0.0, (y - a.y) / (b.y - a.y)));
        splitVertices.push_back({ outline.sources[edgeStart], outline.sources[edgeEnd], t });
        const std::size_t id = vertexCount + splitVertices.size() - 1;
        corners.emplace(key, id);
        return id;
    };
    auto addTriangle = [&](std::size_t a, std::size_t b, std::size_t c) {
        if (a != b && b != c && a != c) {
            triangles.push_back({ { a, b, c } });
        }
    };

    // A trapezoid stays open while the same edge pair bounds the next slab, so a
    // long run between two edges becomes two triangles.
    struct OpenTrapezoid
    {
        std::size_t right;
        std::size_t startLevel;
        std::size_t seenLevel;
    };
    std::unordered_map<std::size_t, OpenTrapezoid> open;
    double extent = 0;
    for (const Point2& p : q) {
        extent = std::max({ extent, std::fabs(p.x), std::fabs(p.y) });
    }
    const double widthTolerance = 1e-12 * extent;
    auto edgeX = [&](std::size_t edgeStart, double y) {
        const Point2& a = q[edgeStart];
        const Point2& b = q[(edgeStart + 1) % n];
        return a.x + (y - a.y) * (b.x - a.x) / (b.y - a.y);
    };
    auto closeTrapezoid = [&](std::size_t left, const OpenTrapezoid& trapezoid, std::size_t level) {
        // Where the two edges meet (a crossing), that side has no width and
        // only one triangle remains.
        const double startY = ys[trapezoid.startLevel];
        const bool wideStart
            = edgeX(trapezoid.right, startY) - edgeX(left, startY) > widthTolerance;
        const bool wideEnd
            = edgeX(trapezoid.right, ys[level]) - edgeX(left, ys[level]) > widthTolerance;
        if (!wideStart && !wideEnd) {
            return;
        }
        const std::size_t a0 = cornerAt(left, trapezoid.startLevel);
        const std::size_t b1 = cornerAt(trapezoid.right, level);
        if (wideStart) {
            addTriangle(a0, cornerAt(trapezoid.right, trapezoid.startLevel), b1);
        }
        if (wideEnd) {
            addTriangle(a0, b1, cornerAt(left, level));
        }
    };
    std::vector<const SlabEdge*> active;
    std::vector<std::pair<double, std::size_t>> crossings;
    std::vector<std::size_t> closing;
    std::size_t nextEdge = 0;
    for (std::size_t level = 0; level + 1 < ys.size(); ++level) {
        const double y0 = ys[level];
        const double y1 = ys[level + 1];
        while (nextEdge < edges.size() && edges[nextEdge].ylow <= y0) {
            active.push_back(&edges[nextEdge++]);
        }
        std::size_t kept = 0;
        for (const SlabEdge* edge : active) {
            if (edge->yhigh > y0) {
                active[kept++] = edge;
            }
        }
        active.resize(kept);
        const double ym = 0.5 * (y0 + y1);
        crossings.clear();
        for (const SlabEdge* edge : active) {
            const Point2& a = q[edge->start];
            const Point2& b = q[(edge->start + 1) % n];
            crossings.emplace_back(a.x + (ym - a.y) * (b.x - a.x) / (b.y - a.y), edge->start);
        }
        std::sort(crossings.begin(), crossings.end());
        for (std::size_t i = 0; i + 1 < crossings.size(); i += 2) {
            const std::size_t left = crossings[i].second;
            const std::size_t right = crossings[i + 1].second;
            auto found = open.find(left);
            if (found != open.end() && found->second.right == right
                && found->second.seenLevel + 1 == level) {
                found->second.seenLevel = level;
                continue;
            }
            if (found != open.end()) {
                closeTrapezoid(left, found->second, found->second.seenLevel + 1);
                open.erase(found);
            }
            open.emplace(left, OpenTrapezoid { right, level, level });
        }
        closing.clear();
        for (const auto& entry : open) {
            if (entry.second.seenLevel != level) {
                closing.push_back(entry.first);
            }
        }
        for (std::size_t left : closing) {
            const auto found = open.find(left);
            closeTrapezoid(left, found->second, found->second.seenLevel + 1);
            open.erase(found);
        }
    }
    for (const auto& entry : open) {
        closeTrapezoid(entry.first, entry.second, entry.second.seenLevel + 1);
    }
}
//=============================================================================
// True when the sub-path is a convex polygon: every turn has one sign and the
// x direction reverses at most twice (a star polygon turns one way but winds
// more than once).
inline bool
isConvexSubPath(const std::vector<point>& vertices, const std::vector<std::size_t>& subPath)
{
    const int dropped = subPathProjectionAxis(vertices, subPath);
    if (dropped < 0) {
        return false;
    }
    const point& origin = vertices[subPath[0]];
    auto project = [&](std::size_t index) {
        const point& v = vertices[index];
        const double dx = v.x - origin.x;
        const double dy = v.y - origin.y;
        const double dz = v.z - origin.z;
        return dropped == 0 ? Point2 { dy, dz }
                            : (dropped == 1 ? Point2 { dx, dz } : Point2 { dx, dy });
    };
    const std::size_t n = subPath.size();
    int turnSign = 0;
    int reversals = 0;
    double lastDx = 0;
    double firstDx = 0;
    for (std::size_t i = 0; i < n; ++i) {
        const Point2 a = project(subPath[i]);
        const Point2 b = project(subPath[(i + 1) % n]);
        const Point2 c = project(subPath[(i + 2) % n]);
        const int s = orientation2(a, b, c);
        if (s != 0) {
            if (turnSign != 0 && s != turnSign) {
                return false;
            }
            turnSign = s;
        }
        const double dx = b.x - a.x;
        if (dx != 0) {
            if (lastDx != 0 && (dx > 0) != (lastDx > 0)) {
                ++reversals;
            }
            if (firstDx == 0) {
                firstDx = dx;
            }
            lastDx = dx;
        }
    }
    if (firstDx != 0 && lastDx != 0 && (firstDx > 0) != (lastDx > 0)) {
        ++reversals;
    }
    return turnSign != 0 && reversals <= 2;
}
//=============================================================================
} // namespace PatchTriangulateDetail
//=============================================================================
// Appends to `triangles` the triangles covering the even-odd interior of the
// finite run `subPath` of `vertices`. An index below vertices.size() names a
// vertex; a larger one names splitVertices[index - vertices.size()], a point
// the triangulation added on a boundary edge (self-intersecting runs only).
inline void
triangulatePatchSubPath(const std::vector<point>& vertices, const std::vector<std::size_t>& subPath,
    std::vector<std::array<std::size_t, 3>>& triangles,
    std::vector<PatchSplitVertex>& splitVertices)
{
    using namespace PatchTriangulateDetail;
    if (subPath.size() < 3) {
        return;
    }
    if (subPath.size() == 3) {
        triangles.push_back({ { subPath[0], subPath[1], subPath[2] } });
        return;
    }
    if (isConvexSubPath(vertices, subPath)) {
        for (std::size_t i = 1; i + 1 < subPath.size(); ++i) {
            triangles.push_back({ { subPath[0], subPath[i], subPath[i + 1] } });
        }
        return;
    }
    ProjectedOutline outline;
    if (!buildProjectedOutline(vertices, subPath, outline)) {
        return;
    }
    if (outline.points.size() == 3) {
        triangles.push_back({ { outline.sources[0], outline.sources[1], outline.sources[2] } });
        return;
    }
    const bool simple = !findEdgeContacts(outline.points, true, nullptr, 0);
    if (simple && earClipOutline(outline, triangles)) {
        return;
    }
    slabFillOutline(outline, vertices.size(), triangles, splitVertices);
}
//=============================================================================
inline point
lerpPatchPoint(const point& a, const point& b, double t)
{
    return point(a.x + t * (b.x - a.x), a.y + t * (b.y - a.y), a.z + t * (b.z - a.z));
}
//=============================================================================
inline RGBAColorData
lerpPatchColor(const RGBAColorData& a, const RGBAColorData& b, double t)
{
    return RGBAColorData(
        a.r + t * (b.r - a.r), a.g + t * (b.g - a.g), a.b + t * (b.b - a.b), a.a + t * (b.a - a.a));
}
//=============================================================================
// Appends the split vertices to `face`, interpolating every per-vertex
// attribute, so the triangle indices of triangulatePatchSubPath address the
// face directly. `vertexCount` is the vertex count the indices were built for.
inline void
appendPatchSplitVertices(
    Face& face, std::size_t vertexCount, const std::vector<PatchSplitVertex>& splitVertices)
{
    if (splitVertices.empty()) {
        return;
    }
    const bool perVertexColors = face.vertexcolors.size() == vertexCount;
    const bool perVertexEdgeColors = face.edgecolors.size() == vertexCount;
    const bool perVertexNormals = face.normals.size() == vertexCount;
    for (const PatchSplitVertex& split : splitVertices) {
        face.vertices.push_back(
            lerpPatchPoint(face.vertices[split.from], face.vertices[split.to], split.t));
        if (perVertexColors) {
            face.vertexcolors.push_back(lerpPatchColor(
                face.vertexcolors[split.from], face.vertexcolors[split.to], split.t));
        }
        if (perVertexEdgeColors) {
            face.edgecolors.push_back(
                lerpPatchColor(face.edgecolors[split.from], face.edgecolors[split.to], split.t));
        }
        if (perVertexNormals) {
            face.normals.push_back(
                lerpPatchPoint(face.normals[split.from], face.normals[split.to], split.t));
        }
    }
}
//=============================================================================
