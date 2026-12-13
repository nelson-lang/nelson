//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GraphLayout.hpp"
#include <algorithm>
#include <cmath>
#include <deque>
#include <limits>
#include <numeric>
#include <stdexcept>
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
static const double pi = 3.14159265358979323846;
//=============================================================================
static std::vector<double>
balancedCoordinates(const std::vector<std::vector<index_t>>& layers,
    const std::vector<std::vector<index_t>>& vpred, const std::vector<std::vector<index_t>>& vsucc,
    index_t realNodes);
static std::vector<Point3>
smoothedLongEdge(const std::vector<Point3>& path, bool layersAlongY);
//=============================================================================
// Undirected neighbour lists (self-loops removed, duplicates removed).
static std::vector<std::vector<index_t>>
undirectedNeighbors(const Graph& graph)
{
    const index_t n = graph.numNodes();
    std::vector<std::vector<index_t>> nb(n);
    for (index_t e = 0; e < graph.numEdges(); ++e) {
        index_t s = graph.edgeSource(e);
        index_t t = graph.edgeTarget(e);
        if (s != t) {
            nb[s].push_back(t);
            nb[t].push_back(s);
        }
    }
    for (auto& row : nb) {
        std::sort(row.begin(), row.end());
        row.erase(std::unique(row.begin(), row.end()), row.end());
    }
    return nb;
}
//=============================================================================
LayoutResult
circleLayout(const Graph& graph, index_t center)
{
    const index_t n = graph.numNodes();
    LayoutResult r;
    r.x.assign(n, 0.);
    r.y.assign(n, 0.);
    r.z.assign(n, 0.);
    if (center != invalidIndex && center >= n) {
        throw std::out_of_range("center node out of range.");
    }
    const index_t onCircle = (center == invalidIndex) ? n : n - 1;
    index_t k = 0;
    for (index_t v = 0; v < n; ++v) {
        if (v == center) {
            continue;
        }
        const double angle = 2. * pi * static_cast<double>(k) / static_cast<double>(onCircle);
        r.x[v] = std::cos(angle);
        r.y[v] = std::sin(angle);
        k++;
    }
    return r;
}
//=============================================================================
// Breadth-first distances on the undirected graph (inf when unreachable).
static void
bfsDistances(const std::vector<std::vector<index_t>>& nb, index_t source, std::vector<double>& dist)
{
    const double inf = std::numeric_limits<double>::infinity();
    std::fill(dist.begin(), dist.end(), inf);
    std::deque<index_t> queue;
    dist[source] = 0;
    queue.push_back(source);
    while (!queue.empty()) {
        index_t u = queue.front();
        queue.pop_front();
        for (index_t w : nb[u]) {
            if (dist[w] == inf) {
                dist[w] = dist[u] + 1;
                queue.push_back(w);
            }
        }
    }
}
//=============================================================================
// Top eigenvectors of a symmetric matrix (m x m, row major) by power iteration with deflation.
static std::vector<std::vector<double>>
topEigenvectors(std::vector<double> S, index_t m, int count)
{
    std::vector<std::vector<double>> result;
    for (int c = 0; c < count; ++c) {
        std::vector<double> v(m);
        for (index_t i = 0; i < m; ++i) {
            // deterministic, not orthogonal to the usual leading vectors
            v[i] = 1.0 + 0.1 * static_cast<double>((i * 7 + c * 3) % 11);
        }
        double lambda = 0;
        for (int it = 0; it < 500; ++it) {
            std::vector<double> w(m, 0.);
            for (index_t i = 0; i < m; ++i) {
                double acc = 0;
                for (index_t j = 0; j < m; ++j) {
                    acc += S[i * m + j] * v[j];
                }
                w[i] = acc;
            }
            for (const auto& prev : result) {
                double d = 0;
                for (index_t i = 0; i < m; ++i) {
                    d += w[i] * prev[i];
                }
                for (index_t i = 0; i < m; ++i) {
                    w[i] -= d * prev[i];
                }
            }
            double norm = 0;
            for (double a : w) {
                norm += a * a;
            }
            norm = std::sqrt(norm);
            if (norm < 1e-300) {
                break;
            }
            double change = 0;
            for (index_t i = 0; i < m; ++i) {
                double a = w[i] / norm;
                change += std::abs(a - v[i]);
                v[i] = a;
            }
            lambda = norm;
            if (change < 1e-12) {
                break;
            }
        }
        // sign convention: largest absolute component positive
        index_t best = 0;
        for (index_t i = 1; i < m; ++i) {
            if (std::abs(v[i]) > std::abs(v[best]) + 1e-12) {
                best = i;
            }
        }
        if (m > 0 && v[best] < 0) {
            for (double& a : v) {
                a = -a;
            }
        }
        (void)lambda;
        result.push_back(v);
    }
    return result;
}
//=============================================================================
LayoutResult
subspaceLayout(const Graph& graph, int dims, index_t dimension)
{
    const index_t n = graph.numNodes();
    LayoutResult r;
    r.x.assign(n, 0.);
    r.y.assign(n, 0.);
    r.z.assign(n, 0.);
    if (n == 0) {
        return r;
    }
    if (n == 1) {
        return r;
    }
    auto nb = undirectedNeighbors(graph);
    index_t m = std::min(std::max<index_t>(dimension, static_cast<index_t>(dims)), n);
    // pivots: farthest-first traversal from node 0
    std::vector<double> minDist(n, std::numeric_limits<double>::infinity());
    std::vector<std::vector<double>> columns;
    std::vector<double> dist(n);
    index_t pivot = 0;
    for (index_t p = 0; p < m; ++p) {
        bfsDistances(nb, pivot, dist);
        columns.push_back(dist);
        for (index_t v = 0; v < n; ++v) {
            minDist[v] = std::min(minDist[v], dist[v]);
        }
        // next pivot: farthest node (unreachable nodes first), lowest index on ties
        index_t next = invalidIndex;
        double best = -1;
        for (index_t v = 0; v < n; ++v) {
            double d = minDist[v];
            if (d > best) {
                best = d;
                next = v;
            }
        }
        if (best <= 0) {
            m = p + 1;
            break;
        }
        pivot = next;
    }
    // replace infinite distances by (max finite + 1)
    double maxFinite = 0;
    for (const auto& col : columns) {
        for (double d : col) {
            if (std::isfinite(d)) {
                maxFinite = std::max(maxFinite, d);
            }
        }
    }
    for (auto& col : columns) {
        double mean = 0;
        for (double& d : col) {
            if (!std::isfinite(d)) {
                d = maxFinite + 1;
            }
            mean += d;
        }
        mean /= static_cast<double>(n);
        for (double& d : col) {
            d -= mean;
        }
    }
    // covariance of the pivot columns
    std::vector<double> S(m * m, 0.);
    for (index_t i = 0; i < m; ++i) {
        for (index_t j = i; j < m; ++j) {
            double acc = 0;
            for (index_t v = 0; v < n; ++v) {
                acc += columns[i][v] * columns[j][v];
            }
            S[i * m + j] = acc;
            S[j * m + i] = acc;
        }
    }
    auto vecs = topEigenvectors(S, m, dims);
    std::vector<double>* outs[3] = { &r.x, &r.y, &r.z };
    for (int d = 0; d < dims; ++d) {
        for (index_t v = 0; v < n; ++v) {
            double acc = 0;
            for (index_t i = 0; i < m; ++i) {
                acc += columns[i][v] * vecs[d][i];
            }
            (*outs[d])[v] = acc;
        }
    }
    return r;
}
//=============================================================================
// Above this number of nodes, the repulsion uses a grid of cells.
static const index_t gridThreshold = 400;
//=============================================================================
// Repulsion between the nodes of the same or neighbouring cells of a grid whose
// cells hold about four nodes: linear cost instead of quadratic.
static void
gridRepulsion(const std::vector<index_t>& nodes, int dims, double k, const std::vector<double>& x,
    const std::vector<double>& y, const std::vector<double>& z, std::vector<double>& dx,
    std::vector<double>& dy, std::vector<double>& dz)
{
    const index_t n = nodes.size();
    double lo[3] = { x[nodes[0]], y[nodes[0]], z[nodes[0]] };
    double hi[3] = { lo[0], lo[1], lo[2] };
    for (index_t v : nodes) {
        const double p[3] = { x[v], y[v], z[v] };
        for (int d = 0; d < 3; ++d) {
            lo[d] = std::min(lo[d], p[d]);
            hi[d] = std::max(hi[d], p[d]);
        }
    }
    double volume = 1;
    for (int d = 0; d < dims; ++d) {
        volume *= std::max(hi[d] - lo[d], 1e-9);
    }
    double cell = std::max(2 * k, std::pow(4 * volume / static_cast<double>(n), 1.0 / dims));
    index_t count[3] = { 1, 1, 1 };
    for (;;) {
        double cells = 1;
        for (int d = 0; d < dims; ++d) {
            count[d] = static_cast<index_t>(std::floor((hi[d] - lo[d]) / cell)) + 1;
            cells *= static_cast<double>(count[d]);
        }
        if (cells <= 4.0 * static_cast<double>(n) + 64) {
            break;
        }
        cell *= 1.5;
    }
    auto cellOf = [&](index_t v, index_t c[3]) {
        const double p[3] = { x[v], y[v], z[v] };
        for (int d = 0; d < 3; ++d) {
            c[d] = (d < dims)
                ? std::min(count[d] - 1, static_cast<index_t>(std::floor((p[d] - lo[d]) / cell)))
                : 0;
        }
    };
    const size_t total = static_cast<size_t>(count[0] * count[1] * count[2]);
    std::vector<index_t> head(total, invalidIndex);
    std::vector<index_t> next(n, invalidIndex);
    // insert in reverse order so each cell lists its nodes in increasing order
    for (index_t i = n; i-- > 0;) {
        index_t c[3];
        cellOf(nodes[i], c);
        const size_t key = static_cast<size_t>((c[2] * count[1] + c[1]) * count[0] + c[0]);
        next[i] = head[key];
        head[key] = i;
    }
    const double limit2 = (2 * cell) * (2 * cell);
    for (index_t i = 0; i < n; ++i) {
        const index_t a = nodes[i];
        index_t c[3];
        cellOf(a, c);
        const index_t zFirst = (dims == 3 && c[2] > 0) ? c[2] - 1 : c[2];
        const index_t zLast = (dims == 3) ? std::min(count[2] - 1, c[2] + 1) : c[2];
        for (index_t cz = zFirst; cz <= zLast; ++cz) {
            for (index_t cy = (c[1] > 0 ? c[1] - 1 : 0); cy <= std::min(count[1] - 1, c[1] + 1);
                ++cy) {
                for (index_t cx = (c[0] > 0 ? c[0] - 1 : 0); cx <= std::min(count[0] - 1, c[0] + 1);
                    ++cx) {
                    const size_t key = static_cast<size_t>((cz * count[1] + cy) * count[0] + cx);
                    for (index_t j = head[key]; j != invalidIndex; j = next[j]) {
                        if (j == i) {
                            continue;
                        }
                        const index_t b = nodes[j];
                        double ddx = x[a] - x[b];
                        double ddy = y[a] - y[b];
                        double ddz = (dims == 3) ? z[a] - z[b] : 0.;
                        double d2 = ddx * ddx + ddy * ddy + ddz * ddz;
                        if (d2 > limit2) {
                            continue;
                        }
                        if (d2 < 1e-18) {
                            const index_t lowIdx = std::min(i, j);
                            const index_t highIdx = std::max(i, j);
                            const double sign = (i < j) ? 1. : -1.;
                            ddx = sign * 1e-3 * static_cast<double>((lowIdx % 7) + 1);
                            ddy = sign * 1e-3 * static_cast<double>((highIdx % 5) + 1);
                            d2 = ddx * ddx + ddy * ddy;
                        }
                        const double f = k * k / d2;
                        dx[i] += ddx * f;
                        dy[i] += ddy * f;
                        dz[i] += ddz * f;
                    }
                }
            }
        }
    }
}
//=============================================================================
// Force-directed layout of one connected set of nodes (indices in `nodes`).
static void
forceComponent(const std::vector<index_t>& nodes, const std::vector<std::vector<index_t>>& nbIdx,
    const std::vector<std::vector<double>>& nbLen, int dims, index_t iterations, bool gravity,
    std::vector<double>& x, std::vector<double>& y, std::vector<double>& z)
{
    const index_t n = nodes.size();
    if (n < 2) {
        return;
    }
    const double k = 1.0; // ideal edge length
    // initial temperature from the current extent
    double minx = x[nodes[0]], maxx = minx, miny = y[nodes[0]], maxy = miny;
    for (index_t v : nodes) {
        minx = std::min(minx, x[v]);
        maxx = std::max(maxx, x[v]);
        miny = std::min(miny, y[v]);
        maxy = std::max(maxy, y[v]);
    }
    double temperature = std::max(0.1, 0.1 * std::max(maxx - minx, maxy - miny));
    const double cooling = temperature / static_cast<double>(iterations + 1);
    std::vector<double> dx(n), dy(n), dz(n);
    std::vector<index_t> local(x.size(), invalidIndex);
    for (index_t i = 0; i < n; ++i) {
        local[nodes[i]] = i;
    }
    for (index_t it = 0; it < iterations; ++it) {
        std::fill(dx.begin(), dx.end(), 0.);
        std::fill(dy.begin(), dy.end(), 0.);
        std::fill(dz.begin(), dz.end(), 0.);
        // repulsion: exact for small sets, grid variant of the original
        // spring-embedder article above (only nodes of neighbouring cells repel)
        if (n > gridThreshold) {
            gridRepulsion(nodes, dims, k, x, y, z, dx, dy, dz);
        }
        for (index_t i = 0; i < n && n <= gridThreshold; ++i) {
            const index_t a = nodes[i];
            for (index_t j = i + 1; j < n; ++j) {
                const index_t b = nodes[j];
                double ddx = x[a] - x[b];
                double ddy = y[a] - y[b];
                double ddz = (dims == 3) ? z[a] - z[b] : 0.;
                double d2 = ddx * ddx + ddy * ddy + ddz * ddz;
                if (d2 < 1e-18) {
                    // coincident nodes: deterministic small push
                    ddx = 1e-3 * static_cast<double>((i % 7) + 1);
                    ddy = 1e-3 * static_cast<double>((j % 5) + 1);
                    d2 = ddx * ddx + ddy * ddy;
                }
                double f = k * k / d2;
                dx[i] += ddx * f;
                dy[i] += ddy * f;
                dz[i] += ddz * f;
                dx[j] -= ddx * f;
                dy[j] -= ddy * f;
                dz[j] -= ddz * f;
            }
        }
        // attraction
        for (index_t i = 0; i < n; ++i) {
            const index_t a = nodes[i];
            for (size_t q = 0; q < nbIdx[a].size(); ++q) {
                const index_t b = nbIdx[a][q];
                if (b <= a) {
                    continue;
                }
                const index_t j = local[b];
                double ddx = x[a] - x[b];
                double ddy = y[a] - y[b];
                double ddz = (dims == 3) ? z[a] - z[b] : 0.;
                double d = std::sqrt(ddx * ddx + ddy * ddy + ddz * ddz);
                if (d < 1e-12) {
                    continue;
                }
                const double len = nbLen[a][q];
                double f = d / (k * len);
                dx[i] -= ddx * f;
                dy[i] -= ddy * f;
                dz[i] -= ddz * f;
                dx[j] += ddx * f;
                dy[j] += ddy * f;
                dz[j] += ddz * f;
            }
        }
        if (gravity) {
            double cx = 0, cy = 0, cz = 0;
            for (index_t v : nodes) {
                cx += x[v];
                cy += y[v];
                cz += z[v];
            }
            cx /= n;
            cy /= n;
            cz /= n;
            for (index_t i = 0; i < n; ++i) {
                dx[i] -= 0.1 * (x[nodes[i]] - cx);
                dy[i] -= 0.1 * (y[nodes[i]] - cy);
                dz[i] -= 0.1 * (z[nodes[i]] - cz);
            }
        }
        for (index_t i = 0; i < n; ++i) {
            double d = std::sqrt(dx[i] * dx[i] + dy[i] * dy[i] + dz[i] * dz[i]);
            if (d < 1e-12) {
                continue;
            }
            double step = std::min(d, temperature) / d;
            x[nodes[i]] += dx[i] * step;
            y[nodes[i]] += dy[i] * step;
            if (dims == 3) {
                z[nodes[i]] += dz[i] * step;
            }
        }
        temperature = std::max(temperature - cooling, 1e-3);
    }
}
//=============================================================================
LayoutResult
forceLayout(const Graph& graph, const ForceOptions& options)
{
    const index_t n = graph.numNodes();
    const int dims = (options.dims == 3) ? 3 : 2;
    LayoutResult r;
    if (!options.xStart.empty() && options.xStart.size() == n && options.yStart.size() == n) {
        r.x = options.xStart;
        r.y = options.yStart;
        r.z = (options.zStart.size() == n) ? options.zStart : std::vector<double>(n, 0.);
    } else {
        // deterministic start: subspace embedding (or circle for tiny graphs)
        r = (n > 2) ? subspaceLayout(graph, dims, std::min<index_t>(n, 100)) : circleLayout(graph);
        // break exact symmetries (e.g. cycles) with a tiny deterministic offset
        for (index_t v = 0; v < n; ++v) {
            r.x[v] += 1e-4 * std::cos(static_cast<double>(v) * 2.399963);
            r.y[v] += 1e-4 * std::sin(static_cast<double>(v) * 2.399963);
            if (dims == 3) {
                r.z[v] += 1e-4 * std::cos(static_cast<double>(v) * 1.3);
            }
        }
    }
    if (r.z.size() != n) {
        r.z.assign(n, 0.);
    }
    // neighbour lists with desired lengths (parallel edges summed for weights)
    std::vector<std::vector<index_t>> nbIdx(n);
    std::vector<std::vector<double>> nbLen(n);
    {
        std::vector<std::vector<std::pair<index_t, double>>> acc(n);
        for (index_t e = 0; e < graph.numEdges(); ++e) {
            index_t s = graph.edgeSource(e);
            index_t t = graph.edgeTarget(e);
            if (s == t) {
                continue;
            }
            double w = (e < options.weights.size()) ? options.weights[e] : 1.0;
            acc[s].push_back({ t, w });
            acc[t].push_back({ s, w });
        }
        for (index_t v = 0; v < n; ++v) {
            auto& row = acc[v];
            std::sort(row.begin(), row.end());
            for (size_t q = 0; q < row.size(); ++q) {
                if (!nbIdx[v].empty() && nbIdx[v].back() == row[q].first) {
                    nbLen[v].back() += row[q].second;
                } else {
                    nbIdx[v].push_back(row[q].first);
                    nbLen[v].push_back(row[q].second);
                }
            }
            for (double& len : nbLen[v]) {
                switch (options.weightEffect) {
                case WeightEffect::Direct:
                    len = (len > 0) ? len : 1.0;
                    break;
                case WeightEffect::Inverse:
                    len = (len > 0) ? 1.0 / len : 1.0;
                    break;
                default:
                    len = 1.0;
                    break;
                }
            }
        }
    }
    index_t nbComp = 0;
    std::vector<index_t> comp = weakComponents(graph, nbComp);
    std::vector<std::vector<index_t>> members(nbComp);
    for (index_t v = 0; v < n; ++v) {
        members[comp[v]].push_back(v);
    }
    if (options.useGravity || nbComp == 1) {
        std::vector<index_t> all(n);
        std::iota(all.begin(), all.end(), static_cast<index_t>(0));
        forceComponent(all, nbIdx, nbLen, dims, options.iterations,
            options.useGravity || nbComp > 1, r.x, r.y, r.z);
        return r;
    }
    // each component on its own, then packed on a grid (largest first)
    std::vector<index_t> order(nbComp);
    std::iota(order.begin(), order.end(), static_cast<index_t>(0));
    std::stable_sort(order.begin(), order.end(),
        [&](index_t a, index_t b) { return members[a].size() > members[b].size(); });
    const index_t cols = static_cast<index_t>(std::ceil(std::sqrt(static_cast<double>(nbComp))));
    double cellSize = 0;
    for (index_t c = 0; c < nbComp; ++c) {
        forceComponent(members[c], nbIdx, nbLen, dims, options.iterations, false, r.x, r.y, r.z);
        double minx = r.x[members[c][0]], maxx = minx, miny = r.y[members[c][0]], maxy = miny;
        for (index_t v : members[c]) {
            minx = std::min(minx, r.x[v]);
            maxx = std::max(maxx, r.x[v]);
            miny = std::min(miny, r.y[v]);
            maxy = std::max(maxy, r.y[v]);
        }
        for (index_t v : members[c]) {
            r.x[v] -= (minx + maxx) / 2;
            r.y[v] -= (miny + maxy) / 2;
        }
        cellSize = std::max(cellSize, std::max(maxx - minx, maxy - miny));
    }
    cellSize += 1.0;
    for (index_t k = 0; k < nbComp; ++k) {
        index_t c = order[k];
        double ox = static_cast<double>(k % cols) * cellSize;
        double oy = -static_cast<double>(k / cols) * cellSize;
        for (index_t v : members[c]) {
            r.x[v] += ox;
            r.y[v] += oy;
        }
    }
    return r;
}
//=============================================================================
LayoutResult
layeredLayout(const Graph& graph, const LayeredOptions& options)
{
    const index_t n = graph.numNodes();
    LayoutResult r;
    r.x.assign(n, 0.);
    r.y.assign(n, 0.);
    r.z.assign(n, 0.);
    const index_t m = graph.numEdges();
    if (n == 0) {
        return r;
    }
    // 1. oriented edges (self-loops dropped from the layering)
    std::vector<char> isSource(n, 0), isSink(n, 0);
    for (index_t v : options.sources) {
        if (v < n) {
            isSource[v] = 1;
        }
    }
    for (index_t v : options.sinks) {
        if (v < n) {
            isSink[v] = 1;
        }
    }
    std::vector<index_t> from(m), to(m);
    std::vector<char> reversed(m, 0);
    if (graph.isDirected()) {
        // cycle removal: DFS from sources then in node order; back edges are reversed
        std::vector<int> state(n, 0);
        std::vector<char> back(m, 0);
        const Adjacency& out = graph.outAdjacency();
        std::vector<index_t> roots;
        for (index_t v = 0; v < n; ++v) {
            if (isSource[v]) {
                roots.push_back(v);
            }
        }
        std::vector<index_t> indeg = graph.inDegree();
        for (index_t v = 0; v < n; ++v) {
            if (!isSource[v] && indeg[v] == 0) {
                roots.push_back(v);
            }
        }
        for (index_t v = 0; v < n; ++v) {
            roots.push_back(v);
        }
        std::vector<std::pair<index_t, index_t>> stack;
        for (index_t root : roots) {
            if (state[root] != 0) {
                continue;
            }
            state[root] = 1;
            stack.push_back({ root, out.offsets[root] });
            while (!stack.empty()) {
                auto& top = stack.back();
                index_t u = top.first;
                if (top.second < out.offsets[u + 1]) {
                    index_t k = top.second++;
                    index_t w = out.targets[k];
                    index_t e = out.edges[k];
                    if (w == u) {
                        continue;
                    }
                    if (state[w] == 1 || isSink[u] || isSource[w]) {
                        back[e] = 1;
                    } else if (state[w] == 0) {
                        state[w] = 1;
                        stack.push_back({ w, out.offsets[w] });
                    }
                } else {
                    state[u] = 2;
                    stack.pop_back();
                }
            }
        }
        for (index_t e = 0; e < m; ++e) {
            from[e] = graph.edgeSource(e);
            to[e] = graph.edgeTarget(e);
            if (back[e]) {
                std::swap(from[e], to[e]);
                reversed[e] = 1;
            }
        }
    } else {
        // undirected: orient along the discovery order of a depth-first search from the
        // sources (or the first node of each component)
        auto nb = undirectedNeighbors(graph);
        std::vector<index_t> order(n, invalidIndex);
        index_t counter = 0;
        std::vector<std::pair<index_t, size_t>> stack;
        auto visit = [&](index_t root) {
            if (order[root] != invalidIndex) {
                return;
            }
            order[root] = counter++;
            stack.push_back({ root, 0 });
            while (!stack.empty()) {
                auto& top = stack.back();
                if (top.second < nb[top.first].size()) {
                    const index_t w = nb[top.first][top.second++];
                    if (order[w] == invalidIndex) {
                        order[w] = counter++;
                        stack.push_back({ w, 0 });
                    }
                } else {
                    stack.pop_back();
                }
            }
        };
        // given sinks without sources: the search starts from the sinks and the edges point
        // toward them
        const bool anySource = std::find(isSource.begin(), isSource.end(), 1) != isSource.end();
        const bool towardRoots
            = !anySource && std::find(isSink.begin(), isSink.end(), 1) != isSink.end();
        const std::vector<char>& starts = towardRoots ? isSink : isSource;
        for (index_t v = 0; v < n; ++v) {
            if (starts[v]) {
                visit(v);
            }
        }
        for (index_t v = 0; v < n; ++v) {
            visit(v);
        }
        for (index_t e = 0; e < m; ++e) {
            index_t s = graph.edgeSource(e);
            index_t t = graph.edgeTarget(e);
            bool forward = towardRoots ? order[s] >= order[t] : order[s] <= order[t];
            // as for a directed graph, no edge leaves a sink or enters a source
            const index_t a = forward ? s : t;
            const index_t b = forward ? t : s;
            if ((isSink[a] && !isSink[b]) || (isSource[b] && !isSource[a])) {
                forward = !forward;
            }
            if (forward) {
                from[e] = s;
                to[e] = t;
            } else {
                from[e] = t;
                to[e] = s;
                reversed[e] = 1;
            }
        }
    }
    // 2. layer assignment on the acyclic orientation; an edge between two sources or between
    // two sinks does not constrain the layers
    std::vector<std::vector<index_t>> succ(n), pred(n);
    for (index_t e = 0; e < m; ++e) {
        const index_t a = from[e];
        const index_t b = to[e];
        if (a != b && !(isSource[a] && isSource[b]) && !(isSink[a] && isSink[b])) {
            succ[a].push_back(b);
            pred[b].push_back(a);
        }
    }
    // the given sources alone fill the first layer and the given sinks alone the last one:
    // the other nodes without predecessor (successor) get one, for the layering only
    {
        const auto firstSource = std::find(isSource.begin(), isSource.end(), 1);
        const auto firstSink = std::find(isSink.begin(), isSink.end(), 1);
        std::vector<char> noPred(n), noSucc(n);
        for (index_t v = 0; v < n; ++v) {
            noPred[v] = pred[v].empty();
            noSucc[v] = succ[v].empty();
        }
        if (firstSource != isSource.end()) {
            const index_t s0 = static_cast<index_t>(firstSource - isSource.begin());
            for (index_t v = 0; v < n; ++v) {
                if (!isSource[v] && noPred[v]) {
                    succ[s0].push_back(v);
                    pred[v].push_back(s0);
                }
            }
        }
        if (firstSink != isSink.end()) {
            const index_t t0 = static_cast<index_t>(firstSink - isSink.begin());
            for (index_t v = 0; v < n; ++v) {
                if (!isSink[v] && noSucc[v]) {
                    succ[v].push_back(t0);
                    pred[t0].push_back(v);
                }
            }
        }
    }
    auto topoOrder = [&]() {
        std::vector<index_t> indeg(n, 0);
        for (index_t v = 0; v < n; ++v) {
            indeg[v] = pred[v].size();
        }
        std::vector<index_t> order;
        std::deque<index_t> queue;
        for (index_t v = 0; v < n; ++v) {
            if (indeg[v] == 0) {
                queue.push_back(v);
            }
        }
        while (!queue.empty()) {
            index_t u = queue.front();
            queue.pop_front();
            order.push_back(u);
            for (index_t w : succ[u]) {
                if (--indeg[w] == 0) {
                    queue.push_back(w);
                }
            }
        }
        return order;
    };
    std::vector<index_t> topo = topoOrder();
    std::vector<index_t> asap(n, 0);
    for (index_t u : topo) {
        for (index_t w : succ[u]) {
            asap[w] = std::max(asap[w], asap[u] + 1);
        }
    }
    index_t height = 0;
    for (index_t v = 0; v < n; ++v) {
        height = std::max(height, asap[v]);
    }
    std::vector<index_t> alap(n, height);
    for (auto it = topo.rbegin(); it != topo.rend(); ++it) {
        index_t u = *it;
        if (succ[u].empty()) {
            alap[u] = height;
            continue;
        }
        index_t best = height;
        for (index_t w : succ[u]) {
            best = std::min(best, alap[w] - 1);
        }
        alap[u] = best;
    }
    auto span = [&](const std::vector<index_t>& layer) {
        double total = 0;
        for (index_t e = 0; e < m; ++e) {
            if (from[e] != to[e]) {
                total += static_cast<double>(layer[to[e]] - layer[from[e]]);
            }
        }
        return total;
    };
    std::vector<index_t> layer;
    switch (options.assignment) {
    case LayerAssignment::Asap:
        layer = asap;
        break;
    case LayerAssignment::Alap:
        layer = alap;
        break;
    default:
        layer = (span(alap) < span(asap)) ? alap : asap;
        break;
    }
    for (index_t v = 0; v < n; ++v) {
        if (isSource[v]) {
            layer[v] = 0;
        }
        if (isSink[v]) {
            layer[v] = height;
        }
    }
    // keep edges pointing down after the constraints
    for (index_t pass = 0; pass < n; ++pass) {
        bool changed = false;
        for (index_t u : topo) {
            for (index_t w : succ[u]) {
                if (layer[w] <= layer[u] && !isSink[w]) {
                    layer[w] = layer[u] + 1;
                    changed = true;
                }
            }
        }
        if (!changed) {
            break;
        }
    }
    index_t nbLayers = 0;
    for (index_t v = 0; v < n; ++v) {
        nbLayers = std::max(nbLayers, layer[v] + 1);
    }
    // 3. dummy nodes: virtual node ids n, n+1, ...
    std::vector<index_t> vlayer(layer);
    std::vector<std::vector<index_t>> chain(m); // virtual nodes along each edge, from -> to
    std::vector<std::vector<index_t>> vsucc(n), vpred(n);
    auto addVirtualEdge = [&](index_t a, index_t b) {
        vsucc[a].push_back(b);
        vpred[b].push_back(a);
    };
    for (index_t e = 0; e < m; ++e) {
        if (from[e] == to[e]) {
            continue;
        }
        index_t a = from[e];
        index_t la = vlayer[a];
        index_t lb = layer[to[e]];
        if (lb <= la) {
            continue;
        }
        index_t prev = a;
        for (index_t l = la + 1; l < lb; ++l) {
            index_t d = vlayer.size();
            vlayer.push_back(l);
            vsucc.emplace_back();
            vpred.emplace_back();
            chain[e].push_back(d);
            addVirtualEdge(prev, d);
            prev = d;
        }
        addVirtualEdge(prev, to[e]);
    }
    const index_t nv = vlayer.size();
    std::vector<std::vector<index_t>> layers(nbLayers);
    for (index_t v = 0; v < nv; ++v) {
        layers[vlayer[v]].push_back(v);
    }
    // 4. crossing reduction: barycenter sweeps; the connected components stay side by side
    index_t nbComponents = 0;
    std::vector<index_t> component = weakComponents(graph, nbComponents);
    component.resize(nv, 0);
    for (index_t e = 0; e < m; ++e) {
        for (index_t d : chain[e]) {
            component[d] = component[from[e]];
        }
    }
    std::vector<double> pos(nv, 0.);
    auto updatePos = [&]() {
        for (auto& L : layers) {
            for (index_t i = 0; i < L.size(); ++i) {
                pos[L[i]] = static_cast<double>(i);
            }
        }
    };
    updatePos();
    // two segments between adjacent layers cross when their ends are in strictly opposite
    // orders: sorted by (upper, lower) end, the crossings are the inversions of the lower ends,
    // counted with a Fenwick tree
    std::vector<std::pair<index_t, index_t>> segs;
    std::vector<index_t> fenwick;
    auto countCrossings = [&]() {
        double total = 0;
        for (index_t l = 0; l + 1 < nbLayers; ++l) {
            segs.clear();
            for (index_t a : layers[l]) {
                for (index_t b : vsucc[a]) {
                    segs.push_back({ static_cast<index_t>(pos[a]), static_cast<index_t>(pos[b]) });
                }
            }
            std::sort(segs.begin(), segs.end());
            const index_t width = layers[l + 1].size();
            fenwick.assign(width + 1, 0);
            index_t seen = 0;
            for (const auto& seg : segs) {
                index_t notAfter = 0;
                for (index_t i = seg.second + 1; i > 0; i &= i - 1) {
                    notAfter += fenwick[i];
                }
                total += static_cast<double>(seen - notAfter);
                for (index_t i = seg.second + 1; i <= width; i += i & (~i + 1)) {
                    fenwick[i]++;
                }
                ++seen;
            }
        }
        return total;
    };
    std::vector<std::vector<index_t>> bestLayers = layers;
    double bestCross = countCrossings();
    for (int sweep = 0; sweep < 12; ++sweep) {
        bool down = (sweep % 2 == 0);
        for (index_t k = 1; k < nbLayers; ++k) {
            index_t l = down ? k : nbLayers - 1 - k;
            auto& L = layers[l];
            // a node without neighbours on the swept side takes the mean of the other side
            // and goes before the nodes of equal mean
            std::vector<double> bary(L.size());
            std::vector<char> linked(L.size(), 1);
            for (index_t i = 0; i < L.size(); ++i) {
                const auto* refs = down ? &vpred[L[i]] : &vsucc[L[i]];
                if (refs->empty()) {
                    linked[i] = 0;
                    refs = down ? &vsucc[L[i]] : &vpred[L[i]];
                }
                if (refs->empty()) {
                    bary[i] = pos[L[i]];
                } else {
                    double acc = 0;
                    for (index_t q : *refs) {
                        acc += pos[q];
                    }
                    bary[i] = acc / static_cast<double>(refs->size());
                }
            }
            std::vector<index_t> idx(L.size());
            std::iota(idx.begin(), idx.end(), static_cast<index_t>(0));
            std::stable_sort(idx.begin(), idx.end(), [&](index_t a, index_t b) {
                if (component[L[a]] != component[L[b]]) {
                    return component[L[a]] < component[L[b]];
                }
                if (bary[a] != bary[b]) {
                    return bary[a] < bary[b];
                }
                return linked[a] < linked[b];
            });
            std::vector<index_t> sorted(L.size());
            for (index_t i = 0; i < L.size(); ++i) {
                sorted[i] = L[idx[i]];
            }
            L = sorted;
            for (index_t i = 0; i < L.size(); ++i) {
                pos[L[i]] = static_cast<double>(i);
            }
        }
        double cross = countCrossings();
        if (cross <= bestCross) {
            bestCross = cross;
            bestLayers = layers;
        }
    }
    layers = bestLayers;
    updatePos();
    // 5. coordinates: four aligned compactions balanced (Brandes and Koepf)
    std::vector<double> xc = balancedCoordinates(layers, vpred, vsucc, n);
    // the drawing starts at 1 across the layers
    {
        double low = 0;
        for (index_t v = 0; v < nv; ++v) {
            low = (v == 0) ? xc[v] : std::min(low, xc[v]);
        }
        for (index_t v = 0; v < nv; ++v) {
            xc[v] += 1.0 - low;
        }
    }
    // 6. output, oriented by direction: layers at 1, 2, ..., nbLayers
    auto place = [&](index_t v, double& px, double& py) {
        const double first = static_cast<double>(vlayer[v]) + 1.0;
        const double last = static_cast<double>(nbLayers - vlayer[v]);
        double across = xc[v];
        switch (options.direction) {
        case LayerDirection::Up:
            px = across;
            py = first;
            break;
        case LayerDirection::Left:
            px = last;
            py = across;
            break;
        case LayerDirection::Right:
            px = first;
            py = across;
            break;
        default:
            px = across;
            py = last;
            break;
        }
        // no negative zero in the output
        px += 0.0;
        py += 0.0;
    };
    for (index_t v = 0; v < n; ++v) {
        place(v, r.x[v], r.y[v]);
    }
    r.edgePaths.resize(m);
    for (index_t e = 0; e < m; ++e) {
        std::vector<Point3> path;
        index_t s = graph.edgeSource(e);
        index_t t = graph.edgeTarget(e);
        path.push_back({ r.x[s], r.y[s], 0. });
        std::vector<index_t> mids = chain[e];
        if (reversed[e]) {
            std::reverse(mids.begin(), mids.end());
        }
        for (index_t d : mids) {
            double px = 0, py = 0;
            place(d, px, py);
            path.push_back({ px, py, 0. });
        }
        path.push_back({ r.x[t], r.y[t], 0. });
        if (path.size() > 2) {
            const bool layersAlongY = options.direction != LayerDirection::Left
                && options.direction != LayerDirection::Right;
            path = smoothedLongEdge(path, layersAlongY);
        }
        r.edgePaths[e] = path;
    }
    return r;
}
//=============================================================================
// One alignment and compaction of Brandes and Koepf, toward the top-left: each node is
// aligned with a median upper neighbour, blocks are packed to the left with a unit spacing.
// upper[v] holds the upper neighbours of v sorted by position.
static std::vector<double>
alignedCompaction(const std::vector<std::vector<index_t>>& layers,
    const std::vector<std::vector<index_t>>& upper, const std::vector<index_t>& pos,
    const std::vector<char>& conflicts, const std::vector<std::vector<index_t>>& conflictUpper)
{
    const index_t nv = pos.size();
    std::vector<index_t> root(nv), align(nv);
    std::iota(root.begin(), root.end(), static_cast<index_t>(0));
    std::iota(align.begin(), align.end(), static_cast<index_t>(0));
    auto isMarked = [&](index_t u, index_t v) {
        if (!conflicts[v]) {
            return false;
        }
        const auto& marks = conflictUpper[v];
        return std::find(marks.begin(), marks.end(), u) != marks.end();
    };
    for (size_t l = 1; l < layers.size(); ++l) {
        double r = -1;
        for (index_t v : layers[l]) {
            const auto& ups = upper[v];
            const size_t d = ups.size();
            if (d == 0) {
                continue;
            }
            const size_t lowMedian = (d - 1) / 2;
            const size_t highMedian = d / 2;
            for (size_t m = lowMedian; m <= highMedian; ++m) {
                if (align[v] != v) {
                    break;
                }
                const index_t u = ups[m];
                if (!isMarked(u, v) && r < static_cast<double>(pos[u])) {
                    align[u] = v;
                    root[v] = root[u];
                    align[v] = root[v];
                    r = static_cast<double>(pos[u]);
                }
            }
        }
    }
    // left neighbour of each node in its layer
    std::vector<index_t> leftOf(nv, invalidIndex);
    for (const auto& L : layers) {
        for (size_t i = 1; i < L.size(); ++i) {
            leftOf[L[i]] = L[i - 1];
        }
    }
    const double undefinedX = std::numeric_limits<double>::quiet_NaN();
    std::vector<double> x(nv, undefinedX);
    std::vector<index_t> sink(nv);
    std::iota(sink.begin(), sink.end(), static_cast<index_t>(0));
    // separation constraints between classes: shift[left class] <= shift[right class] + gap
    std::vector<std::vector<std::pair<index_t, double>>> classGaps(nv);
    // iterative place_block: a frame per block root, walking its block
    struct Frame
    {
        index_t v;
        index_t w;
        bool waiting;
    };
    std::vector<Frame> stack;
    auto placeBlock = [&](index_t start) {
        if (!std::isnan(x[start])) {
            return;
        }
        x[start] = 0;
        stack.push_back({ start, start, false });
        while (!stack.empty()) {
            Frame& f = stack.back();
            const index_t v = f.v;
            const index_t w = f.w;
            if (leftOf[w] != invalidIndex) {
                const index_t u = root[leftOf[w]];
                if (!f.waiting && std::isnan(x[u])) {
                    f.waiting = true;
                    x[u] = 0;
                    stack.push_back({ u, u, false });
                    continue;
                }
                f.waiting = false;
                if (sink[v] == v) {
                    sink[v] = sink[u];
                }
                if (sink[v] != sink[u]) {
                    classGaps[sink[u]].push_back({ sink[v], x[v] - x[u] - 1.0 });
                } else {
                    x[v] = std::max(x[v], x[u] + 1.0);
                }
            }
            f.w = align[w];
            if (f.w == v) {
                stack.pop_back();
            }
        }
    };
    for (const auto& L : layers) {
        for (index_t v : L) {
            if (root[v] == v) {
                placeBlock(v);
            }
        }
    }
    // class shifts: as far right as the classes on their right allow
    const double unset = std::numeric_limits<double>::infinity();
    std::vector<double> shift(nv, unset);
    std::vector<char> state(nv, 0);
    std::vector<std::pair<index_t, size_t>> walk;
    for (index_t c = 0; c < nv; ++c) {
        if (sink[c] != c || state[c] != 0) {
            continue;
        }
        walk.push_back({ c, 0 });
        state[c] = 1;
        while (!walk.empty()) {
            auto& top = walk.back();
            const index_t k = top.first;
            if (top.second < classGaps[k].size()) {
                const index_t next = classGaps[k][top.second++].first;
                if (state[next] == 0) {
                    state[next] = 1;
                    walk.push_back({ next, 0 });
                }
                continue;
            }
            double value = classGaps[k].empty() ? 0.0 : unset;
            for (const auto& gap : classGaps[k]) {
                const double right = (shift[gap.first] == unset) ? 0.0 : shift[gap.first];
                value = std::min(value, right + gap.second);
            }
            shift[k] = value;
            state[k] = 2;
            walk.pop_back();
        }
    }
    std::vector<double> result(nv, 0.);
    for (index_t v = 0; v < nv; ++v) {
        const index_t c = sink[root[v]];
        result[v] = x[root[v]] + ((shift[c] == unset) ? 0.0 : shift[c]);
    }
    return result;
}
//=============================================================================
// Horizontal coordinates of a layered drawing: the four alignments of Brandes and Koepf
// (upper or lower medians, packed left or right), aligned on the narrowest one, then the
// mean of the two middle candidates of each node. Inner segments (between two virtual
// nodes) keep their vertical alignment.
static std::vector<double>
balancedCoordinates(const std::vector<std::vector<index_t>>& layers,
    const std::vector<std::vector<index_t>>& vpred, const std::vector<std::vector<index_t>>& vsucc,
    index_t realNodes)
{
    const index_t nv = vpred.size();
    const size_t h = layers.size();
    std::vector<index_t> pos(nv, 0);
    for (const auto& L : layers) {
        for (size_t i = 0; i < L.size(); ++i) {
            pos[L[i]] = static_cast<index_t>(i);
        }
    }
    auto isVirtual = [&](index_t v) { return v >= realNodes; };
    // type 1 conflicts: a non-inner segment crossing an inner segment is not aligned
    std::vector<char> conflicts(nv, 0);
    std::vector<std::vector<index_t>> conflictUpper(nv);
    for (size_t i = 0; i + 1 < h; ++i) {
        const auto& upperLayer = layers[i];
        const auto& lowerLayer = layers[i + 1];
        double k0 = -1;
        size_t l = 0;
        for (size_t l1 = 0; l1 < lowerLayer.size(); ++l1) {
            const index_t v = lowerLayer[l1];
            index_t innerUpper = invalidIndex;
            if (isVirtual(v)) {
                for (index_t u : vpred[v]) {
                    if (isVirtual(u)) {
                        innerUpper = u;
                    }
                }
            }
            if (l1 + 1 == lowerLayer.size() || innerUpper != invalidIndex) {
                double k1 = static_cast<double>(upperLayer.size());
                if (innerUpper != invalidIndex) {
                    k1 = static_cast<double>(pos[innerUpper]);
                }
                for (; l <= l1; ++l) {
                    const index_t w = lowerLayer[l];
                    for (index_t u : vpred[w]) {
                        const double k = static_cast<double>(pos[u]);
                        if ((k < k0 || k > k1) && !(isVirtual(u) && isVirtual(w))) {
                            conflicts[w] = 1;
                            conflictUpper[w].push_back(u);
                            conflicts[u] = 1;
                            conflictUpper[u].push_back(w);
                        }
                    }
                }
                k0 = k1;
            }
        }
    }
    std::vector<std::vector<double>> candidates;
    for (int vertical = 0; vertical < 2; ++vertical) {
        for (int horizontal = 0; horizontal < 2; ++horizontal) {
            // bring the wanted direction back to top-left: reverse the layer list for a
            // bottom alignment, reverse each layer for a right packing
            std::vector<std::vector<index_t>> L(layers);
            if (vertical == 1) {
                std::reverse(L.begin(), L.end());
            }
            if (horizontal == 1) {
                for (auto& row : L) {
                    std::reverse(row.begin(), row.end());
                }
            }
            std::vector<index_t> p(nv, 0);
            for (const auto& row : L) {
                for (size_t i = 0; i < row.size(); ++i) {
                    p[row[i]] = static_cast<index_t>(i);
                }
            }
            std::vector<std::vector<index_t>> upper(vertical == 0 ? vpred : vsucc);
            for (auto& row : upper) {
                std::sort(
                    row.begin(), row.end(), [&](index_t a, index_t b) { return p[a] < p[b]; });
            }
            std::vector<double> xs = alignedCompaction(L, upper, p, conflicts, conflictUpper);
            if (horizontal == 1) {
                for (double& value : xs) {
                    value = -value;
                }
            }
            candidates.push_back(xs);
        }
    }
    // align on the narrowest candidate: left packings on its minimum, right ones on its maximum
    std::vector<double> low(4), high(4);
    size_t narrowest = 0;
    for (size_t c = 0; c < 4; ++c) {
        low[c] = *std::min_element(candidates[c].begin(), candidates[c].end());
        high[c] = *std::max_element(candidates[c].begin(), candidates[c].end());
        if (high[c] - low[c] < high[narrowest] - low[narrowest]) {
            narrowest = c;
        }
    }
    for (size_t c = 0; c < 4; ++c) {
        const bool right = (c % 2) == 1;
        const double delta = right ? high[narrowest] - high[c] : low[narrowest] - low[c];
        for (double& value : candidates[c]) {
            value += delta;
        }
    }
    std::vector<double> xc(nv, 0.);
    for (index_t v = 0; v < nv; ++v) {
        double values[4]
            = { candidates[0][v], candidates[1][v], candidates[2][v], candidates[3][v] };
        std::sort(values, values + 4);
        xc[v] = (values[1] + values[2]) / 2;
    }
    return xc;
}
//=============================================================================
// A long edge crosses one layer per point of path: its cross-layer coordinate is a monotone
// piecewise cubic Hermite curve (pchip slopes) of the layer coordinate, sampled ten times
// between two layers.
static std::vector<Point3>
smoothedLongEdge(const std::vector<Point3>& path, bool layersAlongY)
{
    const size_t np = path.size();
    const int layerAxis = layersAlongY ? 1 : 0;
    const int crossAxis = layersAlongY ? 0 : 1;
    std::vector<double> a(np), delta(np - 1), slope(np, 0.);
    for (size_t k = 0; k < np; ++k) {
        a[k] = path[k][crossAxis];
    }
    for (size_t k = 0; k + 1 < np; ++k) {
        delta[k] = a[k + 1] - a[k];
    }
    auto sign = [](double v) { return (v > 0) - (v < 0); };
    for (size_t k = 1; k + 1 < np; ++k) {
        if (sign(delta[k - 1]) * sign(delta[k]) > 0) {
            slope[k] = 2. / (1. / delta[k - 1] + 1. / delta[k]);
        }
    }
    // three-point end slopes, kept shape-preserving
    auto endSlope = [&](double d0, double d1) {
        double d = (3. * d0 - d1) / 2.;
        if (sign(d) != sign(d0)) {
            return 0.;
        }
        if (sign(d0) != sign(d1) && std::fabs(d) > std::fabs(3. * d0)) {
            return 3. * d0;
        }
        return d;
    };
    slope[0] = endSlope(delta[0], delta[1]);
    slope[np - 1] = endSlope(delta[np - 2], delta[np - 3]);
    const int samples = 10;
    std::vector<Point3> curve;
    curve.reserve((np - 1) * samples + 1);
    for (size_t k = 0; k + 1 < np; ++k) {
        const double l0 = path[k][layerAxis];
        const double l1 = path[k + 1][layerAxis];
        for (int j = 0; j < samples; ++j) {
            const double t = static_cast<double>(j) / samples;
            const double t2 = t * t;
            const double t3 = t2 * t;
            const double across = (2 * t3 - 3 * t2 + 1) * a[k] + (t3 - 2 * t2 + t) * slope[k]
                + (-2 * t3 + 3 * t2) * a[k + 1] + (t3 - t2) * slope[k + 1];
            Point3 p = { 0., 0., 0. };
            p[layerAxis] = l0 + (l1 - l0) * t;
            p[crossAxis] = across;
            curve.push_back(p);
        }
    }
    curve.push_back(path[np - 1]);
    return curve;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
