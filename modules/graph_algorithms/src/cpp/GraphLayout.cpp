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
        // undirected: orient along a breadth-first search from the sources (or node 0 of each
        // component)
        auto nb = undirectedNeighbors(graph);
        std::vector<index_t> order(n, invalidIndex);
        index_t counter = 0;
        std::deque<index_t> queue;
        auto visit = [&](index_t root) {
            if (order[root] != invalidIndex) {
                return;
            }
            order[root] = counter++;
            queue.push_back(root);
            while (!queue.empty()) {
                index_t u = queue.front();
                queue.pop_front();
                for (index_t w : nb[u]) {
                    if (order[w] == invalidIndex) {
                        order[w] = counter++;
                        queue.push_back(w);
                    }
                }
            }
        };
        for (index_t v = 0; v < n; ++v) {
            if (isSource[v]) {
                visit(v);
            }
        }
        for (index_t v = 0; v < n; ++v) {
            visit(v);
        }
        for (index_t e = 0; e < m; ++e) {
            index_t s = graph.edgeSource(e);
            index_t t = graph.edgeTarget(e);
            if (order[s] <= order[t]) {
                from[e] = s;
                to[e] = t;
            } else {
                from[e] = t;
                to[e] = s;
                reversed[e] = 1;
            }
        }
    }
    // 2. layer assignment on the acyclic orientation
    std::vector<std::vector<index_t>> succ(n), pred(n);
    for (index_t e = 0; e < m; ++e) {
        if (from[e] != to[e]) {
            succ[from[e]].push_back(to[e]);
            pred[to[e]].push_back(from[e]);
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
    // 4. crossing reduction: barycenter sweeps
    std::vector<double> pos(nv, 0.);
    auto updatePos = [&]() {
        for (auto& L : layers) {
            for (index_t i = 0; i < L.size(); ++i) {
                pos[L[i]] = static_cast<double>(i);
            }
        }
    };
    updatePos();
    auto countCrossings = [&]() {
        double total = 0;
        for (index_t l = 0; l + 1 < nbLayers; ++l) {
            std::vector<std::pair<double, double>> segs;
            for (index_t a : layers[l]) {
                for (index_t b : vsucc[a]) {
                    segs.push_back({ pos[a], pos[b] });
                }
            }
            for (size_t i = 0; i < segs.size(); ++i) {
                for (size_t j = i + 1; j < segs.size(); ++j) {
                    if ((segs[i].first - segs[j].first) * (segs[i].second - segs[j].second) < 0) {
                        total += 1;
                    }
                }
            }
        }
        return total;
    };
    std::vector<std::vector<index_t>> bestLayers = layers;
    double bestCross = countCrossings();
    for (int sweep = 0; sweep < 12 && bestCross > 0; ++sweep) {
        bool down = (sweep % 2 == 0);
        for (index_t k = 1; k < nbLayers; ++k) {
            index_t l = down ? k : nbLayers - 1 - k;
            auto& L = layers[l];
            std::vector<double> bary(L.size());
            for (index_t i = 0; i < L.size(); ++i) {
                const auto& refs = down ? vpred[L[i]] : vsucc[L[i]];
                if (refs.empty()) {
                    bary[i] = pos[L[i]];
                } else {
                    double acc = 0;
                    for (index_t q : refs) {
                        acc += pos[q];
                    }
                    bary[i] = acc / static_cast<double>(refs.size());
                }
            }
            std::vector<index_t> idx(L.size());
            std::iota(idx.begin(), idx.end(), static_cast<index_t>(0));
            std::stable_sort(
                idx.begin(), idx.end(), [&](index_t a, index_t b) { return bary[a] < bary[b]; });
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
        if (cross < bestCross) {
            bestCross = cross;
            bestLayers = layers;
        }
    }
    layers = bestLayers;
    updatePos();
    // 5. coordinates: centre each layer, then pull nodes toward their neighbours' mean
    //    while keeping order and a unit spacing.
    std::vector<double> xc(nv, 0.);
    for (auto& L : layers) {
        double offset = -(static_cast<double>(L.size()) - 1) / 2;
        for (index_t i = 0; i < L.size(); ++i) {
            xc[L[i]] = offset + static_cast<double>(i);
        }
    }
    auto median = [](std::vector<double>& values) {
        std::sort(values.begin(), values.end());
        const size_t k = values.size();
        return (k % 2) ? values[k / 2] : (values[k / 2 - 1] + values[k / 2]) / 2;
    };
    for (int it = 0; it < 24; ++it) {
        const bool down = (it % 2 == 0);
        for (index_t step = 0; step < nbLayers; ++step) {
            const index_t l = down ? step : nbLayers - 1 - step;
            auto& L = layers[l];
            std::vector<double> desired(L.size());
            for (index_t i = 0; i < L.size(); ++i) {
                std::vector<double> refs;
                for (index_t q : (down ? vpred[L[i]] : vsucc[L[i]])) {
                    refs.push_back(xc[q]);
                }
                if (refs.empty()) {
                    for (index_t q : (down ? vsucc[L[i]] : vpred[L[i]])) {
                        refs.push_back(xc[q]);
                    }
                }
                desired[i] = refs.empty() ? xc[L[i]] : median(refs);
            }
            // left-to-right then right-to-left to respect the unit spacing
            for (index_t i = 0; i < L.size(); ++i) {
                double x = desired[i];
                if (i > 0) {
                    x = std::max(x, xc[L[i - 1]] + 1.0);
                }
                xc[L[i]] = x;
            }
            for (index_t i = L.size(); i-- > 1;) {
                if (xc[L[i - 1]] > xc[L[i]] - 1.0) {
                    xc[L[i - 1]] = xc[L[i]] - 1.0;
                }
            }
        }
    }
    // recentre the drawing on x = 0
    {
        double low = 0, high = 0;
        for (index_t v = 0; v < nv; ++v) {
            low = (v == 0) ? xc[v] : std::min(low, xc[v]);
            high = (v == 0) ? xc[v] : std::max(high, xc[v]);
        }
        const double middle = (low + high) / 2;
        for (index_t v = 0; v < nv; ++v) {
            xc[v] -= middle;
        }
    }
    // 6. output, oriented by direction
    auto place = [&](index_t v, double& px, double& py) {
        double along = static_cast<double>(vlayer[v]);
        double across = xc[v];
        switch (options.direction) {
        case LayerDirection::Up:
            px = across;
            py = along;
            break;
        case LayerDirection::Left:
            px = -along;
            py = across;
            break;
        case LayerDirection::Right:
            px = along;
            py = across;
            break;
        default:
            px = across;
            py = -along;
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
        r.edgePaths[e] = path;
    }
    return r;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
