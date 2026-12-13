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
#include <functional>
#include <limits>
#include <queue>
#include "GraphAlgorithmsCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
namespace {
    //=========================================================================
    // Distances from source along adjacency (breadth-first when cost is
    // empty, Dijkstra otherwise); order: nodes by nondecreasing distance;
    // sigma: number of shortest paths; preds: predecessor edges positions.
    struct SingleSource
    {
        std::vector<double> distance;
        std::vector<double> sigma;
        std::vector<std::vector<index_t>> preds;
        std::vector<index_t> order;
    };
    //=========================================================================
    void
    singleSource(const Graph& graph, const Adjacency& adj, const std::vector<double>& cost,
        index_t source, bool withPaths, SingleSource& r)
    {
        const index_t n = graph.numNodes();
        const double inf = std::numeric_limits<double>::infinity();
        r.distance.assign(n, inf);
        r.order.clear();
        if (withPaths) {
            r.sigma.assign(n, 0.0);
            r.preds.assign(n, {});
            r.sigma[source] = 1;
        }
        r.distance[source] = 0;
        if (cost.empty()) {
            std::deque<index_t> queue;
            queue.push_back(source);
            while (!queue.empty()) {
                index_t u = queue.front();
                queue.pop_front();
                r.order.push_back(u);
                for (index_t pos = adj.offsets[u]; pos < adj.offsets[u + 1]; ++pos) {
                    index_t w = adj.targets[pos];
                    if (w == u) {
                        continue;
                    }
                    if (r.distance[w] == inf) {
                        r.distance[w] = r.distance[u] + 1;
                        queue.push_back(w);
                    }
                    if (withPaths && r.distance[w] == r.distance[u] + 1) {
                        r.sigma[w] += r.sigma[u];
                        r.preds[w].push_back(u);
                    }
                }
            }
            return;
        }
        using Item = std::pair<double, index_t>;
        std::priority_queue<Item, std::vector<Item>, std::greater<Item>> heap;
        std::vector<bool> done(n, false);
        heap.push({ 0.0, source });
        while (!heap.empty()) {
            auto [d, u] = heap.top();
            heap.pop();
            if (done[u] || d > r.distance[u]) {
                continue;
            }
            done[u] = true;
            r.order.push_back(u);
            for (index_t pos = adj.offsets[u]; pos < adj.offsets[u + 1]; ++pos) {
                index_t w = adj.targets[pos];
                if (w == u) {
                    continue;
                }
                double nd = d + cost[adj.edges[pos]];
                if (nd < r.distance[w]) {
                    r.distance[w] = nd;
                    heap.push({ nd, w });
                    if (withPaths) {
                        r.sigma[w] = r.sigma[u];
                        r.preds[w].assign(1, u);
                    }
                } else if (withPaths && nd == r.distance[w] && !done[w]) {
                    r.sigma[w] += r.sigma[u];
                    r.preds[w].push_back(u);
                }
            }
        }
    }
    //=========================================================================
} // namespace
//=============================================================================
std::vector<double>
closenessCentrality(const Graph& graph, const std::vector<double>& cost, bool incoming)
{
    const index_t n = graph.numNodes();
    std::vector<double> c(n, 0.0);
    if (!cost.empty() && cost.size() != graph.numEdges()) {
        throw GraphAlgorithmError(GraphAlgorithmError::Kind::InvalidWeights, "invalid costs");
    }
    const Adjacency& adj
        = (incoming && graph.isDirected()) ? graph.inAdjacency() : graph.outAdjacency();
    SingleSource r;
    for (index_t v = 0; v < n; ++v) {
        singleSource(graph, adj, cost, v, false, r);
        double reached = 0, total = 0;
        for (index_t w = 0; w < n; ++w) {
            if (w != v && r.distance[w] < std::numeric_limits<double>::infinity()) {
                reached += 1;
                total += r.distance[w];
            }
        }
        if (reached > 0 && total > 0) {
            double f = reached / static_cast<double>(n - 1);
            c[v] = f * f / total;
        } else if (reached > 0) {
            c[v] = std::numeric_limits<double>::infinity();
        }
    }
    return c;
}
//=============================================================================
std::vector<double>
betweennessCentrality(const Graph& graph, const std::vector<double>& cost)
{
    const index_t n = graph.numNodes();
    std::vector<double> c(n, 0.0);
    if (!cost.empty() && cost.size() != graph.numEdges()) {
        throw GraphAlgorithmError(GraphAlgorithmError::Kind::InvalidWeights, "invalid costs");
    }
    const Adjacency& adj = graph.outAdjacency();
    SingleSource r;
    std::vector<double> delta(n);
    for (index_t s = 0; s < n; ++s) {
        singleSource(graph, adj, cost, s, true, r);
        std::fill(delta.begin(), delta.end(), 0.0);
        for (index_t k = r.order.size(); k-- > 0;) {
            index_t w = r.order[k];
            for (index_t v : r.preds[w]) {
                delta[v] += r.sigma[v] / r.sigma[w] * (1 + delta[w]);
            }
            if (w != s) {
                c[w] += delta[w];
            }
        }
    }
    if (!graph.isDirected()) {
        for (double& v : c) {
            v /= 2;
        }
    }
    return c;
}
//=============================================================================
std::vector<double>
spectralCentrality(const Graph& graph, const std::vector<double>& weights, SpectralKind kind,
    double followProbability, double tolerance, index_t maxIterations)
{
    const index_t n = graph.numNodes();
    const index_t m = graph.numEdges();
    std::vector<double> w = weights;
    if (w.empty()) {
        w.assign(m, 1.0);
    }
    if (w.size() != m) {
        throw GraphAlgorithmError(GraphAlgorithmError::Kind::InvalidWeights, "invalid weights");
    }
    // arcs (u -> v, weight): both directions of an undirected edge, a self-loop once
    std::vector<index_t> from, to;
    std::vector<double> value;
    for (index_t e = 0; e < m; ++e) {
        index_t u = graph.edgeSource(e), v = graph.edgeTarget(e);
        from.push_back(u);
        to.push_back(v);
        value.push_back(w[e]);
        if (!graph.isDirected() && u != v) {
            from.push_back(v);
            to.push_back(u);
            value.push_back(w[e]);
        }
    }
    const size_t arcs = from.size();
    std::vector<double> x(n, n > 0 ? 1.0 / static_cast<double>(n) : 0.0);
    if (n == 0) {
        return x;
    }
    auto maxChange = [](const std::vector<double>& a, const std::vector<double>& b,
                         const std::vector<index_t>& nodes) {
        double r = 0;
        for (index_t v : nodes) {
            r = std::max(r, std::fabs(a[v] - b[v]));
        }
        return r;
    };
    if (kind == SpectralKind::PageRank) {
        std::vector<double> outWeight(n, 0.0);
        for (size_t k = 0; k < arcs; ++k) {
            outWeight[from[k]] += value[k];
        }
        std::vector<index_t> all(n);
        for (index_t v = 0; v < n; ++v) {
            all[v] = v;
        }
        const double d = followProbability;
        const double nd = static_cast<double>(n);
        std::vector<double> next(n);
        for (index_t it = 0; it < maxIterations; ++it) {
            double sinks = 0;
            for (index_t v = 0; v < n; ++v) {
                if (outWeight[v] == 0) {
                    sinks += x[v];
                }
            }
            std::fill(next.begin(), next.end(), d * sinks / nd + (1 - d) / nd);
            for (size_t k = 0; k < arcs; ++k) {
                next[to[k]] += d * value[k] * x[from[k]] / outWeight[from[k]];
            }
            double change = maxChange(next, x, all);
            x.swap(next);
            if (change <= tolerance) {
                break;
            }
        }
        return x;
    }
    // per weakly connected component, scaled by its share of the nodes; all
    // components iterate together, each one stops when it has converged
    index_t count = 0;
    std::vector<index_t> bins = weakComponents(graph, count);
    std::vector<index_t> size(count, 0);
    std::vector<bool> touched(count, false);
    for (index_t v = 0; v < n; ++v) {
        ++size[bins[v]];
    }
    for (size_t k = 0; k < arcs; ++k) {
        touched[bins[from[k]]] = true;
    }
    std::vector<bool> active(count, true);
    std::vector<double> cur(n), next(n), tmp(n), total(count), change(count);
    for (index_t v = 0; v < n; ++v) {
        cur[v] = 1.0 / static_cast<double>(size[bins[v]]);
    }
    // authorities a = A' h, normalized per component, converge on their own change
    const bool authorities = kind == SpectralKind::Authorities;
    std::vector<double> authority(authorities ? cur : std::vector<double>());
    const bool eigen = kind == SpectralKind::Eigenvector;
    const index_t iterations = eigen ? std::max<index_t>(maxIterations, 1000) : maxIterations;
    const double tol = eigen ? 1e-12 : tolerance;
    // y = A' x (or y = x + A x for the symmetric eigenvector case)
    auto transposeProduct
        = [&](const std::vector<double>& in, std::vector<double>& out, bool addIdentity) {
              for (index_t v = 0; v < n; ++v) {
                  out[v] = (active[bins[v]] && addIdentity) ? in[v] : 0.0;
              }
              for (size_t k = 0; k < arcs; ++k) {
                  if (active[bins[from[k]]]) {
                      out[to[k]] += value[k] * in[from[k]];
                  }
              }
          };
    index_t remaining = count;
    for (index_t it = 0; it < iterations && remaining > 0; ++it) {
        if (eigen) {
            transposeProduct(cur, next, true);
        } else {
            // A * (A' * h)
            transposeProduct(cur, tmp, false);
            for (index_t v = 0; v < n; ++v) {
                next[v] = 0.0;
            }
            for (size_t k = 0; k < arcs; ++k) {
                if (active[bins[from[k]]]) {
                    next[from[k]] += value[k] * tmp[to[k]];
                }
            }
        }
        std::fill(total.begin(), total.end(), 0.0);
        std::fill(change.begin(), change.end(), 0.0);
        for (index_t v = 0; v < n; ++v) {
            if (active[bins[v]]) {
                total[bins[v]] += next[v];
            }
        }
        for (index_t v = 0; v < n; ++v) {
            index_t c = bins[v];
            if (!active[c] || total[c] == 0) {
                continue;
            }
            double y = next[v] / total[c];
            change[c] = std::max(change[c], std::fabs(y - cur[v]));
            cur[v] = y;
        }
        if (authorities) {
            transposeProduct(cur, tmp, false);
            std::fill(total.begin(), total.end(), 0.0);
            std::fill(change.begin(), change.end(), 0.0);
            for (index_t v = 0; v < n; ++v) {
                if (active[bins[v]]) {
                    total[bins[v]] += tmp[v];
                }
            }
            for (index_t v = 0; v < n; ++v) {
                index_t c = bins[v];
                if (!active[c] || total[c] == 0) {
                    continue;
                }
                double y = tmp[v] / total[c];
                change[c] = std::max(change[c], std::fabs(y - authority[v]));
                authority[v] = y;
            }
        }
        for (index_t c = 0; c < count; ++c) {
            if (active[c] && (total[c] == 0 || change[c] <= tol)) {
                active[c] = false;
                --remaining;
            }
        }
    }
    if (authorities) {
        cur.swap(authority);
    }
    std::fill(total.begin(), total.end(), 0.0);
    for (index_t v = 0; v < n; ++v) {
        total[bins[v]] += cur[v];
    }
    std::vector<double> result(n, 0.0);
    for (index_t v = 0; v < n; ++v) {
        index_t c = bins[v];
        const double share = static_cast<double>(size[c]) / static_cast<double>(n);
        if (!touched[c] && size[c] == 1) {
            result[v] = 1.0 / static_cast<double>(n);
        } else if (total[c] > 0) {
            result[v] = cur[v] / total[c] * share;
        } else {
            result[v] = share / static_cast<double>(size[c]);
        }
    }
    return result;
}
//=============================================================================
} // namespace Nelson::GraphAlgorithms
//=============================================================================
