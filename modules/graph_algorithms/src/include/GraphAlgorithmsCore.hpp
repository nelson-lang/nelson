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
// Traversals, connectivity, shortest paths and spanning trees of the internal
// graph core. Same conventions as GraphCore.hpp: 0-based nodes and edge
// positions, neighbours visited in increasing node index then edge position,
// deterministic results.
//=============================================================================
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>
#include "GraphCore.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
/** Error raised by the algorithms; kind tells the caller which message to show. */
#ifdef _MSC_VER
#pragma warning(push)
// Exceptions cross only between modules built with the same MSVC runtime.
#pragma warning(disable : 4275)
#endif
class NLSGRAPH_ALGORITHMS_IMPEXP GraphAlgorithmError : public std::runtime_error
{
public:
    enum class Kind
    {
        NegativeCycle,
        NotAcyclic,
        NegativeWeight,
        InvalidWeights
    };
    GraphAlgorithmError(Kind kind, const std::string& message)
        : std::runtime_error(message), errorKind(kind)
    {
    }
    Kind
    kind() const
    {
        return errorKind;
    }

private:
    Kind errorKind;
};
#ifdef _MSC_VER
#pragma warning(pop)
#endif
//=============================================================================
/** Union-find with path halving and union by size. */
#ifdef _MSC_VER
#pragma warning(push)
// DisjointSets is exchanged only between modules built with the same MSVC runtime.
#pragma warning(disable : 4251)
#endif
class NLSGRAPH_ALGORITHMS_IMPEXP DisjointSets
{
public:
    explicit DisjointSets(index_t n);
    index_t
    find(index_t v);
    /** Returns false when a and b were already in the same set. */
    bool
    unite(index_t a, index_t b);
    index_t
    size(index_t v)
    {
        return sizes[find(v)];
    }

private:
    std::vector<index_t> parents;
    std::vector<index_t> sizes;
};
#ifdef _MSC_VER
#pragma warning(pop)
#endif
//=============================================================================
// Graph search
//=============================================================================
enum class SearchEvent : int
{
    StartNode = 0,
    DiscoverNode = 1,
    FinishNode = 2,
    EdgeToNew = 3,
    EdgeToDiscovered = 4,
    EdgeToFinished = 5
};
/** Bit of an event in a search event mask. */
constexpr unsigned
searchEventBit(SearchEvent e)
{
    return 1u << static_cast<int>(e);
}
struct SearchRecord
{
    SearchEvent event;
    index_t node; // node events, invalidIndex otherwise
    index_t from; // edge events (from the visited node), invalidIndex otherwise
    index_t to;
    index_t edge;
};
/**
 * Breadth- or depth-first search from start. Only the events in mask are
 * recorded. With restart, the search continues from the smallest undiscovered
 * node until every node is discovered. An undirected edge is examined once.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<SearchRecord>
graphSearch(const Graph& graph, index_t start, bool depthFirst, unsigned mask, bool restart);
//=============================================================================
// Connectivity
//=============================================================================
/** Weak components (components of an undirected graph), numbered by smallest node. */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
weakComponents(const Graph& graph, index_t& count);
/**
 * Strong components (Tarjan). Numbered so that every edge between two
 * components goes from a smaller to a larger number (topological order).
 * For an undirected graph, same as weakComponents.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
strongComponents(const Graph& graph, index_t& count);
/** No cycle: directed acyclic graph, or forest for an undirected graph (a self-loop is a cycle). */
NLSGRAPH_ALGORITHMS_IMPEXP bool
isAcyclic(const Graph& graph);
/** True when the graph has a cycle (undirected: self-loop, parallel edges or a loop of edges). */
NLSGRAPH_ALGORITHMS_IMPEXP bool
hasCycles(const Graph& graph);
/**
 * Topological order of a directed acyclic graph.
 * stable = false: reverse postorder of a depth-first search started from the
 * nodes in increasing order. stable = true: lexicographically smallest order.
 * Throws GraphAlgorithmError(NotAcyclic).
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
topologicalSort(const Graph& graph, bool stable);
/** Edges (u, v), sorted, such that a nonempty path goes from u to v. */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<std::pair<index_t, index_t>>
transitiveClosure(const Graph& graph);
/**
 * Fewest edges with the same reachability. Each strong component becomes the
 * cycle of its nodes in increasing order; components are linked through their
 * smallest node. For a directed acyclic graph, the result is a subgraph.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<std::pair<index_t, index_t>>
transitiveReduction(const Graph& graph);
//=============================================================================
// Shortest paths
//=============================================================================
enum class PathMethod
{
    Unweighted,
    Positive,
    Mixed,
    Acyclic
};
struct ShortestPathTree
{
    std::vector<double> distance; // +inf when unreachable
    std::vector<index_t> parent; // previous node on the path (next node when reverse)
    std::vector<index_t> parentEdge; // edge to the parent, invalidIndex for none
};
/**
 * Single-source shortest paths. weights holds one value per edge (ignored for
 * Unweighted). reverse: paths ending at source (incoming edges). Among parallel
 * edges, the lightest (then the first) is used.
 * Throws GraphAlgorithmError (NegativeWeight, NegativeCycle, NotAcyclic).
 */
NLSGRAPH_ALGORITHMS_IMPEXP ShortestPathTree
shortestPaths(const Graph& graph, const std::vector<double>& weights, index_t source,
    PathMethod method, bool reverse = false);
//=============================================================================
// Spanning trees
//=============================================================================
struct SpanningForest
{
    std::vector<index_t> edges; // ascending edge positions
    std::vector<index_t> parent; // invalidIndex for roots and nodes outside the tree
    std::vector<bool> inTree;
};
/**
 * Minimum spanning tree of an undirected graph (prim: Prim from root;
 * otherwise Kruskal). forest: every component, the others rooted at their
 * smallest node; otherwise only the component of root.
 */
NLSGRAPH_ALGORITHMS_IMPEXP SpanningForest
minimumSpanningTree(
    const Graph& graph, const std::vector<double>& weights, index_t root, bool prim, bool forest);
//=============================================================================
// Flows
struct MaxFlowResult
{
    double value;
    std::vector<double> flow; // per edge, from source to target (signed when undirected)
    std::vector<bool> sourceSide; // minimum cut: nodes reachable from the source
};
/**
 * Maximum flow from source to sink (Dinic). capacity: one nonnegative finite
 * value per edge; an undirected edge carries flow in either direction.
 * Throws GraphAlgorithmError (InvalidWeights, NegativeWeight).
 */
NLSGRAPH_ALGORITHMS_IMPEXP MaxFlowResult
maxFlow(const Graph& graph, const std::vector<double>& capacity, index_t source, index_t sink);
struct MinCostFlowResult
{
    double value; // amount sent
    double cost;
    std::vector<double> flow; // per edge (signed when undirected)
};
/**
 * Cheapest flow of at most amount units from source to sink (successive
 * shortest paths with potentials); amount = +inf sends a maximum flow.
 * Throws GraphAlgorithmError(NegativeCycle) for a negative-cost cycle.
 */
NLSGRAPH_ALGORITHMS_IMPEXP MinCostFlowResult
minCostFlow(const Graph& graph, const std::vector<double>& capacity,
    const std::vector<double>& cost, index_t source, index_t sink, double amount);
/**
 * Edges of an Euler circuit (closed) or Euler trail (open) using every edge
 * once, in order (Hierholzer, neighbours in adjacency order). exists is false
 * when there is none. A circuit starts at the smallest node with edges, a trail
 * at its only possible start (smallest odd-degree node when undirected).
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
eulerTrail(const Graph& graph, bool closed, bool& exists);
/** Sorted unique edges between distinct components (bins: component of each node). */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<std::pair<index_t, index_t>>
condensationEdges(const Graph& graph, const std::vector<index_t>& bins);
// Structure
struct BiconnectedComponents
{
    std::vector<index_t> edgeBins; // component of each edge, invalidIndex for self-loops
    std::vector<index_t> cutVertices; // ascending
    index_t count;
};
/**
 * Biconnected components of an undirected graph (Tarjan, depth-first from the
 * nodes in increasing order). Components are numbered in the order they are
 * completed.
 */
NLSGRAPH_ALGORITHMS_IMPEXP BiconnectedComponents
biconnectedComponents(const Graph& graph);
/** Cycles or paths as node lists, with the edges between consecutive nodes. */
struct CycleList
{
    std::vector<std::vector<index_t>> nodes;
    std::vector<std::vector<index_t>> edges;
};
/**
 * Fundamental cycle basis of an undirected graph: breadth-first spanning tree
 * of each component from its node of largest degree, one cycle per edge
 * outside the tree, in edge order. Each cycle starts at its smallest node and
 * goes towards the smaller of that node's two neighbours on the cycle.
 */
NLSGRAPH_ALGORITHMS_IMPEXP CycleList
cycleBasis(const Graph& graph);
/**
 * Every simple path from source to target with minLength..maxLength edges, in
 * lexicographic order of nodes (then edges); at most maxCount paths.
 */
NLSGRAPH_ALGORITHMS_IMPEXP CycleList
allPaths(const Graph& graph, index_t source, index_t target, index_t maxCount, index_t maxLength,
    index_t minLength);
/**
 * Every cycle with minLength..maxLength edges, each starting at its smallest
 * node, in lexicographic order; an undirected cycle is listed once (towards the
 * smaller neighbour). Self-loops are cycles; at most maxCount cycles.
 */
NLSGRAPH_ALGORITHMS_IMPEXP CycleList
allCycles(const Graph& graph, index_t maxCount, index_t maxLength, index_t minLength);
/**
 * Isomorphism from g1 to g2 (backtracking with the VF2 feasibility rules).
 * nodeMap[v] is the node of g2 matched with node v of g1, edgeMap[e] the edge
 * of g2 matched with edge e of g1. Optional labels (one per node or edge, or
 * empty) must be preserved. Returns false when there is no isomorphism.
 */
NLSGRAPH_ALGORITHMS_IMPEXP bool
isomorphism(const Graph& g1, const Graph& g2, const std::vector<index_t>& nodeLabels1,
    const std::vector<index_t>& nodeLabels2, const std::vector<index_t>& edgeLabels1,
    const std::vector<index_t>& edgeLabels2, std::vector<index_t>& nodeMap,
    std::vector<index_t>& edgeMap);
// Centrality
/**
 * Closeness: (A / (N - 1))^2 / C for each node, A the number of nodes it
 * reaches (incoming: that reach it), C the sum of their distances; 0 when it
 * reaches no node. cost: one nonnegative value per edge, or empty (unit).
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<double>
closenessCentrality(const Graph& graph, const std::vector<double>& cost, bool incoming);
/**
 * Betweenness (Brandes): sum over pairs s, t of the fraction of shortest s-t
 * paths through the node, not normalized; halved for an undirected graph.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<double>
betweennessCentrality(const Graph& graph, const std::vector<double>& cost);
// Matching and sparse structure
/**
 * Pairs (row, column), sorted by column, minimizing (or maximizing) the sum
 * of the matched costs plus costUnmatched for each unmatched row and column.
 * cost is m-by-n, column-major; NaN and +Inf (-Inf when maximizing) forbid a pair.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<std::pair<index_t, index_t>>
matchPairs(
    const std::vector<double>& cost, index_t m, index_t n, double costUnmatched, bool maximize);
/** Structure of an m-by-n sparse matrix (compressed columns, rows ascending). */
struct SparsePattern
{
    index_t rows;
    index_t cols;
    std::vector<index_t> colPtr;
    std::vector<index_t> rowInd;
};
/** Maximum matching: row matched to each column, invalidIndex if unmatched. */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
maximumMatching(const SparsePattern& A);
struct DulmageMendelsohn
{
    std::vector<index_t> p; // row permutation
    std::vector<index_t> q; // column permutation
    std::vector<index_t> r; // fine block row boundaries (0-based, last = rows)
    std::vector<index_t> s; // fine block column boundaries
    index_t rr[5]; // coarse row boundaries
    index_t cc[5]; // coarse column boundaries
};
/** Dulmage-Mendelsohn decomposition: A(p, q) is block upper triangular. */
NLSGRAPH_ALGORITHMS_IMPEXP DulmageMendelsohn
dulmageMendelsohn(const SparsePattern& A);
/**
 * Elimination tree of a square matrix from the entries above the diagonal
 * (columnTree = false), or column elimination tree, tree of A'A (columnTree = true).
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
eliminationTree(const SparsePattern& A, bool columnTree);
/** Postorder of a forest: roots and children in increasing order. */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
treePostorder(const std::vector<index_t>& parent);
struct TreeLayout
{
    std::vector<double> x;
    std::vector<double> y;
    index_t height;
    index_t separator; // nodes from the root down to the first node without exactly one child
};
/** Coordinates of a forest drawing in the unit square (leaves spaced in postorder). */
NLSGRAPH_ALGORITHMS_IMPEXP TreeLayout
treeLayout(const std::vector<index_t>& parent, const std::vector<index_t>& post);
enum class SpectralKind
{
    PageRank,
    Eigenvector,
    Hubs,
    Authorities
};
/**
 * Power iteration centralities, weights one per edge (empty: 1). PageRank:
 * random surfer following an edge with followProbability, sinks spread to
 * every node. Eigenvector (undirected), hubs and authorities (directed) are
 * computed per weakly connected component and scaled by its share of nodes;
 * authorities are A' * hubs. Iterations stop when no value changes by more
 * than tolerance.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<double>
spectralCentrality(const Graph& graph, const std::vector<double>& weights, SpectralKind kind,
    double followProbability, double tolerance, index_t maxIterations);
// Insertion order: adjacency lists kept in the order their entries were added
/**
 * Kahn's topological sort with a FIFO queue: first the nodes without
 * predecessor in increasing index, then each node when its last predecessor
 * is taken, successors visited in list order. Each list entry counts as one
 * edge. When the graph has a cycle, the nodes on a cycle or after one are
 * missing from the result (size below the number of nodes).
 * Throws std::out_of_range for a successor index not below the list count.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
kahnOrder(const std::vector<std::vector<index_t>>& successors);
/**
 * Same FIFO sort, started from an explicit queue: `seeds` are taken first, in
 * that order, repeats included (a repeated seed is output again and its edges
 * are counted again). Other nodes join the queue only when the count of their
 * untaken predecessors drops to 0, so a node with no predecessor that is not a
 * seed is never output.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<index_t>
kahnOrder(const std::vector<std::vector<index_t>>& successors, const std::vector<index_t>& seeds);
/**
 * Strongly connected components (Tarjan, iterative): roots tried in increasing
 * index, successors in list order. Components come in completion order (each
 * after every component it reaches), members in stack pop order (the root of
 * the component last). Throws std::out_of_range for an invalid successor.
 */
NLSGRAPH_ALGORITHMS_IMPEXP std::vector<std::vector<index_t>>
tarjanComponents(const std::vector<std::vector<index_t>>& successors);
} // namespace Nelson::GraphAlgorithms
//=============================================================================
