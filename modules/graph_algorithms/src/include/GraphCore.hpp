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
// Internal graph core of Nelson.
//
// Pure C++17: no dependency on the interpreter, the types or the figures, so
// that any native module (NFlow, nmm, image processing...) can use it, even
// when the graph_algorithms user module is disabled.
//
// Conventions:
//  - nodes and edges are 0-based indices;
//  - an edge keeps the identifier given by the caller (stable across sorts);
//  - multigraphs are supported: self-loops and parallel edges are kept;
//  - every result is deterministic (stable sorts, no hash-order iteration).
//=============================================================================
#include <cstddef>
#include <cstdint>
#include <vector>
#include "nlsGraph_algorithms_exports.h"
//=============================================================================
namespace Nelson::GraphAlgorithms {
//=============================================================================
using index_t = std::size_t;
constexpr index_t invalidIndex = static_cast<index_t>(-1);
//=============================================================================
/**
 * Compressed adjacency: the neighbours of node v are
 * targets[offsets[v] .. offsets[v + 1]), reached through edges[...] (edge
 * positions in the graph edge list). Inside a node, entries are sorted by
 * neighbour then by edge position.
 */
struct Adjacency
{
    std::vector<index_t> offsets;
    std::vector<index_t> targets;
    std::vector<index_t> edges;
    index_t
    degree(index_t v) const
    {
        return offsets[v + 1] - offsets[v];
    }
};
//=============================================================================
#ifdef _MSC_VER
#pragma warning(push)
// These public C++ classes are built and consumed with the same MSVC runtime.
#pragma warning(disable : 4251)
#endif
class NLSGRAPH_ALGORITHMS_IMPEXP Graph
{
public:
    /**
     * Build a graph with nbNodes nodes from an edge list. Edge k goes from
     * source[k] to target[k]. ids[k] is the caller identifier of edge k; when
     * ids is empty, the identifier is the input position.
     * The edge list is kept as given; use canonicalize() to put it in the
     * standard order (see sortEdges).
     */
    Graph(index_t nbNodes, std::vector<index_t> source, std::vector<index_t> target, bool directed,
        std::vector<std::uint64_t> ids = {});

    index_t
    numNodes() const
    {
        return nbNodes;
    }
    index_t
    numEdges() const
    {
        return src.size();
    }
    bool
    isDirected() const
    {
        return directed;
    }
    index_t
    edgeSource(index_t e) const
    {
        return src[e];
    }
    index_t
    edgeTarget(index_t e) const
    {
        return dst[e];
    }
    std::uint64_t
    edgeId(index_t e) const
    {
        return ids[e];
    }

    /** Put edges in the standard order; returns the permutation applied (new -> old). */
    std::vector<index_t>
    canonicalize();

    /** Outgoing adjacency (all incident edges for an undirected graph). */
    const Adjacency&
    outAdjacency() const;
    /** Incoming adjacency (same as outAdjacency for an undirected graph). */
    const Adjacency&
    inAdjacency() const;

    /** Out-degree (degree for an undirected graph; a self-loop counts twice). */
    std::vector<index_t>
    outDegree() const;
    std::vector<index_t>
    inDegree() const;

    /** Sorted unique successors (neighbours for an undirected graph). */
    std::vector<index_t>
    successors(index_t v) const;
    std::vector<index_t>
    predecessors(index_t v) const;

    /** Positions of every edge from s to t (either direction when undirected), ascending. */
    std::vector<index_t>
    findEdges(index_t s, index_t t) const;

    /** True when the graph has parallel edges (self-loops alone do not count). */
    bool
    isMultigraph() const;

private:
    index_t nbNodes;
    bool directed;
    std::vector<index_t> src;
    std::vector<index_t> dst;
    std::vector<std::uint64_t> ids;
    mutable bool outValid = false;
    mutable bool inValid = false;
    mutable Adjacency outAdj;
    mutable Adjacency inAdj;
    void
    invalidate();
    Adjacency
    buildAdjacency(bool incoming) const;
};
//=============================================================================
/**
 * Forest given by a parent array (parent[v] == invalidIndex for a root).
 * Used for hierarchical diagrams (state machines, nested subsystems).
 */
class NLSGRAPH_ALGORITHMS_IMPEXP Hierarchy
{
public:
    /** Throws std::invalid_argument when the parent array has a cycle or an out-of-range entry. */
    explicit Hierarchy(const std::vector<index_t>& parent);

    index_t
    size() const
    {
        return parents.size();
    }
    index_t
    parent(index_t v) const
    {
        return parents[v];
    }
    index_t
    depth(index_t v) const
    {
        return depths[v];
    }
    /** Children of v in ascending order. */
    const std::vector<index_t>&
    children(index_t v) const
    {
        return childLists[v];
    }
    /** v first, then its parent, up to the root. */
    std::vector<index_t>
    ancestors(index_t v) const;
    /** True when a is v or an ancestor of v. */
    bool
    isAncestor(index_t a, index_t v) const;
    /** Lowest common ancestor, or invalidIndex when a and b are in different trees. */
    index_t
    lowestCommonAncestor(index_t a, index_t b) const;

private:
    std::vector<index_t> parents;
    std::vector<index_t> depths;
    std::vector<std::vector<index_t>> childLists;
};
//=============================================================================
} // namespace Nelson::GraphAlgorithms
#ifdef _MSC_VER
#pragma warning(pop)
#endif
//=============================================================================
