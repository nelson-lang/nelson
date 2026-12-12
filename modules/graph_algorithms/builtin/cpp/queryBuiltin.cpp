//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <set>
#include "queryBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
// Queries on the internal graph core. Graph given as (n, s, t, directed), 1-based.
//   ids = nelson.graph_algorithms.internal.query('successors', n, s, t, directed, node)
//   ids = nelson.graph_algorithms.internal.query('predecessors', n, s, t, directed, node)
//   ids = nelson.graph_algorithms.internal.query('neighbors', n, s, t, directed, node)   % union,
//   sorted idx = nelson.graph_algorithms.internal.query('findedge', n, s, t, directed, u, v)     %
//   first edge, 0 if none [idx, k] = nelson.graph_algorithms.internal.query('findedges', n, s, t,
//   directed, u, v) % all edges, pair index tf =
//   nelson.graph_algorithms.internal.query('ismultigraph', n, s, t, directed) [outdeg, indeg] =
//   nelson.graph_algorithms.internal.query('degree', n, s, t, directed)
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::queryBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5, 7);
    nargoutcheck(nLhs, 0, 2);
    const std::wstring op = argIn[0].asWideString();
    Graph graph = graphFromArguments(argIn, 1);
    ArrayOfVector retval;
    if (op == L"successors" || op == L"predecessors" || op == L"neighbors") {
        nargincheck(argIn, 6, 6);
        std::vector<index_t> nodes = toZeroBasedIndices(argIn[5], L"node");
        if (nodes.size() != 1 || nodes[0] >= graph.numNodes()) {
            Error(L"Nelson:graph_algorithms:invalidNode", L"Invalid node index.");
        }
        std::vector<index_t> result;
        if (op == L"successors") {
            result = graph.successors(nodes[0]);
        } else if (op == L"predecessors") {
            result = graph.predecessors(nodes[0]);
        } else {
            std::vector<index_t> a = graph.successors(nodes[0]);
            std::vector<index_t> b = graph.predecessors(nodes[0]);
            std::set<index_t> u(a.begin(), a.end());
            u.insert(b.begin(), b.end());
            result.assign(u.begin(), u.end());
        }
        retval << toDoubleColumn(result, 1);
        return retval;
    }
    if (op == L"findedge" || op == L"findedges") {
        nargincheck(argIn, 7, 7);
        std::vector<index_t> u = toZeroBasedIndices(argIn[5], L"s");
        std::vector<index_t> v = toZeroBasedIndices(argIn[6], L"t");
        if (u.size() == 1 && v.size() > 1) {
            u.assign(v.size(), u[0]);
        } else if (v.size() == 1 && u.size() > 1) {
            v.assign(u.size(), v[0]);
        }
        if (u.size() != v.size()) {
            Error(L"Nelson:graph_algorithms:endNodesSizeMismatch",
                L"Source and target node vectors must have the same number of elements.");
        }
        if (op == L"findedge") {
            std::vector<index_t> first(u.size(), 0);
            for (size_t k = 0; k < u.size(); ++k) {
                std::vector<index_t> found = graph.findEdges(u[k], v[k]);
                first[k] = found.empty() ? 0 : found[0] + 1;
            }
            retval << toDoubleColumn(first, 0);
            return retval;
        }
        std::vector<index_t> all;
        std::vector<index_t> pair;
        for (size_t k = 0; k < u.size(); ++k) {
            for (index_t e : graph.findEdges(u[k], v[k])) {
                all.push_back(e);
                pair.push_back(k);
            }
        }
        retval << toDoubleColumn(all, 1);
        if (nLhs > 1) {
            retval << toDoubleColumn(pair, 1);
        }
        return retval;
    }
    if (op == L"ismultigraph") {
        retval << ArrayOf::logicalScalar(graph.isMultigraph());
        return retval;
    }
    if (op == L"degree") {
        retval << toDoubleColumn(graph.outDegree(), 0);
        if (nLhs > 1) {
            retval << toDoubleColumn(graph.inDegree(), 0);
        }
        return retval;
    }
    Error(L"Nelson:graph_algorithms:invalidQuery", L"Unknown graph query.");
    return retval;
}
//=============================================================================
